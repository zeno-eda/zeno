{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Zeno.Lowering.Vector
-- Description : Whole-design unboxed contiguous-Word64 vector lowering pass
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Analyzes fixed-width @bit_vector@ and @std_logic_vector@ registers across an
-- entire design, packs them into contiguous unboxed @Word64@ pools, rewrites
-- hot instructions into explicit packed-vector IR ops with constant-bound
-- folding, and inserts explicit 'BoxVec'/'UnboxVec' only at cold boundaries.
module Zeno.Lowering.Vector
    ( VecSlotInfo (..)
    , VecArraySlotInfo (..)
    , VecLayout (..)
    , emptyVecLayout
    , vecWordCount
    , packBytesToWords
    , unpackWordsToBytes
    , packArrayBytesToWords
    , remapPureReg
    , collectStreamRegUses
    , collectConstIntsWith
    , collectImmutableGlobalInts
    , lowerDesignVectors
    , validateVecLayout
    )
where

import Data.Array (Array, bounds, listArray, (!))
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import Data.Maybe (isJust)
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , ForeignTypeDesc (..)
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ParamMode (..)
    , ResolveKind (..)
    , SignalDriverMap
    , SubprogId (..)
    , UnOpKind (..)
    , Value (..)
    , VecElemIndex (..)
    , VecRepKind (..)
    , VecSliceBounds (..)
    , VectorOp (..)
    , getDef
    , getUses
    , logic9ToWord8
    )

-- | Static layout descriptor for a single lowered unboxed vector register.
data VecSlotInfo = VecSlotInfo
    { vsiKind :: !VecRepKind
      -- ^ Element encoding ('VecBit' or 'VecLogic').
    , vsiWidth :: !Int
      -- ^ Exact static vector length in elements (@>= 1@).
    , vsiWordOff :: !Int
      -- ^ Zero-based starting word offset inside the flat @Word64@ pool.
    , vsiWordCount :: !Int
      -- ^ Contiguous @Word64@ count (@ceil(width/64)@ or @ceil(width/16)@).
    }
    deriving (Show, Eq)

-- | Static layout descriptor for a fixed-length 1D array of fixed-width unboxed vectors.
data VecArraySlotInfo = VecArraySlotInfo
    { vaiKind :: !VecRepKind
      -- ^ Element vector encoding ('VecBit' or 'VecLogic').
    , vaiElemWidth :: !Int
      -- ^ Exact static width of each vector element (@>= 1@).
    , vaiArrayLen :: !Int
      -- ^ Exact static number of elements in the array (@>= 1@).
    , vaiWordOff :: !Int
      -- ^ Zero-based starting @Word64@ offset inside the flat @Word64@ pool.
    , vaiElemWords :: !Int
      -- ^ Contiguous @Word64@ words per vector element.
    , vaiTotalWords :: !Int
      -- ^ Total @Word64@ words allocated (@vaiArrayLen * vaiElemWords@).
    }
    deriving (Show, Eq)

-- | Whole-design unboxed vector memory layout shared by VM and C backends.
data VecLayout = VecLayout
    { vlRegs :: !(IM.IntMap VecSlotInfo)
      -- ^ Lowered global register map (@MemIndex -> VecSlotInfo@).
    , vlVecArrays :: !(IM.IntMap VecArraySlotInfo)
      -- ^ Lowered global 1D vector-array map (@MemIndex -> VecArraySlotInfo@).
    , vlTotalWords :: !Int
      -- ^ Total @Word64@ slots required for the primary vector pool.
    , vlNextOff :: !(IM.IntMap Int)
      -- ^ Compact shadow word offset in @sig_next_vec@ (driver targets only).
    , vlNextTotalWords :: !Int
      -- ^ Total @Word64@ slots required for @sig_next_vec@.
    , vlLastOff :: !(IM.IntMap Int)
      -- ^ Compact shadow word offset in @sig_last_vec@ (tracked signals only).
    , vlLastTotalWords :: !Int
      -- ^ Total @Word64@ slots required for @sig_last_vec@.
    , vlCombOldOff :: !(IM.IntMap Int)
      -- ^ Compact shadow word offset in @comb_old_vec@ (CombDAG targets only).
    , vlCombOldTotalWords :: !Int
      -- ^ Total @Word64@ slots required for @comb_old_vec@.
    }
    deriving (Show, Eq)

-- | Empty vector layout used when unboxed vector lowering is disabled.
emptyVecLayout :: VecLayout
emptyVecLayout = VecLayout IM.empty IM.empty 0 IM.empty 0 IM.empty 0 IM.empty 0

-- | Number of contiguous @Word64@ registers required for @(kind, width)@.
vecWordCount :: VecRepKind -> Int -> Int
vecWordCount VecBit !w = max 1 ((w + 63) `div` 64)
vecWordCount VecLogic !w = max 1 ((w + 15) `div` 16)

-- | Pack a 'BS.ByteString' of bit/logic elements (leftmost at index 0) into
-- canonical @Word64@ words with unused trailing bits/nibbles zeroed.
packBytesToWords :: VecRepKind -> Int -> BS.ByteString -> [Word64]
packBytesToWords kind !w bs =
    [buildWord k | k <- [0 .. nWords - 1]]
    where
        !nWords = vecWordCount kind w
        !bsLen = BS.length bs
        byteAt !i
            | i < bsLen = BS.index bs i
            | otherwise = 0
        buildWord !k = case kind of
            VecBit ->
                let !base = k * 64
                    !lim = min 64 (w - base)
                    step !acc !j
                        | byteAt (base + j) .&. 1 /= 0 = acc .|. (1 `shiftL` j)
                        | otherwise = acc
                 in foldl' step 0 [0 .. lim - 1]
            VecLogic ->
                let !base = k * 16
                    !lim = min 16 (w - base)
                    step !acc !j =
                        let !nib = fromIntegral (byteAt (base + j) .&. 0xF) :: Word64
                         in acc .|. (nib `shiftL` (j * 4))
                 in foldl' step 0 [0 .. lim - 1]

-- | Unpack canonical @Word64@ words back into a 'BS.ByteString' of length @w@.
unpackWordsToBytes :: VecRepKind -> Int -> [Word64] -> BS.ByteString
unpackWordsToBytes kind !w ws =
    BS.pack [elemByte i | i <- [0 .. w - 1]]
    where
        !wArr = listArray (0, max 0 (length ws - 1)) (if null ws then [0] else ws)
        wordAt !idx
            | idx >= 0 && idx <= snd (bounds wArr) = wArr ! idx
            | otherwise = 0
        elemByte !i = case kind of
            VecBit ->
                let !word = wordAt (i `shiftR` 6)
                 in fromIntegral ((word `shiftR` (i .&. 63)) .&. 1) :: Word8
            VecLogic ->
                let !word = wordAt (i `shiftR` 4)
                 in fromIntegral ((word `shiftR` ((i .&. 15) * 4)) .&. 0xF) :: Word8

-- | Pack a homogeneous list of element 'BS.ByteString' values into contiguous
-- @Word64@ words for a lowered vector array.
packArrayBytesToWords :: VecRepKind -> Int -> [BS.ByteString] -> [Word64]
packArrayBytesToWords kind !elemW = concatMap (packBytesToWords kind elemW)

-- | Shift a register index (positive global slot or negative local frame slot)
-- by a non-negative slot offset @k@.
slotOffsetDir :: MemIndex -> Int -> MemIndex
slotOffsetDir !r !k
    | r < 0 = r - k
    | otherwise = r + k

-- | Remap a virtual register inside a pure subprogram body onto its static frame.
remapPureReg :: MemIndex -> MemIndex -> MemIndex
remapPureReg !fBase !r
    | r < 0 = fBase + abs r - 1
    | otherwise = r

-- | Collect all non-negative 'MemIndex' registers referenced across instruction streams.
collectStreamRegUses :: [[Instr]] -> IS.IntSet
collectStreamRegUses = foldl' addStream IS.empty
    where
        addStream = foldl' addInst
        addInst !s inst =
            foldl'
                (\a r -> if r >= 0 then IS.insert r a else a)
                s
                (maybe [] (: []) (getDef inst) ++ getUses inst)

-- | Descriptor of a pure subprogram's static frame & parameter mapping used by
-- the lowering pass without importing @LoweredDesign@ (avoiding cycles).
data PureSubRef = PureSubRef
    { psrId :: !Int
      -- ^ Numeric subprogram identifier.
    , psrFrameBase :: !MemIndex
      -- ^ Base static 'MemIndex' for the subprogram's dedicated frame.
    , psrParamOffsets :: ![(Int, ParamMode)]
      -- ^ Formal parameters as @(localOffset, mode)@ pairs.
    , psrReturnIdx :: !Int
      -- ^ Starting virtual slot of the return value (if any).
    , psrReturnCount :: !Int
      -- ^ Number of return slots (1 for scalar/vector return).
    , psrInsts :: ![Instr]
      -- ^ Unlowered instruction stream of the pure subprogram.
    }

-- | Canonical symbolic integer expression for inferring slice widths.
data SliceSym
    = SZero
    | SConstTerm !Int
    | SVar !Int
    | SBinSym !BinOpKind !SliceSym !SliceSym
    deriving (Eq, Ord)

-- | Run whole-design unboxed vector lowering on extracted design parts.
-- Returns @(newTotalMem, vecLayout, initVecValues, remainingInitValues,
-- mInitInsts', seqProcInsts', combNodeInsts', pureSubInsts')@.
lowerDesignVectors
    :: Int
    -> Int
    -> Int
    -> Int
    -> [(MemIndex, Value)]
    -> Maybe [Instr]
    -> [[Instr]]
    -> [([MemIndex], [Instr])]
    -> [(Int, MemIndex, [(Int, ParamMode)], Int, Int, [Instr])]
    -> [(Int, [ParamMode], [Instr])]
    -> SignalDriverMap
    -> IS.IntSet
    -> IS.IntSet
    -> ( Int
       , VecLayout
       , [(MemIndex, [Word64])]
       , [(MemIndex, Value)]
       , Maybe [Instr]
       , [[Instr]]
       , [[Instr]]
       , [(Int, [Instr])]
       )
lowerDesignVectors
    !maxWidth
    !maxArrLen
    !maxArrWords
    !totalMem
    initVals
    mInitInsts
    seqProcInsts
    combNodes
    pureSubSpecs
    coroSubInsts
    drivers
    trackedSigs
    amsRegs
        | maxWidth <= 0 =
            ( totalMem
            , emptyVecLayout
            , []
            , initVals
            , mInitInsts
            , seqProcInsts
            , map snd combNodes
            , [(sid, ins) | (sid, _, _, _, _, ins) <- pureSubSpecs]
            )
        | otherwise =
            ( finalMem
            , layout
            , initVecVals
            , initBoxVals
            , mInitInsts'
            , seqProcInsts'
            , combNodeInsts'
            , pureSubInsts'
            )
        where
            pureRefs =
                [ PureSubRef sid fBase pOffs rIdx rCnt ins
                | (sid, fBase, pOffs, rIdx, rCnt, ins) <- pureSubSpecs
                ]
            pureById = IM.fromList [(psrId r, r) | r <- pureRefs]

            -- Gather all instruction streams mapped to global MemIndex for analysis.
            allGlobalStreams :: [[Instr]]
            allGlobalStreams =
                maybe [] (: []) mInitInsts
                    ++ seqProcInsts
                    ++ map snd combNodes
                    ++ [ map (remapInstrWith (remapPureReg (psrFrameBase r))) (psrInsts r)
                       | r <- pureRefs
                       ]

            coroGlobalUses :: IS.IntSet
            coroGlobalUses = collectStreamRegUses [ins | (_, _, ins) <- coroSubInsts]

            coroModes :: IM.IntMap [ParamMode]
            coroModes = IM.fromList [(sid, modes) | (sid, modes, _) <- coroSubInsts]

            pureModes :: IM.IntMap [ParamMode]
            pureModes = IM.fromList [(psrId r, map snd (psrParamOffsets r)) | r <- pureRefs]

            globalConstInts :: IM.IntMap Int
            globalConstInts =
                collectImmutableGlobalInts
                    initVals
                    allGlobalStreams
                    pureModes
                    drivers
                    (IS.union amsRegs coroGlobalUses)

            rawVecElemSpec :: Value -> Maybe (VecRepKind, Int)
            rawVecElemSpec = \case
                VBitVector bs -> Just (VecBit, BS.length bs)
                VLogicVector bs -> Just (VecLogic, BS.length bs)
                _ -> Nothing

            initVecElemSpec :: Value -> Maybe (VecRepKind, Int)
            initVecElemSpec v = case rawVecElemSpec v of
                Just (k, w) | w >= 1 && w <= maxWidth -> Just (k, w)
                _ -> Nothing

            arrayVecSpec :: Value -> Maybe (Int, VecRepKind, Int)
            arrayVecSpec = \case
                VArray (e0 : es)
                    | maxArrLen > 0
                    , maxArrWords > 0
                    , n <= maxArrLen ->
                        case rawVecElemSpec e0 of
                            Just (k, w)
                                | w >= 1
                                , w <= maxWidth
                                , n * vecWordCount k w <= maxArrWords
                                , all (\e -> rawVecElemSpec e == Just (k, w)) es ->
                                    Just (n, k, w)
                            _ -> Nothing
                    where
                        !n = 1 + length es
                _ -> Nothing

            -- Step 1: Identify registers that can NEVER be scalar-vector lowered (forbidden set).
            forbidden0 :: IS.IntSet
            forbidden0 =
                foldl'
                    scanStreamForbidden
                    (IS.union amsRegs coroGlobalUses)
                    allGlobalStreams

            forbidden1 :: IS.IntSet
            forbidden1 = foldl' scanInitForbidden forbidden0 initVals

            scanInitForbidden !s (r, v)
                | isJust (initVecElemSpec v) = s
                | otherwise = IS.insert r s

            -- Infer constant slice widths (including sIdx == eIdx and structural symbolic offsets).
            inferStreamSliceWidths :: IM.IntMap Int -> [Instr] -> IM.IntMap Int
            inferStreamSliceWidths cInts insts =
                snd $ foldl' stepAff (IM.empty, IM.empty) (zip [0 ..] insts)
                where
                    -- Canonical symbolic integer representation: (depRegs, nonConstTerm, constOffset)
                    killReg r =
                        IM.filterWithKey (\k (deps, _, _) -> k /= r && not (IS.member r deps))
                    lookupVal aff r = case IM.lookup r aff of
                        Just v -> v
                        Nothing -> case IM.lookup r cInts of
                            Just c -> (IS.empty, SZero, c)
                            Nothing -> (IS.singleton r, SVar r, 0)
                    fullTerm b o
                        | o == 0 = b
                        | b == SZero = SConstTerm o
                        | otherwise = SBinSym OpAddInt b (SConstTerm o)
                    normAdd (d1, b1, o1) (d2, b2, o2)
                        | b1 == SZero = (d2, b2, o1 + o2)
                        | b2 == SZero = (d1, b1, o1 + o2)
                        | otherwise =
                            let !tb =
                                    if b1 <= b2
                                        then SBinSym OpAddInt b1 b2
                                        else SBinSym OpAddInt b2 b1
                             in (IS.union d1 d2, tb, o1 + o2)
                    normSub (d1, b1, o1) (d2, b2, o2)
                        | b2 == SZero = (d1, b1, o1 - o2)
                        | b1 == b2 = (IS.empty, SZero, o1 - o2)
                        | otherwise = (IS.union d1 d2, SBinSym OpSubInt b1 b2, o1 - o2)
                    normMul (d1, b1, o1) (d2, b2, o2)
                        | b1 == SZero && b2 == SZero = (IS.empty, SZero, o1 * o2)
                        | b2 == SZero && b1 /= SZero =
                            let !t =
                                    if b1 <= SConstTerm o2
                                        then SBinSym OpMulInt b1 (SConstTerm o2)
                                        else SBinSym OpMulInt (SConstTerm o2) b1
                             in (d1, t, o1 * o2)
                        | b1 == SZero && b2 /= SZero =
                            let !t =
                                    if b2 <= SConstTerm o1
                                        then SBinSym OpMulInt b2 (SConstTerm o1)
                                        else SBinSym OpMulInt (SConstTerm o1) b2
                             in (d2, t, o1 * o2)
                        | otherwise =
                            let !f1 = fullTerm b1 o1
                                !f2 = fullTerm b2 o2
                                !t =
                                    if f1 <= f2
                                        then SBinSym OpMulInt f1 f2
                                        else SBinSym OpMulInt f2 f1
                             in (IS.union d1 d2, t, 0)
                    stepAff (!aff, !widths) (pc, inst) = case inst of
                        LoadConst (VInt v) d ->
                            (IM.insert d (IS.empty, SZero, fromIntegral v) (killReg d aff), widths)
                        Move s d ->
                            let !p = lookupVal aff s
                             in (IM.insert d p (killReg d aff), widths)
                        BinOp op s1 s2 d
                            | op == OpAdd || op == OpAddInt ->
                                let !v = normAdd (lookupVal aff s1) (lookupVal aff s2)
                                 in (IM.insert d v (killReg d aff), widths)
                            | op == OpSub || op == OpSubInt ->
                                let !v = normSub (lookupVal aff s1) (lookupVal aff s2)
                                 in (IM.insert d v (killReg d aff), widths)
                            | op == OpMul || op == OpMulInt ->
                                let !v = normMul (lookupVal aff s1) (lookupVal aff s2)
                                 in (IM.insert d v (killReg d aff), widths)
                        LoadSlice _ sIdx eIdx _ _ _ d ->
                            let (_, b1, o1) = lookupVal aff sIdx
                                (_, b2, o2) = lookupVal aff eIdx
                                mLen = case (IM.lookup sIdx cInts, IM.lookup eIdx cInts) of
                                    (Just sv, Just ev) -> Just (abs (sv - ev) + 1)
                                    _
                                        | sIdx == eIdx -> Just 1
                                        | b1 == b2 -> Just (abs (o1 - o2) + 1)
                                        | otherwise -> Nothing
                                !widths' = case mLen of
                                    Just len
                                        | len >= 1 && len <= maxWidth -> IM.insert pc len widths
                                    _ -> widths
                             in (killReg d aff, widths')
                        Jump{} -> (IM.empty, widths)
                        JumpIf{} -> (IM.empty, widths)
                        JumpIfNot{} -> (IM.empty, widths)
                        Wait{} -> (IM.empty, widths)
                        Phi{} -> (IM.empty, widths)
                        _ -> case getDef inst of
                            Just d -> (killReg d aff, widths)
                            Nothing -> (aff, widths)

            scanStreamForbidden !s0 insts =
                let cInts = collectConstIntsWith globalConstInts insts
                    slW = inferStreamSliceWidths cInts insts
                 in foldl' (scanInstrForbidden slW cInts) s0 (zip [0 ..] insts)

            scanInstrForbidden slW cInts !s (pc, inst) = case inst of
                LoadConst v d
                    | isJust (initVecElemSpec v) -> s
                    | otherwise -> IS.insert d s
                AllocGC src cnt d ->
                    IS.insert d $
                        foldl' (\a k -> IS.insert (slotOffsetDir src k) a) s [0 .. max 0 (cnt - 1)]
                LoadGCField h _ d -> IS.insert h (IS.insert d s)
                StoreGCField h _ _ -> IS.insert h s
                LoadGCElem h _ d -> IS.insert h (IS.insert d s)
                StoreGCElem h _ _ -> IS.insert h s
                FreeGC h -> IS.insert h s
                SetGCBounds h l _ -> IS.insert h (IS.insert l s)
                ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> IS.insert t s
                ConstructArray _ d -> IS.insert d s
                InitArray d sz v -> case (IM.lookup sz cInts, v) of
                    (Just n, VBit _) | n >= 1 && n <= maxWidth -> s
                    (Just n, VLogic _) | n >= 1 && n <= maxWidth -> s
                    (Just n, VEnum e) | n >= 1 && n <= maxWidth && e >= 0 && e <= 8 -> s
                    _ -> IS.insert d s
                InitArrayDynamic d sz _ -> case IM.lookup sz cInts of
                    Just n | n >= 1 && n <= maxWidth -> s
                    _ -> IS.insert d s
                LoadArray{} -> s
                LoadRecordField r _ _ -> IS.insert r s
                StoreRecordField r _ _ -> IS.insert r s
                LoadArrayAttr _ _ _ d -> IS.insert d s
                Image _ _ d -> IS.insert d s
                Value _ _ d -> IS.insert d s
                Cast _ _ d -> IS.insert d s
                LoadEvent _ d -> IS.insert d s
                LoadLastEvent _ d -> IS.insert d s
                LoadLastActive _ d -> IS.insert d s
                LoadActive _ d -> IS.insert d s
                LoadTransaction _ d -> IS.insert d s
                LoadQuiet _ _ d -> IS.insert d s
                LoadStable _ _ d -> IS.insert d s
                LoadDriving _ d -> IS.insert d s
                EnumToInt _ d -> IS.insert d s
                IntToEnum _ d -> IS.insert d s
                Equ _ _ d -> IS.insert d s
                Above _ _ d -> IS.insert d s
                Dot _ d -> IS.insert d s
                Integ _ d -> IS.insert d s
                Delayed _ _ d -> IS.insert d s
                Tolerance _ d -> IS.insert d s
                Slew _ _ d -> IS.insert d s
                Laplace _ _ d -> IS.insert d s
                ZTransform _ _ d -> IS.insert d s
                BinOp op _ _ d
                    | isVectorResultBinOp op -> s
                    | otherwise -> IS.insert d s
                UnOp op _ d
                    | isVectorResultUnOp op -> s
                    | otherwise -> IS.insert d s
                LoadSlice _ _ _ _ _ _ d ->
                    if IM.member pc slW then s else IS.insert d s
                Call target _ d -> case target of
                    UserSubprog sid _
                        | IM.member (unSubId sid) pureById -> s
                        | otherwise -> IS.insert d s
                    NativeIntrinsic (IntrinVectorPkg vop) -> case vop of
                        VecToInteger _ -> s
                        VecToUnsigned _ -> s
                        VecToSigned _ -> s
                        VecResize _ _ -> s
                        VecIsX -> s
                        VecToHString -> s
                        VecAdd _ _ -> s
                        VecSub _ _ -> s
                        VecMul _ _ _ -> s
                        VecShiftLeft _ _ -> s
                        VecShiftRight _ _ -> s
                        VecRotLeft _ _ -> s
                        VecRotRight _ _ -> s
                        _ -> IS.insert d s
                    NativeIntrinsic (IntrinForeign fSpec) -> case fcRet fSpec of
                        Just (FtVec _ w) | w >= 1 && w <= maxWidth -> s
                        _ -> IS.insert d s
                    NativeIntrinsic _ -> IS.insert d s
                _ -> s

            unSubId (SubprogId sid) = sid

            -- Determine registers strictly proven to hold 1-bit scalar elements
            -- (VBit/VLogic) or signed integers (VInt), parameterized by current
            -- vector candidates so LoadArray on a lowered vector produces SKElem.
            inferScalarKinds
                :: IM.IntMap (Maybe (VecRepKind, Int)) -> (IS.IntSet, IS.IntSet, IS.IntSet)
            inferScalarKinds vecCands = (bitsSet, logicsSet, intsSet)
                where
                    skOtherInit =
                        IS.unions
                            [ amsRegs
                            , coroGlobalUses
                            , IS.fromList [r | (r, Just _) <- IM.toList vecCands]
                            ]
                    skFromInit = foldl' addInit IM.empty initVals
                        where
                            addInit !m (r, v) = case v of
                                VBit _ -> joinReg r 1 m
                                VLogic _ -> joinReg r 2 m
                                VEnum e
                                    | e >= 2 && e <= 8 -> joinReg r 2 m
                                    | e == 0 || e == 1 -> joinReg r 5 m
                                VInt _ -> joinReg r 3 m
                                _ -> joinReg r 4 m
                    skSeed = IS.foldl' (\acc r -> IM.insert r 4 acc) skFromInit skOtherInit

                    -- Lattice encoding: 1 = SKBit, 2 = SKLogic, 3 = SKInt, 4 = SKOther (top),
                    -- 5 = SKEnumSmall (VEnum 0/1, promoted to 1/2 only by Bit/Logic usage).
                    skOf !r !m
                        | r < 0 = 4 :: Int
                        | otherwise = IM.findWithDefault 0 r m

                    joinSK :: Int -> Int -> Int
                    joinSK 0 y = y
                    joinSK x 0 = x
                    joinSK 5 y | y == 1 || y == 2 || y == 5 = y
                    joinSK x 5 | x == 1 || x == 2 = x
                    joinSK x y
                        | x == y = x
                        | otherwise = 4

                    vecSK :: VecRepKind -> Int
                    vecSK VecBit = 1
                    vecSK VecLogic = 2

                    promoteSmall :: Int -> MemIndex -> IM.IntMap Int -> IM.IntMap Int
                    promoteSmall !sk !r !m
                        | skOf r m == 5 = joinReg r sk m
                        | otherwise = m

                    promoteVecElem :: MemIndex -> MemIndex -> IM.IntMap Int -> IM.IntMap Int
                    promoteVecElem !t !s !m = case IM.lookup t vecCands of
                        Just (Just (k, _)) -> promoteSmall (vecSK k) s m
                        _ -> m

                    joinReg :: MemIndex -> Int -> IM.IntMap Int -> IM.IntMap Int
                    joinReg !r !sk !m
                        | r < 0 || sk == 0 = m
                        | otherwise = case IM.lookup r m of
                            Nothing -> IM.insert r sk m
                            Just prev ->
                                let !nxt = joinSK prev sk
                                 in if nxt == prev then m else IM.insert r nxt m

                    stepSK !m = \case
                        LoadConst v d -> case v of
                            VBit _ -> joinReg d 1 m
                            VLogic _ -> joinReg d 2 m
                            VEnum e
                                | e >= 2 && e <= 8 -> joinReg d 2 m
                                | e == 0 || e == 1 -> joinReg d 5 m
                            VInt _ -> joinReg d 3 m
                            _ -> joinReg d 4 m
                        Move s d -> joinReg d (skOf s m) m
                        ScheduleAssign s t _ -> joinReg t (skOf s m) m
                        LoadLastValue s d -> joinReg d (skOf s m) m
                        LoadDrivingValue s d -> joinReg d (skOf s m) m
                        LoadArray a _ _ _ d -> case IM.lookup a vecCands of
                            Just (Just (VecBit, _)) -> joinReg d 1 m
                            Just (Just (VecLogic, _)) -> joinReg d 2 m
                            _ -> joinReg d 4 m
                        StoreArray a _ _ _ s -> promoteVecElem a s (joinReg a 4 m)
                        ScheduleArrayAssign s _ t _ -> promoteVecElem t s (joinReg t 4 m)
                        StoreSlice a _ _ _ _ _ s -> promoteVecElem a s (joinReg a 4 m)
                        ScheduleSliceAssign s _ _ _ _ _ t _ -> promoteVecElem t s (joinReg t 4 m)
                        CopyMem s d cnt ->
                            foldl'
                                ( \acc k ->
                                    joinReg (slotOffsetDir d k) (skOf (slotOffsetDir s k) acc) acc
                                )
                                m
                                [0 .. max 0 (cnt - 1)]
                        AllocGC s cnt d ->
                            joinReg d 4 $
                                foldl'
                                    (\acc k -> joinReg (slotOffsetDir s k) 4 acc)
                                    m
                                    [0 .. max 0 (cnt - 1)]
                        UnOp op s d
                            | op == OpNotBit -> promoteSmall 1 s (joinReg d 1 m)
                            | op == OpNotLogic -> promoteSmall 2 s (joinReg d 2 m)
                            | op `elem` bitUnOps -> joinReg d 1 m
                            | op `elem` logicUnOps -> joinReg d 2 m
                            | op == OpNegInt || op == OpAbsInt -> joinReg d 3 m
                            | op == OpNot && (skOf s m == 1 || skOf s m == 2) ->
                                joinReg d (skOf s m) m
                            | (op == OpNeg || op == OpAbs) && skOf s m == 3 -> joinReg d 3 m
                            | otherwise -> joinReg d 4 m
                        BinOp op s1 s2 d
                            | op `elem` bitBinOps ->
                                promoteSmall 1 s1 (promoteSmall 1 s2 (joinReg d 1 m))
                            | op `elem` logicBinOps ->
                                promoteSmall 2 s1 (promoteSmall 2 s2 (joinReg d 2 m))
                            | op `elem` intBinOps -> joinReg d 3 m
                            | op == OpConcatBitVec ->
                                promoteSmall 1 s1 (promoteSmall 1 s2 (joinReg d 4 m))
                            | op == OpConcatLogicVec ->
                                promoteSmall 2 s1 (promoteSmall 2 s2 (joinReg d 4 m))
                            | op == OpConcat
                            , Just (Just (k, _)) <- IM.lookup d vecCands ->
                                let !skK = vecSK k
                                 in promoteSmall skK s1 (promoteSmall skK s2 (joinReg d 4 m))
                            | op `elem` [OpAnd, OpOr, OpXor]
                                && skOf s1 m == skOf s2 m
                                && (skOf s1 m == 1 || skOf s1 m == 2) ->
                                joinReg d (skOf s1 m) m
                            | op `elem` [OpAdd, OpSub, OpMul, OpDiv, OpMod, OpRem, OpPow]
                                && skOf s1 m == 3
                                && skOf s2 m == 3 ->
                                joinReg d 3 m
                            | otherwise -> joinReg d 4 m
                        Resolve rk drvs d
                            | (rk == ResolveStdLogic || rk == ResolveBit) && not (null drvs) ->
                                joinReg d (foldl' (\acc r -> joinSK acc (skOf r m)) 0 drvs) m
                            | otherwise -> joinReg d 4 m
                        Call target acts d -> case target of
                            NativeIntrinsic (IntrinVectorPkg (VecToInteger _)) -> joinReg d 3 m
                            NativeIntrinsic (IntrinVectorPkg VecIsX) -> joinReg d 0 m
                            NativeIntrinsic (IntrinVectorPkg _) -> joinReg d 4 m
                            NativeIntrinsic (IntrinFixedPkg _) -> joinReg d 4 m
                            NativeIntrinsic (IntrinMath1 _) -> joinReg d 4 m
                            NativeIntrinsic (IntrinMath2 _) -> joinReg d 4 m
                            NativeIntrinsic (IntrinEnv _) -> joinReg d 4 m
                            NativeIntrinsic (IntrinForeign fSpec) ->
                                let m1 = case fcRet fSpec of
                                        Just FtInt -> joinReg d 3 m
                                        Just (FtVec _ _) -> m
                                        Just _ -> joinReg d 4 m
                                        Nothing -> m
                                    joinForeignArg acc (fa, act)
                                        | faMode fa == ParamIn = acc
                                        | otherwise = case faType fa of
                                            FtInt -> joinReg act 3 acc
                                            FtVec _ _ -> acc
                                            _ -> joinReg act 4 acc
                                 in foldl' joinForeignArg m1 (zip (fcArgs fSpec) acts)
                            UserSubprog sid _
                                | Just psr <- IM.lookup (unSubId sid) pureById ->
                                    let fBase = psrFrameBase psr
                                        stepArg !acc (act, (off, md)) =
                                            let !fReg = fBase + off
                                                !acc1 = joinReg fReg (skOf act acc) acc
                                             in if md == ParamOut || md == ParamInOut
                                                    then joinReg act (skOf fReg acc1) acc1
                                                    else acc1
                                        !m1 = foldl' stepArg m (zip acts (psrParamOffsets psr))
                                        !rCnt = psrReturnCount psr
                                        !retBase = fBase + abs (psrReturnIdx psr) - 1
                                     in if psrReturnIdx psr /= 0 && rCnt >= 1
                                            then
                                                foldl'
                                                    ( \acc k ->
                                                        joinReg
                                                            (slotOffsetDir d k)
                                                            (skOf (retBase + k) acc)
                                                            acc
                                                    )
                                                    m1
                                                    [0 .. rCnt - 1]
                                            else joinReg d 4 m1
                            _ ->
                                foldl' (\acc r -> joinReg r 4 acc) (joinReg d 4 m) acts
                        inst -> case getDef inst of
                            Just d -> joinReg d 4 m
                            Nothing -> m

                    bitUnOps =
                        [ OpNotBit
                        , OpReduceAndBitVec
                        , OpReduceOrBitVec
                        , OpReduceXorBitVec
                        ]
                    logicUnOps =
                        [ OpNotLogic
                        , OpReduceAndLogicVec
                        , OpReduceOrLogicVec
                        , OpReduceXorLogicVec
                        ]
                    bitBinOps = [OpAndBit, OpOrBit, OpXorBit]
                    logicBinOps = [OpAndLogic, OpOrLogic, OpXorLogic]
                    intBinOps =
                        [ OpAddInt
                        , OpSubInt
                        , OpMulInt
                        , OpDivInt
                        , OpModInt
                        , OpRemInt
                        , OpPowInt
                        ]

                    propDriversSK m =
                        IM.foldlWithKey'
                            ( \acc sig drvMap ->
                                let allRegs = sig : IM.elems drvMap
                                    joined = foldl' (\a r -> joinSK a (skOf r acc)) 0 allRegs
                                 in if joined == 0
                                        then acc
                                        else foldl' (\a r -> joinReg r joined a) acc allRegs
                            )
                            m
                            drivers

                    goSK :: Int -> IM.IntMap Int -> IM.IntMap Int
                    goSK 0 m = m
                    goSK !n m =
                        let !m1 = foldl' (\acc ins -> foldl' stepSK acc ins) m allGlobalStreams
                            !m2 = propDriversSK m1
                         in if m2 == m then m else goSK (n - 1) m2

                    finalSK = goSK 8 skSeed
                    bitsSet = IS.fromList [r | (r, 1) <- IM.toList finalSK]
                    logicsSet = IS.fromList [r | (r, 2) <- IM.toList finalSK]
                    intsSet = IS.fromList [r | (r, 3) <- IM.toList finalSK]

            pureFrameRegs :: IS.IntSet
            pureFrameRegs =
                IS.fromList
                    [ remapPureReg (psrFrameBase psr) r
                    | psr <- pureRefs
                    , inst <- psrInsts psr
                    , r <- maybe [] (: []) (getDef inst) ++ getUses inst
                    , r < 0
                    ]

            multiDrvSet :: IS.IntSet
            multiDrvSet =
                IM.foldlWithKey'
                    ( \acc sig drvMap ->
                        foldl' (flip IS.insert) (IS.insert sig acc) (IM.elems drvMap)
                    )
                    IS.empty
                    drivers

            arrForbidden0 :: IS.IntSet
            arrForbidden0
                | maxArrLen <= 0 || maxArrWords <= 0 = IS.empty
                | otherwise =
                    foldl'
                        scanStreamArrForbidden
                        (IS.unions [amsRegs, coroGlobalUses, multiDrvSet, pureFrameRegs])
                        allGlobalStreams

            arrForbidden1 :: IS.IntSet
            arrForbidden1
                | maxArrLen <= 0 || maxArrWords <= 0 = IS.empty
                | otherwise = foldl' scanInitArrForbidden arrForbidden0 initVals

            scanInitArrForbidden !s (r, v) =
                if isJust (arrayVecSpec v) then s else IS.insert r s

            scanStreamArrForbidden !s0 insts =
                let cInts = collectConstIntsWith globalConstInts insts
                 in foldl' (scanInstrArrForbidden cInts) s0 insts

            scanInstrArrForbidden cInts !s inst = case inst of
                LoadConst v d -> if isJust (arrayVecSpec v) then s else IS.insert d s
                InitArray d sz v ->
                    let s1 = IS.insert sz s
                     in case (IM.lookup sz cInts, initVecElemSpec v) of
                            (Just n, Just (k, w))
                                | n >= 1 && n <= maxArrLen && n * vecWordCount k w <= maxArrWords ->
                                    s1
                            _ -> IS.insert d s1
                InitArrayDynamic d sz el ->
                    let s1 = IS.insert sz (IS.insert el s)
                     in case IM.lookup sz cInts of
                            Just n | n >= 1 && n <= maxArrLen -> s1
                            _ -> IS.insert d s1
                ConstructArray xs d ->
                    let s1 = foldl' (flip IS.insert) s xs
                        n = length xs
                     in if n >= 1 && n <= maxArrLen then s1 else IS.insert d s1
                LoadArray _ i b _ d -> foldl' (flip IS.insert) s [i, b, d]
                StoreArray _ i b _ src -> foldl' (flip IS.insert) s [i, b, src]
                ScheduleArrayAssign src idx _ _ -> IS.insert src (IS.insert idx s)
                ScheduleArraySliceAssign src idx l r b _ _ _ _ ->
                    foldl' (flip IS.insert) s [src, idx, l, r, b]
                Move{} -> s
                CopyMem{} -> s
                ScheduleAssign{} -> s
                LoadLastValue{} -> s
                LoadDrivingValue{} -> s
                LoadArrayAttr _ _ _ d -> IS.insert d s
                Wait{} -> s
                other ->
                    foldl'
                        (\acc reg -> if reg >= 0 then IS.insert reg acc else acc)
                        s
                        (maybe [] (: []) (getDef other) ++ getUses other)

            -- Step 2: Joint fixed-point width & kind inference across vectors and 1D vector arrays.
            seedCands :: IM.IntMap (Maybe (VecRepKind, Int))
            seedCands = foldl' seedInit IM.empty initVals
                where
                    seedInit m (r, v) = case initVecElemSpec v of
                        Just kw -> joinCand forbidden1 r kw m
                        Nothing -> m

            seedArrCands :: IM.IntMap (Maybe (Int, VecRepKind, Int))
            seedArrCands
                | maxArrLen <= 0 || maxArrWords <= 0 = IM.empty
                | otherwise = foldl' seedArrInit IM.empty initVals
                where
                    seedArrInit m (r, v) = case arrayVecSpec v of
                        Just spec -> joinCand arrForbidden1 r spec m
                        Nothing -> m

            streamConsts :: [(IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, [Instr])]
            streamConsts = map mkStreamInfo allGlobalStreams
                where
                    mkStreamInfo ins =
                        let cInts = collectConstIntsWith globalConstInts ins
                            slW = inferStreamSliceWidths cInts ins
                            enumSizes =
                                IM.fromListWith
                                    (\_ _ -> -1)
                                    [ (d, n)
                                    | InitArray d sz (VEnum e) <- ins
                                    , e >= 0 && e <= 8
                                    , Just n <- [IM.lookup sz cInts]
                                    , n >= 1 && n <= maxWidth
                                    ]
                         in (cInts, enumSizes, slW, ins)

            sk0 :: (IS.IntSet, IS.IntSet, IS.IntSet)
            sk0 = inferScalarKinds IM.empty

            cands0 :: IM.IntMap (Maybe (VecRepKind, Int))
            cands0 = runVecInfer IM.empty sk0

            arrCands0 :: IM.IntMap (Maybe (Int, VecRepKind, Int))
            arrCands0 = runArrInfer cands0

            cands1 :: IM.IntMap (Maybe (VecRepKind, Int))
            cands1 = runVecInfer arrCands0 (inferScalarKinds cands0)

            arrCands1 :: IM.IntMap (Maybe (Int, VecRepKind, Int))
            arrCands1 = runArrInfer cands1

            inferredCands :: IM.IntMap (Maybe (VecRepKind, Int))
            inferredCands = runVecInfer arrCands1 (inferScalarKinds cands1)

            inferredArrCands :: IM.IntMap (Maybe (Int, VecRepKind, Int))
            inferredArrCands = arrCands1

            runArrInfer
                :: IM.IntMap (Maybe (VecRepKind, Int)) -> IM.IntMap (Maybe (Int, VecRepKind, Int))
            runArrInfer vecC
                | maxArrLen <= 0 || maxArrWords <= 0 = IM.empty
                | otherwise = fixpoint 8 seedArrCands
                where
                    fixpoint 0 m = m
                    fixpoint !n m =
                        let m1 =
                                foldl'
                                    (\acc (cInts, _, _, ins) -> foldl' (propArrInstr cInts) acc ins)
                                    m
                                    streamConsts
                         in if m1 == m then m else fixpoint (n - 1) m1

                    propArrCopy s d m = case IM.lookup s m of
                        Just (Just spec) -> joinCand arrForbidden1 d spec m
                        _ -> m

                    propArrBoth a b m = propArrCopy b a (propArrCopy a b m)

                    propArrInstr cInts !m inst = case inst of
                        LoadConst v d -> case arrayVecSpec v of
                            Just spec -> joinCand arrForbidden1 d spec m
                            Nothing -> m
                        InitArray d sz v -> case (IM.lookup sz cInts, initVecElemSpec v) of
                            (Just n, Just (k, w))
                                | n >= 1 && n <= maxArrLen && n * vecWordCount k w <= maxArrWords ->
                                    joinCand arrForbidden1 d (n, k, w) m
                            _ -> m
                        InitArrayDynamic d sz el -> case (IM.lookup sz cInts, IM.lookup el vecC) of
                            (Just n, Just (Just (k, w)))
                                | n >= 1 && n <= maxArrLen && n * vecWordCount k w <= maxArrWords ->
                                    joinCand arrForbidden1 d (n, k, w) m
                            _ -> m
                        ConstructArray (x0 : xs) d ->
                            let n = 1 + length xs
                             in case IM.lookup x0 vecC of
                                    Just (Just (k, w))
                                        | n <= maxArrLen
                                            && n * vecWordCount k w <= maxArrWords
                                            && all (\x -> IM.lookup x vecC == Just (Just (k, w))) xs ->
                                            joinCand arrForbidden1 d (n, k, w) m
                                    _ -> m
                        Move s d -> propArrBoth s d m
                        CopyMem src dst cnt ->
                            foldl'
                                ( \acc k ->
                                    propArrBoth (slotOffsetDir src k) (slotOffsetDir dst k) acc
                                )
                                m
                                [0 .. max 0 (cnt - 1)]
                        ScheduleAssign s t _ -> propArrBoth s t m
                        LoadLastValue s d -> propArrBoth s d m
                        LoadDrivingValue s d -> propArrBoth s d m
                        _ -> m

            runVecInfer
                :: IM.IntMap (Maybe (Int, VecRepKind, Int))
                -> (IS.IntSet, IS.IntSet, IS.IntSet)
                -> IM.IntMap (Maybe (VecRepKind, Int))
            runVecInfer arrC (bitsSet, logicsSet, intsSet) = fixpoint 8 seedCands
                where
                    elemKindOf !r
                        | IS.member r bitsSet = Just VecBit
                        | IS.member r logicsSet = Just VecLogic
                        | otherwise = Nothing
                    fixpoint 0 m = m
                    fixpoint !n m =
                        let m1 =
                                foldl'
                                    ( \acc (cInts, enumSizes, slW, ins) ->
                                        foldl' (propInstr cInts enumSizes slW) acc (zip [0 ..] ins)
                                    )
                                    m
                                    streamConsts
                            m2 = propDrivers m1
                         in if m2 == m then m else fixpoint (n - 1) m2

                    propDrivers m =
                        IM.foldlWithKey'
                            ( \acc sig drvMap ->
                                let drvs = IM.elems drvMap
                                    allRegs = sig : drvs
                                    cands = [IM.lookup r acc | r <- allRegs]
                                 in case [kw | Just (Just kw) <- cands] of
                                        (kw : rest)
                                            | all (== kw) rest
                                                && all (\r -> not (IS.member r forbidden1)) allRegs
                                                && not (any (== Just Nothing) cands) ->
                                                foldl'
                                                    (\a r -> joinCand forbidden1 r kw a)
                                                    acc
                                                    allRegs
                                        [] -> acc
                                        _ -> foldl' (\a r -> IM.insert r Nothing a) acc allRegs
                            )
                            m
                            drivers

                    propInstr cInts enumSizes slW !m (pc, inst) = case inst of
                        LoadConst v d -> case initVecElemSpec v of
                            Just kw -> joinCand forbidden1 d kw m
                            Nothing -> m
                        InitArray d sz v -> case (IM.lookup sz cInts, v) of
                            (Just n, VBit _)
                                | n >= 1 && n <= maxWidth -> joinCand forbidden1 d (VecBit, n) m
                            (Just n, VLogic _)
                                | n >= 1 && n <= maxWidth -> joinCand forbidden1 d (VecLogic, n) m
                            (Just n, VEnum e)
                                | n >= 1 && n <= maxWidth && e >= 2 && e <= 8 ->
                                    joinCand forbidden1 d (VecLogic, n) m
                            _ -> m
                        StoreArray a _ _ _ el ->
                            case IM.lookup a arrC of
                                Just (Just (_, k, ew)) -> joinCand forbidden1 el (k, ew) m
                                _ -> case (IM.lookup a enumSizes, elemKindOf el) of
                                    (Just n, Just k)
                                        | n >= 1 && n <= maxWidth -> joinCand forbidden1 a (k, n) m
                                    _ -> m
                        StoreSlice a _ _ _ _ _ src ->
                            case (IM.lookup a enumSizes, IM.lookup src m) of
                                (Just n, Just (Just (k, _)))
                                    | n >= 1 && n <= maxWidth -> joinCand forbidden1 a (k, n) m
                                _ -> m
                        InitArrayDynamic d sz el -> case (IM.lookup sz cInts, elemKindOf el) of
                            (Just n, Just k)
                                | n >= 1 && n <= maxWidth -> joinCand forbidden1 d (k, n) m
                            _ -> m
                        Move s d -> propBoth s d m
                        CopyMem src dst cnt ->
                            foldl'
                                (\acc k -> propBoth (slotOffsetDir src k) (slotOffsetDir dst k) acc)
                                m
                                [0 .. max 0 (cnt - 1)]
                        ScheduleAssign s t _ -> propCopy s t m
                        LoadLastValue s d -> propBoth s d m
                        LoadDrivingValue s d -> propBoth s d m
                        Resolve rk drvs d
                            | rk == ResolveStdLogic || rk == ResolveBit ->
                                case [kw | r <- drvs, Just (Just kw) <- [IM.lookup r m]] of
                                    (kw : rest)
                                        | all (== kw) rest && length rest + 1 == length drvs ->
                                            joinCand forbidden1 d kw m
                                    _ -> m
                            | otherwise -> m
                        UnOp op s d
                            | op == OpNotBitVec || op == OpNotLogicVec -> propBoth s d m
                            | otherwise -> m
                        BinOp op s1 s2 d -> case op of
                            OpConcatBitVec -> propConcatKind (Just VecBit) s1 s2 d m
                            OpConcatLogicVec -> propConcatKind (Just VecLogic) s1 s2 d m
                            OpConcat -> propConcatKind Nothing s1 s2 d m
                            _
                                | isSymVecBitwiseOp op ->
                                    case [kw | r <- [s1, s2, d], Just (Just kw) <- [IM.lookup r m]] of
                                        (kw : rest)
                                            | all (== kw) rest ->
                                                foldl'
                                                    (\acc r -> joinCand forbidden1 r kw acc)
                                                    m
                                                    [s1, s2, d]
                                        _ -> m
                                | isShiftVecBinOp op ->
                                    propBoth d s1 m
                                | otherwise -> m
                        LoadSlice a _ _ _ _ _ d ->
                            case (IM.lookup a m, IM.lookup pc slW) of
                                (Just (Just (k, _)), Just len) ->
                                    joinCand forbidden1 d (k, len) m
                                _ -> m
                        LoadArray a _ _ _ d ->
                            case IM.lookup a arrC of
                                Just (Just (_, k, ew)) -> joinCand forbidden1 d (k, ew) m
                                _ -> m
                        ScheduleArrayAssign s _ t _ ->
                            case IM.lookup t arrC of
                                Just (Just (_, k, ew)) -> joinCand forbidden1 s (k, ew) m
                                _ -> m
                        Call (NativeIntrinsic (IntrinVectorPkg vop)) acts d -> case (vop, acts) of
                            (VecToUnsigned isBit, [_, lenReg]) ->
                                propSizedVec cInts isBit lenReg d m
                            (VecToSigned isBit, [_, lenReg]) -> propSizedVec cInts isBit lenReg d m
                            (VecResize _ isBit, [_, lenReg]) -> propSizedVec cInts isBit lenReg d m
                            (VecSub _ _, [a]) -> propBoth a d m
                            (VecAdd _ _, [a, b]) -> propArithBin a b d m
                            (VecSub _ _, [a, b]) -> propArithBin a b d m
                            (VecMul _ isBit True, [a, b]) ->
                                propConcatKind (Just (if isBit then VecBit else VecLogic)) a b d m
                            (VecMul _ _ False, [a, b]) -> propArithBin a b d m
                            (VecShiftLeft _ isBit, [a, _]) -> propShift isBit a d m
                            (VecShiftRight _ isBit, [a, _]) -> propShift isBit a d m
                            (VecRotLeft _ isBit, [a, _]) -> propShift isBit a d m
                            (VecRotRight _ isBit, [a, _]) -> propShift isBit a d m
                            _ -> m
                        Call (NativeIntrinsic (IntrinForeign fSpec)) acts d ->
                            let propArg acc (fa, act) = case faType fa of
                                    FtVec k w
                                        | w >= 1 && w <= maxWidth ->
                                            joinCand forbidden1 act (k, w) acc
                                    _ -> acc
                                m1 = foldl' propArg m (zip (fcArgs fSpec) acts)
                             in case fcRet fSpec of
                                    Just (FtVec k w)
                                        | w >= 1 && w <= maxWidth -> joinCand forbidden1 d (k, w) m1
                                    _ -> m1
                        Call (UserSubprog sid _) acts d
                            | Just psr <- IM.lookup (unSubId sid) pureById ->
                                let fBase = psrFrameBase psr
                                    stepArg acc (act, (off, md)) =
                                        let fReg = fBase + off
                                            a1 = propCopy act fReg acc
                                         in if md == ParamOut || md == ParamInOut
                                                then propCopy fReg act a1
                                                else a1
                                    m1 = foldl' stepArg m (zip acts (psrParamOffsets psr))
                                    rCnt = psrReturnCount psr
                                    retBase = fBase + abs (psrReturnIdx psr) - 1
                                 in if psrReturnIdx psr /= 0 && rCnt >= 1
                                        then
                                            foldl'
                                                ( \acc k ->
                                                    propBoth (slotOffsetDir d k) (retBase + k) acc
                                                )
                                                m1
                                                [0 .. rCnt - 1]
                                        else m1
                        _ -> m

                    propSizedVec cInts isBit lenReg d m
                        | Just len <- IM.lookup lenReg cInts
                        , len >= 1 && len <= maxWidth =
                            joinCand forbidden1 d (if isBit then VecBit else VecLogic, len) m
                        | otherwise = m

                    propCopy s d m = case IM.lookup s m of
                        Just (Just kw) -> joinCand forbidden1 d kw m
                        _ -> m

                    propBoth a b m = propCopy b a (propCopy a b m)

                    propShift isBit a d m =
                        let kReq = if isBit then VecBit else VecLogic
                            propIfKind src dst acc = case IM.lookup src acc of
                                Just (Just (k, _)) | k == kReq -> propCopy src dst acc
                                _ -> acc
                         in propIfKind d a (propIfKind a d m)

                    propArithBin a b d m = case (IM.lookup a m, IM.lookup b m) of
                        (Just (Just (k1, w1)), Just (Just (k2, w2)))
                            | k1 == k2 && max w1 w2 <= maxWidth ->
                                joinCand forbidden1 d (k1, max w1 w2) m
                        (Just (Just (k1, w1)), _)
                            | IS.member b intsSet ->
                                joinCand forbidden1 d (k1, w1) m
                        (_, Just (Just (k2, w2)))
                            | IS.member a intsSet ->
                                joinCand forbidden1 d (k2, w2) m
                        _ -> m

                    propConcatKind mReq s1 s2 d m =
                        let kindOk k = case mReq of
                                Just kr -> k == kr
                                Nothing -> True
                         in case (IM.lookup s1 m, IM.lookup s2 m) of
                                (Just (Just (k1, w1)), Just (Just (k2, w2)))
                                    | kindOk k1 && k1 == k2 && w1 + w2 <= maxWidth ->
                                        joinCand forbidden1 d (k1, w1 + w2) m
                                (Just (Just (k1, w1)), _)
                                    | kindOk k1 && elemKindOf s2 == Just k1 && w1 + 1 <= maxWidth ->
                                        joinCand forbidden1 d (k1, w1 + 1) m
                                (_, Just (Just (k2, w2)))
                                    | kindOk k2 && elemKindOf s1 == Just k2 && 1 + w2 <= maxWidth ->
                                        joinCand forbidden1 d (k2, 1 + w2) m
                                _ -> case (elemKindOf s1, elemKindOf s2) of
                                    (Just k1, Just k2)
                                        | kindOk k1 && k1 == k2 && 2 <= maxWidth ->
                                            joinCand forbidden1 d (k1, 2) m
                                    _ -> m

            -- Fixed-point demotion: any register mutated in-place (not via getDef) by
            -- an instruction that cannot be lowered to a Vec* op must be demoted to
            -- boxed, because wrapBoundary cannot write back to signal/in-place targets.
            initialAccepted0 :: IM.IntMap (VecRepKind, Int)
            initialAccepted0 =
                IM.fromList
                    [ (r, kw)
                    | (r, Just kw@(k, w)) <- IM.toAscList inferredCands
                    , not (IS.member r forbidden1)
                    , w >= 1 && w <= maxWidth
                    , k == VecBit || k == VecLogic
                    ]

            initialArrAccepted0 :: IM.IntMap (Int, VecRepKind, Int)
            initialArrAccepted0 =
                IM.fromList
                    [ (r, spec)
                    | (r, Just spec@(n, k, w)) <- IM.toAscList inferredArrCands
                    , not (IS.member r arrForbidden1)
                    , not (IM.member r initialAccepted0)
                    , n >= 1 && n <= maxArrLen
                    , w >= 1 && w <= maxWidth
                    , n * vecWordCount k w <= maxArrWords
                    , k == VecBit || k == VecLogic
                    ]

            ((finalAccepted, finalArrAccepted), (finalBitSet0, finalLogicSet0, finalIntSet0)) =
                demoteFix (initialAccepted0, initialArrAccepted0)
                where
                    demoteFix (!acc, !arrAcc) =
                        let sk@(bitsNow, logicsNow, _) = inferScalarKinds (IM.map Just acc)
                            elemsNow = IS.union bitsNow logicsNow
                            elemKindNow !r
                                | IS.member r bitsNow = Just VecBit
                                | IS.member r logicsNow = Just VecLogic
                                | otherwise = Nothing
                            bad0 = IM.foldlWithKey' (checkDriverGroup acc) IS.empty drivers
                            (bad1, badA1) =
                                foldl'
                                    (checkStream elemsNow elemKindNow acc arrAcc)
                                    (bad0, IS.empty)
                                    allGlobalStreams
                            (bad2, badA2) =
                                foldl'
                                    ( \(b, ba) psr ->
                                        checkStreamWith
                                            elemsNow
                                            elemKindNow
                                            (remapPureReg (psrFrameBase psr))
                                            acc
                                            arrAcc
                                            (b, ba)
                                            (psrInsts psr)
                                    )
                                    (bad1, badA1)
                                    pureRefs
                         in if IS.null bad2 && IS.null badA2
                                then ((acc, arrAcc), sk)
                                else
                                    demoteFix
                                        ( IS.foldl' (flip IM.delete) acc bad2
                                        , IS.foldl' (flip IM.delete) arrAcc badA2
                                        )

                    checkDriverGroup acc !bad sig drvMap =
                        let members = sig : IM.elems drvMap
                            lookups = map (`IM.lookup` acc) members
                         in case [kw | Just kw <- lookups] of
                                [] -> bad
                                (kw0 : rest)
                                    | length (kw0 : rest) == length members && all (== kw0) rest ->
                                        bad
                                    | otherwise ->
                                        foldl'
                                            (flip IS.insert)
                                            bad
                                            [r | r <- members, IM.member r acc]

                    checkStream elemsNow elemKindNow acc arrAcc =
                        checkStreamWith elemsNow elemKindNow id acc arrAcc

                    checkStreamWith elemsNow elemKindNow regMap acc arrAcc !badPair insts =
                        foldl' step badPair insts
                        where
                            cInts = collectConstIntsWith globalConstInts insts
                            vOf r = IM.lookup (regMap r) acc
                            vaOf r = IM.lookup (regMap r) arrAcc
                            demote r (!b, !ba) =
                                let mr = regMap r
                                 in (if IM.member mr acc then IS.insert mr b else b, ba)
                            demoteA r (!b, !ba) =
                                let mr = regMap r
                                 in (b, if IM.member mr arrAcc then IS.insert mr ba else ba)
                            checkArrPair !s !d !accB = case (vaOf s, vaOf d) of
                                (Nothing, Nothing) -> accB
                                (Just sp1, Just sp2) | sp1 == sp2 -> accB
                                _ -> demoteA s (demoteA d accB)
                            step !bb = \case
                                Move s d -> checkArrPair s d bb
                                CopyMem src dst cnt ->
                                    foldl'
                                        ( \accB k ->
                                            checkArrPair
                                                (slotOffsetDir src k)
                                                (slotOffsetDir dst k)
                                                accB
                                        )
                                        bb
                                        [0 .. max 0 (cnt - 1)]
                                LoadLastValue s d -> checkArrPair s d bb
                                LoadDrivingValue s d -> checkArrPair s d bb
                                ScheduleAssign s t _ ->
                                    let bb1 = case (vOf s, vOf t) of
                                            (Just kw1, Just kw2) | kw1 == kw2 -> bb
                                            (_, Just _) -> demote t bb
                                            _ -> bb
                                     in checkArrPair s t bb1
                                ScheduleSliceAssign s _ _ _ _ _ t _ ->
                                    case (vOf s, vOf t) of
                                        (Just (k1, _), Just (k2, _)) | k1 == k2 -> bb
                                        (Nothing, Just _)
                                            | IS.member (regMap s) elemsNow -> bb
                                        (_, Just _) -> demote t bb
                                        _ -> bb
                                ScheduleArrayAssign s _ t _ ->
                                    let bb1 = case (vOf s, vOf t) of
                                            (Nothing, Just _)
                                                | IS.member (regMap s) elemsNow -> bb
                                            (_, Just _) -> demote t bb
                                            _ -> bb
                                     in case (vOf s, vaOf t) of
                                            (Just (k1, w1), Just (_, k2, w2))
                                                | k1 == k2
                                                    && w1 == w2
                                                    && not (IS.member (regMap t) multiDrvSet) ->
                                                    bb1
                                            (_, Just _) -> demoteA t bb1
                                            _ -> bb1
                                ScheduleArraySliceAssign s _ _ _ _ _ _ t _ ->
                                    let bb1 = demote t bb
                                     in case (vOf s, vaOf t) of
                                            (Just (k1, _), Just (_, k2, _))
                                                | k1 == k2 && not (IS.member (regMap t) multiDrvSet) ->
                                                    bb1
                                            (Nothing, Just (_, k2, _))
                                                | elemKindNow (regMap s) == Just k2
                                                    && not (IS.member (regMap t) multiDrvSet) ->
                                                    bb1
                                            (_, Just _) -> demoteA t bb1
                                            _ -> bb1
                                StoreSlice a _ _ _ _ _ s ->
                                    case (vOf a, vOf s) of
                                        (Just (k1, _), Just (k2, _)) | k1 == k2 -> bb
                                        (Just _, Nothing)
                                            | IS.member (regMap s) elemsNow -> bb
                                        (Just _, _) -> demote a bb
                                        _ -> bb
                                LoadArray a _ _ _ d ->
                                    let bb1 = case (vOf a, vOf d) of
                                            (Just _, Just _) -> demote d bb
                                            _ -> bb
                                     in case (vaOf a, vOf d) of
                                            (Just (_, k, ew), Just (kd, wd))
                                                | k == kd && ew == wd -> bb1
                                            (Just _, _) -> demoteA a bb1
                                            _ -> bb1
                                StoreArray a _ _ _ s ->
                                    let bb1 = case (vOf a, vOf s) of
                                            (Just _, Nothing) -> bb
                                            (Just _, Just _) -> demote a bb
                                            _ -> bb
                                     in case (vaOf a, vOf s) of
                                            (Just (_, k, ew), Just (ks, ws))
                                                | k == ks && ew == ws -> bb1
                                            (Just _, _) -> demoteA a bb1
                                            _ -> bb1
                                ConstructArray xs d -> case vaOf d of
                                    Nothing -> bb
                                    Just (n, k, ew)
                                        | length xs == n && all (\x -> vOf x == Just (k, ew)) xs ->
                                            bb
                                        | otherwise -> demoteA d bb
                                InitArray a sz v ->
                                    let bb1 = case (vOf a, IM.lookup sz cInts, v) of
                                            (Nothing, _, _) -> bb
                                            (Just (VecBit, w), Just n, VBit _)
                                                | w == n && n >= 1 && n <= maxWidth -> bb
                                            (Just (VecLogic, w), Just n, VLogic _)
                                                | w == n && n >= 1 && n <= maxWidth -> bb
                                            (Just (VecBit, w), Just n, VEnum e)
                                                | w == n && e >= 0 && e <= 1 -> bb
                                            (Just (VecLogic, w), Just n, VEnum e)
                                                | w == n && e >= 0 && e <= 8 -> bb
                                            _ -> demote a bb
                                     in case (vaOf a, IM.lookup sz cInts, initVecElemSpec v) of
                                            (Nothing, _, _) -> bb1
                                            (Just (n, k, ew), Just n', Just (kv, wv))
                                                | n == n' && k == kv && ew == wv -> bb1
                                            _ -> demoteA a bb1
                                InitArrayDynamic a sz el ->
                                    let bb1 = case ( vOf a
                                                   , IM.lookup sz cInts
                                                   , elemKindNow (regMap el)
                                                   ) of
                                            (Nothing, _, _) -> bb
                                            (Just (k, w), Just n, Just ek) | k == ek && w == n -> bb
                                            _ -> demote a bb
                                     in case (vaOf a, IM.lookup sz cInts, vOf el) of
                                            (Nothing, _, _) -> bb1
                                            (Just (n, k, ew), Just n', Just (ke, we))
                                                | n == n' && k == ke && ew == we -> bb1
                                            _ -> demoteA a bb1
                                StoreRecordField a _ _ -> demote a bb
                                Resolve rk drvs d ->
                                    case vOf d of
                                        Just kw
                                            | (rk == ResolveStdLogic || rk == ResolveBit)
                                                && all (\r -> vOf r == Just kw) drvs ->
                                                bb
                                            | otherwise -> demote d bb
                                        Nothing -> bb
                                Call (UserSubprog sid _) acts d
                                    | Just psr <- IM.lookup (unSubId sid) pureById ->
                                        let fBase = psrFrameBase psr
                                            -- Keep scalar formal boxed when any callsite passes
                                            -- a boxed or different-width actual.
                                            stepArg !accB (act, (off, _)) =
                                                let fReg = fBase + off
                                                    (!b0, !ba0) = accB
                                                    !b1 = case IM.lookup fReg acc of
                                                        Just kwF
                                                            | vOf act /= Just kwF ->
                                                                IS.insert fReg b0
                                                        _ -> b0
                                                    !ba1 = case (IM.lookup fReg arrAcc, vaOf act) of
                                                        (Nothing, Nothing) -> ba0
                                                        (Just sF, Just sA) | sF == sA -> ba0
                                                        (Just _, _) ->
                                                            IS.insert
                                                                fReg
                                                                (snd (demoteA act (b1, ba0)))
                                                        (Nothing, Just _) ->
                                                            snd (demoteA act (b1, ba0))
                                                 in (b1, ba1)
                                            bbArgs =
                                                foldl' stepArg bb (zip acts (psrParamOffsets psr))
                                            rCnt = psrReturnCount psr
                                            retBase = fBase + abs (psrReturnIdx psr) - 1
                                            demoteRet (!b0, !ba0) k =
                                                let rReg = retBase + k
                                                    dReg = slotOffsetDir d k
                                                    dGlobal = regMap dReg
                                                    !b1 = case (IM.lookup rReg acc, vOf dReg) of
                                                        (Just kwR, Just kwD)
                                                            | kwR /= kwD ->
                                                                IS.insert
                                                                    rReg
                                                                    (IS.insert dGlobal b0)
                                                        (Just _, Nothing) -> IS.insert rReg b0
                                                        (Nothing, Just _)
                                                            | rCnt > 1 -> IS.insert dGlobal b0
                                                        _ -> b0
                                                    !ba1 = case (IM.lookup rReg arrAcc, vaOf dReg) of
                                                        (Nothing, Nothing) -> ba0
                                                        (Just sR, Just sD) | sR == sD -> ba0
                                                        (Just _, _) ->
                                                            IS.insert
                                                                rReg
                                                                (snd (demoteA dReg (b1, ba0)))
                                                        (Nothing, Just _) ->
                                                            snd (demoteA dReg (b1, ba0))
                                                 in (b1, ba1)
                                         in if psrReturnIdx psr /= 0 && rCnt >= 1
                                                then foldl' demoteRet bbArgs [0 .. rCnt - 1]
                                                else bbArgs
                                _ -> bb

            finalElemSet0 = IS.union finalBitSet0 finalLogicSet0
            acceptedKeySet = IM.keysSet finalAccepted
            finalElemSet = IS.difference finalElemSet0 acceptedKeySet
            finalBitSet = IS.difference finalBitSet0 acceptedKeySet
            finalLogicSet = IS.difference finalLogicSet0 acceptedKeySet
            finalIntSet = IS.difference finalIntSet0 acceptedKeySet

            -- Final accepted lowered register maps (strictly disjoint).
            acceptedPairs :: [(MemIndex, (VecRepKind, Int))]
            acceptedPairs = IM.toAscList finalAccepted

            acceptedArrPairs :: [(MemIndex, (Int, VecRepKind, Int))]
            acceptedArrPairs = IM.toAscList finalArrAccepted

            -- Build VecLayout with compact shadow pools.
            driverSet :: IS.IntSet
            driverSet = foldl' collectDrvRegs multiDrvSet allGlobalStreams
                where
                    collectDrvRegs acc ins = foldl' addSched acc ins
                    addSched acc = \case
                        ScheduleAssign _ t _ -> IS.insert t acc
                        ScheduleSliceAssign _ _ _ _ _ _ t _ -> IS.insert t acc
                        ScheduleArrayAssign _ _ t _ -> IS.insert t acc
                        ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> IS.insert t acc
                        _ -> acc

            combTargetSet :: IS.IntSet
            combTargetSet =
                foldl' (\acc (ts, _) -> foldl' (flip IS.insert) acc ts) IS.empty combNodes

            (vlRegsMap, scalarVecWords) = foldl' allocPrimary (IM.empty, 0) acceptedPairs
                where
                    allocPrimary (!m, !off) (r, (k, w)) =
                        let !wc = vecWordCount k w
                         in (IM.insert r (VecSlotInfo k w off wc) m, off + wc)

            (vlVecArraysMap, totalVecWords) =
                foldl' allocArrayPrimary (IM.empty, scalarVecWords) acceptedArrPairs
                where
                    allocArrayPrimary (!m, !off) (r, (n, k, ew)) =
                        let !ewc = vecWordCount k ew
                            !totW = n * ewc
                         in (IM.insert r (VecArraySlotInfo k ew n off ewc totW) m, off + totW)

            allWordCounts :: [(MemIndex, Int)]
            allWordCounts =
                [(r, vsiWordCount info) | (r, info) <- IM.toAscList vlRegsMap]
                    ++ [(r, vaiTotalWords info) | (r, info) <- IM.toAscList vlVecArraysMap]

            (nextOffMap, nextTotalWords) = allocShadow (`IS.member` driverSet)
            (lastOffMap, lastTotalWords) = allocShadow (`IS.member` trackedSigs)
            (combOldOffMap, combOldTotalWords) = allocShadow (`IS.member` combTargetSet)

            allocShadow predFn =
                foldl'
                    ( \(!m, !off) (r, wc) ->
                        if predFn r
                            then (IM.insert r off m, off + wc)
                            else (m, off)
                    )
                    (IM.empty, 0)
                    allWordCounts

            layout :: VecLayout
            layout =
                VecLayout
                    { vlRegs = vlRegsMap
                    , vlVecArrays = vlVecArraysMap
                    , vlTotalWords = totalVecWords
                    , vlNextOff = nextOffMap
                    , vlNextTotalWords = nextTotalWords
                    , vlLastOff = lastOffMap
                    , vlLastTotalWords = lastTotalWords
                    , vlCombOldOff = combOldOffMap
                    , vlCombOldTotalWords = combOldTotalWords
                    }

            -- Partition initVals into packed vector/array inits vs boxed inits, preserving
            -- exact declaration order (later writes to the same register must win).
            (initVecValsRev, initBoxValsRev) = foldl' splitInit ([], []) initVals
                where
                    extractElemBs VecBit (VBitVector bstr) = Just bstr
                    extractElemBs VecLogic (VLogicVector bstr) = Just bstr
                    extractElemBs _ _ = Nothing
                    splitInit (vs, bs) pair@(r, val) = case ( IM.lookup r vlRegsMap
                                                            , IM.lookup r vlVecArraysMap
                                                            , val
                                                            ) of
                        (Just (VecSlotInfo VecBit w _ _), _, VBitVector bstr) ->
                            ((r, packBytesToWords VecBit w bstr) : vs, bs)
                        (Just (VecSlotInfo VecLogic w _ _), _, VLogicVector bstr) ->
                            ((r, packBytesToWords VecLogic w bstr) : vs, bs)
                        (_, Just (VecArraySlotInfo k ew n _ _ _), VArray elems)
                            | length elems == n
                            , Just bstrs <- mapM (extractElemBs k) elems ->
                                ((r, packArrayBytesToWords k ew bstrs) : vs, bs)
                        _ -> (vs, pair : bs)
            initVecVals = reverse initVecValsRev
            initBoxVals = reverse initBoxValsRev

            rewriteEnv =
                RewriteEnv
                    { reVecRegs = vlRegsMap
                    , reVecArrays = vlVecArraysMap
                    , rePureById = pureById
                    , reCoroModes = coroModes
                    , reGlobalConsts = globalConstInts
                    , reElemSet = finalElemSet
                    , reBitSet = finalBitSet
                    , reLogicSet = finalLogicSet
                    , reIntSet = finalIntSet
                    , reDrvSet = multiDrvSet
                    }

            -- Step 3: Rewrite all instruction streams and allocate cold scratch boxed regs.
            (mInitInsts', mem1) = case mInitInsts of
                Nothing -> (Nothing, totalMem)
                Just ins ->
                    let (ins', m') = rewriteStream rewriteEnv id totalMem ins
                     in (Just ins', m')

            (seqProcInsts', mem2) = rewriteMany id mem1 seqProcInsts
            (combNodeInsts', mem3) = rewriteMany id mem2 (map snd combNodes)
            (revPureInstsVec, finalMem) = foldl' stepPure ([], mem3) pureRefs
                where
                    stepPure (acc, !m) psr =
                        let (ins', m') =
                                rewriteStream
                                    rewriteEnv
                                    (remapPureReg (psrFrameBase psr))
                                    m
                                    (psrInsts psr)
                         in ((psrId psr, ins') : acc, m')
            pureSubInsts' = reverse revPureInstsVec

            rewriteMany regMap !m0 streams =
                let (revOut, mFinal) = foldl' step ([], m0) streams
                 in (reverse revOut, mFinal)
                where
                    step (acc, !m) ins =
                        let (ins', m') = rewriteStream rewriteEnv regMap m ins
                         in (ins' : acc, m')

-- | Candidate join helper with conflict demotion.
joinCand
    :: Eq a
    => IS.IntSet
    -> MemIndex
    -> a
    -> IM.IntMap (Maybe a)
    -> IM.IntMap (Maybe a)
joinCand forbidden !r kw m
    | r < 0 || IS.member r forbidden = IM.insert r Nothing m
    | otherwise = case IM.lookup r m of
        Nothing -> IM.insert r (Just kw) m
        Just Nothing -> m
        Just (Just kw')
            | kw' == kw -> m
            | otherwise -> IM.insert r Nothing m

-- | Collect global register indices holding immutable constant integers
-- from initial memory values (never modified by any instruction or driver).
collectImmutableGlobalInts
    :: [(MemIndex, Value)]
    -> [[Instr]]
    -> IM.IntMap [ParamMode]
    -> SignalDriverMap
    -> IS.IntSet
    -> IM.IntMap Int
collectImmutableGlobalInts initVals globalStreams pureModes drivers extraMut =
    IM.mapMaybe id $
        IM.filterWithKey (\r _ -> not (IS.member r mutableRegs)) initConstMap
    where
        initConstMap = foldl' stepInit IM.empty initVals
            where
                stepInit !m (r, v) = case (IM.lookup r m, v) of
                    (Nothing, VInt x) | r >= 0 -> IM.insert r (Just x) m
                    (Just (Just y), VInt x) | y == x -> m
                    _ -> IM.insert r Nothing m

        drvRegs =
            IM.foldlWithKey'
                (\acc sig drvMap -> foldl' (flip IS.insert) (IS.insert sig acc) (IM.elems drvMap))
                IS.empty
                drivers

        mutableRegs = foldl' (foldl' addMut) (IS.union extraMut drvRegs) globalStreams
            where
                addMut !s inst =
                    let s1 = case getDef inst of
                            Just d | d >= 0 -> IS.insert d s
                            _ -> s
                     in case inst of
                            ScheduleAssign _ t _ -> ins t s1
                            ScheduleSliceAssign _ _ _ _ _ _ t _ -> ins t s1
                            ScheduleArrayAssign _ _ t _ -> ins t s1
                            ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> ins t s1
                            StoreArray a _ _ _ _ -> ins a s1
                            StoreSlice a _ _ _ _ _ _ -> ins a s1
                            StoreRecordField r _ _ -> ins r s1
                            InitArray d _ _ -> ins d s1
                            InitArrayDynamic d _ _ -> ins d s1
                            CopyMem src dst cnt ->
                                foldl'
                                    ( \a k ->
                                        ins (slotOffsetDir src k) (ins (slotOffsetDir dst k) a)
                                    )
                                    s1
                                    [0 .. max 0 (cnt - 1)]
                            AllocGC src cnt d ->
                                ins d $
                                    foldl'
                                        (\a k -> ins (slotOffsetDir src k) a)
                                        s1
                                        [0 .. max 0 (cnt - 1)]
                            StoreGCField h _ _ -> ins h s1
                            StoreGCElem h _ _ -> ins h s1
                            Call (NativeIntrinsic (IntrinForeign fSpec)) acts _ ->
                                foldl'
                                    (\a (act, fa) -> if faMode fa == ParamIn then a else ins act a)
                                    s1
                                    (zip acts (fcArgs fSpec))
                            Call (NativeIntrinsic _) _ _ -> s1
                            Call (UserSubprog (SubprogId sid) _) acts _
                                | Just modes <- IM.lookup sid pureModes ->
                                    foldl'
                                        (\a (act, md) -> if md == ParamIn then a else ins act a)
                                        s1
                                        (zip acts modes)
                            Call _ acts _ -> foldl' (flip ins) s1 acts
                            _ -> s1
                ins r s = if r >= 0 then IS.insert r s else s

-- | Collect constant integer registers within an instruction stream, seeded with
-- immutable global integer constants and folding integer arithmetic chains.
collectConstIntsWith :: IM.IntMap Int -> [Instr] -> IM.IntMap Int
collectConstIntsWith globalConsts insts
    | IM.null locals = globalConsts
    | otherwise =
        let killed = IM.mapMaybe (\mv -> case mv of Nothing -> Just (); Just _ -> Nothing) locals
            base = if IM.null killed then globalConsts else IM.difference globalConsts killed
         in IM.union (IM.mapMaybe id locals) base
    where
        locals = iteratePasses (6 :: Int) IM.empty

        iteratePasses 0 prev = prev
        iteratePasses !n prev =
            let !nxt = foldl' (step prev) IM.empty insts
             in if nxt == prev then nxt else iteratePasses (n - 1) nxt

        joinInt !d mx m = case (IM.lookup d m, mx) of
            (Nothing, Just x) -> IM.insert d (Just x) m
            (Just (Just y), Just x) | y == x -> m
            _ -> IM.insert d Nothing m

        lookupConst prev !r = case IM.lookup r prev of
            Just mv -> mv
            Nothing -> IM.lookup r globalConsts

        binIntOp op a b = case op of
            OpAddInt -> Just (a + b)
            OpAdd -> Just (a + b)
            OpSubInt -> Just (a - b)
            OpSub -> Just (a - b)
            OpMulInt -> Just (a * b)
            OpMul -> Just (a * b)
            _ -> Nothing

        step prev !m = \case
            LoadConst (VInt x) d -> joinInt d (Just x) m
            Move s d -> case lookupConst prev s of
                Just x -> joinInt d (Just x) m
                Nothing -> IM.insert d Nothing m
            UnOp op s d
                | op == OpNegInt || op == OpNeg
                , Just x <- lookupConst prev s ->
                    joinInt d (Just (-x)) m
            BinOp op s1 s2 d
                | Just x1 <- lookupConst prev s1
                , Just x2 <- lookupConst prev s2
                , Just res <- binIntOp op x1 x2 ->
                    joinInt d (Just res) m
            inst -> case getDef inst of
                Just d -> IM.insert d Nothing m
                Nothing -> m

-- | Fold static slice bounds using constant integer map.
foldSlice
    :: IM.IntMap Int
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> VecSliceBounds
foldSlice cInts sIdx eIdx bIdx arrDw slDw =
    case (IM.lookup sIdx cInts, IM.lookup eIdx cInts, IM.lookup bIdx cInts) of
        (Just sv, Just ev, Just bv)
            | not (if slDw then sv < ev else sv > ev) ->
                let !so = if arrDw then bv - sv else sv - bv
                    !eo = if arrDw then bv - ev else ev - bv
                    !lo = min so eo
                    !hi = max so eo
                    !len = hi - lo + 1
                 in if so >= 0 && eo >= 0
                        then SliceConst so len (so > eo)
                        else SliceDyn sIdx eIdx bIdx arrDw slDw
        _ -> SliceDyn sIdx eIdx bIdx arrDw slDw

allocBoxScratch :: Int -> (MemIndex, Int)
allocBoxScratch !m = (m, m + 1)

isVectorResultBinOp :: BinOpKind -> Bool
isVectorResultBinOp = \case
    OpAndBitVec -> True
    OpOrBitVec -> True
    OpXorBitVec -> True
    OpAndLogicVec -> True
    OpOrLogicVec -> True
    OpXorLogicVec -> True
    OpSllBitVec -> True
    OpSrlBitVec -> True
    OpSlaBitVec -> True
    OpSraBitVec -> True
    OpRolBitVec -> True
    OpRorBitVec -> True
    OpSllLogicVec -> True
    OpSrlLogicVec -> True
    OpSlaLogicVec -> True
    OpSraLogicVec -> True
    OpRolLogicVec -> True
    OpRorLogicVec -> True
    OpConcatBitVec -> True
    OpConcatLogicVec -> True
    OpConcat -> True
    _ -> False

isWidthPreservingVecBinOp :: BinOpKind -> Bool
isWidthPreservingVecBinOp = \case
    OpAndBitVec -> True
    OpOrBitVec -> True
    OpXorBitVec -> True
    OpAndLogicVec -> True
    OpOrLogicVec -> True
    OpXorLogicVec -> True
    OpSllBitVec -> True
    OpSrlBitVec -> True
    OpSlaBitVec -> True
    OpSraBitVec -> True
    OpRolBitVec -> True
    OpRorBitVec -> True
    OpSllLogicVec -> True
    OpSrlLogicVec -> True
    OpSlaLogicVec -> True
    OpSraLogicVec -> True
    OpRolLogicVec -> True
    OpRorLogicVec -> True
    _ -> False

isShiftVecBinOp :: BinOpKind -> Bool
isShiftVecBinOp = \case
    OpSllBitVec -> True
    OpSrlBitVec -> True
    OpSlaBitVec -> True
    OpSraBitVec -> True
    OpRolBitVec -> True
    OpRorBitVec -> True
    OpSllLogicVec -> True
    OpSrlLogicVec -> True
    OpSlaLogicVec -> True
    OpSraLogicVec -> True
    OpRolLogicVec -> True
    OpRorLogicVec -> True
    _ -> False

isSymVecBitwiseOp :: BinOpKind -> Bool
isSymVecBitwiseOp = \case
    OpAndBitVec -> True
    OpOrBitVec -> True
    OpXorBitVec -> True
    OpAndLogicVec -> True
    OpOrLogicVec -> True
    OpXorLogicVec -> True
    _ -> False

isVectorResultUnOp :: UnOpKind -> Bool
isVectorResultUnOp = \case
    OpNotBitVec -> True
    OpNotLogicVec -> True
    _ -> False

-- | Immutable layout and classification environment passed to 'rewriteStream'.
data RewriteEnv = RewriteEnv
    { reVecRegs :: !(IM.IntMap VecSlotInfo)
      -- ^ Accepted scalar lowered vectors keyed by global 'MemIndex'.
    , reVecArrays :: !(IM.IntMap VecArraySlotInfo)
      -- ^ Accepted 1D lowered vector arrays keyed by global 'MemIndex'.
    , rePureById :: !(IM.IntMap PureSubRef)
      -- ^ Analyzed pure subprogram frames keyed by numeric subprogram ID.
    , reCoroModes :: !(IM.IntMap [ParamMode])
      -- ^ Parameter modes for non-pure (coroutine) subprograms keyed by ID.
    , reGlobalConsts :: !(IM.IntMap Int)
      -- ^ Immutable global integer constants available for folding.
    , reElemSet :: !IS.IntSet
      -- ^ Registers whose runtime values represent vector elements.
    , reBitSet :: !IS.IntSet
      -- ^ Registers known to hold @bit@ elements.
    , reLogicSet :: !IS.IntSet
      -- ^ Registers known to hold @std_ulogic@ elements.
    , reIntSet :: !IS.IntSet
      -- ^ Registers known to hold integer values.
    , reDrvSet :: !IS.IntSet
      -- ^ Signal registers with multiple drivers (requiring boxed fallback).
    }

-- | Rewrite a single instruction stream into lowered @Vec*@ instructions with
-- explicit 'BoxVec'/'UnboxVec' at cold boundaries and exact relative jump remapping.
rewriteStream :: RewriteEnv -> (MemIndex -> MemIndex) -> Int -> [Instr] -> ([Instr], Int)
rewriteStream env toGlobal !nextMem0 insts =
    (patchedInsts, nextMemFinal)
    where
        vl = reVecRegs env
        vlArr = reVecArrays env
        pureById = rePureById env
        coroModes = reCoroModes env
        globalConsts = reGlobalConsts env
        elemSet = reElemSet env
        bitSet = reBitSet env
        logicSet = reLogicSet env
        intSet = reIntSet env
        drvSet = reDrvSet env
        cInts = collectConstIntsWith globalConsts insts
        vInfo r = IM.lookup (toGlobal r) vl
        vaInfo r = IM.lookup (toGlobal r) vlArr
        elemKindOf !r
            | IS.member r bitSet = Just VecBit
            | IS.member r logicSet = Just VecLogic
            | otherwise = Nothing

        useCounts :: IM.IntMap Int
        useCounts =
            foldl'
                (\acc ins -> foldl' (\m r -> IM.insertWith (+) r 1 m) acc (getUses ins))
                IM.empty
                insts

        jumpTargets :: IS.IntSet
        jumpTargets = foldl' addTgt IS.empty (zip [0 ..] insts)
            where
                addTgt !acc (pc, ins) = case ins of
                    Jump off -> IS.insert (pc + off) acc
                    JumpIf _ off -> IS.insert (pc + off) acc
                    JumpIfNot _ off -> IS.insert (pc + off) acc
                    _ -> acc

        isReduceOp = \case
            OpReduceAnd -> True
            OpReduceOr -> True
            OpReduceXor -> True
            OpReduceAndBitVec -> True
            OpReduceOrBitVec -> True
            OpReduceXorBitVec -> True
            OpReduceAndLogicVec -> True
            OpReduceOrLogicVec -> True
            OpReduceXorLogicVec -> True
            _ -> False

        (fusedSliceReduceMap, fusedDropPcs) = goFuse (zip [0 ..] insts) IM.empty IS.empty
            where
                goFuse
                    ( (pc, LoadSlice a sIdx eIdx bIdx arrDw slDw tmp)
                        : rest@((pc2, UnOp rop uSrc d) : _)
                    )
                    !fm
                    !ds
                        | uSrc == tmp
                        , isReduceOp rop
                        , IS.notMember pc2 jumpTargets
                        , IM.findWithDefault 0 tmp useCounts == 1
                        , Nothing <- vInfo d
                        , Just (VecSlotInfo ka sw _ _) <- vInfo a =
                            let !redInstr =
                                    VecReduceSlice
                                        rop
                                        ka
                                        sw
                                        a
                                        (foldSlice cInts sIdx eIdx bIdx arrDw slDw)
                                        d
                             in goFuse rest (IM.insert pc redInstr fm) (IS.insert pc2 ds)
                goFuse (_ : rest) !fm !ds = goFuse rest fm ds
                goFuse [] !fm !ds = (fm, ds)

        (revChunks, nextMemFinal) = foldl' step ([], nextMem0) (zip [0 ..] insts)
        chunks = reverse revChunks

        step (acc, !m) (pc, inst)
            | IS.member pc fusedDropPcs = ([] : acc, m)
            | Just fused <- IM.lookup pc fusedSliceReduceMap = ([fused] : acc, m)
            | otherwise =
                let (out, m') = rewriteOne m inst
                 in (out : acc, m')

        -- Compute oldPC -> newPC start index for relative Jump remapping.
        nOld = length chunks
        offsets = scanl (\off ch -> off + length ch) 0 chunks
        oldToNew :: Array Int Int
        oldToNew = listArray (0, nOld) offsets

        patchedInsts =
            concat
                [ zipWith (\subIdx ins -> patchJump (oldPc, startPc + subIdx) ins) [0 ..] ch
                | (oldPc, startPc, ch) <- zip3 [0 ..] offsets chunks
                ]

        patchJump (oldPc, newPc) = \case
            Jump off ->
                let !tgt = max 0 (min nOld (oldPc + off))
                 in Jump ((oldToNew ! tgt) - newPc)
            JumpIf c off ->
                let !tgt = max 0 (min nOld (oldPc + off))
                 in JumpIf c ((oldToNew ! tgt) - newPc)
            JumpIfNot c off ->
                let !tgt = max 0 (min nOld (oldPc + off))
                 in JumpIfNot c ((oldToNew ! tgt) - newPc)
            other -> other

        foldElem idx base isDw = case (IM.lookup idx cInts, IM.lookup base cInts) of
            (Just iv, Just bv) ->
                let !actual = if isDw then bv - iv else iv - bv
                 in if actual >= 0 then ElemConst actual else ElemDyn idx base isDw
            _ -> ElemDyn idx base isDw

        rewriteOne :: Int -> Instr -> ([Instr], Int)
        rewriteOne !st inst = case inst of
            LoadConst (VBitVector bs) d
                | Just (VecSlotInfo VecBit w _ _) <- vInfo d ->
                    ([LoadConstVec VecBit w (packBytesToWords VecBit w bs) d], st)
            LoadConst (VLogicVector bs) d
                | Just (VecSlotInfo VecLogic w _ _) <- vInfo d ->
                    ([LoadConstVec VecLogic w (packBytesToWords VecLogic w bs) d], st)
            LoadConst (VArray elems) d
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo d
                , length elems == n
                , Just bstrs <-
                    mapM
                        ( \el -> case (k, el) of
                            (VecBit, VBitVector bs) -> Just bs
                            (VecLogic, VLogicVector bs) -> Just bs
                            _ -> Nothing
                        )
                        elems ->
                    ([LoadConstVecArray k ew n (packArrayBytesToWords k ew bstrs) d], st)
            InitArray d _ (VBit b)
                | Just (VecSlotInfo VecBit w _ _) <- vInfo d ->
                    let bs = BS.replicate w (if b /= 0 then 1 else 0)
                     in ([LoadConstVec VecBit w (packBytesToWords VecBit w bs) d], st)
            InitArray d _ (VLogic l)
                | Just (VecSlotInfo VecLogic w _ _) <- vInfo d ->
                    let bs = BS.replicate w (logic9ToWord8 l)
                     in ([LoadConstVec VecLogic w (packBytesToWords VecLogic w bs) d], st)
            InitArray d _ (VEnum e)
                | Just (VecSlotInfo k w _ _) <- vInfo d ->
                    let byteVal = case k of
                            VecBit -> if (e .&. 1) /= 0 then 1 else 0
                            VecLogic -> fromIntegral e
                        bs = BS.replicate w byteVal
                     in ([LoadConstVec k w (packBytesToWords k w bs) d], st)
            InitArray d sz (VBitVector bs)
                | Just (VecArraySlotInfo VecBit ew n _ _ _) <- vaInfo d
                , IM.lookup sz cInts == Just n
                , BS.length bs == ew ->
                    ([InitVecArrayConst VecBit ew n (packBytesToWords VecBit ew bs) d], st)
            InitArray d sz (VLogicVector bs)
                | Just (VecArraySlotInfo VecLogic ew n _ _ _) <- vaInfo d
                , IM.lookup sz cInts == Just n
                , BS.length bs == ew ->
                    ([InitVecArrayConst VecLogic ew n (packBytesToWords VecLogic ew bs) d], st)
            InitArrayDynamic d sz el
                | Just (VecSlotInfo k w _ _) <- vInfo d
                , IM.lookup sz cInts == Just w
                , elemKindOf (toGlobal el) == Just k ->
                    ([VecSplatElem k w el d], st)
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo d
                , IM.lookup sz cInts == Just n
                , Just (VecSlotInfo ke we _ _) <- vInfo el
                , ke == k && we == ew ->
                    ([InitVecArraySplat k ew n el d], st)
            ConstructArray xs d
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo d
                , length xs == n
                , all
                    ( \x -> case vInfo x of
                        Just (VecSlotInfo kx wx _ _) -> kx == k && wx == ew
                        _ -> False
                    )
                    xs ->
                    ([ConstructVecArray k ew xs d], st)
            Move s d -> ([emitMoveOne s d], st)
            CopyMem src dst cnt ->
                let pairs =
                        [(slotOffsetDir src k, slotOffsetDir dst k) | k <- [0 .. max 0 (cnt - 1)]]
                    anyLowered =
                        any
                            ( \(s, d) ->
                                isJust (vInfo s)
                                    || isJust (vInfo d)
                                    || isJust (vaInfo s)
                                    || isJust (vaInfo d)
                            )
                            pairs
                 in if anyLowered
                        then ([emitMoveOne s d | (s, d) <- pairs], st)
                        else ([inst], st)
            ScheduleAssign s t dly -> case (vInfo s, vInfo t, vaInfo s, vaInfo t) of
                (Just (VecSlotInfo k w _ _), Just (VecSlotInfo k' w' _ _), _, _)
                    | k == k' && w == w' -> ([ScheduleAssignVec k w s t dly], st)
                (_, _, Just (VecArraySlotInfo k ew n _ _ _), Just (VecArraySlotInfo k' ew' n' _ _ _))
                    | k == k' && ew == ew' && n == n' ->
                        ([ScheduleAssignVecArray k ew n s t dly], st)
                _ -> wrapBoundary st inst
            ScheduleSliceAssign s sIdx eIdx bIdx arrDw slDw t dly
                | Just (VecSlotInfo kt tw _ _) <- vInfo t ->
                    let !bounds = foldSlice cInts sIdx eIdx bIdx arrDw slDw
                     in case vInfo s of
                            Just (VecSlotInfo ks sw _ _)
                                | ks == kt ->
                                    ([ScheduleSliceAssignVec kt tw sw s bounds t dly], st)
                            Nothing
                                | IS.member (toGlobal s) elemSet ->
                                    ([ScheduleSliceAssignVec kt tw 0 s bounds t dly], st)
                            _ -> wrapBoundary st inst
                | otherwise -> wrapBoundary st inst
            ScheduleArrayAssign s idx t dly
                | Just (VecSlotInfo k w _ _) <- vInfo t
                , Nothing <- vInfo s
                , IS.member (toGlobal s) elemSet ->
                    case IM.lookup idx cInts of
                        Just actual ->
                            ( [ ScheduleSliceAssignVec
                                    k
                                    w
                                    0
                                    s
                                    (SliceConst actual actual False)
                                    t
                                    dly
                              ]
                            , st
                            )
                        Nothing ->
                            ([ScheduleVecElem k w s idx t dly], st)
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo t
                , Just (VecSlotInfo ks ws _ _) <- vInfo s
                , ks == k && ws == ew
                , not (IS.member (toGlobal t) drvSet) ->
                    ([ScheduleVecArrayElem k ew n s idx t dly], st)
            ScheduleArraySliceAssign s idx sIdx eIdx bIdx arrDw slDw t dly
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo t
                , not (IS.member (toGlobal t) drvSet) ->
                    let !bounds = foldSlice cInts sIdx eIdx bIdx arrDw slDw
                     in case vInfo s of
                            Just (VecSlotInfo ks sw _ _)
                                | ks == k ->
                                    ([ScheduleVecArraySlice k ew sw n s idx bounds t dly], st)
                            Nothing
                                | IS.member (toGlobal s) elemSet ->
                                    ([ScheduleVecArraySlice k ew 0 n s idx bounds t dly], st)
                            _ -> wrapBoundary st inst
            LoadLastValue s d -> emitPairVecOp LoadLastValueVec LoadLastValueVecArray s d st inst
            LoadDrivingValue s d ->
                emitPairVecOp LoadDrivingValueVec LoadDrivingValueVecArray s d st inst
            Resolve rk drvs d
                | (rk == ResolveStdLogic || rk == ResolveBit)
                , Just (VecSlotInfo k w _ _) <- vInfo d
                , all
                    ( \r -> case vInfo r of
                        Just (VecSlotInfo k' w' _ _) -> k' == k && w' == w
                        _ -> False
                    )
                    drvs ->
                    ([ResolveVec k w drvs d], st)
            LoadArray a i b arrDw d
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo d ->
                    ([VecLoadElem k w a (foldElem i b arrDw) d], st)
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo a
                , Just (VecSlotInfo kd wd _ _) <- vInfo d
                , k == kd && ew == wd ->
                    ([LoadVecArrayElem k ew n a (foldElem i b arrDw) d], st)
            StoreArray a i b arrDw src
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo src ->
                    ([VecStoreElem k w a (foldElem i b arrDw) src], st)
                | Just (VecArraySlotInfo k ew n _ _ _) <- vaInfo a
                , Just (VecSlotInfo ks ws _ _) <- vInfo src
                , k == ks && ew == ws ->
                    ([StoreVecArrayElem k ew n a (foldElem i b arrDw) src], st)
            LoadSlice a sIdx eIdx bIdx arrDw slDw d
                | Just (VecSlotInfo ka sw _ _) <- vInfo a
                , Just (VecSlotInfo kd dw _ _) <- vInfo d
                , ka == kd ->
                    ([VecLoadSlice ka sw dw a (foldSlice cInts sIdx eIdx bIdx arrDw slDw) d], st)
            StoreSlice a sIdx eIdx bIdx arrDw slDw src
                | Just (VecSlotInfo ka dw _ _) <- vInfo a ->
                    let !bounds = foldSlice cInts sIdx eIdx bIdx arrDw slDw
                     in case vInfo src of
                            Just (VecSlotInfo ks sw _ _)
                                | ks == ka ->
                                    ([VecStoreSlice ka dw sw a bounds src], st)
                            Nothing
                                | IS.member (toGlobal src) elemSet ->
                                    ([VecStoreSlice ka dw 0 a bounds src], st)
                            _ -> wrapBoundary st inst
            UnOp op s d
                | Just (VecSlotInfo k w _ _) <- vInfo s
                , isVecUnOp op ->
                    case (isVectorResultUnOp op, vInfo d) of
                        (True, Just (VecSlotInfo k' w' _ _))
                            | k == k' && w == w' -> ([VecUnOp op k w s d], st)
                        (False, Nothing) -> ([VecUnOp op k w s d], st)
                        _ -> wrapBoundary st inst
            BinOp op s1 s2 d -> case (vInfo s1, vInfo s2, vInfo d) of
                (Just (VecSlotInfo k1 w1 _ _), Just (VecSlotInfo k2 w2 _ _), Just (VecSlotInfo kd wd _ _))
                    | k1 == k2 && k1 == kd && isWidthPreservingVecBinOp op && w1 == w2 && w1 == wd ->
                        ([VecBinOp op k1 w1 w2 s1 s2 d], st)
                    | k1 == k2 && k1 == kd && isConcatOp op && w1 + w2 == wd ->
                        ([VecBinOp (concatOpFor k1) k1 w1 w2 s1 s2 d], st)
                (Just (VecSlotInfo k1 w1 _ _), Nothing, Just (VecSlotInfo kd wd _ _))
                    | k1 == kd
                        && isConcatOp op
                        && elemKindOf (toGlobal s2) == Just k1
                        && w1 + 1 == wd ->
                        ([VecBinOp (concatOpFor k1) k1 w1 0 s1 s2 d], st)
                    | k1 == kd && isShiftVecBinOp op && w1 == wd ->
                        ([VecBinOp op k1 w1 0 s1 s2 d], st)
                (Nothing, Just (VecSlotInfo k2 w2 _ _), Just (VecSlotInfo kd wd _ _))
                    | k2 == kd
                        && isConcatOp op
                        && elemKindOf (toGlobal s1) == Just k2
                        && 1 + w2 == wd ->
                        ([VecBinOp (concatOpFor k2) k2 0 w2 s1 s2 d], st)
                (Nothing, Nothing, Just (VecSlotInfo kd wd _ _))
                    | isConcatOp op
                        && elemKindOf (toGlobal s1) == Just kd
                        && elemKindOf (toGlobal s2) == Just kd
                        && wd == 2 ->
                        ([VecBinOp (concatOpFor kd) kd 0 0 s1 s2 d], st)
                (Just (VecSlotInfo k1 w1 _ _), Just (VecSlotInfo k2 w2 _ _), Nothing)
                    | k1 == k2 && isRelVecBinOp op && w1 == w2 ->
                        ([VecBinOp op k1 w1 w2 s1 s2 d], st)
                _ -> wrapBoundary st inst
                where
                    isConcatOp o = o == OpConcatBitVec || o == OpConcatLogicVec || o == OpConcat
                    concatOpFor VecLogic = OpConcatLogicVec
                    concatOpFor VecBit = OpConcatBitVec
            Call (NativeIntrinsic (IntrinVectorPkg vop)) acts d ->
                rewriteVecArith st vop acts d inst
            Call (NativeIntrinsic (IntrinForeign _)) _ _ -> ([inst], st)
            Call (UserSubprog sid _) acts d
                | Just psr <- IM.lookup (unSubId sid) pureById ->
                    rewritePureCall st psr acts d inst
                | Just modes <- IM.lookup (unSubId sid) coroModes ->
                    rewriteCoroCall st modes acts d inst
            -- Metadata-only queries on signals/arrays work directly on lowered MemIndex:
            Wait{} -> ([inst], st)
            LoadEvent{} -> ([inst], st)
            LoadLastEvent{} -> ([inst], st)
            LoadLastActive{} -> ([inst], st)
            LoadActive{} -> ([inst], st)
            LoadTransaction{} -> ([inst], st)
            LoadQuiet{} -> ([inst], st)
            LoadStable{} -> ([inst], st)
            LoadDriving{} -> ([inst], st)
            LoadArrayAttr{} -> ([inst], st)
            _ -> wrapBoundary st inst

        unSubId (SubprogId sid) = sid

        isVecUnOp = \case
            OpNotBitVec -> True
            OpNotLogicVec -> True
            OpReduceAndBitVec -> True
            OpReduceOrBitVec -> True
            OpReduceXorBitVec -> True
            OpReduceAndLogicVec -> True
            OpReduceOrLogicVec -> True
            OpReduceXorLogicVec -> True
            _ -> False

        isRelVecBinOp = \case
            OpEq -> True
            OpEqBitVec -> True
            OpEqLogicVec -> True
            OpNeq -> True
            OpNeqBitVec -> True
            OpNeqLogicVec -> True
            OpLt -> True
            OpLtBitVec -> True
            OpLtLogicVec -> True
            OpLte -> True
            OpLteBitVec -> True
            OpLteLogicVec -> True
            OpGt -> True
            OpGtBitVec -> True
            OpGtLogicVec -> True
            OpGte -> True
            OpGteBitVec -> True
            OpGteLogicVec -> True
            OpMatchEq -> True
            OpMatchEqBitVec -> True
            OpMatchEqLogicVec -> True
            OpMatchNeq -> True
            OpMatchNeqBitVec -> True
            OpMatchNeqLogicVec -> True
            _ -> False

        rewriteVecArith !st vop acts d orig = case (vop, acts) of
            (VecToInteger _, [a])
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo d ->
                    ([VecArith vop k w 0 0 [a] d], st)
            (VecIsX, [a])
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo d ->
                    ([VecArith VecIsX k w 0 0 [a] d], st)
                | Nothing <- vInfo a
                , Nothing <- vInfo d ->
                    ([orig], st)
            (VecToHString, [a])
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo d ->
                    ([VecArith VecToHString k w 0 0 [a] d], st)
            (VecToUnsigned isBit, [valReg, lenReg])
                | Nothing <- vInfo valReg
                , Nothing <- vInfo lenReg
                , Just (VecSlotInfo k dw _ _) <- vInfo d
                , k == (if isBit then VecBit else VecLogic) ->
                    ([VecArith vop k 0 0 dw [valReg, lenReg] d], st)
            (VecToSigned isBit, [valReg, lenReg])
                | Nothing <- vInfo valReg
                , Nothing <- vInfo lenReg
                , Just (VecSlotInfo k dw _ _) <- vInfo d
                , k == (if isBit then VecBit else VecLogic) ->
                    ([VecArith vop k 0 0 dw [valReg, lenReg] d], st)
            (VecResize isSigned isBit, [a, lenReg])
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Nothing <- vInfo lenReg
                , Just (VecSlotInfo kd dw _ _) <- vInfo d
                , k == (if isBit then VecBit else VecLogic)
                , k == kd ->
                    ([VecArith (VecResize isSigned isBit) k w 0 dw [a, lenReg] d], st)
            (VecAdd _ _, [a, b]) -> rewriteBinArith st vop a b d orig
            (VecSub _ _, [a, b]) -> rewriteBinArith st vop a b d orig
            (VecSub isSigned _, [a])
                | Just (VecSlotInfo k w _ _) <- vInfo a
                , Just (VecSlotInfo kd dw _ _) <- vInfo d
                , k == kd ->
                    ([VecArith (VecSub isSigned (k == VecBit)) k w 0 dw [a] d], st)
            (VecMul _ _ True, [a, b])
                | Just (VecSlotInfo k1 w1 _ _) <- vInfo a
                , Just (VecSlotInfo k2 w2 _ _) <- vInfo b
                , Just (VecSlotInfo kd dw _ _) <- vInfo d
                , k1 == k2 && k1 == kd ->
                    ([VecArith vop k1 w1 w2 dw [a, b] d], st)
            (VecMul _ _ False, [a, b]) -> rewriteBinArith st vop a b d orig
            (op, [a, b])
                | op `elem` arithCmpOps ->
                    case (vInfo a, vInfo b, vInfo d) of
                        (Just (VecSlotInfo k1 w1 _ _), Just (VecSlotInfo k2 w2 _ _), Nothing)
                            | k1 == k2 -> ([VecArith vop k1 w1 w2 0 [a, b] d], st)
                        (Just (VecSlotInfo k1 w1 _ _), Nothing, Nothing)
                            | IS.member (toGlobal b) intSet ->
                                ([VecArith vop k1 w1 0 0 [a, b] d], st)
                        (Nothing, Just (VecSlotInfo k2 w2 _ _), Nothing)
                            | IS.member (toGlobal a) intSet ->
                                ([VecArith vop k2 0 w2 0 [a, b] d], st)
                        _ -> wrapBoundary st orig
            (op, [a, cnt])
                | Just isBit <- shiftPkgIsBit op
                , Just (VecSlotInfo k w _ _) <- vInfo a
                , Just (VecSlotInfo kd dw _ _) <- vInfo d
                , k == (if isBit then VecBit else VecLogic)
                , k == kd && w == dw
                , Nothing <- vInfo cnt
                , Nothing <- vaInfo cnt ->
                    ([VecArith op k w 0 dw [a, cnt] d], st)
            _ -> wrapBoundary st orig

        shiftPkgIsBit = \case
            VecShiftLeft _ isB -> Just isB
            VecShiftRight _ isB -> Just isB
            VecRotLeft _ isB -> Just isB
            VecRotRight _ isB -> Just isB
            _ -> Nothing

        arithCmpOps =
            [ VecEq True
            , VecEq False
            , VecNeq True
            , VecNeq False
            , VecLt True
            , VecLt False
            , VecLte True
            , VecLte False
            , VecGt True
            , VecGt False
            , VecGte True
            , VecGte False
            ]

        rewriteBinArith !st vop a b d orig = case (vInfo a, vInfo b, vInfo d) of
            (Just (VecSlotInfo k1 w1 _ _), Just (VecSlotInfo k2 w2 _ _), Just (VecSlotInfo kd dw _ _))
                | k1 == k2 && k1 == kd -> ([VecArith vop k1 w1 w2 dw [a, b] d], st)
            (Just (VecSlotInfo k1 w1 _ _), Nothing, Just (VecSlotInfo kd dw _ _))
                | k1 == kd && IS.member (toGlobal b) intSet ->
                    ([VecArith vop k1 w1 0 dw [a, b] d], st)
            (Nothing, Just (VecSlotInfo k2 w2 _ _), Just (VecSlotInfo kd dw _ _))
                | k2 == kd && IS.member (toGlobal a) intSet ->
                    ([VecArith vop k2 0 w2 dw [a, b] d], st)
            _ -> wrapBoundary st orig

        -- For pure subprogram calls, matching lowered formals stay unboxed directly;
        -- mismatched actual/formal pairs get explicit BoxVec/UnboxVec around the call.
        rewritePureCall !st0 psr acts d orig =
            let fBase = psrFrameBase psr
                fInfo off = IM.lookup (fBase + off) vl
                retInfo =
                    if psrReturnIdx psr /= 0 && psrReturnCount psr == 1
                        then IM.lookup (fBase + abs (psrReturnIdx psr) - 1) vl
                        else Nothing
                stepArg (!pre, !post, !newActs, !st) (act, (off, md)) =
                    case (vInfo act, fInfo off) of
                        (Just (VecSlotInfo k w _ _), Just (VecSlotInfo kf wf _ _))
                            | k == kf && w == wf -> (pre, post, act : newActs, st)
                        (Just (VecSlotInfo k w _ _), Nothing) ->
                            let (sc, st') = allocBoxScratch st
                                pre' = pre ++ [BoxVec k w act sc]
                                post' =
                                    if md == ParamOut || md == ParamInOut
                                        then post ++ [UnboxVec k w sc act]
                                        else post
                             in (pre', post', sc : newActs, st')
                        (Nothing, Just _) ->
                            (pre, post, act : newActs, st)
                        _ -> (pre, post, act : newActs, st)
                (preIn, postOut, revActs, st1) =
                    foldl' stepArg ([], [], [], st0) (zip acts (psrParamOffsets psr))
                acts' = reverse revActs
             in case (psrReturnCount psr > 1, vInfo d, retInfo) of
                    (False, Just (VecSlotInfo k w _ _), Nothing) ->
                        let (sc, st2) = allocBoxScratch st1
                            call' = case orig of
                                Call t _ _ -> Call t acts' sc
                                _ -> orig
                         in (preIn ++ [call', UnboxVec k w sc d] ++ postOut, st2)
                    _ ->
                        let call' = case orig of
                                Call t _ _ -> Call t acts' d
                                _ -> orig
                         in (preIn ++ [call'] ++ postOut, st1)

        -- For non-pure (coroutine) subprogram calls, box every lowered vector
        -- actual into a scratch slot and unbox ParamOut/ParamInOut actuals (and
        -- any lowered vector return target) back after the call returns.
        rewriteCoroCall !st0 modes acts d orig =
            let paddedModes = modes ++ repeat ParamIn
                stepArg (!pre, !post, !newActs, !st) (act, md) =
                    case vInfo act of
                        Just (VecSlotInfo k w _ _) ->
                            let (sc, st') = allocBoxScratch st
                                pre' = pre ++ [BoxVec k w act sc]
                                post' =
                                    if md == ParamOut || md == ParamInOut
                                        then post ++ [UnboxVec k w sc act]
                                        else post
                             in (pre', post', sc : newActs, st')
                        Nothing -> (pre, post, act : newActs, st)
                (preIn, postOut, revActs, st1) =
                    foldl' stepArg ([], [], [], st0) (zip acts paddedModes)
                acts' = reverse revActs
             in case (d >= 0, vInfo d) of
                    (True, Just (VecSlotInfo k w _ _)) ->
                        let (sc, st2) = allocBoxScratch st1
                            call' = case orig of
                                Call t _ _ -> Call t acts' sc
                                _ -> orig
                         in (preIn ++ [call', UnboxVec k w sc d] ++ postOut, st2)
                    _ ->
                        let call' = case orig of
                                Call t _ _ -> Call t acts' d
                                _ -> orig
                         in (preIn ++ [call'] ++ postOut, st1)

        -- Generic cold-boundary wrapper: box any lowered inputs, unbox any lowered def.
        wrapBoundary !st0 orig =
            let uses = getUses orig
                mDef = getDef orig
                needBox = any (isJust . vInfo) uses
                needUnbox = maybe False (isJust . vInfo) mDef
             in if not needBox && not needUnbox
                    then ([orig], st0)
                    else
                        let allocUse (!pre, !umap, !st) r = case (vInfo r, IM.lookup r umap) of
                                (Just (VecSlotInfo k w _ _), Nothing) ->
                                    let (sc, st') = allocBoxScratch st
                                     in (pre ++ [BoxVec k w r sc], IM.insert r sc umap, st')
                                _ -> (pre, umap, st)
                            (preBox, umap, st1) = foldl' allocUse ([], IM.empty, st0) uses
                            inst1 = remapUsesWith (\r -> IM.findWithDefault r r umap) orig
                         in case mDef >>= \d -> fmap (\inf -> (d, inf)) (vInfo d) of
                                Just (d, VecSlotInfo k w _ _) ->
                                    let (sc, st2) = allocBoxScratch st1
                                        inst2 = setDef sc inst1
                                     in (preBox ++ [inst2, UnboxVec k w sc d], st2)
                                Nothing -> (preBox ++ [inst1], st1)

        emitMoveOne !s !d = case (vInfo s, vInfo d, vaInfo s, vaInfo d) of
            (Just (VecSlotInfo k w _ _), Just (VecSlotInfo k' w' _ _), _, _)
                | k == k' && w == w' -> MoveVec k w s d
            (Just (VecSlotInfo k w _ _), Nothing, _, Nothing) -> BoxVec k w s d
            (Nothing, Just (VecSlotInfo k w _ _), Nothing, _) -> UnboxVec k w s d
            (_, _, Just (VecArraySlotInfo k ew n _ _ _), Just (VecArraySlotInfo k' ew' n' _ _ _))
                | k == k' && ew == ew' && n == n' -> MoveVecArray k ew n s d
            _ -> Move s d

        emitPairVecOp vecOp vecArrOp s d !st orig = case (vInfo s, vInfo d, vaInfo s, vaInfo d) of
            (Just (VecSlotInfo k w _ _), Just (VecSlotInfo k' w' _ _), _, _)
                | k == k' && w == w' -> ([vecOp k w s d], st)
            (_, _, Just (VecArraySlotInfo k ew n _ _ _), Just (VecArraySlotInfo k' ew' n' _ _ _))
                | k == k' && ew == ew' && n == n' -> ([vecArrOp k ew n s d], st)
            _ -> wrapBoundary st orig

-- | Remap every register (defs and uses) via a total function.
remapInstrWith :: (MemIndex -> MemIndex) -> Instr -> Instr
remapInstrWith f inst =
    let inst1 = remapUsesWith f inst
     in case getDef inst of
            Just d -> setDef (f d) inst1
            Nothing -> inst1

remapUsesWith :: (MemIndex -> MemIndex) -> Instr -> Instr
remapUsesWith f = \case
    BinOp op s1 s2 d -> BinOp op (f s1) (f s2) d
    UnOp op s d -> UnOp op (f s) d
    Move s d -> Move (f s) d
    ScheduleAssign s t dly -> ScheduleAssign (f s) (f t) dly
    ScheduleArrayAssign s idx t dly -> ScheduleArrayAssign (f s) (f idx) (f t) dly
    ScheduleSliceAssign s a b c d1 d2 t dly ->
        ScheduleSliceAssign (f s) (f a) (f b) (f c) d1 d2 (f t) dly
    ScheduleArraySliceAssign s i a b c d1 d2 t dly ->
        ScheduleArraySliceAssign (f s) (f i) (f a) (f b) (f c) d1 d2 (f t) dly
    Resolve rk drvs d -> Resolve rk (map f drvs) d
    LoadArray a i b dw d -> LoadArray (f a) (f i) (f b) dw d
    StoreArray a i b dw s -> StoreArray (f a) (f i) (f b) dw (f s)
    LoadSlice a s e b d1 d2 d -> LoadSlice (f a) (f s) (f e) (f b) d1 d2 d
    StoreSlice a s e b d1 d2 src -> StoreSlice (f a) (f s) (f e) (f b) d1 d2 (f src)
    ConstructArray xs d -> ConstructArray (map f xs) d
    InitArray a s v -> InitArray (f a) (f s) v
    InitArrayDynamic a s v -> InitArrayDynamic (f a) (f s) (f v)
    LoadRecordField r k d -> LoadRecordField (f r) k d
    StoreRecordField r k s -> StoreRecordField (f r) k (f s)
    LoadGCField h o d -> LoadGCField (f h) o d
    StoreGCField h o s -> StoreGCField (f h) o (f s)
    LoadGCElem h o d -> LoadGCElem (f h) o d
    StoreGCElem h o s -> StoreGCElem (f h) o (f s)
    LoadArrayAttr r ak dw d -> LoadArrayAttr (f r) ak dw d
    CopyMem s d cnt -> CopyMem (f s) (f d) cnt
    AllocGC s cnt d -> AllocGC (f s) cnt d
    FreeGC h -> FreeGC (f h)
    SetGCBounds h l bd -> SetGCBounds (f h) (f l) bd
    Image fmt s d -> Image fmt (f s) d
    Value fmt s d -> Value fmt (f s) d
    Cast ck s d -> Cast ck (f s) d
    Equ s1 s2 d -> Equ (f s1) (f s2) d
    Above q t d -> Above (f q) (f t) d
    Dot q d -> Dot (f q) d
    Integ q d -> Integ (f q) d
    Delayed q t d -> Delayed (f q) (f t) d
    Tolerance q d -> Tolerance (f q) d
    Slew q m d -> Slew (f q) (f m) d
    Laplace q p d -> Laplace (f q) (f p) d
    ZTransform q p d -> ZTransform (f q) (f p) d
    LoadEvent s d -> LoadEvent (f s) d
    LoadLastValue s d -> LoadLastValue (f s) d
    LoadLastEvent s d -> LoadLastEvent (f s) d
    LoadLastActive s d -> LoadLastActive (f s) d
    LoadActive s d -> LoadActive (f s) d
    LoadTransaction s d -> LoadTransaction (f s) d
    LoadQuiet s t d -> LoadQuiet (f s) (f t) d
    LoadStable s t d -> LoadStable (f s) (f t) d
    LoadDriving s d -> LoadDriving (f s) d
    LoadDrivingValue s d -> LoadDrivingValue (f s) d
    JumpIf c o -> JumpIf (f c) o
    JumpIfNot c o -> JumpIfNot (f c) o
    Break sens els mc -> Break (map f sens) (map (\(a, b) -> (f a, f b)) els) (fmap f mc)
    Wait sigs t -> Wait (map f sigs) t
    Assert c m sev -> Assert (f c) (fmap f m) sev
    Report m sev -> Report (fmap f m) sev
    EnumToInt s d -> EnumToInt (f s) d
    IntToEnum s d -> IntToEnum (f s) d
    Call t acts d -> Call t (map f acts) d
    o@LoadConstVecArray{} -> o
    o@InitVecArrayConst{} -> o
    InitVecArraySplat k ew al s d -> InitVecArraySplat k ew al (f s) d
    ConstructVecArray k ew xs d -> ConstructVecArray k ew (map f xs) d
    MoveVecArray k ew al s d -> MoveVecArray k ew al (f s) d
    ScheduleAssignVecArray k ew al s t dly -> ScheduleAssignVecArray k ew al (f s) (f t) dly
    ScheduleVecElem k w s i t dly -> ScheduleVecElem k w (f s) (f i) (f t) dly
    ScheduleVecArrayElem k ew al s i t dly -> ScheduleVecArrayElem k ew al (f s) (f i) (f t) dly
    ScheduleVecArraySlice k ew sw al s i b t dly ->
        ScheduleVecArraySlice k ew sw al (f s) (f i) (remapBounds b) (f t) dly
    LoadVecArrayElem k ew al a idx d -> LoadVecArrayElem k ew al (f a) (remapElemIdx idx) d
    StoreVecArrayElem k ew al a idx s -> StoreVecArrayElem k ew al (f a) (remapElemIdx idx) (f s)
    LoadLastValueVecArray k ew al s d -> LoadLastValueVecArray k ew al (f s) d
    LoadDrivingValueVecArray k ew al s d -> LoadDrivingValueVecArray k ew al (f s) d
    other -> other
    where
        remapElemIdx = \case
            ElemConst c -> ElemConst c
            ElemDyn i b dw -> ElemDyn (f i) (f b) dw
        remapBounds = \case
            SliceConst a l rev -> SliceConst a l rev
            SliceDyn s e b dw1 dw2 -> SliceDyn (f s) (f e) (f b) dw1 dw2

setDef :: MemIndex -> Instr -> Instr
setDef !nd = \case
    BinOp op s1 s2 _ -> BinOp op s1 s2 nd
    UnOp op s _ -> UnOp op s nd
    LoadConst v _ -> LoadConst v nd
    Move s _ -> Move s nd
    Resolve rk drvs _ -> Resolve rk drvs nd
    LoadArray a i b dw _ -> LoadArray a i b dw nd
    LoadSlice a s e b d1 d2 _ -> LoadSlice a s e b d1 d2 nd
    ConstructArray xs _ -> ConstructArray xs nd
    InitArray _ s v -> InitArray nd s v
    InitArrayDynamic _ s v -> InitArrayDynamic nd s v
    LoadRecordField r k _ -> LoadRecordField r k nd
    LoadGCField h o _ -> LoadGCField h o nd
    LoadGCElem h o _ -> LoadGCElem h o nd
    LoadArrayAttr r ak dw _ -> LoadArrayAttr r ak dw nd
    AllocGC s cnt _ -> AllocGC s cnt nd
    Image fmt s _ -> Image fmt s nd
    Value fmt s _ -> Value fmt s nd
    Cast ck s _ -> Cast ck s nd
    LoadEvent s _ -> LoadEvent s nd
    LoadLastValue s _ -> LoadLastValue s nd
    LoadLastEvent s _ -> LoadLastEvent s nd
    LoadLastActive s _ -> LoadLastActive s nd
    LoadActive s _ -> LoadActive s nd
    LoadTransaction s _ -> LoadTransaction s nd
    LoadQuiet s t _ -> LoadQuiet s t nd
    LoadStable s t _ -> LoadStable s t nd
    LoadDriving s _ -> LoadDriving s nd
    LoadDrivingValue s _ -> LoadDrivingValue s nd
    EnumToInt s _ -> EnumToInt s nd
    IntToEnum s _ -> IntToEnum s nd
    Call t acts _ -> Call t acts nd
    LoadConstVecArray k ew al ws _ -> LoadConstVecArray k ew al ws nd
    InitVecArrayConst k ew al ws _ -> InitVecArrayConst k ew al ws nd
    InitVecArraySplat k ew al s _ -> InitVecArraySplat k ew al s nd
    ConstructVecArray k ew xs _ -> ConstructVecArray k ew xs nd
    MoveVecArray k ew al s _ -> MoveVecArray k ew al s nd
    LoadVecArrayElem k ew al a idx _ -> LoadVecArrayElem k ew al a idx nd
    LoadLastValueVecArray k ew al s _ -> LoadLastValueVecArray k ew al s nd
    LoadDrivingValueVecArray k ew al s _ -> LoadDrivingValueVecArray k ew al s nd
    other -> other

-- | Validate structural invariants of a lowered 'VecLayout' and instruction list.
validateVecLayout :: VecLayout -> [(MemIndex -> MemIndex, [Instr])] -> [String]
validateVecLayout layout streams =
    spanErrs ++ arrSpanErrs ++ disjointErrs ++ concatMap checkStream streams
    where
        vl = vlRegs layout
        vlArr = vlVecArrays layout
        !tot = vlTotalWords layout

        spanErrs =
            [ "VecSlotInfo for reg " ++ show r ++ " exceeds vlTotalWords"
            | (r, VecSlotInfo _ w off wc) <- IM.toList vl
            , w <= 0 || off < 0 || wc <= 0 || off + wc > tot
            ]

        arrSpanErrs =
            [ "VecArraySlotInfo for reg " ++ show r ++ " exceeds vlTotalWords"
            | (r, VecArraySlotInfo k ew n off ewc totW) <- IM.toList vlArr
            , ew <= 0
                || n <= 0
                || off < 0
                || ewc /= vecWordCount k ew
                || totW /= n * ewc
                || off + totW > tot
            ]

        disjointErrs =
            [ "Register " ++ show r ++ " present in both vlRegs and vlVecArrays"
            | r <- IM.keys vl
            , IM.member r vlArr
            ]

        checkStream (toGlobal, insts) = concatMap (checkInstr toGlobal) insts

        checkVecReg toGlobal ctx k w r = case IM.lookup (toGlobal r) vl of
            Just (VecSlotInfo k' w' _ _)
                | k' == k && w' == w -> []
                | otherwise ->
                    [ ctx
                        ++ ": reg "
                        ++ show r
                        ++ " expected "
                        ++ show (k, w)
                        ++ " got "
                        ++ show (k', w')
                    ]
            Nothing -> [ctx ++ ": reg " ++ show r ++ " is not in vlRegs"]

        checkVecArrReg toGlobal ctx k ew n r = case IM.lookup (toGlobal r) vlArr of
            Just (VecArraySlotInfo k' ew' n' _ _ _)
                | k' == k && ew' == ew && n' == n -> []
                | otherwise ->
                    [ ctx
                        ++ ": reg "
                        ++ show r
                        ++ " expected arr "
                        ++ show (k, ew, n)
                        ++ " got "
                        ++ show (k', ew', n')
                    ]
            Nothing -> [ctx ++ ": reg " ++ show r ++ " is not in vlVecArrays"]

        checkNotVec toGlobal ctx r =
            [ ctx ++ ": boxed instruction touches lowered vec reg " ++ show r
            | IM.member (toGlobal r) vl
            ]
                ++ [ ctx ++ ": boxed instruction touches lowered vec-array reg " ++ show r
                   | IM.member (toGlobal r) vlArr
                   ]

        checkInstr toGlobal = \case
            LoadConstVec k w ws d ->
                checkVecReg toGlobal "LoadConstVec" k w d
                    ++ ["LoadConstVec word count mismatch" | length ws /= vecWordCount k w]
            MoveVec k w s d ->
                checkVecReg toGlobal "MoveVec.src" k w s ++ checkVecReg toGlobal "MoveVec.dst" k w d
            ScheduleAssignVec k w s t _ ->
                checkVecReg toGlobal "ScheduleAssignVec.src" k w s
                    ++ checkVecReg toGlobal "ScheduleAssignVec.tgt" k w t
            ScheduleSliceAssignVec k tw sw s _ t _ ->
                ( if sw == 0
                    then checkNotVec toGlobal "ScheduleSliceAssignVec.elem" s
                    else checkVecReg toGlobal "ScheduleSliceAssignVec.src" k sw s
                )
                    ++ checkVecReg toGlobal "ScheduleSliceAssignVec.tgt" k tw t
            VecBinOp op k w1 w2 s1 s2 d
                | op `elem` [OpConcatBitVec, OpConcatLogicVec, OpConcat] ->
                    let dwExp = (if w1 == 0 then 1 else w1) + (if w2 == 0 then 1 else w2)
                        check1 =
                            if w1 == 0
                                then checkNotVec toGlobal "VecBinOp.concat.s1" s1
                                else checkVecReg toGlobal "VecBinOp.s1" k w1 s1
                        check2 =
                            if w2 == 0
                                then checkNotVec toGlobal "VecBinOp.concat.s2" s2
                                else checkVecReg toGlobal "VecBinOp.s2" k w2 s2
                     in check1
                            ++ check2
                            ++ checkVecReg toGlobal "VecBinOp.concat" k dwExp d
                | otherwise ->
                    checkVecReg toGlobal "VecBinOp.s1" k w1 s1
                        ++ ( if w2 > 0
                                then checkVecReg toGlobal "VecBinOp.s2" k w2 s2
                                else checkNotVec toGlobal "VecBinOp.shift" s2
                           )
                        ++ ( if isVectorResultBinOp op
                                then checkVecReg toGlobal "VecBinOp.dst" k w1 d
                                else checkNotVec toGlobal "VecBinOp.rel" d
                           )
            VecUnOp op k w s d ->
                checkVecReg toGlobal "VecUnOp.src" k w s
                    ++ ( if isVectorResultUnOp op
                            then checkVecReg toGlobal "VecUnOp.dst" k w d
                            else checkNotVec toGlobal "VecUnOp.red" d
                       )
            VecSplatElem k w el d ->
                checkNotVec toGlobal "VecSplatElem.elem" el
                    ++ checkVecReg toGlobal "VecSplatElem.dst" k w d
            VecLoadElem k w v _ d ->
                checkVecReg toGlobal "VecLoadElem.vec" k w v
                    ++ checkNotVec toGlobal "VecLoadElem.dst" d
            VecStoreElem k w v _ s ->
                checkVecReg toGlobal "VecStoreElem.vec" k w v
                    ++ checkNotVec toGlobal "VecStoreElem.src" s
            VecLoadSlice k sw dw v _ d ->
                checkVecReg toGlobal "VecLoadSlice.src" k sw v
                    ++ checkVecReg toGlobal "VecLoadSlice.dst" k dw d
            VecReduceSlice _ k sw v _ d ->
                checkVecReg toGlobal "VecReduceSlice.src" k sw v
                    ++ checkNotVec toGlobal "VecReduceSlice.dst" d
            VecStoreSlice k dw sw v _ s ->
                checkVecReg toGlobal "VecStoreSlice.dst" k dw v
                    ++ ( if sw == 0
                            then checkNotVec toGlobal "VecStoreSlice.elem" s
                            else checkVecReg toGlobal "VecStoreSlice.src" k sw s
                       )
            ResolveVec k w drvs d ->
                concatMap (checkVecReg toGlobal "ResolveVec.drv" k w) drvs
                    ++ checkVecReg toGlobal "ResolveVec.dst" k w d
            LoadLastValueVec k w s d ->
                checkVecReg toGlobal "LoadLastValueVec.sig" k w s
                    ++ checkVecReg toGlobal "LoadLastValueVec.dst" k w d
            LoadDrivingValueVec k w s d ->
                checkVecReg toGlobal "LoadDrivingValueVec.sig" k w s
                    ++ checkVecReg toGlobal "LoadDrivingValueVec.dst" k w d
            BoxVec k w s d ->
                checkVecReg toGlobal "BoxVec.src" k w s ++ checkNotVec toGlobal "BoxVec.dst" d
            UnboxVec k w s d ->
                checkNotVec toGlobal "UnboxVec.src" s ++ checkVecReg toGlobal "UnboxVec.dst" k w d
            VecArith vop k w1 w2 dw args d -> case (vop, args) of
                (VecToInteger _, [a]) ->
                    checkVecReg toGlobal "VecArith.toInt" k w1 a
                        ++ checkNotVec toGlobal "VecArith.toInt.dst" d
                (VecIsX, [a]) ->
                    checkVecReg toGlobal "VecArith.isX" k w1 a
                        ++ checkNotVec toGlobal "VecArith.isX.dst" d
                (VecToHString, [a]) ->
                    checkVecReg toGlobal "VecArith.toHStr" k w1 a
                        ++ checkNotVec toGlobal "VecArith.toHStr.dst" d
                (VecToUnsigned _, [v, l]) ->
                    checkNotVec toGlobal "VecArith.toU.val" v
                        ++ checkNotVec toGlobal "VecArith.toU.len" l
                        ++ checkVecReg toGlobal "VecArith.toU.dst" k dw d
                (VecToSigned _, [v, l]) ->
                    checkNotVec toGlobal "VecArith.toS.val" v
                        ++ checkNotVec toGlobal "VecArith.toS.len" l
                        ++ checkVecReg toGlobal "VecArith.toS.dst" k dw d
                (VecResize _ _, [a, l]) ->
                    checkVecReg toGlobal "VecArith.resize.arg" k w1 a
                        ++ checkNotVec toGlobal "VecArith.resize.len" l
                        ++ checkVecReg toGlobal "VecArith.resize.dst" k dw d
                (VecAdd _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.add.dst" k dw d
                (VecSub _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.sub.dst" k dw d
                (VecSub _ _, [a]) ->
                    checkVecReg toGlobal "VecArith.neg.arg" k w1 a
                        ++ checkVecReg toGlobal "VecArith.neg.dst" k dw d
                (VecMul _ _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.mul.dst" k dw d
                (VecShiftLeft _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.shift.dst" k dw d
                (VecShiftRight _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.shift.dst" k dw d
                (VecRotLeft _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.shift.dst" k dw d
                (VecRotRight _ _, [a, b]) ->
                    checkArithArgs a b ++ checkVecReg toGlobal "VecArith.shift.dst" k dw d
                (_, [a, b]) -> checkArithArgs a b ++ checkNotVec toGlobal "VecArith.cmp.dst" d
                _ -> ["VecArith bad arity"]
                where
                    checkArithArgs a b =
                        ( if w1 == 0
                            then checkNotVec toGlobal "VecArith.a0" a
                            else checkVecReg toGlobal "VecArith.a0" k w1 a
                        )
                            ++ ( if w2 == 0
                                    then checkNotVec toGlobal "VecArith.a1" b
                                    else checkVecReg toGlobal "VecArith.a1" k w2 b
                               )
            Wait{} -> []
            LoadEvent{} -> []
            LoadLastEvent{} -> []
            LoadLastActive{} -> []
            LoadActive{} -> []
            LoadTransaction{} -> []
            LoadQuiet{} -> []
            LoadStable{} -> []
            LoadDriving{} -> []
            LoadArrayAttr{} -> []
            LoadConstVecArray k ew n ws d ->
                checkVecArrReg toGlobal "LoadConstVecArray" k ew n d
                    ++ [ "LoadConstVecArray word count mismatch"
                       | length ws /= n * vecWordCount k ew
                       ]
            InitVecArrayConst k ew n ws d ->
                checkVecArrReg toGlobal "InitVecArrayConst" k ew n d
                    ++ ["InitVecArrayConst word count mismatch" | length ws /= vecWordCount k ew]
            InitVecArraySplat k ew n el d ->
                checkVecReg toGlobal "InitVecArraySplat.elem" k ew el
                    ++ checkVecArrReg toGlobal "InitVecArraySplat.dst" k ew n d
            ConstructVecArray k ew xs d ->
                checkVecArrReg toGlobal "ConstructVecArray.dst" k ew (length xs) d
                    ++ concatMap (checkVecReg toGlobal "ConstructVecArray.elem" k ew) xs
            MoveVecArray k ew n s d ->
                checkVecArrReg toGlobal "MoveVecArray.src" k ew n s
                    ++ checkVecArrReg toGlobal "MoveVecArray.dst" k ew n d
            ScheduleAssignVecArray k ew n s t _ ->
                checkVecArrReg toGlobal "ScheduleAssignVecArray.src" k ew n s
                    ++ checkVecArrReg toGlobal "ScheduleAssignVecArray.tgt" k ew n t
            ScheduleVecElem k w s idx t _ ->
                checkNotVec toGlobal "ScheduleVecElem.elem" s
                    ++ checkNotVec toGlobal "ScheduleVecElem.idx" idx
                    ++ checkVecReg toGlobal "ScheduleVecElem.tgt" k w t
            ScheduleVecArrayElem k ew n s idx t _ ->
                checkVecReg toGlobal "ScheduleVecArrayElem.src" k ew s
                    ++ checkNotVec toGlobal "ScheduleVecArrayElem.idx" idx
                    ++ checkVecArrReg toGlobal "ScheduleVecArrayElem.tgt" k ew n t
            ScheduleVecArraySlice k ew sw n s idx _ t _ ->
                ( if sw == 0
                    then checkNotVec toGlobal "ScheduleVecArraySlice.elem" s
                    else checkVecReg toGlobal "ScheduleVecArraySlice.src" k sw s
                )
                    ++ checkNotVec toGlobal "ScheduleVecArraySlice.idx" idx
                    ++ checkVecArrReg toGlobal "ScheduleVecArraySlice.tgt" k ew n t
            LoadVecArrayElem k ew n a _ d ->
                checkVecArrReg toGlobal "LoadVecArrayElem.arr" k ew n a
                    ++ checkVecReg toGlobal "LoadVecArrayElem.dst" k ew d
            StoreVecArrayElem k ew n a _ s ->
                checkVecArrReg toGlobal "StoreVecArrayElem.arr" k ew n a
                    ++ checkVecReg toGlobal "StoreVecArrayElem.src" k ew s
            LoadLastValueVecArray k ew n s d ->
                checkVecArrReg toGlobal "LoadLastValueVecArray.sig" k ew n s
                    ++ checkVecArrReg toGlobal "LoadLastValueVecArray.dst" k ew n d
            LoadDrivingValueVecArray k ew n s d ->
                checkVecArrReg toGlobal "LoadDrivingValueVecArray.sig" k ew n s
                    ++ checkVecArrReg toGlobal "LoadDrivingValueVecArray.dst" k ew n d
            Call (UserSubprog{}) _ _ -> []
            Call (NativeIntrinsic (IntrinForeign _)) _ _ -> []
            other ->
                concatMap
                    (checkNotVec toGlobal (take 24 (show other)))
                    (maybe [] (: []) (getDef other) ++ getUses other)
