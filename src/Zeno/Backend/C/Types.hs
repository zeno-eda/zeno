{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.Types
-- Description : Configuration and global storage analysis for the C backend
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Defines configuration options, register storage bank classification
-- ('CStoragePlan'), contiguous-range protection analysis, and pure-subprogram
-- frame remapping consumed by the C99 simulation emitter.
module Zeno.Backend.C.Types
    ( CConfig (..)
    , defaultCConfig
    , CRegBank (..)
    , CRegLoc (..)
    , CStoragePlan (..)
    , CSubEntry (..)
    , CSubRegistry (..)
    , analyzeCStorage
    , buildSubRegistry
    , lookupSubEntry
    , remapPureInstr
    , sanitizeCIdent
    , showT
    , chunkRows
    , cInt64Lit
    , foreignRetCType
    , foreignParamCType
    )
where

-- Standard libraries
import Data.Array (Array, elems, listArray)
import Data.Char (isAlphaNum)
import Data.Int (Int64)
-- External libraries
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- Zeno modules
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , CastKind (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , ForeignTypeDesc (..)
    , Instr (..)
    , Intrinsic (..)
    , MathOp1 (..)
    , MathOp2 (..)
    , MemIndex
    , ParamInfo (..)
    , ParamMode (..)
    , Renamable (..)
    , SubprogId (..)
    , TraceConfig (..)
    , TraceSignal (..)
    , TypeTag (..)
    , UnOpKind (..)
    , Value (..)
    , VecRepKind (..)
    , VectorOp (..)
    , getDef
    , getUses
    )
import Zeno.Lowering.Design
    ( LoweredAMS (..)
    , LoweredCombDAG (..)
    , LoweredCombNode (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , LoweredSubprogram (..)
    , ParamPassKind (..)
    , ParamSlotSpec (..)
    , PureSubprogAnalysis (..)
    , lookupPureAnalysis
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    )

-- | Compile-time configuration baked into the emitted C simulation program.
data CConfig = CConfig
    { ccTraceConfig :: !TraceConfig
      -- ^ Baked-in waveform trace filter ('TraceAll', 'TraceNone', or paths).
    , ccWaveFile :: !FilePath
      -- ^ Output FST waveform path baked into the binary.
    , ccAsciiWave :: !Bool
      -- ^ Whether ASCII waveform output is enabled.
    , ccTrajRegs :: ![MemIndex]
      -- ^ Static target register indices sampled for @--fft@ / @--meas-*@.
    , ccOptLevel :: !Int
      -- ^ Optimization level passed to C compiler (@0..3@, default @2@).
    , ccCompiler :: !(Maybe FilePath)
      -- ^ Explicit C compiler binary override (defaults to @CC@ / @gcc@ / @clang@ / @cc@).
    , ccDefaultStopFs :: !Int64
      -- ^ Default @--stop-time@ in femtoseconds baked into @main()@.
    , ccExtraRunArgs :: ![String]
      -- ^ Extra CLI flags passed when running the compiled binary directly.
    , ccVhpiFiles :: ![FilePath]
      -- ^ External C\/object\/shared-library files passed via @--vhpi@.
    , ccLogLevel :: !Int
      -- ^ Minimum diagnostic severity threshold (@0=note .. 4=none@).
    }
    deriving (Show, Eq)

-- | Default configuration targeting FST output at @-O1@ (fast compile and runtime).
defaultCConfig :: CConfig
defaultCConfig =
    CConfig
        { ccTraceConfig = TraceAll
        , ccWaveFile = "waveform.fst"
        , ccAsciiWave = False
        , ccTrajRegs = []
        , ccOptLevel = 1
        , ccCompiler = Nothing
        , ccDefaultStopFs = 1000000000000
        , ccExtraRunArgs = []
        , ccVhpiFiles = []
        , ccLogLevel = 0
        }

-- | Physical C storage bank assigned to a static register.
data CRegBank
    = -- | Unboxed @int64_t@ array (@TyInt@, @TyTime@).
      BankI64
    | -- | Unboxed @double@ array (@TyReal@).
      BankF64
    | -- | Unboxed @uint8_t@ array (@TyBool@, @TyBit@, @TyLogic@, small @TyEnum@).
      BankU8
    | -- | Unboxed @int32_t@ array (@TyEnum@ when ordinals may exceed @250@).
      BankI32
    | -- | Unboxed @uint64_t@ bit vector pool (@g_vec[]@) with static width @W@.
      BankVecBit !Int
    | -- | Unboxed @uint64_t@ logic vector pool (@g_vec[]@) with static width @W@.
      BankVecLogic !Int
    | -- | Unboxed @uint64_t@ 1D bit-vector array in @g_vec[]@ (@(arrLen, elemW)@).
      BankVecArrayBit !Int !Int
    | -- | Unboxed @uint64_t@ 1D logic-vector array in @g_vec[]@ (@(arrLen, elemW)@).
      BankVecArrayLogic !Int !Int
    | -- | General @ZenoSlot@ tagged array (composites, contiguous ranges, polymorphic).
      BankSlot
    deriving (Show, Eq, Ord)

-- | Storage location and known scalar tag for a static register index.
data CRegLoc = CRegLoc
    { crlBank :: !CRegBank
      -- ^ Selected C storage array bank.
    , crlIndex :: !Int
      -- ^ Zero-based dense index within that bank's C array.
    , crlTypeTag :: !TypeTag
      -- ^ Statically proven scalar 'TypeTag' (or 'TyGeneric' for 'BankSlot').
    }
    deriving (Show, Eq)

-- | Global static storage layout produced for a 'LoweredDesign'.
data CStoragePlan = CStoragePlan
    { cspTotalMem :: !Int
      -- ^ Total static memory register count (@[0 .. cspTotalMem - 1]@).
    , cspNumI64 :: !Int
      -- ^ Number of registers placed in @g_i64[]@.
    , cspNumF64 :: !Int
      -- ^ Number of registers placed in @g_f64[]@.
    , cspNumU8 :: !Int
      -- ^ Number of registers placed in @g_u8[]@.
    , cspNumI32 :: !Int
      -- ^ Number of registers placed in @g_i32[]@.
    , cspNumSlots :: !Int
      -- ^ Number of registers placed in @g_slots[]@.
    , cspVecLayout :: !VecLayout
      -- ^ Unboxed vector layout shared from 'LoweredDesign'.
    , cspVecArrays :: ![(MemIndex, VecArraySlotInfo)]
      -- ^ Dense ordered table of lowered 1D vector arrays matching @BankVecArray*@ indices.
    , cspLocations :: !(Array MemIndex CRegLoc)
      -- ^ Total register locations indexed by original global 'MemIndex'.
    , cspContigProtected :: !IS.IntSet
      -- ^ Static registers forced into 'BankSlot' for contiguous or indirect access.
    , cspWriteTags :: !(IM.IntMap TypeTag)
      -- ^ Per-register inferred write 'TypeTag' ('TyGeneric' if mixed/polymorphic).
    , cspMultiDriverSigs :: !IS.IntSet
      -- ^ Signal register indices with multiple resolved drivers.
    , cspTrajRegs :: !IS.IntSet
      -- ^ Register indices inspected at runtime by trajectory capture.
    }
    deriving (Show)

-- | Format any 'Show' value as strict 'T.Text'.
showT :: Show a => a -> T.Text
showT = T.pack . show

-- | Break a flat list of C initializer tokens into indented rows of width @n@.
chunkRows :: Int -> [T.Text] -> [T.Text]
chunkRows _ [] = []
chunkRows n xs =
    let (h, t) = splitAt n xs
     in ("    " <> T.intercalate " " h) : chunkRows n t

-- | Format a 64-bit signed integer safely for strict C99 (avoiding overflow on
-- @INT64_MIN@).
cInt64Lit :: Integral a => a -> T.Text
cInt64Lit iv
    | i == toInteger (minBound :: Int64) = "INT64_MIN"
    | otherwise = "INT64_C(" <> showT i <> ")"
    where
        i = toInteger iv

-- | Sanitize an arbitrary identifier into a valid C99 identifier suffix.
sanitizeCIdent :: T.Text -> String
sanitizeCIdent txt
    | null cleaned = "sym"
    | otherwise = cleaned
    where
        cleaned = map (\c -> if isAlphaNum c || c == '_' then c else '_') (T.unpack txt)

-- | Accumulator state for assigning dense per-bank indices in 'analyzeCStorage'.
data SlotAllocState = SlotAllocState
    { sasNumI64 :: !Int
    , sasNumF64 :: !Int
    , sasNumU8 :: !Int
    , sasNumI32 :: !Int
    , sasNumSlots :: !Int
    , sasNumVecArr :: !Int
    , sasRevVecArr :: ![(MemIndex, VecArraySlotInfo)]
    , sasRevLocs :: ![CRegLoc]
    }

-- | Remap a virtual register inside a pure subprogram body onto its static frame.
remapPureReg :: MemIndex -> MemIndex -> MemIndex
remapPureReg !fBase !r
    | r < 0 = fBase + abs r - 1
    | otherwise = r

-- | Remap all register operands in an instruction of a pure subprogram body.
remapPureInstr :: MemIndex -> Instr -> Instr
remapPureInstr !fBase inst
    | Map.null rMap = inst
    | otherwise = renameRegs rMap inst
    where
        negRegs = [r | r <- getUses inst ++ maybe [] (: []) (getDef inst), r < 0]
        rMap = Map.fromList [(r, remapPureReg fBase r) | r <- negRegs]

-- | Analyze all writes, contiguous range uses, and indirect signal parameter uses
-- in a 'LoweredDesign' to produce a sound 'CStoragePlan'.
analyzeCStorage :: LoweredDesign -> CStoragePlan
analyzeCStorage ld =
    CStoragePlan
        { cspTotalMem = totalMem
        , cspNumI64 = sasNumI64 allocFinal
        , cspNumF64 = sasNumF64 allocFinal
        , cspNumU8 = sasNumU8 allocFinal
        , cspNumI32 = sasNumI32 allocFinal
        , cspNumSlots = sasNumSlots allocFinal
        , cspVecLayout = vecLayout
        , cspVecArrays = reverse (sasRevVecArr allocFinal)
        , cspLocations = locArr
        , cspContigProtected = contigProtected
        , cspWriteTags = propagatedWrites
        , cspMultiDriverSigs = IS.fromList (IM.keys (ldDrivers ld))
        , cspTrajRegs = IS.empty
        }
    where
        totalMem = max 1 (ldTotalMemSize ld)
        vecLayout = ldVecLayout ld

        -- Remap instructions from pure subprograms before scanning contiguous uses/writes.
        pureInsts =
            [ remapPureInstr fBase inst
            | (lsub, fBase) <- IM.elems (psaById (ldPureSubprograms ld))
            , inst <- elems (lsubInsts lsub)
            ]

        staticProcInsts =
            concatMap (elems . lpInsts) (maybe id (:) (ldInitProcess ld) (ldProcesses ld))
                ++ concatMap lcnInstrs (elems (lcdNodes (ldCombDAG ld)))

        generalSubInsts =
            [ inst
            | lsub <- IM.elems (ldSubprogsById ld)
            , not (lsubIsPure lsub)
            , inst <- elems (lsubInsts lsub)
            ]

        allStaticInsts = pureInsts ++ staticProcInsts

        lookupTargetSub :: CallTarget -> Maybe LoweredSubprogram
        lookupTargetSub (UserSubprog (SubprogId sid) name)
            | sid >= 0, Just s <- IM.lookup sid (ldSubprogsById ld) = Just s
            | otherwise = Map.lookup name (ldSubprogsByName ld)
        lookupTargetSub _ = Nothing

        addRange :: Int -> Int -> IS.IntSet -> IS.IntSet
        addRange !base !cnt acc
            | base < 0 || cnt <= 0 = acc
            | otherwise =
                foldl'
                    (\s r -> if r < totalMem then IS.insert r s else s)
                    acc
                    [base .. base + cnt - 1]

        -- Collect all registers requiring contiguous ZenoSlot storage or indirect lookup.
        contigFromInst acc = \case
            CopyMem s d cnt ->
                let acc1 = if s >= 0 then addRange s cnt acc else acc
                 in if d >= 0 then addRange d cnt acc1 else acc1
            AllocGC s cnt _ ->
                if s >= 0 && cnt > 0 then addRange s cnt acc else acc
            LoadGCElem r _ _ ->
                if r >= 0 then IS.insert r acc else acc
            StoreGCElem r _ _ ->
                if r >= 0 then IS.insert r acc else acc
            LoadGCField r off _ ->
                if r >= 0 && off >= 0 then addRange r (off + 1) acc else acc
            StoreGCField r off _ ->
                if r >= 0 && off >= 0 then addRange r (off + 1) acc else acc
            Call target acts rdest ->
                let accRet = case lookupTargetSub target of
                        Just lsub
                            | Just _ <- lsubReturnSlot lsub
                            , lsubReturnCount lsub > 1
                            , rdest >= 0 ->
                                addRange rdest (lsubReturnCount lsub) acc
                        _ -> acc
                    accSig = case lookupTargetSub target of
                        Just lsub ->
                            foldl'
                                ( \s (spec, act) ->
                                    if pssPassKind spec == PassBySignalRef
                                        && act >= 0
                                        && act < totalMem
                                        then IS.insert act s
                                        else s
                                )
                                accRet
                                (zip (lsubParamSpecs lsub) acts)
                        _ -> accRet
                 in accSig
            _ -> acc

        contigFromDrivers acc =
            foldl'
                ( \s (sig, drvMap) ->
                    let s1 = if sig >= 0 && sig < totalMem then IS.insert sig s else s
                     in foldl'
                            (\s' d -> if d >= 0 && d < totalMem then IS.insert d s' else s')
                            s1
                            (IM.elems drvMap)
                )
                acc
                (IM.toList (ldDrivers ld))

        contigFromFiles acc =
            foldl'
                (\s k -> if k >= 0 && k < totalMem then IS.insert k s else s)
                acc
                (IM.keys (ldFileInfos ld))

        -- General subprograms running dynamically may also contain static slots passed
        -- or used in CopyMem / Call.
        contigProtected =
            contigFromFiles
                . contigFromDrivers
                $ foldl' contigFromInst IS.empty (allStaticInsts ++ generalSubInsts)

        mergeTag :: TypeTag -> TypeTag -> TypeTag
        mergeTag TyGeneric _ = TyGeneric
        mergeTag _ TyGeneric = TyGeneric
        mergeTag TyLogic TyEnum = TyLogic
        mergeTag TyEnum TyLogic = TyLogic
        mergeTag TyBool TyEnum = TyBool
        mergeTag TyEnum TyBool = TyBool
        mergeTag TyBit TyEnum = TyBit
        mergeTag TyEnum TyBit = TyBit
        mergeTag a b
            | a == b = a
            | otherwise = TyGeneric

        -- Collect direct write TypeTags and Move edges across every static write site.
        insertTag !r !tag m
            | r < 0 || r >= totalMem = m
            | otherwise = IM.insertWith mergeTag r tag m

        valueTag :: Value -> (TypeTag, Bool)
        valueTag = \case
            VInt _ -> (TyInt, False)
            VBool _ -> (TyBool, False)
            VReal _ -> (TyReal, False)
            VEnum n -> (TyEnum, n < 0 || n > 250)
            VBit _ -> (TyBit, False)
            VLogic _ -> (TyLogic, False)
            VTime _ -> (TyTime, False)
            _ -> (TyGeneric, False)

        scanValueWrites (wMap, wideEnums) r v =
            let (tg, isWide) = valueTag v
                wMap' = insertTag r tg wMap
                wide' = if isWide && r >= 0 then IS.insert r wideEnums else wideEnums
             in (wMap', wide')

        binOpResultTag :: BinOpKind -> TypeTag
        binOpResultTag = \case
            OpAddInt -> TyInt
            OpSubInt -> TyInt
            OpMulInt -> TyInt
            OpDivInt -> TyInt
            OpModInt -> TyInt
            OpRemInt -> TyInt
            OpPowInt -> TyInt
            OpAddReal -> TyReal
            OpSubReal -> TyReal
            OpMulReal -> TyReal
            OpDivReal -> TyReal
            OpModReal -> TyReal
            OpPowReal -> TyReal
            OpPowRealInt -> TyReal
            OpAddTime -> TyTime
            OpSubTime -> TyTime
            OpMulTimeInt -> TyTime
            OpMulIntTime -> TyTime
            OpMulTimeReal -> TyTime
            OpMulRealTime -> TyTime
            OpDivTimeInt -> TyTime
            OpDivTimeReal -> TyTime
            OpDivTime -> TyInt
            OpAndBool -> TyBool
            OpOrBool -> TyBool
            OpXorBool -> TyBool
            OpAndBit -> TyBit
            OpOrBit -> TyBit
            OpXorBit -> TyBit
            OpAndLogic -> TyLogic
            OpOrLogic -> TyLogic
            OpXorLogic -> TyLogic
            OpEqInt -> TyBool
            OpEqReal -> TyBool
            OpEqTime -> TyBool
            OpEqBool -> TyBool
            OpEqBit -> TyBool
            OpEqLogic -> TyBool
            OpEqBitVec -> TyBool
            OpEqLogicVec -> TyBool
            OpEqString -> TyBool
            OpNeqInt -> TyBool
            OpNeqReal -> TyBool
            OpNeqTime -> TyBool
            OpNeqBool -> TyBool
            OpNeqBit -> TyBool
            OpNeqLogic -> TyBool
            OpNeqBitVec -> TyBool
            OpNeqLogicVec -> TyBool
            OpNeqString -> TyBool
            OpLtInt -> TyBool
            OpLtReal -> TyBool
            OpLtTime -> TyBool
            OpLtBitVec -> TyBool
            OpLtLogicVec -> TyBool
            OpLtString -> TyBool
            OpLteInt -> TyBool
            OpLteReal -> TyBool
            OpLteTime -> TyBool
            OpLteBitVec -> TyBool
            OpLteLogicVec -> TyBool
            OpLteString -> TyBool
            OpGtInt -> TyBool
            OpGtReal -> TyBool
            OpGtTime -> TyBool
            OpGtBitVec -> TyBool
            OpGtLogicVec -> TyBool
            OpGtString -> TyBool
            OpGteInt -> TyBool
            OpGteReal -> TyBool
            OpGteTime -> TyBool
            OpGteBitVec -> TyBool
            OpGteLogicVec -> TyBool
            OpGteString -> TyBool
            OpEq -> TyBool
            OpNeq -> TyBool
            OpLt -> TyBool
            OpLte -> TyBool
            OpGt -> TyBool
            OpGte -> TyBool
            OpLtBit -> TyBool
            OpLteBit -> TyBool
            OpGtBit -> TyBool
            OpGteBit -> TyBool
            OpLtLogic -> TyBool
            OpLteLogic -> TyBool
            OpGtLogic -> TyBool
            OpGteLogic -> TyBool
            OpMatchEq -> TyLogic
            OpMatchNeq -> TyLogic
            OpMatchLt -> TyLogic
            OpMatchLte -> TyLogic
            OpMatchGt -> TyLogic
            OpMatchGte -> TyLogic
            OpMatchEqBit -> TyBit
            OpMatchNeqBit -> TyBit
            OpMatchEqBitVec -> TyBit
            OpMatchNeqBitVec -> TyBit
            OpMatchEqLogic -> TyLogic
            OpMatchNeqLogic -> TyLogic
            OpMatchEqLogicVec -> TyLogic
            OpMatchNeqLogicVec -> TyLogic
            OpMatchLtLogic -> TyLogic
            OpMatchLteLogic -> TyLogic
            OpMatchGtLogic -> TyLogic
            OpMatchGteLogic -> TyLogic
            OpMatchLtLogicVec -> TyLogic
            OpMatchLteLogicVec -> TyLogic
            OpMatchGtLogicVec -> TyLogic
            OpMatchGteLogicVec -> TyLogic
            _ -> TyGeneric

        unOpResultTag :: UnOpKind -> TypeTag
        unOpResultTag = \case
            OpAbsInt -> TyInt
            OpNegInt -> TyInt
            OpAbsReal -> TyReal
            OpNegReal -> TyReal
            OpAbsTime -> TyTime
            OpNegTime -> TyTime
            OpNotBool -> TyBool
            OpNotBit -> TyBit
            OpNotLogic -> TyLogic
            OpCondition -> TyBool
            OpConditionLogic -> TyBool
            OpConditionBit -> TyBool
            OpReduceAndBitVec -> TyBit
            OpReduceOrBitVec -> TyBit
            OpReduceXorBitVec -> TyBit
            OpReduceAndLogicVec -> TyLogic
            OpReduceOrLogicVec -> TyLogic
            OpReduceXorLogicVec -> TyLogic
            _ -> TyGeneric

        castResultTag :: CastKind -> TypeTag
        castResultTag = \case
            CastToInt -> TyInt
            CastToReal -> TyReal
            CastToTime -> TyTime

        addMoveOrGeneric s d (wMap, moves, wideEnums)
            | s >= 0 && s < totalMem && d >= 0 && d < totalMem = (wMap, (s, d) : moves, wideEnums)
            | otherwise = (insertTag d TyGeneric wMap, moves, wideEnums)

        markActGeneric (wMap, moves, wideEnums) acts rdest =
            let w1 = foldl' (\m a -> insertTag a TyGeneric m) (insertTag rdest TyGeneric wMap) acts
             in (w1, moves, wideEnums)

        scanInstr acc@(wMap, moves, wideEnums) inst = case inst of
            LoadConst v d ->
                let (wMap', wide') = scanValueWrites (wMap, wideEnums) d v
                 in (wMap', moves, wide')
            Move s d -> addMoveOrGeneric s d acc
            ScheduleAssign s d _ -> addMoveOrGeneric s d acc
            ScheduleArrayAssign _ d _ _ -> (insertTag d TyGeneric wMap, moves, wideEnums)
            ScheduleSliceAssign _ _ _ _ _ _ d _ -> (insertTag d TyGeneric wMap, moves, wideEnums)
            ScheduleArraySliceAssign _ _ _ _ _ _ _ d _ ->
                (insertTag d TyGeneric wMap, moves, wideEnums)
            BinOp op _ _ d -> (insertTag d (binOpResultTag op) wMap, moves, wideEnums)
            UnOp op _ d -> (insertTag d (unOpResultTag op) wMap, moves, wideEnums)
            Cast ck _ d -> (insertTag d (castResultTag ck) wMap, moves, wideEnums)
            EnumToInt _ d -> (insertTag d TyInt wMap, moves, wideEnums)
            IntToEnum _ d ->
                ( insertTag d TyEnum wMap
                , moves
                , if d >= 0 then IS.insert d wideEnums else wideEnums
                )
            LoadEvent _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            LoadActive _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            LoadQuiet _ _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            LoadStable _ _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            LoadDriving _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            LoadDrivingValue s d -> addMoveOrGeneric s d acc
            LoadLastValue s d -> addMoveOrGeneric s d acc
            LoadLastEvent _ d -> (insertTag d TyTime wMap, moves, wideEnums)
            LoadLastActive _ d -> (insertTag d TyTime wMap, moves, wideEnums)
            LoadTransaction _ d -> (insertTag d TyEnum wMap, moves, wideEnums)
            LoadArrayAttr _ _ _ d -> (insertTag d TyInt wMap, moves, wideEnums)
            LoadArray _ _ _ _ d ->
                ( insertTag d TyGeneric wMap
                , moves
                , if d >= 0 then IS.insert d wideEnums else wideEnums
                )
            StoreArray a _ _ _ _ -> (insertTag a TyGeneric wMap, moves, wideEnums)
            LoadSlice _ _ _ _ _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            StoreSlice a _ _ _ _ _ _ -> (insertTag a TyGeneric wMap, moves, wideEnums)
            ConstructArray _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            InitArray a _ _ -> (insertTag a TyGeneric wMap, moves, wideEnums)
            InitArrayDynamic a _ _ -> (insertTag a TyGeneric wMap, moves, wideEnums)
            LoadRecordField _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            StoreRecordField r _ _ -> (insertTag r TyGeneric wMap, moves, wideEnums)
            AllocGC _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            LoadGCElem _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            LoadGCField _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            CopyMem _ d cnt ->
                let wMap' = foldl' (\m r -> insertTag r TyGeneric m) wMap [d .. d + max 1 cnt - 1]
                 in (wMap', moves, wideEnums)
            Image _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            Value _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            Resolve _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            Equ _ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Above _ _ d -> (insertTag d TyBool wMap, moves, wideEnums)
            Dot _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Integ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Delayed _ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Tolerance _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Slew _ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Laplace _ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            ZTransform _ _ d -> (insertTag d TyReal wMap, moves, wideEnums)
            Break _ assigns _ ->
                let wMap' = foldl' (\m (_, r) -> insertTag r TyReal m) wMap assigns
                 in (wMap', moves, wideEnums)
            Call target acts rdest -> case target of
                NativeIntrinsic IntrinNow -> (insertTag rdest TyTime wMap, moves, wideEnums)
                NativeIntrinsic (IntrinMath1 _) -> (insertTag rdest TyReal wMap, moves, wideEnums)
                NativeIntrinsic (IntrinMath2 _) -> (insertTag rdest TyReal wMap, moves, wideEnums)
                NativeIntrinsic (IntrinMinMax _) ->
                    (insertTag rdest TyGeneric wMap, moves, wideEnums)
                NativeIntrinsic IntrinUniform ->
                    let w1 = case acts of
                            (a0 : a1 : a2 : _) ->
                                insertTag a2 TyReal
                                    $ insertTag a1 TyInt
                                    $ insertTag a0 TyInt wMap
                            _ -> insertTag rdest TyGeneric wMap
                     in (w1, moves, wideEnums)
                NativeIntrinsic (IntrinTextio _) -> markActGeneric acc acts rdest
                NativeIntrinsic (IntrinEnv _) -> markActGeneric acc acts rdest
                NativeIntrinsic (IntrinVectorPkg VecIsX) ->
                    let acc1 = (insertTag rdest TyBool wMap, moves, wideEnums)
                     in case acts of
                            (a : _) -> markActGeneric acc1 [a] rdest
                            [] -> acc1
                NativeIntrinsic (IntrinForeign fSpec) ->
                    let w1 = case fcRet fSpec of
                            Just FtInt -> insertTag rdest TyInt wMap
                            Just FtReal -> insertTag rdest TyReal wMap
                            Just (FtScalarEnum _) -> insertTag rdest TyEnum wMap
                            Just _ -> insertTag rdest TyGeneric wMap
                            Nothing -> wMap
                        markOutParam wm (fa, act)
                            | faMode fa == ParamIn = wm
                            | otherwise = case faType fa of
                                FtInt -> insertTag act TyInt wm
                                FtReal -> insertTag act TyReal wm
                                FtScalarEnum _ -> insertTag act TyEnum wm
                                _ -> insertTag act TyGeneric wm
                        w2 = foldl' markOutParam w1 (zip (fcArgs fSpec) acts)
                        we1 = case fcRet fSpec of
                            Just (FtScalarEnum n)
                                | n > 250 && rdest >= 0 && rdest < totalMem ->
                                    IS.insert rdest wideEnums
                            _ -> wideEnums
                        we2 =
                            foldl'
                                ( \s (fa, act) -> case faType fa of
                                    FtScalarEnum n
                                        | faMode fa /= ParamIn
                                            && n > 250
                                            && act >= 0
                                            && act < totalMem ->
                                            IS.insert act s
                                    _ -> s
                                )
                                we1
                                (zip (fcArgs fSpec) acts)
                     in (w2, moves, we2)
                UserSubprog{} -> case lookupTargetSub target of
                    Just lsub ->
                        let retCnt = lsubReturnCount lsub
                            wRet = case (lsubReturnSlot lsub, lsubStaticFrameBase lsub) of
                                (Just ro, Just fb)
                                    | retCnt == 1 ->
                                        let srcReg = fb + ro
                                         in if srcReg >= 0
                                                && srcReg < totalMem
                                                && rdest >= 0
                                                && rdest < totalMem
                                                then (wMap, (srcReg, rdest) : moves)
                                                else (insertTag rdest TyGeneric wMap, moves)
                                (Just _, _)
                                    | retCnt > 1 ->
                                        ( foldl'
                                            (\m r -> insertTag r TyGeneric m)
                                            wMap
                                            [rdest .. rdest + retCnt - 1]
                                        , moves
                                        )
                                (Just _, _) -> (insertTag rdest TyGeneric wMap, moves)
                                (Nothing, _) -> (wMap, moves)
                            addOutParam (wm, mv) (spec, act)
                                | pssPassKind spec == PassByValue
                                , pssMode spec /= ParamIn =
                                    (insertTag act TyGeneric wm, mv)
                                | otherwise = (wm, mv)
                         in let (w1, mv1) = wRet
                                (w2, mv2) =
                                    foldl' addOutParam (w1, mv1) (zip (lsubParamSpecs lsub) acts)
                             in (w2, mv2, wideEnums)
                    Nothing -> (insertTag rdest TyGeneric wMap, moves, wideEnums)
                _ -> (insertTag rdest TyGeneric wMap, moves, wideEnums)
            VecLoadElem VecBit _ _ _ d -> (insertTag d TyBit wMap, moves, wideEnums)
            VecLoadElem VecLogic _ _ _ d -> (insertTag d TyLogic wMap, moves, wideEnums)
            VecUnOp op _ _ _ d -> case op of
                OpReduceAndBitVec -> (insertTag d TyBit wMap, moves, wideEnums)
                OpReduceOrBitVec -> (insertTag d TyBit wMap, moves, wideEnums)
                OpReduceXorBitVec -> (insertTag d TyBit wMap, moves, wideEnums)
                OpReduceAndLogicVec -> (insertTag d TyLogic wMap, moves, wideEnums)
                OpReduceOrLogicVec -> (insertTag d TyLogic wMap, moves, wideEnums)
                OpReduceXorLogicVec -> (insertTag d TyLogic wMap, moves, wideEnums)
                _ -> (wMap, moves, wideEnums)
            VecBinOp op k _ _ _ _ d -> case op of
                OpEq -> (insertTag d TyBool wMap, moves, wideEnums)
                OpEqBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpEqLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpNeq -> (insertTag d TyBool wMap, moves, wideEnums)
                OpNeqBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpNeqLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLt -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLtBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLtLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLte -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLteBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpLteLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGt -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGtBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGtLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGte -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGteBitVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpGteLogicVec -> (insertTag d TyBool wMap, moves, wideEnums)
                OpMatchEqBitVec -> (insertTag d TyBit wMap, moves, wideEnums)
                OpMatchNeqBitVec -> (insertTag d TyBit wMap, moves, wideEnums)
                OpMatchEqLogicVec -> (insertTag d TyLogic wMap, moves, wideEnums)
                OpMatchNeqLogicVec -> (insertTag d TyLogic wMap, moves, wideEnums)
                OpMatchEq ->
                    (insertTag d (if k == VecBit then TyBit else TyLogic) wMap, moves, wideEnums)
                OpMatchNeq ->
                    (insertTag d (if k == VecBit then TyBit else TyLogic) wMap, moves, wideEnums)
                _ -> (wMap, moves, wideEnums)
            VecReduceSlice _ k _ _ _ d ->
                (insertTag d (if k == VecBit then TyBit else TyLogic) wMap, moves, wideEnums)
            VecArith vop _ _ _ _ _ d -> case vop of
                VecToInteger _ -> (insertTag d TyInt wMap, moves, wideEnums)
                VecEq _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecNeq _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecLt _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecLte _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecGt _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecGte _ -> (insertTag d TyBool wMap, moves, wideEnums)
                VecIsX -> (insertTag d TyBool wMap, moves, wideEnums)
                VecToHString -> (insertTag d TyGeneric wMap, moves, wideEnums)
                _ -> (wMap, moves, wideEnums)
            BoxVec _ _ _ d -> (insertTag d TyGeneric wMap, moves, wideEnums)
            _ -> (wMap, moves, wideEnums)

        (initWrites0, wideEnums0) =
            foldl' (\acc (r, v) -> scanValueWrites acc r v) (IM.empty, IS.empty) (ldInitValues ld)

        ams = ldAMS ld
        (initWrites1, wideEnums1) =
            foldl'
                (\acc (r, v) -> scanValueWrites acc r v)
                (initWrites0, wideEnums0)
                (lamsStaticConsts ams)

        amsInsts = elems (lamsFusedInsts ams)
        amsRegWrites =
            foldl'
                (\m r -> insertTag r TyReal m)
                initWrites1
                ( lamsUniqueQuants ams
                    ++ lamsAlgRegs ams
                    ++ concatMap (\(q, d) -> [q, d]) (lamsDiffPairs ams)
                    ++ lamsEquResRegs ams
                    ++ [lamsDomainReg ams, lamsFreqReg ams]
                )
        amsAllWrites =
            foldl' (\m (_, _, dst) -> insertTag dst TyBool m) amsRegWrites (lamsAboveTriples ams)

        (rawWrites, rawMoves, rawWideEnums) =
            foldl'
                scanInstr
                (amsAllWrites, [], wideEnums1)
                (allStaticInsts ++ generalSubInsts ++ amsInsts)

        -- Propagate Move / ScheduleAssign edges in O(V + E) via adjacency list queue.
        adjMap = foldl' (\m (s, d) -> IM.insertWith (++) s [d] m) IM.empty rawMoves

        nonEnumSeeds maxOrd =
            IS.fromList $
                [r | (r, VEnum n) <- ldInitValues ld, n < 0 || n > maxOrd, r >= 0]
                    ++ [r | (r, VEnum n) <- lamsStaticConsts ams, n < 0 || n > maxOrd, r >= 0]
                    ++ [ d
                       | inst <- allStaticInsts ++ generalSubInsts ++ amsInsts
                       , d <- case inst of
                            LoadConst (VEnum n) r | (n < 0 || n > maxOrd) && r >= 0 -> [r]
                            IntToEnum _ r | r >= 0 -> [r]
                            _ -> []
                       ]

        nonLogicSeeds = nonEnumSeeds 8
        nonBoolSeeds = nonEnumSeeds 1

        propagateReach visited [] = visited
        propagateReach visited (r : q) =
            let nexts = filter (\d -> not (IS.member d visited)) (IM.findWithDefault [] r adjMap)
             in propagateReach (foldl' (flip IS.insert) visited nexts) (q ++ nexts)

        finalWideEnums = propagateReach rawWideEnums (IS.toList rawWideEnums)
        nonLogicEnums = propagateReach nonLogicSeeds (IS.toList nonLogicSeeds)
        nonBoolEnums = propagateReach nonBoolSeeds (IS.toList nonBoolSeeds)

        propagateQueue wMap [] = wMap
        propagateQueue wMap (src : q) =
            case (IM.lookup src wMap, IM.lookup src adjMap) of
                (Just sTag, Just dsts) ->
                    let step (!m, !nq) dst = case IM.lookup dst m of
                            Nothing -> (IM.insert dst sTag m, dst : nq)
                            Just dTag ->
                                let merged = mergeTag sTag dTag
                                 in if merged == dTag
                                        then (m, nq)
                                        else (IM.insert dst merged m, dst : nq)
                        (wMap', q') = foldl' step (wMap, q) dsts
                     in propagateQueue wMap' q'
                _ -> propagateQueue wMap q

        propagatedWrites = propagateQueue rawWrites (IM.keys rawWrites)

        classifyReg r
            | IS.member r contigProtected = (BankSlot, TyGeneric)
            | Just singleTag <- IM.lookup r propagatedWrites =
                case singleTag of
                    TyInt -> (BankI64, TyInt)
                    TyTime -> (BankI64, TyTime)
                    TyReal -> (BankF64, TyReal)
                    TyBool ->
                        if IS.member r nonBoolEnums || IS.member r finalWideEnums
                            then (BankSlot, TyGeneric)
                            else (BankU8, TyBool)
                    TyBit -> (BankU8, TyBit)
                    TyLogic ->
                        if IS.member r nonLogicEnums || IS.member r finalWideEnums
                            then (BankSlot, TyGeneric)
                            else (BankU8, TyLogic)
                    TyEnum ->
                        if IS.member r finalWideEnums
                            then (BankI32, TyEnum)
                            else (BankU8, TyEnum)
                    _ -> (BankSlot, TyGeneric)
            | otherwise = (BankSlot, TyGeneric)

        stepAlloc :: SlotAllocState -> Int -> SlotAllocState
        stepAlloc st r
            | Just info <- IM.lookup r (vlRegs vecLayout) =
                let loc = case vsiKind info of
                        VecBit -> CRegLoc (BankVecBit (vsiWidth info)) (vsiWordOff info) TyBitVector
                        VecLogic ->
                            CRegLoc (BankVecLogic (vsiWidth info)) (vsiWordOff info) TyLogicVector
                 in st{sasRevLocs = loc : sasRevLocs st}
            | Just ainfo <- IM.lookup r (vlVecArrays vecLayout) =
                let idx = sasNumVecArr st
                    loc = case vaiKind ainfo of
                        VecBit ->
                            CRegLoc
                                (BankVecArrayBit (vaiArrayLen ainfo) (vaiElemWidth ainfo))
                                idx
                                TyArray
                        VecLogic ->
                            CRegLoc
                                (BankVecArrayLogic (vaiArrayLen ainfo) (vaiElemWidth ainfo))
                                idx
                                TyArray
                 in st
                        { sasNumVecArr = idx + 1
                        , sasRevVecArr = (r, ainfo) : sasRevVecArr st
                        , sasRevLocs = loc : sasRevLocs st
                        }
            | otherwise =
                let (bank, ttag) = classifyReg r
                    locs = sasRevLocs st
                 in case bank of
                        BankI64 ->
                            st
                                { sasNumI64 = sasNumI64 st + 1
                                , sasRevLocs = CRegLoc BankI64 (sasNumI64 st) ttag : locs
                                }
                        BankF64 ->
                            st
                                { sasNumF64 = sasNumF64 st + 1
                                , sasRevLocs = CRegLoc BankF64 (sasNumF64 st) ttag : locs
                                }
                        BankU8 ->
                            st
                                { sasNumU8 = sasNumU8 st + 1
                                , sasRevLocs = CRegLoc BankU8 (sasNumU8 st) ttag : locs
                                }
                        BankI32 ->
                            st
                                { sasNumI32 = sasNumI32 st + 1
                                , sasRevLocs = CRegLoc BankI32 (sasNumI32 st) ttag : locs
                                }
                        BankSlot ->
                            st
                                { sasNumSlots = sasNumSlots st + 1
                                , sasRevLocs = CRegLoc BankSlot (sasNumSlots st) ttag : locs
                                }
                        BankVecBit w -> st{sasRevLocs = CRegLoc (BankVecBit w) 0 TyBitVector : locs}
                        BankVecLogic w ->
                            st{sasRevLocs = CRegLoc (BankVecLogic w) 0 TyLogicVector : locs}
                        BankVecArrayBit n ew ->
                            st{sasRevLocs = CRegLoc (BankVecArrayBit n ew) 0 TyArray : locs}
                        BankVecArrayLogic n ew ->
                            st{sasRevLocs = CRegLoc (BankVecArrayLogic n ew) 0 TyArray : locs}

        allocInit = SlotAllocState 0 0 0 0 0 0 [] []
        allocFinal = foldl' stepAlloc allocInit [0 .. totalMem - 1]
        locArr = listArray (0, totalMem - 1) (reverse (sasRevLocs allocFinal))

-- | Metadata entry for a unique subprogram in the generated C module.
data CSubEntry = CSubEntry
    { cseIndex :: !Int
      -- ^ Dense index within pure or coroutine table.
    , cseSub :: !LoweredSubprogram
      -- ^ Lowered subprogram definition and CFG.
    , cseIsPure :: !Bool
      -- ^ True if executable as a static-frame synchronous pure C function.
    , cseStaticBase :: !(Maybe MemIndex)
      -- ^ Static base register assigned when 'cseIsPure' is @True@.
    , cseSigParams :: !IS.IntSet
      -- ^ Parameter frame offsets passed as indirect signal references.
    }
    deriving (Show)

-- | Partitioned registry of pure and coroutine subprograms.
data CSubRegistry = CSubRegistry
    { csrPureSubs :: ![CSubEntry]
      -- ^ Topological (callee-first) ordered list of pure subprograms.
    , csrCoroSubs :: ![CSubEntry]
      -- ^ Ordered list of coroutine (recursive / impure / wait-capable) subprograms.
    , csrByRendered :: !(Map.Map T.Text CSubEntry)
      -- ^ Lookup by rendered unique subprogram name.
    , csrById :: !(IM.IntMap CSubEntry)
      -- ^ Lookup by elaborated 'SubprogId'.
    , csrByName :: !(Map.Map T.Text CSubEntry)
      -- ^ Lookup by short or canonical alias name.
    }
    deriving (Show)

-- | Compute the set of zero-based parameter slot offsets passed by signal ref.
subprogSigParams :: LoweredSubprogram -> IS.IntSet
subprogSigParams lsub
    | not (null (lsubParamSpecs lsub)) =
        IS.fromList
            [ pssLocalOffset s
            | s <- lsubParamSpecs lsub
            , pssPassKind s == PassBySignalRef
            ]
    | otherwise =
        IS.fromList
            [ idx
            | (idx, info) <- zip [0 ..] (lsubParamInfos lsub)
            , piIsSignal info
            ]

-- | Build partitioned pure + coroutine subprogram tables from a 'LoweredDesign'.
buildSubRegistry :: LoweredDesign -> CSubRegistry
buildSubRegistry ld =
    CSubRegistry
        { csrPureSubs = pureEntries
        , csrCoroSubs = coroEntries
        , csrByRendered = byRendered
        , csrById = byId
        , csrByName = byName
        }
    where
        psa = ldPureSubprograms ld
        allUnique = psaAllUnique psa

        lookupPureRendered rName = case Map.lookup rName allUnique of
            Just lsub -> lookupPureAnalysis psa (UserSubprog (lsubId lsub) rName)
            Nothing -> Nothing

        pureEntries =
            [ CSubEntry
                { cseIndex = idx
                , cseSub = lsub
                , cseIsPure = True
                , cseStaticBase = Just fBase
                , cseSigParams = IS.empty
                }
            | (idx, rName) <- zip [0 ..] (psaOrderedNames psa)
            , Just (lsub, fBase) <- [lookupPureRendered rName]
            ]

        pureRenderedSet = Map.fromList [(lsubRenderedName (cseSub e), e) | e <- pureEntries]

        coroEntries =
            [ CSubEntry
                { cseIndex = idx
                , cseSub = lsub
                , cseIsPure = False
                , cseStaticBase = Nothing
                , cseSigParams = subprogSigParams lsub
                }
            | (idx, lsub) <-
                zip
                    [0 ..]
                    [ s
                    | s <- Map.elems allUnique
                    , not (Map.member (lsubRenderedName s) pureRenderedSet)
                    ]
            ]

        byRendered =
            Map.fromList
                [(lsubRenderedName (cseSub e), e) | e <- pureEntries ++ coroEntries]

        lookupRenderedEntry lsub = Map.lookup (lsubRenderedName lsub) byRendered

        byId = IM.mapMaybe lookupRenderedEntry (ldSubprogsById ld)
        byName = Map.mapMaybe lookupRenderedEntry (ldSubprogsByName ld)

-- | Resolve a 'CallTarget' to its registered 'CSubEntry'.
lookupSubEntry :: CSubRegistry -> CallTarget -> Maybe CSubEntry
lookupSubEntry reg (UserSubprog (SubprogId sid) name)
    | sid >= 0, Just e <- IM.lookup sid (csrById reg) = Just e
    | Just e <- Map.lookup name (csrByRendered reg) = Just e
    | otherwise = Map.lookup name (csrByName reg)
lookupSubEntry _ _ = Nothing

-- | Map a 'ForeignTypeDesc' to its C99 return / by-value ABI type.
foreignRetCType :: ForeignTypeDesc -> T.Text
foreignRetCType FtInt = "int32_t"
foreignRetCType FtReal = "double"
foreignRetCType (FtScalarEnum n) = if n <= 256 then "uint8_t" else "int32_t"
foreignRetCType (FtVec _ _) = "uint8_t *"
foreignRetCType (FtOpenVec _) = "uint8_t *"
foreignRetCType FtString = "ZenoVhpiFatPtr *"

-- | Map a 'ForeignArgSpec' to its C99 parameter ABI type.
foreignParamCType :: ForeignArgSpec -> T.Text
foreignParamCType (ForeignArgSpec ParamIn ft) = foreignRetCType ft
foreignParamCType (ForeignArgSpec _ ft) = case ft of
    FtVec _ _ -> "uint8_t *"
    FtOpenVec _ -> "uint8_t *"
    FtString -> "ZenoVhpiFatPtr *"
    _ -> foreignRetCType ft <> " *"
