{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.PureVec
-- Description : Step and CombStep compilers for lowered unboxed vector instructions.
module Zeno.Execution.StepCompiler.PureVec
    ( compilePureVecStep
    , compilePureVecComb
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray)
import Data.Bits (complement, unsafeShiftL, unsafeShiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.Word (Word64)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( unsafeReadArray
    , unsafeWriteArray
    )
import Zeno.Elaboration.IR
import Zeno.Execution.LoweredDesign
    ( SlotRef (..)
    , unwrapStaticSlot
    )
import Zeno.Execution.Monad
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types
import Zeno.Execution.VecOps
    ( vecArithIO
    , vecBinOpIO
    , vecBoxIO
    , vecCopyWordsIO
    , vecLoadElemIO
    , vecLoadSliceIO
    , vecNegIO
    , vecReduceSliceIO
    , vecSplatElemIO
    , vecStoreElemIO
    , vecStoreSliceIO
    , vecStoreSliceScalarIO
    , vecTrailingMask
    , vecUnOpIO
    , vecUnboxIO
    )
import Zeno.Lowering.Vector
    ( VecLayout (..)
    , vecWordCount
    )

-- | Write a list of unboxed vector words starting at @off@.
{-# INLINE writeVecWordsIO #-}
writeVecWordsIO :: IOUArray Int Word64 -> Int -> [Word64] -> IO ()
writeVecWordsIO !arr = go
    where
        go :: Int -> [Word64] -> IO ()
        go !_ [] = return ()
        go !k (w : rest) = unsafeWriteArray arr k w >> go (k + 1) rest

-- | Write a list of 64-bit words into a vector word array at compile-time-known small widths.
emitWriteWordList :: StepTarget step => step -> Int -> [Word64] -> step
emitWriteWordList !next !dOff ws = case ws of
    [w0] -> emit0 next $ \mem ->
        unsafeWriteArray (mpVecWords mem) dOff w0
    [w0, w1] -> emit0 next $ \mem -> do
        let !arr = mpVecWords mem
        unsafeWriteArray arr dOff w0
        unsafeWriteArray arr (dOff + 1) w1
    _ -> emit0 next $ \mem ->
        writeVecWordsIO (mpVecWords mem) dOff ws

-- | Compile a last-value vector or vector-array read from 'vlLastOff' with fallback to current slot.
compileLoadLastVec
    :: StepTarget step
    => VecLayout -> (MemIndex -> SlotRef) -> step -> Int -> Int -> MemIndex -> Int -> step
compileLoadLastVec !vl resIdx !next !sOff !dOff sigIdx !nWords =
    let !rsig = unwrapStaticSlot (resIdx sigIdx)
     in case IM.lookup rsig (vlLastOff vl) of
            Just lOff -> emit0 next $ \mem ->
                vecCopyWordsIO (mpLastVecWords mem) lOff (mpVecWords mem) dOff nWords
            Nothing -> emit0 next $ \mem ->
                vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff nWords

-- | Compile a lowered unboxed vector instruction into a continuation step.
{-# SPECIALIZE compilePureVecInstr
    :: VecLayout -> (MemIndex -> SlotRef) -> Step -> Step -> Instr -> Step
    #-}
{-# SPECIALIZE compilePureVecInstr
    :: VecLayout -> (MemIndex -> SlotRef) -> CombStep -> CombStep -> Instr -> CombStep
    #-}
compilePureVecInstr
    :: StepTarget step
    => VecLayout
    -> (MemIndex -> SlotRef)
    -> step
    -> step
    -> Instr
    -> step
compilePureVecInstr !vl resIdx !next fallback inst =
    let {-# INLINE vecOff #-}
        vecOff !reg = vecRegWordOff vl (unwrapStaticSlot (resIdx reg))
        {-# INLINE vecArrOff #-}
        vecArrOff !reg = vecArrWordOff vl (unwrapStaticSlot (resIdx reg))
     in case inst of
            LoadConstVec _ _ ws dest ->
                emitWriteWordList next (vecOff dest) ws
            MoveVec kind width src dest ->
                let !sOff = vecOff src
                    !dOff = vecOff dest
                    !nW = vecWordCount kind width
                 in case nW of
                        1 -> emit0 next $ \mem -> do
                            !w0 <- unsafeReadArray (mpVecWords mem) sOff
                            unsafeWriteArray (mpVecWords mem) dOff w0
                        2 -> emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                            !w0 <- unsafeReadArray arr sOff
                            !w1 <- unsafeReadArray arr (sOff + 1)
                            unsafeWriteArray arr dOff w0
                            unsafeWriteArray arr (dOff + 1) w1
                        _ -> emit0 next $ \mem ->
                            vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff nW
            LoadDrivingValueVec kind width sigIdx dest ->
                let !sOff = vecOff sigIdx
                    !dOff = vecOff dest
                    !nW = vecWordCount kind width
                 in emit0 next $ \mem ->
                        vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff nW
            VecUnOp op kind width src dest ->
                let !sOff = vecOff src
                    !dOff = vecOff dest
                    !nW = vecWordCount kind width
                    !tMask = vecTrailingMask kind width
                    !mE = 0xEEEEEEEEEEEEEEEE .&. tMask
                    !m2 = 0x2222222222222222 .&. tMask
                    !m1 = 0x1111111111111111 .&. tMask
                 in case (op, kind, nW) of
                        (OpNotBitVec, VecBit, 1) ->
                            emit0 next $ \mem -> do
                                !w0 <- unsafeReadArray (mpVecWords mem) sOff
                                unsafeWriteArray (mpVecWords mem) dOff (complement w0 .&. tMask)
                        (OpNotLogicVec, VecLogic, 1) ->
                            emit0 next $ \mem -> do
                                !w0 <- unsafeReadArray (mpVecWords mem) sOff
                                if (w0 .&. mE) == m2
                                    then unsafeWriteArray (mpVecWords mem) dOff (w0 `xor` m1)
                                    else vecUnOpIO mem op kind width sOff dOff 0
                        _ ->
                            emit1 resIdx next dest $ \rd mem ->
                                vecUnOpIO mem op kind width sOff dOff rd
            VecBinOp op kind w1 w2 s1 s2 dest ->
                let !o1 = vecOff s1
                    !o2 = vecOff s2
                    !od = vecOff dest
                    !nW1 = vecWordCount kind w1
                    !tMask1 = vecTrailingMask kind w1
                    !mE = 0xEEEEEEEEEEEEEEEE .&. tMask1
                    !m2 = 0x2222222222222222 .&. tMask1
                    isVecEq = op == OpEq || op == OpEqBitVec || op == OpEqLogicVec
                    isVecNeq = op == OpNeq || op == OpNeqBitVec || op == OpNeqLogicVec
                    isConcat = op == OpConcatBitVec || op == OpConcatLogicVec || op == OpConcat
                    concatShift !w = case kind of VecBit -> w; VecLogic -> w `unsafeShiftL` 2
                    concatElemMask = case kind of VecBit -> 1; VecLogic -> 0xF
                    fitsOneWord !wa !wb =
                        (kind == VecBit && wa + wb <= 64) || (kind == VecLogic && wa + wb <= 16)
                    emitSmallCmp !wantEq = case nW1 of
                        1 ->
                            emit1 resIdx next dest $ \rd mem -> do
                                !a0 <- unsafeReadArray (mpVecWords mem) o1
                                !b0 <- unsafeReadArray (mpVecWords mem) o2
                                unsafeWriteArray
                                    (mpInts mem)
                                    rd
                                    (if (a0 == b0) == wantEq then 1 else 0)
                                unsafeWriteArray (mpTags mem) rd TagBool
                        _ ->
                            emit1 resIdx next dest $ \rd mem -> do
                                let !arr = mpVecWords mem
                                !a0 <- unsafeReadArray arr o1
                                !b0 <- unsafeReadArray arr o2
                                !eq <-
                                    if a0 /= b0
                                        then return False
                                        else do
                                            !a1 <- unsafeReadArray arr (o1 + 1)
                                            !b1 <- unsafeReadArray arr (o2 + 1)
                                            return (a1 == b1)
                                unsafeWriteArray (mpInts mem) rd (if eq == wantEq then 1 else 0)
                                unsafeWriteArray (mpTags mem) rd TagBool
                    emitBitWordOp fn =
                        emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                            !a0 <- unsafeReadArray arr o1
                            !b0 <- unsafeReadArray arr o2
                            unsafeWriteArray arr od (fn a0 b0 .&. tMask1)
                    emitLogicWordOp fn =
                        emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                            !a0 <- unsafeReadArray arr o1
                            !b0 <- unsafeReadArray arr o2
                            if (a0 .&. mE) == m2 && (b0 .&. mE) == m2
                                then unsafeWriteArray arr od (fn a0 b0)
                                else vecBinOpIO mem op kind w1 w2 o1 o2 od 0 0 0
                 in case op of
                        _
                            | isVecEq && w1 > 0 && w2 > 0 && (nW1 == 1 || nW1 == 2) ->
                                emitSmallCmp True
                        _
                            | isVecNeq && w1 > 0 && w2 > 0 && (nW1 == 1 || nW1 == 2) ->
                                emitSmallCmp False
                        OpAndBitVec | nW1 == 1 -> emitBitWordOp (.&.)
                        OpOrBitVec | nW1 == 1 -> emitBitWordOp (.|.)
                        OpXorBitVec | nW1 == 1 -> emitBitWordOp xor
                        OpAndLogicVec | nW1 == 1 -> emitLogicWordOp (.&.)
                        OpOrLogicVec | nW1 == 1 -> emitLogicWordOp (.|.)
                        OpXorLogicVec | nW1 == 1 -> emitLogicWordOp (\a b -> (a `xor` b) .|. m2)
                        _
                            | isConcat && w1 > 0 && w2 > 0 && fitsOneWord w1 w2 ->
                                let !sh = concatShift w1
                                 in emit0 next $ \mem -> do
                                        let !arr = mpVecWords mem
                                        !a0 <- unsafeReadArray arr o1
                                        !b0 <- unsafeReadArray arr o2
                                        unsafeWriteArray arr od (a0 .|. (b0 `unsafeShiftL` sh))
                        _
                            | isConcat && w1 == 0 && w2 > 0 && fitsOneWord 1 w2 ->
                                let !sh = concatShift 1
                                    !elMask = concatElemMask
                                 in emit1 resIdx next s1 $ \r1 mem -> do
                                        let !arr = mpVecWords mem
                                        !elRaw <- unsafeReadArray (mpInts mem) r1
                                        !b0 <- unsafeReadArray arr o2
                                        unsafeWriteArray
                                            arr
                                            od
                                            ( (fromIntegral elRaw .&. elMask)
                                                .|. (b0 `unsafeShiftL` sh)
                                            )
                        _
                            | isConcat && w1 > 0 && w2 == 0 && fitsOneWord w1 1 ->
                                let !sh = concatShift w1
                                    !elMask = concatElemMask
                                 in emit1 resIdx next s2 $ \r2 mem -> do
                                        let !arr = mpVecWords mem
                                        !a0 <- unsafeReadArray arr o1
                                        !elRaw <- unsafeReadArray (mpInts mem) r2
                                        unsafeWriteArray
                                            arr
                                            od
                                            ( a0
                                                .|. ( (fromIntegral elRaw .&. elMask)
                                                        `unsafeShiftL` sh
                                                    )
                                            )
                        _
                            | isConcat && w1 == 0 && w2 == 0 ->
                                let !sh = concatShift 1
                                    !elMask = concatElemMask
                                 in emit2 resIdx next s1 s2 $ \r1 r2 mem -> do
                                        !elRaw1 <- unsafeReadArray (mpInts mem) r1
                                        !elRaw2 <- unsafeReadArray (mpInts mem) r2
                                        let !wA = fromIntegral elRaw1 .&. elMask
                                            !wB = fromIntegral elRaw2 .&. elMask
                                        unsafeWriteArray
                                            (mpVecWords mem)
                                            od
                                            (wA .|. (wB `unsafeShiftL` sh))
                        _ ->
                            emit3 resIdx next s1 s2 dest $ \r1 r2 rd mem ->
                                vecBinOpIO mem op kind w1 w2 o1 o2 od r1 r2 rd
            VecLoadElem kind width arrIdx elemIdx dest ->
                let !aOff = vecOff arrIdx
                 in case elemIdx of
                        ElemConst actual ->
                            let !wIdx = case kind of
                                    VecBit -> aOff + (actual `unsafeShiftR` 6)
                                    VecLogic -> aOff + (actual `unsafeShiftR` 4)
                                !bSh = case kind of
                                    VecBit -> actual .&. 63
                                    VecLogic -> (actual .&. 15) `unsafeShiftL` 2
                                !eMask = case kind of VecBit -> 1 :: Word64; VecLogic -> 0xF
                                !rTag = case kind of VecBit -> TagBit; VecLogic -> TagLogic
                             in if actual >= 0 && actual < width
                                    then emit1 resIdx next dest $ \rd mem -> do
                                        !w <- unsafeReadArray (mpVecWords mem) wIdx
                                        unsafeWriteArray
                                            (mpInts mem)
                                            rd
                                            (fromIntegral ((w `unsafeShiftR` bSh) .&. eMask))
                                        unsafeWriteArray (mpTags mem) rd rTag
                                    else emit1 resIdx next dest $ \rd mem ->
                                        vecLoadElemIO mem kind width aOff actual rd
                        ElemDyn iIdx bIdx isDownto ->
                            emit3 resIdx next iIdx bIdx dest $ \ri rb rd mem -> do
                                !actual <- evalDynStartIO mem ri rb isDownto
                                vecLoadElemIO mem kind width aOff actual rd
            VecStoreElem kind width arrIdx elemIdx src ->
                let !aOff = vecOff arrIdx
                 in case elemIdx of
                        ElemConst actual ->
                            emit1 resIdx next src $ \rs mem ->
                                vecStoreElemIO mem kind width aOff actual rs
                        ElemDyn iIdx bIdx isDownto ->
                            emit3 resIdx next iIdx bIdx src $ \ri rb rs mem -> do
                                !actual <- evalDynStartIO mem ri rb isDownto
                                vecStoreElemIO mem kind width aOff actual rs
            VecLoadSlice kind sw dw arrIdx bounds dest ->
                let !aOff = vecOff arrIdx
                    !dOff = vecOff dest
                 in case bounds of
                        SliceConst aStart _ isRev ->
                            let !step = if isRev then -1 else 1
                             in emit0 next $ \mem ->
                                    vecLoadSliceIO mem kind sw dw aOff dOff aStart step
                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                            emit3 resIdx next sIdx eIdx bIdx $ \rs re rb mem -> do
                                (!aStart, !step) <- evalSliceStartStepIO mem rs re rb arrDw slDw
                                vecLoadSliceIO mem kind sw dw aOff dOff aStart step
            VecReduceSlice op kind sw arrIdx bounds dest ->
                let !aOff = vecOff arrIdx
                 in case bounds of
                        SliceConst aStart aLen isRev ->
                            let !step = if isRev then -1 else 1
                             in emit1 resIdx next dest $ \rd mem ->
                                    vecReduceSliceIO mem op kind sw aOff aStart step aLen rd
                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                            emitList resIdx next [sIdx, eIdx, bIdx] dest $ \args rd mem -> case args of
                                [rs, re, rb] -> do
                                    !sv <- unsafeReadArray (mpInts mem) rs
                                    !ev <- unsafeReadArray (mpInts mem) re
                                    !bv <- unsafeReadArray (mpInts mem) rb
                                    let !aStart = if arrDw then bv - sv else sv - bv
                                        !aEnd = if arrDw then bv - ev else ev - bv
                                        !step = if arrDw == slDw || aEnd >= aStart then 1 else -1
                                        !cnt =
                                            if (slDw && sv < ev) || (not slDw && sv > ev)
                                                then 0
                                                else (if slDw then sv - ev else ev - sv) + 1
                                    vecReduceSliceIO mem op kind sw aOff aStart step cnt rd
                                _ -> return ()
            VecStoreSlice kind dw sw arrIdx bounds src ->
                let !aOff = vecOff arrIdx
                    !sOff = vecOff src
                 in if sw == 0
                        then case bounds of
                            SliceConst aStart _ _ ->
                                emit1 resIdx next src $ \rsrc mem ->
                                    vecStoreSliceScalarIO mem kind dw aOff aStart rsrc
                            SliceDyn sIdx _ bIdx arrDw _ ->
                                emit3 resIdx next sIdx bIdx src $ \rs rb rsrc mem -> do
                                    !aStart <- evalDynStartIO mem rs rb arrDw
                                    vecStoreSliceScalarIO mem kind dw aOff aStart rsrc
                        else case bounds of
                            SliceConst aStart _ isRev ->
                                let !step = if isRev then -1 else 1
                                 in emit0 next $ \mem ->
                                        vecStoreSliceIO mem kind dw sw aOff sOff aStart step
                            SliceDyn sIdx eIdx bIdx arrDw slDw ->
                                emit3 resIdx next sIdx eIdx bIdx $ \rs re rb mem -> do
                                    (!aStart, !step) <- evalSliceStartStepIO mem rs re rb arrDw slDw
                                    vecStoreSliceIO mem kind dw sw aOff sOff aStart step
            VecArith vop kind w1 w2 dw args dest -> case (vop, args) of
                (VecSub isSigned _, [a0]) ->
                    let !o1 = vecOff a0
                        !od = vecOff dest
                     in emit0 next $ \mem ->
                            vecNegIO mem kind isSigned w1 dw o1 od
                _ ->
                    let !o1 = case args of (a0 : _) -> vecOff a0; [] -> 0
                        !o2 = case args of (_ : a1 : _) -> vecOff a1; _ -> 0
                        !od = vecOff dest
                        !a0Reg = case args of (a0 : _) -> a0; [] -> 0
                        !a1Reg = case args of (_ : a1 : _) -> a1; _ -> 0
                     in emit3 resIdx next a0Reg a1Reg dest $ \ra0 ra1 rd mem ->
                            vecArithIO mem vop kind w1 w2 dw o1 o2 od ra0 ra1 rd
            VecSplatElem kind width src dest ->
                let !dOff = vecOff dest
                    !nW = vecWordCount kind width
                    !tMask = vecTrailingMask kind width
                 in case nW of
                        1 -> emit1 resIdx next src $ \rs mem -> do
                            !elRaw <- unsafeReadArray (mpInts mem) rs
                            let !fill = case kind of
                                    VecBit -> if (elRaw .&. 1) /= 0 then complement 0 else 0
                                    VecLogic -> 0x1111111111111111 * (fromIntegral elRaw .&. 0xF)
                            unsafeWriteArray (mpVecWords mem) dOff (fill .&. tMask)
                        _ -> emit1 resIdx next src $ \rs mem ->
                            vecSplatElemIO mem kind width rs dOff
            BoxVec kind width src dest ->
                let !sOff = vecOff src
                 in emit1 resIdx next dest $ \rd mem ->
                        vecBoxIO mem kind width sOff rd
            UnboxVec kind width src dest ->
                let !dOff = vecOff dest
                 in emit1 resIdx next src $ \rs mem ->
                        vecUnboxIO mem kind width rs dOff
            LoadConstVecArray _ _ _ ws dest ->
                emitWriteWordList next (vecArrOff dest) ws
            InitVecArrayConst kind elemW arrLen pat dest ->
                let !dOff = vecArrOff dest
                    !ewc = vecWordCount kind elemW
                 in case pat of
                        [w0] -> emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                                go :: Int -> IO ()
                                go !i
                                    | i >= arrLen = return ()
                                    | otherwise = unsafeWriteArray arr (dOff + i) w0 >> go (i + 1)
                            go 0
                        [w0, w1] -> emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                                go :: Int -> IO ()
                                go !i
                                    | i >= arrLen = return ()
                                    | otherwise = do
                                        let !base = dOff + i * 2
                                        unsafeWriteArray arr base w0
                                        unsafeWriteArray arr (base + 1) w1
                                        go (i + 1)
                            go 0
                        _ -> emit0 next $ \mem -> do
                            let !arr = mpVecWords mem
                                go :: Int -> IO ()
                                go !i
                                    | i >= arrLen = return ()
                                    | otherwise =
                                        writeVecWordsIO arr (dOff + i * ewc) pat >> go (i + 1)
                            go 0
            InitVecArraySplat kind elemW arrLen srcVec dest ->
                let !sOff = vecOff srcVec
                    !dOff = vecArrOff dest
                    !ewc = vecWordCount kind elemW
                 in emit0 next $ \mem -> do
                        let !arr = mpVecWords mem
                            go :: Int -> IO ()
                            go !i
                                | i >= arrLen = return ()
                                | otherwise =
                                    vecCopyWordsIO arr sOff arr (dOff + i * ewc) ewc >> go (i + 1)
                        go 0
            ConstructVecArray kind elemW xs dest ->
                let !dOff = vecArrOff dest
                    !ewc = vecWordCount kind elemW
                    !sOffs = map vecOff xs
                 in emit0 next $ \mem -> do
                        let !arr = mpVecWords mem
                            go :: Int -> [Int] -> IO ()
                            go !_ [] = return ()
                            go !i (sOff : rest) = do
                                case ewc of
                                    1 ->
                                        unsafeReadArray arr sOff >>= unsafeWriteArray arr (dOff + i)
                                    _ -> vecCopyWordsIO arr sOff arr (dOff + i * ewc) ewc
                                go (i + 1) rest
                        go 0 sOffs
            MoveVecArray kind elemW arrLen src dest ->
                let !sOff = vecArrOff src
                    !dOff = vecArrOff dest
                    !totW = arrLen * vecWordCount kind elemW
                 in emit0 next $ \mem ->
                        vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff totW
            LoadDrivingValueVecArray kind elemW arrLen sig dest ->
                let !sOff = vecArrOff sig
                    !dOff = vecArrOff dest
                    !totW = arrLen * vecWordCount kind elemW
                 in emit0 next $ \mem ->
                        vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff totW
            LoadVecArrayElem kind elemW arrLen arrReg elemIdx dest ->
                let !aOff = vecArrOff arrReg
                    !dOff = vecOff dest
                    !ewc = vecWordCount kind elemW
                    copyElem mem !actual
                        | actual >= 0 && actual < arrLen =
                            copyVecWordsFastIO (mpVecWords mem) (aOff + actual * ewc) dOff ewc
                        | otherwise =
                            let !arr = mpVecWords mem
                                clr :: Int -> IO ()
                                clr !k
                                    | k >= ewc = return ()
                                    | otherwise = unsafeWriteArray arr (dOff + k) 0 >> clr (k + 1)
                             in clr 0
                 in case elemIdx of
                        ElemConst actual -> emit0 next $ \mem -> copyElem mem actual
                        ElemDyn iIdx bIdx isDownto ->
                            emit2 resIdx next iIdx bIdx $ \ri rb mem ->
                                evalDynStartIO mem ri rb isDownto >>= copyElem mem
            StoreVecArrayElem kind elemW arrLen arrReg elemIdx src ->
                let !aOff = vecArrOff arrReg
                    !sOff = vecOff src
                    !ewc = vecWordCount kind elemW
                    storeElem mem !actual =
                        when (actual >= 0 && actual < arrLen) $
                            copyVecWordsFastIO (mpVecWords mem) sOff (aOff + actual * ewc) ewc
                 in case elemIdx of
                        ElemConst actual -> emit0 next $ \mem -> storeElem mem actual
                        ElemDyn iIdx bIdx isDownto ->
                            emit2 resIdx next iIdx bIdx $ \ri rb mem ->
                                evalDynStartIO mem ri rb isDownto >>= storeElem mem
            LoadLastValueVec kind width sigIdx dest ->
                compileLoadLastVec
                    vl
                    resIdx
                    next
                    (vecOff sigIdx)
                    (vecOff dest)
                    sigIdx
                    (vecWordCount kind width)
            LoadLastValueVecArray kind elemW arrLen sigIdx dest ->
                compileLoadLastVec
                    vl
                    resIdx
                    next
                    (vecArrOff sigIdx)
                    (vecArrOff dest)
                    sigIdx
                    (arrLen * vecWordCount kind elemW)
            _ -> fallback

-- | Monomorphic 'Step' entry point for lowered unboxed vector instructions.
compilePureVecStep :: VecLayout -> (MemIndex -> SlotRef) -> Step -> Step -> Instr -> Step
compilePureVecStep = compilePureVecInstr

-- | Monomorphic 'CombStep' entry point for lowered unboxed vector instructions.
compilePureVecComb
    :: VecLayout -> (MemIndex -> SlotRef) -> CombStep -> CombStep -> Instr -> CombStep
compilePureVecComb = compilePureVecInstr
