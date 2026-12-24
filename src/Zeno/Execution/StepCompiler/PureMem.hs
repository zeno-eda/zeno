{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.PureMem
-- Description : Pure memory, slice, array, record, GC, cast, AMS, and intrinsic compilers
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Compiles non-vectorized pure memory, slice, array, record, GC, cast, AMS,
-- and native intrinsic instructions into 'StepTarget' continuations.
module Zeno.Execution.StepCompiler.PureMem
    ( compilePureMemStep
    , compilePureMemComb
    )
where

import Control.Monad (when)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.IORef (writeIORef)
import qualified Data.IntMap.Strict as IM
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( fastPtrEq
    , setByteString
    , spliceByteString
    , unsafeReadArray
    , unsafeWriteArray
    , word64ToBitVec
    , word64ToLogicVec
    )
import Zeno.Elaboration.IR
import Zeno.Execution.Composite
import Zeno.Execution.LoweredDesign (SlotRef (..), unwrapStaticSlot)
import Zeno.Execution.Monad
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types
import Zeno.Execution.VectorPkg
    ( integerToBitVec
    , integerToLogicVec
    , shiftVectorVal
    , valToInt64
    , valToInteger
    , valToWord64
    , vecValIsX
    , vecValResize
    , vecValToHString
    )

{-# INLINE srcTagToLogicByte #-}
srcTagToLogicByte :: Word8 -> Int -> Word8
srcTagToLogicByte srcTag srcInt = case srcTag of
    TagLogic -> fromIntegral srcInt
    TagBit -> if srcInt /= 0 then 3 else 2
    TagBool -> if srcInt /= 0 then 3 else 2
    _ -> fromIntegral srcInt

{-# INLINE isLogicScalarTag #-}
isLogicScalarTag :: Word8 -> Bool
isLogicScalarTag t =
    t == TagLogic || t == TagEnum || t == TagInt || t == TagBit || t == TagBool

{-# SPECIALIZE compileBreakOp
    :: (MemIndex -> SlotRef) -> Step -> [(MemIndex, MemIndex)] -> Maybe MemIndex -> Step
    #-}
{-# SPECIALIZE compileBreakOp
    :: (MemIndex -> SlotRef) -> CombStep -> [(MemIndex, MemIndex)] -> Maybe MemIndex -> CombStep
    #-}
-- | Compile an AMS @Break@ instruction.
compileBreakOp
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> [(MemIndex, MemIndex)]
    -> Maybe MemIndex
    -> step
compileBreakOp resIdx !next elems mCondIdx =
    let !resolvedElems =
            [(unwrapStaticSlot (resIdx q), unwrapStaticSlot (resIdx v)) | (q, v) <- elems]
        !mResCond = fmap (unwrapStaticSlot . resIdx) mCondIdx
     in emit0 next $ \mem -> do
            condOk <- case mResCond of
                Nothing -> return True
                Just rc -> isConditionTrueIO mem rc
            when condOk $ do
                forM_ resolvedElems $ \(rq, rv) -> do
                    val <- readRealIO mem rv
                    unsafeWriteArray (mpReals mem) rq val
                    unsafeWriteArray (mpTags mem) rq TagReal
                writeIORef (mpBreakPending mem) 1

{-# SPECIALIZE compileLoadConst :: (MemIndex -> SlotRef) -> Step -> Value -> MemIndex -> Step #-}
{-# SPECIALIZE compileLoadConst
    :: (MemIndex -> SlotRef) -> CombStep -> Value -> MemIndex -> CombStep
    #-}
-- | Compile 'LoadConst'.
compileLoadConst
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> Value
    -> MemIndex
    -> step
compileLoadConst resIdx !next val dest = case val of
    VInt x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagInt
    VBool x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd (if x then 1 else 0)
        unsafeWriteArray (mpTags mem) rd TagBool
    VReal x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpReals mem) rd x
        unsafeWriteArray (mpTags mem) rd TagReal
    VEnum x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagEnum
    VTime x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagTime
    VHeapRef x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagHeapRef
    VFile x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagFile
    VBit x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd (fromIntegral x)
        unsafeWriteArray (mpTags mem) rd TagBit
    VLogic x -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd (fromEnum x)
        unsafeWriteArray (mpTags mem) rd TagLogic
    VBitVector _ -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpCompos mem) rd val
        unsafeWriteArray (mpTags mem) rd TagBitVector
    VLogicVector _ -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpCompos mem) rd val
        unsafeWriteArray (mpTags mem) rd TagLogicVector
    _ -> emit1 resIdx next dest $ \rd mem -> writeMemPool mem rd val

{-# SPECIALIZE compileMove
    :: (MemIndex -> SlotRef) -> (MemIndex -> TypeTag) -> Step -> MemIndex -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileMove
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> MemIndex
    -> MemIndex
    -> CombStep
    #-}
-- | Compile 'Move'.
compileMove
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> step
    -> MemIndex
    -> MemIndex
    -> step
compileMove resIdx lookupType !next src dest = case lookupType src of
    TyInt -> emit2 resIdx next src dest (memCopyInt TagInt)
    TyBool -> emit2 resIdx next src dest (memCopyInt TagBool)
    TyReal -> emit2 resIdx next src dest (memCopyReal TagReal)
    TyEnum -> emit2 resIdx next src dest (memCopyInt TagEnum)
    TyTime -> emit2 resIdx next src dest (memCopyInt TagTime)
    TyHeapRef -> emit2 resIdx next src dest (memCopyInt TagHeapRef)
    TyFile -> emit2 resIdx next src dest (memCopyInt TagFile)
    TyBit -> emit2 resIdx next src dest (memCopyInt TagBit)
    TyLogic -> emit2 resIdx next src dest (memCopyInt TagLogic)
    TyBitVector -> emit2 resIdx next src dest (memCopyCompos TagBitVector)
    TyLogicVector -> emit2 resIdx next src dest (memCopyCompos TagLogicVector)
    _ -> emit2 resIdx next src dest (\rs rd mem -> copySlotIO mem rs rd)

{-# SPECIALIZE compileLoadSlice
    :: (MemIndex -> SlotRef)
    -> Step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compileLoadSlice
    :: (MemIndex -> SlotRef)
    -> CombStep
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> CombStep
    #-}
-- | Compile 'LoadSlice'.
compileLoadSlice
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> step
compileLoadSlice resIdx !next baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto destIdx =
    emit5 resIdx next baseIdx sIdx eIdx bIdx destIdx $ \rBase rs re rb rd mem -> do
        let fallbackLoadSlice baseId s e b = do
                vBase <- readMemPool mem baseId
                actualBase <- derefMemIO mem vBase
                writeMemPool mem rd $
                    extractSliceVal actualBase s e b isArrayDownto isSliceDownto
        actualTag <- unsafeReadArray (mpTags mem) rBase
        withIntFromMem mem rs (error "Invalid types for LoadSlice") $ \s ->
            withIntFromMem mem re (error "Invalid types for LoadSlice") $ \e ->
                let onBadBase =
                        writeMemPool mem rd $
                            VLogicVector (BS.replicate (abs (s - e) + 1) 0)
                 in withIntFromMem mem rb onBadBase $ \b ->
                        case computeSliceRange s e b isArrayDownto isSliceDownto of
                            NullSliceRange ->
                                if actualTag == TagBitVector
                                    then do
                                        unsafeWriteArray (mpTags mem) rd TagBitVector
                                        unsafeWriteArray (mpCompos mem) rd (VBitVector BS.empty)
                                    else do
                                        unsafeWriteArray (mpTags mem) rd TagLogicVector
                                        unsafeWriteArray (mpCompos mem) rd (VLogicVector BS.empty)
                            ValidSliceRange low len isRev
                                | actualTag == TagLogicVector -> do
                                    composVal <- unsafeReadArray (mpCompos mem) rBase
                                    case composVal of
                                        VLogicVector bs -> do
                                            let slice = BS.take len (BS.drop low bs)
                                                !finalSlice =
                                                    cleanLogicBs $
                                                        if isRev then BS.reverse slice else slice
                                            unsafeWriteArray (mpTags mem) rd TagLogicVector
                                            unsafeWriteArray
                                                (mpCompos mem)
                                                rd
                                                (VLogicVector finalSlice)
                                        _ -> fallbackLoadSlice rBase s e b
                                | actualTag == TagBitVector -> do
                                    composVal <- unsafeReadArray (mpCompos mem) rBase
                                    case composVal of
                                        VBitVector bs -> do
                                            let slice = BS.take len (BS.drop low bs)
                                                !finalSlice =
                                                    if isRev then BS.reverse slice else slice
                                            unsafeWriteArray (mpTags mem) rd TagBitVector
                                            unsafeWriteArray
                                                (mpCompos mem)
                                                rd
                                                (VBitVector finalSlice)
                                        _ -> fallbackLoadSlice rBase s e b
                                | otherwise -> fallbackLoadSlice rBase s e b

{-# SPECIALIZE compileStoreSlice
    :: (MemIndex -> SlotRef)
    -> Step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compileStoreSlice
    :: (MemIndex -> SlotRef)
    -> CombStep
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> CombStep
    #-}
-- | Compile 'StoreSlice'.
compileStoreSlice
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> step
compileStoreSlice resIdx !next baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto srcIdx =
    emit5 resIdx next baseIdx sIdx eIdx bIdx srcIdx $ \rBase rs re rb rSrc mem -> do
        let fallbackStoreSlice baseId = do
                vBase <- readMemPool mem baseId
                vS <- readMemPool mem rs >>= derefMemIO mem
                vE <- readMemPool mem re >>= derefMemIO mem
                vB <- readMemPool mem rb >>= derefMemIO mem
                vSrc <- readMemPool mem rSrc >>= derefMemIO mem
                case vBase of
                    VHeapRef href | href > 0 -> do
                        inner <- readGCHeap (mpHeap mem) href 0
                        case applySliceUpdateVal inner vS vE vB isArrayDownto isSliceDownto vSrc of
                            Just newVal -> writeGCHeap (mpHeap mem) href 0 newVal
                            Nothing -> error "Invalid types for StoreSlice"
                    _ ->
                        case applySliceUpdateVal vBase vS vE vB isArrayDownto isSliceDownto vSrc of
                            Just newVal -> writeMemPool mem baseId newVal
                            Nothing -> error "Invalid types for StoreSlice"
        actualTag <- unsafeReadArray (mpTags mem) rBase
        let onBadSlice = fallbackStoreSlice rBase
        withIntFromMem mem rs onBadSlice $ \s ->
            withIntFromMem mem re onBadSlice $ \e ->
                withIntFromMem mem rb onBadSlice $ \b ->
                    case computeSliceRange s e b isArrayDownto isSliceDownto of
                        NullSliceRange -> return ()
                        ValidSliceRange low len isRev
                            | actualTag == TagLogicVector -> do
                                composVal <- unsafeReadArray (mpCompos mem) rBase
                                case composVal of
                                    VLogicVector baseBs -> do
                                        srcTag <- unsafeReadArray (mpTags mem) rSrc
                                        if srcTag == TagLogicVector
                                            then do
                                                srcCompos <- unsafeReadArray (mpCompos mem) rSrc
                                                case srcCompos of
                                                    VLogicVector srcBs -> do
                                                        let !newBs =
                                                                spliceByteString
                                                                    low
                                                                    len
                                                                    isRev
                                                                    255
                                                                    baseBs
                                                                    srcBs
                                                        when (not (fastPtrEq baseBs newBs)) $
                                                            unsafeWriteArray
                                                                (mpCompos mem)
                                                                rBase
                                                                (VLogicVector newBs)
                                                    _ -> fallbackStoreSlice rBase
                                            else
                                                if srcTag == TagBitVector
                                                    then do
                                                        srcCompos <-
                                                            unsafeReadArray (mpCompos mem) rSrc
                                                        case srcCompos of
                                                            VBitVector srcBs -> do
                                                                let converted =
                                                                        BS.map
                                                                            ( \w ->
                                                                                if w /= 0
                                                                                    then 3
                                                                                    else 2
                                                                            )
                                                                            srcBs
                                                                    !newBs =
                                                                        spliceByteString
                                                                            low
                                                                            len
                                                                            isRev
                                                                            255
                                                                            baseBs
                                                                            converted
                                                                unsafeWriteArray
                                                                    (mpCompos mem)
                                                                    rBase
                                                                    (VLogicVector newBs)
                                                            _ -> fallbackStoreSlice rBase
                                                    else
                                                        if isLogicScalarTag srcTag
                                                            then do
                                                                srcInt <-
                                                                    unsafeReadArray
                                                                        (mpInts mem)
                                                                        rSrc
                                                                let !byteVal =
                                                                        srcTagToLogicByte
                                                                            srcTag
                                                                            srcInt
                                                                    !newBs =
                                                                        spliceByteString
                                                                            low
                                                                            len
                                                                            isRev
                                                                            255
                                                                            baseBs
                                                                            ( BS.replicate
                                                                                len
                                                                                byteVal
                                                                            )
                                                                unsafeWriteArray
                                                                    (mpCompos mem)
                                                                    rBase
                                                                    (VLogicVector newBs)
                                                            else fallbackStoreSlice rBase
                                    _ -> fallbackStoreSlice rBase
                            | actualTag == TagBitVector -> do
                                composVal <- unsafeReadArray (mpCompos mem) rBase
                                case composVal of
                                    VBitVector baseBs -> do
                                        srcTag <- unsafeReadArray (mpTags mem) rSrc
                                        if srcTag == TagBitVector
                                            then do
                                                srcCompos <- unsafeReadArray (mpCompos mem) rSrc
                                                case srcCompos of
                                                    VBitVector srcBs -> do
                                                        let !newBs =
                                                                spliceByteString
                                                                    low
                                                                    len
                                                                    isRev
                                                                    0
                                                                    baseBs
                                                                    srcBs
                                                        when (not (fastPtrEq baseBs newBs)) $
                                                            unsafeWriteArray
                                                                (mpCompos mem)
                                                                rBase
                                                                (VBitVector newBs)
                                                    _ -> fallbackStoreSlice rBase
                                            else
                                                if srcTag == TagLogicVector
                                                    then do
                                                        srcCompos <-
                                                            unsafeReadArray (mpCompos mem) rSrc
                                                        case srcCompos of
                                                            VLogicVector srcBs -> do
                                                                let toBit w =
                                                                        if w == 3
                                                                            || w == 1
                                                                            || w == 7
                                                                            then 1
                                                                            else 0
                                                                    !newBs =
                                                                        spliceByteString
                                                                            low
                                                                            len
                                                                            isRev
                                                                            0
                                                                            baseBs
                                                                            (BS.map toBit srcBs)
                                                                unsafeWriteArray
                                                                    (mpCompos mem)
                                                                    rBase
                                                                    (VBitVector newBs)
                                                            _ -> fallbackStoreSlice rBase
                                                    else
                                                        if isLogicScalarTag srcTag
                                                            then do
                                                                srcInt <-
                                                                    unsafeReadArray
                                                                        (mpInts mem)
                                                                        rSrc
                                                                let !byteVal =
                                                                        fromIntegral (srcInt .&. 1)
                                                                    !newBs =
                                                                        spliceByteString
                                                                            low
                                                                            len
                                                                            isRev
                                                                            0
                                                                            baseBs
                                                                            ( BS.replicate
                                                                                len
                                                                                byteVal
                                                                            )
                                                                unsafeWriteArray
                                                                    (mpCompos mem)
                                                                    rBase
                                                                    (VBitVector newBs)
                                                            else fallbackStoreSlice rBase
                                    _ -> fallbackStoreSlice rBase
                            | otherwise -> fallbackStoreSlice rBase

{-# SPECIALIZE compileStoreArray
    :: (MemIndex -> SlotRef) -> Step -> MemIndex -> MemIndex -> MemIndex -> Bool -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileStoreArray
    :: (MemIndex -> SlotRef)
    -> CombStep
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> MemIndex
    -> CombStep
    #-}
-- | Compile 'StoreArray'.
compileStoreArray
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> MemIndex
    -> step
compileStoreArray resIdx !next arrIdx iIdx bIdx isDownto src =
    emit4 resIdx next arrIdx iIdx bIdx src $ \rarr ri rb rsrc mem -> do
        let fallbackStoreArray arrIndex i b = do
                vArr <- readMemPool mem arrIndex
                vSrc <- readMemPool mem rsrc
                actualArr <- derefMemIO mem vArr
                case applyStoreArrayFast actualArr i b isDownto vSrc of
                    Just newArr -> writeMemPool mem arrIndex newArr
                    Nothing -> error "Invalid StoreArray operation"
        actualTag <- unsafeReadArray (mpTags mem) rarr
        withIntFromMem mem ri (error "Invalid StoreArray index/base") $ \i ->
            withIntFromMem mem rb (error "Invalid StoreArray index/base") $ \b -> do
                let !actualIdx = if isDownto then b - i else i - b
                if actualTag == TagLogicVector
                    then do
                        composVal <- unsafeReadArray (mpCompos mem) rarr
                        case composVal of
                            VLogicVector bs -> do
                                srcTag <- unsafeReadArray (mpTags mem) rsrc
                                if isLogicScalarTag srcTag
                                    then do
                                        srcInt <- unsafeReadArray (mpInts mem) rsrc
                                        when (actualIdx >= 0) $ do
                                            let !byteVal = srcTagToLogicByte srcTag srcInt
                                                !newBs = setByteString actualIdx byteVal 255 bs
                                            unsafeWriteArray
                                                (mpCompos mem)
                                                rarr
                                                (VLogicVector newBs)
                                    else fallbackStoreArray rarr i b
                            _ -> fallbackStoreArray rarr i b
                    else
                        if actualTag == TagBitVector
                            then do
                                composVal <- unsafeReadArray (mpCompos mem) rarr
                                case composVal of
                                    VBitVector bs -> do
                                        srcTag <- unsafeReadArray (mpTags mem) rsrc
                                        if isLogicScalarTag srcTag
                                            then do
                                                srcInt <- unsafeReadArray (mpInts mem) rsrc
                                                when (actualIdx >= 0) $ do
                                                    let !byteVal = fromIntegral (srcInt .&. 1)
                                                        !newBs =
                                                            setByteString actualIdx byteVal 0 bs
                                                    unsafeWriteArray
                                                        (mpCompos mem)
                                                        rarr
                                                        (VBitVector newBs)
                                            else fallbackStoreArray rarr i b
                                    _ -> fallbackStoreArray rarr i b
                            else fallbackStoreArray rarr i b

{-# SPECIALIZE compileLoadRecordField
    :: (MemIndex -> SlotRef) -> Step -> MemIndex -> Int -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileLoadRecordField
    :: (MemIndex -> SlotRef) -> CombStep -> MemIndex -> Int -> MemIndex -> CombStep
    #-}
-- | Compile 'LoadRecordField'.
compileLoadRecordField
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> Int
    -> MemIndex
    -> step
compileLoadRecordField resIdx !next recIdx fieldOrd dest =
    emit2 resIdx next recIdx dest $ \rrec rdest mem -> do
        actualRec <- getRecFromMem mem rrec
        case actualRec of
            VRecordVal fields ->
                case IM.lookup fieldOrd fields of
                    Just v -> writeMemPool mem rdest v
                    Nothing -> do
                        unsafeWriteArray (mpInts mem) rdest 0
                        unsafeWriteArray (mpTags mem) rdest TagEnum
            _ -> do
                unsafeWriteArray (mpInts mem) rdest 0
                unsafeWriteArray (mpTags mem) rdest TagEnum

{-# SPECIALIZE compileStoreRecordField
    :: (MemIndex -> SlotRef) -> Step -> MemIndex -> Int -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileStoreRecordField
    :: (MemIndex -> SlotRef) -> CombStep -> MemIndex -> Int -> MemIndex -> CombStep
    #-}
-- | Compile 'StoreRecordField'.
compileStoreRecordField
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> Int
    -> MemIndex
    -> step
compileStoreRecordField resIdx !next recIdx fieldOrd src =
    emit2 resIdx next recIdx src $ \rrec rsrc mem -> do
        vRec <- readMemPool mem rrec
        vSrc <- readMemPool mem rsrc
        case vRec of
            VHeapRef href -> do
                actualRec <- readGCHeap (mpHeap mem) href 0
                case actualRec of
                    VRecordVal fields ->
                        case IM.lookup fieldOrd fields of
                            Just curVal | fastEqValues curVal vSrc -> return ()
                            _ ->
                                writeGCHeap
                                    (mpHeap mem)
                                    href
                                    0
                                    (VRecordVal (IM.insert fieldOrd vSrc fields))
                    _ -> writeGCHeap (mpHeap mem) href 0 (VRecordVal (IM.singleton fieldOrd vSrc))
            VRecordVal fields ->
                case IM.lookup fieldOrd fields of
                    Just curVal | fastEqValues curVal vSrc -> return ()
                    _ -> writeMemPool mem rrec (VRecordVal (IM.insert fieldOrd vSrc fields))
            _ -> writeMemPool mem rrec (VRecordVal (IM.singleton fieldOrd vSrc))

{-# SPECIALIZE compileConstructArray
    :: (MemIndex -> SlotRef) -> Step -> [MemIndex] -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileConstructArray
    :: (MemIndex -> SlotRef) -> CombStep -> [MemIndex] -> MemIndex -> CombStep
    #-}
-- | Compile 'ConstructArray'.
compileConstructArray
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> [MemIndex]
    -> MemIndex
    -> step
compileConstructArray resIdx !next idxs dest =
    emitList resIdx next idxs dest $ \ridxs rdest mem -> do
        vals <- mapM (readMemPool mem) ridxs
        let isLogicEnum (VEnum _) = True
            isLogicEnum (VLogic _) = True
            isLogicEnum _ = False
            isBitVal (VBit _) = True
            isBitVal _ = False
            !val
                | not (null vals) && all isLogicEnum vals = toLogicVector vals
                | not (null vals) && all isBitVal vals = toBitVector vals
                | otherwise = VArray vals
        writeMemPool mem rdest val

{-# SPECIALIZE compileCastOp
    :: (MemIndex -> SlotRef) -> Step -> CastKind -> MemIndex -> MemIndex -> Step
    #-}
{-# SPECIALIZE compileCastOp
    :: (MemIndex -> SlotRef) -> CombStep -> CastKind -> MemIndex -> MemIndex -> CombStep
    #-}
-- | Compile 'Cast'.
compileCastOp
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> CastKind
    -> MemIndex
    -> MemIndex
    -> step
compileCastOp resIdx !next castKind src dest =
    emit2 resIdx next src dest $ \rs rd mem -> do
        tag <- unsafeReadArray (mpTags mem) rs
        case castKind of
            CastToInt
                | tag == TagReal -> do
                    r <- unsafeReadArray (mpReals mem) rs
                    unsafeWriteArray (mpInts mem) rd (round r)
                    unsafeWriteArray (mpTags mem) rd TagInt
                | tag == TagInt || tag == TagTime -> do
                    iVal <- unsafeReadArray (mpInts mem) rs
                    unsafeWriteArray (mpInts mem) rd iVal
                    unsafeWriteArray (mpTags mem) rd TagInt
                | otherwise -> readMemPool mem rs >>= writeMemPool mem rd
            CastToReal
                | tag == TagInt || tag == TagTime -> do
                    iVal <- unsafeReadArray (mpInts mem) rs
                    unsafeWriteArray (mpReals mem) rd (fromIntegral iVal)
                    unsafeWriteArray (mpTags mem) rd TagReal
                | tag == TagReal -> do
                    r <- unsafeReadArray (mpReals mem) rs
                    unsafeWriteArray (mpReals mem) rd r
                    unsafeWriteArray (mpTags mem) rd TagReal
                | otherwise -> readMemPool mem rs >>= writeMemPool mem rd
            CastToTime
                | tag == TagInt || tag == TagTime -> do
                    iVal <- unsafeReadArray (mpInts mem) rs
                    unsafeWriteArray (mpInts mem) rd iVal
                    unsafeWriteArray (mpTags mem) rd TagTime
                | tag == TagReal -> do
                    r <- unsafeReadArray (mpReals mem) rs
                    unsafeWriteArray (mpInts mem) rd (round r)
                    unsafeWriteArray (mpTags mem) rd TagTime
                | otherwise -> readMemPool mem rs >>= writeMemPool mem rd

{-# SPECIALIZE compilePureIntrinsic
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> Step
    -> Intrinsic
    -> [MemIndex]
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compilePureIntrinsic
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> CombStep
    -> Intrinsic
    -> [MemIndex]
    -> MemIndex
    -> CombStep
    #-}
-- | Compile pure native intrinsic calls ('IntrinMath1', 'IntrinMath2', 'IntrinMinMax', 'IntrinUniform', 'IntrinVectorPkg', 'IntrinFixedPkg').
compilePureIntrinsic
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> step
    -> step
    -> Intrinsic
    -> [MemIndex]
    -> MemIndex
    -> step
compilePureIntrinsic resIdx lookupType !next fallback intrin actuals retDest =
    let emitToVec isSigned isBit sVal sSize =
            emit3 resIdx next sVal sSize retDest $ \rVal rSize rd mem -> do
                vVal <- readMemPool mem rVal
                vSize <- readMemPool mem rSize
                let size = case getIntValue vSize of Just s -> s; _ -> 32
                if size <= 64
                    then do
                        let w :: Word64
                            w =
                                if isSigned
                                    then fromIntegral (valToInt64 True vVal)
                                    else valToWord64 vVal
                            !resVal =
                                if isBit
                                    then VBitVector (word64ToBitVec size w)
                                    else VLogicVector (word64ToLogicVec size w)
                        writeMemPool mem rd resVal
                    else do
                        let iv = valToInteger isSigned vVal
                            !resVal =
                                if isBit
                                    then VBitVector (integerToBitVec size iv)
                                    else VLogicVector (integerToLogicVec size iv)
                        writeMemPool mem rd resVal
     in case intrin of
            IntrinMath1 mop -> case actuals of
                [s] -> emit2 resIdx next s retDest $ \rs rd mem -> do
                    x <- readRealIO mem rs
                    let !res = evalMath1 mop x
                    unsafeWriteArray (mpReals mem) rd res
                    unsafeWriteArray (mpTags mem) rd TagReal
                _ -> fallback
            IntrinMath2 mop -> case actuals of
                [s1, s2] -> emit3 resIdx next s1 s2 retDest $ \r1 r2 rd mem -> do
                    x1 <- readRealIO mem r1
                    x2 <- readRealIO mem r2
                    let !res = evalMath2 mop x1 x2
                    unsafeWriteArray (mpReals mem) rd res
                    unsafeWriteArray (mpTags mem) rd TagReal
                _ -> fallback
            IntrinMinMax mop -> case actuals of
                [a1, a2] ->
                    let cmpInt = case mop of MinOp -> min; MaxOp -> max
                        cmpReal = case mop of MinOp -> min; MaxOp -> max
                     in case lookupType a1 of
                            TyInt -> emit3 resIdx next a1 a2 retDest (memBinaryInt cmpInt TagInt)
                            TyReal ->
                                emit3 resIdx next a1 a2 retDest (memBinaryReal cmpReal TagReal)
                            TyTime -> emit3 resIdx next a1 a2 retDest (memBinaryInt cmpInt TagTime)
                            _ -> emit3 resIdx next a1 a2 retDest $ \r1 r2 rd mem -> do
                                t1 <- unsafeReadArray (mpTags mem) r1
                                t2 <- unsafeReadArray (mpTags mem) r2
                                if t1 == TagInt && t2 == TagInt
                                    then do
                                        x1 <- unsafeReadArray (mpInts mem) r1
                                        x2 <- unsafeReadArray (mpInts mem) r2
                                        unsafeWriteArray (mpInts mem) rd (cmpInt x1 x2)
                                        unsafeWriteArray (mpTags mem) rd TagInt
                                    else
                                        if t1 == TagReal && t2 == TagReal
                                            then do
                                                x1 <- unsafeReadArray (mpReals mem) r1
                                                x2 <- unsafeReadArray (mpReals mem) r2
                                                unsafeWriteArray (mpReals mem) rd (cmpReal x1 x2)
                                                unsafeWriteArray (mpTags mem) rd TagReal
                                            else
                                                if t1 == TagTime && t2 == TagTime
                                                    then do
                                                        x1 <- unsafeReadArray (mpInts mem) r1
                                                        x2 <- unsafeReadArray (mpInts mem) r2
                                                        unsafeWriteArray
                                                            (mpInts mem)
                                                            rd
                                                            (cmpInt x1 x2)
                                                        unsafeWriteArray (mpTags mem) rd TagTime
                                                    else do
                                                        v1 <- readMemPool mem r1
                                                        v2 <- readMemPool mem r2
                                                        let !res = case mop of
                                                                MinOp ->
                                                                    if compareValues v1 v2 == GT
                                                                        then v2
                                                                        else v1
                                                                MaxOp ->
                                                                    if compareValues v1 v2 == LT
                                                                        then v2
                                                                        else v1
                                                        writeMemPool mem rd res
                _ -> fallback
            IntrinUniform -> case actuals of
                [a0, a1, a2] -> emit3 resIdx next a0 a1 a2 $ \ra0 ra1 ra2 mem -> do
                    s1 <- readIntIO mem ra0
                    s2 <- readIntIO mem ra1
                    let !k1 = s1 `div` 53668
                        !s1' = 40014 * (s1 - k1 * 53668) - k1 * 12211
                        !newSeed1 = if s1' < 0 then s1' + 2147483563 else s1'
                        !k2 = s2 `div` 52774
                        !s2' = 40692 * (s2 - k2 * 52774) - k2 * 3791
                        !newSeed2 = if s2' < 0 then s2' + 2147483399 else s2'
                        !dir = newSeed1 - newSeed2
                        !dir' = if dir < 1 then dir + 2147483562 else dir
                        !newX = fromIntegral dir' * 4.656613e-10
                    unsafeWriteArray (mpInts mem) ra0 newSeed1
                    unsafeWriteArray (mpTags mem) ra0 TagInt
                    unsafeWriteArray (mpInts mem) ra1 newSeed2
                    unsafeWriteArray (mpTags mem) ra1 TagInt
                    unsafeWriteArray (mpReals mem) ra2 newX
                    unsafeWriteArray (mpTags mem) ra2 TagReal
                _ -> fallback
            IntrinVectorPkg vop ->
                let emitVecShift mode isS isB = case actuals of
                        [s1, s2] -> emit3 resIdx next s1 s2 retDest $ \r1 r2 rd mem -> do
                            v1 <- readMemPool mem r1
                            v2 <- readMemPool mem r2
                            writeMemPool mem rd (shiftVectorVal mode isS isB v1 v2)
                        _ -> fallback
                 in case vop of
                        VecToInteger isSigned -> case actuals of
                            [s] -> emit2 resIdx next s retDest (memVecToInteger isSigned)
                            _ -> fallback
                        VecAdd isSigned isBit -> case actuals of
                            [a1, a2] ->
                                emit3
                                    resIdx
                                    next
                                    a1
                                    a2
                                    retDest
                                    (memVecArith (+) False isSigned isBit)
                            _ -> fallback
                        VecSub isSigned isBit -> case actuals of
                            [a1, a2] ->
                                emit3
                                    resIdx
                                    next
                                    a1
                                    a2
                                    retDest
                                    (memVecArith (-) False isSigned isBit)
                            _ -> fallback
                        VecMul isSigned isBit isDouble -> case actuals of
                            [a1, a2] ->
                                emit3
                                    resIdx
                                    next
                                    a1
                                    a2
                                    retDest
                                    (memVecArith (*) isDouble isSigned isBit)
                            _ -> fallback
                        VecDiv isSigned isBit -> case actuals of
                            [a1, a2] ->
                                emit3 resIdx next a1 a2 retDest (memVecDivLike div isSigned isBit)
                            _ -> fallback
                        VecRem isSigned isBit -> case actuals of
                            [a1, a2] ->
                                emit3 resIdx next a1 a2 retDest (memVecDivLike rem isSigned isBit)
                            _ -> fallback
                        VecMod isSigned isBit -> case actuals of
                            [a1, a2] ->
                                emit3 resIdx next a1 a2 retDest (memVecDivLike mod isSigned isBit)
                            _ -> fallback
                        VecToUnsigned isBit -> case actuals of
                            [sVal, sSize] -> emitToVec False isBit sVal sSize
                            _ -> fallback
                        VecToSigned isBit -> case actuals of
                            [sVal, sSize] -> emitToVec True isBit sVal sSize
                            _ -> fallback
                        VecEq isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (== EQ) isSigned)
                            _ -> fallback
                        VecNeq isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (/= EQ) isSigned)
                            _ -> fallback
                        VecLt isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (== LT) isSigned)
                            _ -> fallback
                        VecLte isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (/= GT) isSigned)
                            _ -> fallback
                        VecGt isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (== GT) isSigned)
                            _ -> fallback
                        VecGte isSigned -> case actuals of
                            [s1, s2] -> emit3 resIdx next s1 s2 retDest (memVecRel (/= LT) isSigned)
                            _ -> fallback
                        VecShiftLeft isSigned isBit -> emitVecShift 0 isSigned isBit
                        VecShiftRight isSigned isBit -> emitVecShift 1 isSigned isBit
                        VecRotLeft isSigned isBit -> emitVecShift 2 isSigned isBit
                        VecRotRight isSigned isBit -> emitVecShift 3 isSigned isBit
                        VecIsX -> case actuals of
                            [s] -> emit2 resIdx next s retDest $ \rs rd mem ->
                                readMemPool mem rs >>= writeMemPool mem rd . VBool . vecValIsX
                            _ -> fallback
                        VecToHString -> case actuals of
                            [s] -> emit2 resIdx next s retDest $ \rs rd mem ->
                                readMemPool mem rs
                                    >>= writeMemPool mem rd . VString . vecValToHString
                            _ -> fallback
                        VecResize isSigned isBit -> case actuals of
                            [sVal, sSize] -> emit3 resIdx next sVal sSize retDest $ \rVal rSize rd mem -> do
                                vVal <- readMemPool mem rVal
                                vSize <- readMemPool mem rSize
                                let size = max 0 (case getIntValue vSize of Just s -> s; _ -> 0)
                                writeMemPool mem rd (vecValResize isSigned isBit size vVal)
                            _ -> fallback
            IntrinFixedPkg fop -> emitList resIdx next actuals retDest (memFixedPkgIO fop)
            _ -> fallback

-- | Dispatch all pure non-vector memory, array, record, GC, AMS, and intrinsic instructions.
{-# SPECIALIZE compilePureMemInstr
    :: (MemIndex -> SlotRef) -> (MemIndex -> TypeTag) -> Step -> Step -> Instr -> Step
    #-}
{-# SPECIALIZE compilePureMemInstr
    :: (MemIndex -> SlotRef) -> (MemIndex -> TypeTag) -> CombStep -> CombStep -> Instr -> CombStep
    #-}
compilePureMemInstr
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> step
    -> step
    -> Instr
    -> step
compilePureMemInstr resIdx lookupType !next fallback inst = case inst of
    FreeGC ptrIdx -> emit1 resIdx next ptrIdx memFreeGC
    SetGCBounds ptrIdx leftIdx isDownto ->
        emit2 resIdx next ptrIdx leftIdx (memSetGCBounds isDownto)
    Break _ elems mCondIdx -> compileBreakOp resIdx next elems mCondIdx
    Equ lIdx rIdx destIdx -> emit3 resIdx next lIdx rIdx destIdx (memBinaryReal (-) TagReal)
    Above qIdx thIdx destIdx -> emit3 resIdx next qIdx thIdx destIdx (memRelReal (>))
    Dot srcIdx destIdx -> emit2 resIdx next srcIdx destIdx (memCopyReal TagReal)
    Integ _ _ -> emit0 next (\_ -> return ())
    Delayed _ _ _ -> emit0 next (\_ -> return ())
    Slew _ _ _ -> emit0 next (\_ -> return ())
    Laplace srcIdx argIdx destIdx
        | argIdx < 0 -> emit0 next (\_ -> return ())
        | otherwise -> emit3 resIdx next srcIdx argIdx destIdx (memBinaryReal (*) TagReal)
    ZTransform srcIdx argIdx destIdx
        | argIdx < 0 -> emit0 next (\_ -> return ())
        | otherwise -> emit3 resIdx next srcIdx argIdx destIdx (memBinaryReal (*) TagReal)
    Tolerance _ _ -> emit0 next (\_ -> return ())
    LoadConst val dest -> compileLoadConst resIdx next val dest
    Move src dest -> compileMove resIdx lookupType next src dest
    LoadDriving _ dest -> emit1 resIdx next dest $ \rd mem -> do
        unsafeWriteArray (mpInts mem) rd 1
        unsafeWriteArray (mpTags mem) rd TagBool
    LoadDrivingValue sigIdx dest ->
        emit2 resIdx next sigIdx dest (\rs rd mem -> copySlotIO mem rs rd)
    LoadSlice baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto destIdx ->
        compileLoadSlice resIdx next baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto destIdx
    StoreSlice baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto srcIdx ->
        compileStoreSlice resIdx next baseIdx sIdx eIdx bIdx isArrayDownto isSliceDownto srcIdx
    LoadArray arrIdx iIdx bIdx isDownto dest ->
        emit4 resIdx next arrIdx iIdx bIdx dest $ \rarr ri rb rdest mem ->
            execLoadArrayIO mem rarr ri rb isDownto rdest
    StoreArray arrIdx iIdx bIdx isDownto src ->
        compileStoreArray resIdx next arrIdx iIdx bIdx isDownto src
    LoadArrayAttr arrIdx attrKind isDownto dest ->
        emit2 resIdx next arrIdx dest $ \rarr rdest mem ->
            execLoadArrayAttrIO mem rarr rdest attrKind isDownto
    InitArray arrIdx sizeIdx defVal ->
        emit2 resIdx next arrIdx sizeIdx $ \rarr rsize mem ->
            withIntFromMem mem rsize (error "Invalid size type for InitArray") $ \size -> do
                let !val = buildInitArrayVal size defVal
                writeMemPool mem rarr val
    InitArrayDynamic arrIdx sizeIdx valIdx ->
        emit3 resIdx next arrIdx sizeIdx valIdx $ \rarr rsize rval mem -> do
            elemVal <- readMemPool mem rval
            withIntFromMem mem rsize (error "Invalid size type for InitArrayDynamic") $ \size -> do
                let !val = buildInitArrayVal size elemVal
                writeMemPool mem rarr val
    ConstructArray idxs dest ->
        compileConstructArray resIdx next idxs dest
    LoadRecordField recIdx fieldOrd dest ->
        compileLoadRecordField resIdx next recIdx fieldOrd dest
    LoadGCField recIdx off dest ->
        emit2 resIdx next recIdx dest (memLoadGCField off)
    StoreRecordField recIdx fieldOrd src ->
        compileStoreRecordField resIdx next recIdx fieldOrd src
    StoreGCField recIdx off src ->
        emit2 resIdx next recIdx src (memStoreGCField off)
    CopyMem src dest count ->
        emit2 resIdx next src dest $ \rsrc rdest mem ->
            forM_ [0 .. count - 1] $ \i -> do
                v <- readMemPool mem (rsrc + i)
                writeMemPool mem (rdest + i) v
    AllocGC src count dest ->
        emit2 resIdx next src dest (memAllocGC count)
    LoadGCElem ptrIdx off dest ->
        emit2 resIdx next ptrIdx dest (memLoadGCElem off)
    StoreGCElem ptrIdx off src ->
        emit2 resIdx next ptrIdx src (memStoreGCElem off)
    EnumToInt src dest -> emit2 resIdx next src dest $ \rs rd mem -> do
        x <- unsafeReadArray (mpInts mem) rs
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagInt
    IntToEnum src dest -> emit2 resIdx next src dest $ \rs rd mem -> do
        x <- unsafeReadArray (mpInts mem) rs
        unsafeWriteArray (mpInts mem) rd x
        unsafeWriteArray (mpTags mem) rd TagEnum
    Cast castKind src dest ->
        compileCastOp resIdx next castKind src dest
    Image fmt src dest -> emit2 resIdx next src dest (memImageIO fmt)
    Value fmt src dest -> emit2 resIdx next src dest (memValueIO fmt)
    Call (NativeIntrinsic intrin) actuals retDest ->
        compilePureIntrinsic resIdx lookupType next fallback intrin actuals retDest
    _ -> fallback

-- | Monomorphic 'Step' entry point for non-vector pure memory instructions.
compilePureMemStep
    :: (MemIndex -> SlotRef) -> (MemIndex -> TypeTag) -> Step -> Step -> Instr -> Step
compilePureMemStep = compilePureMemInstr

-- | Monomorphic 'CombStep' entry point for non-vector pure memory instructions.
compilePureMemComb
    :: (MemIndex -> SlotRef) -> (MemIndex -> TypeTag) -> CombStep -> CombStep -> Instr -> CombStep
compilePureMemComb = compilePureMemInstr
