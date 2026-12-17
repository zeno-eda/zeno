{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.PureArith
-- Description : Pure scalar/vector arithmetic, logic, relational, and subprogram call compilers
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Compiles 'BinOp', 'UnOp', and pure 'UserSubprog' calls into 'StepTarget'
-- continuations, keeping each category out of line so GHC does not bloat a
-- single mega-case in 'StepCompiler'.
module Zeno.Execution.StepCompiler.PureArith
    ( compileBinOpStep
    , compileBinOpComb
    , compileUnOpStep
    , compileUnOpComb
    , compilePureSubprogCallStep
    , compilePureSubprogCallComb
    )
where

import Control.Monad (when, zipWithM_)
import Data.Bits (xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.Word (Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( andBitVecByteString
    , andLogicVecByteString
    , notBitVecByteString
    , notLogicVecByteString
    , orBitVecByteString
    , orLogicVecByteString
    , unsafeReadArray
    , unsafeWriteArray
    , xorBitVecByteString
    , xorLogicVecByteString
    )
import Zeno.Elaboration.IR
import Zeno.Execution.Composite (isConditionTrueIO)
import Zeno.Execution.LoweredDesign (SlotRef (..))
import Zeno.Execution.Monad
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types

{-# INLINE isComparableScalarType #-}
isComparableScalarType :: TypeTag -> TypeTag -> Bool
isComparableScalarType t1 t2 =
    (t1 == TyInt && t2 == TyInt)
        || (t1 == TyTime && t2 == TyTime)
        || (t1 == TyEnum && t2 == TyEnum)
        || (t1 == TyBool && t2 == TyBool)
        || (t1 == TyBit && t2 == TyBit)
        || (t1 == TyLogic && t2 == TyLogic)

{-# INLINE emitBitVecReduce #-}
emitBitVecReduce
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> (BS.ByteString -> Word8)
    -> step
emitBitVecReduce resIdx !next s d f =
    emit2 resIdx next s d $ \r1 rd mem -> do
        v <- readMemPool mem r1
        let !res = f (toBitVecBytes v)
        unsafeWriteArray (mpInts mem) rd (fromIntegral res)
        unsafeWriteArray (mpTags mem) rd TagBit

{-# INLINE emitLogicVecReduce #-}
emitLogicVecReduce
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> Word8
    -> (Word8 -> Word8 -> Word8)
    -> step
emitLogicVecReduce resIdx !next s d emptyVal stepFn =
    emit2 resIdx next s d $ \r1 rd mem -> do
        v <- readMemPool mem r1
        let bs = toLogicVecBytes v
            !res = if BS.null bs then emptyVal else BS.foldl1 stepFn bs
        unsafeWriteArray (mpInts mem) rd (fromIntegral res)
        unsafeWriteArray (mpTags mem) rd TagLogic

{-# INLINE emitLogicVecRel #-}
emitLogicVecRel
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> (Value -> Value -> Value)
    -> step
emitLogicVecRel resIdx !next s1 s2 d relFn =
    emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
        v1 <- readMemPool mem r1
        v2 <- readMemPool mem r2
        let !res = case relFn v1 v2 of
                VBool b -> b
                _ -> False
        unsafeWriteArray (mpInts mem) rd (if res then 1 else 0)
        unsafeWriteArray (mpTags mem) rd TagBool

{-# SPECIALIZE compileBinOp
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> BinOpKind
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compileBinOp
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> BinOpKind
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> CombStep
    #-}
-- | Compile a binary scalar or composite operation into a 'StepTarget' continuation.
compileBinOp
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> step
    -> BinOpKind
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> step
compileBinOp resIdx lookupType !next op s1 s2 d =
    let {-# INLINE emitBinInt #-}
        emitBinInt f tag = emit3 resIdx next s1 s2 d (memBinaryInt f tag)
        {-# INLINE emitBinReal #-}
        emitBinReal f tag = emit3 resIdx next s1 s2 d (memBinaryReal f tag)
        {-# INLINE emitRInt #-}
        emitRInt cmp = emit3 resIdx next s1 s2 d (memRelInt cmp)
        {-# INLINE emitRReal #-}
        emitRReal cmp = emit3 resIdx next s1 s2 d (memRelReal cmp)
        {-# INLINE emitDynamicLogic #-}
        emitDynamicLogic boolFn bitFn logicFn valFn =
            emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                t1 <- unsafeReadArray (mpTags mem) r1
                t2 <- unsafeReadArray (mpTags mem) r2
                if t1 == TagBool && t2 == TagBool
                    then do
                        x <- unsafeReadArray (mpInts mem) r1
                        y <- unsafeReadArray (mpInts mem) r2
                        unsafeWriteArray (mpInts mem) rd (if boolFn x y then 1 else 0)
                        unsafeWriteArray (mpTags mem) rd TagBool
                    else
                        if t1 == TagBit && t2 == TagBit
                            then do
                                x <- unsafeReadArray (mpInts mem) r1
                                y <- unsafeReadArray (mpInts mem) r2
                                unsafeWriteArray (mpInts mem) rd (if bitFn x y then 1 else 0)
                                unsafeWriteArray (mpTags mem) rd TagBit
                            else
                                if (t1 == TagLogic || t1 == TagEnum)
                                    && (t2 == TagLogic || t2 == TagEnum)
                                    then do
                                        x <- unsafeReadArray (mpInts mem) r1
                                        y <- unsafeReadArray (mpInts mem) r2
                                        let !res = logicFn x y
                                            !tag =
                                                if t1 == TagLogic || t2 == TagLogic
                                                    then TagLogic
                                                    else TagEnum
                                        unsafeWriteArray (mpInts mem) rd res
                                        unsafeWriteArray (mpTags mem) rd tag
                                    else memReadWrite2 valFn r1 r2 rd mem
        {-# INLINE emitAddSubFallback #-}
        emitAddSubFallback intOp realOp hasTime valOp =
            emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                t1 <- unsafeReadArray (mpTags mem) r1
                t2 <- unsafeReadArray (mpTags mem) r2
                if t1 == TagInt && t2 == TagInt
                    then do
                        x <- unsafeReadArray (mpInts mem) r1
                        y <- unsafeReadArray (mpInts mem) r2
                        unsafeWriteArray (mpInts mem) rd (intOp x y)
                        unsafeWriteArray (mpTags mem) rd TagInt
                    else
                        if t1 == TagReal && t2 == TagReal
                            then do
                                x <- unsafeReadArray (mpReals mem) r1
                                y <- unsafeReadArray (mpReals mem) r2
                                unsafeWriteArray (mpReals mem) rd (realOp x y)
                                unsafeWriteArray (mpTags mem) rd TagReal
                            else
                                if hasTime && t1 == TagTime && t2 == TagTime
                                    then do
                                        x <- unsafeReadArray (mpInts mem) r1
                                        y <- unsafeReadArray (mpInts mem) r2
                                        unsafeWriteArray (mpInts mem) rd (intOp x y)
                                        unsafeWriteArray (mpTags mem) rd TagTime
                                    else memReadWrite2 valOp r1 r2 rd mem
     in case op of
            -- Untyped Arithmetic
            OpAdd -> case lookupType d of
                TyInt -> emitBinInt (+) TagInt
                TyReal -> emitBinReal (+) TagReal
                TyTime -> emitBinInt (+) TagTime
                _ -> emitAddSubFallback (+) (+) True addValues
            OpSub -> case lookupType d of
                TyInt -> emitBinInt (-) TagInt
                TyReal -> emitBinReal (-) TagReal
                TyTime -> emitBinInt (-) TagTime
                _ -> emitAddSubFallback (-) (-) True subValues
            OpMul -> case lookupType d of
                TyInt -> emitBinInt (*) TagInt
                TyReal -> emitBinReal (*) TagReal
                _ -> emitAddSubFallback (*) (*) False mulValues
            OpDiv -> case lookupType d of
                TyInt -> emit3 resIdx next s1 s2 d (memDivInt TagInt)
                TyReal -> emit3 resIdx next s1 s2 d (memDivReal TagReal)
                _ -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                    t1 <- unsafeReadArray (mpTags mem) r1
                    t2 <- unsafeReadArray (mpTags mem) r2
                    if t1 == TagInt && t2 == TagInt
                        then do
                            x <- unsafeReadArray (mpInts mem) r1
                            y <- unsafeReadArray (mpInts mem) r2
                            let !res = if y == 0 then 0 else x `div` y
                            unsafeWriteArray (mpInts mem) rd res
                            unsafeWriteArray (mpTags mem) rd TagInt
                        else
                            if t1 == TagReal && t2 == TagReal
                                then do
                                    x <- unsafeReadArray (mpReals mem) r1
                                    y <- unsafeReadArray (mpReals mem) r2
                                    let !res = if y == 0.0 then 0.0 else x / y
                                    unsafeWriteArray (mpReals mem) rd res
                                    unsafeWriteArray (mpTags mem) rd TagReal
                                else memReadWrite2 divValues r1 r2 rd mem
            OpMod -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                t1 <- unsafeReadArray (mpTags mem) r1
                t2 <- unsafeReadArray (mpTags mem) r2
                if t1 == TagInt && t2 == TagInt
                    then do
                        x <- unsafeReadArray (mpInts mem) r1
                        y <- unsafeReadArray (mpInts mem) r2
                        let !res = if y == 0 then 0 else x `mod` y
                        unsafeWriteArray (mpInts mem) rd res
                        unsafeWriteArray (mpTags mem) rd TagInt
                    else memReadWrite2 modValues r1 r2 rd mem
            OpRem -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                t1 <- unsafeReadArray (mpTags mem) r1
                t2 <- unsafeReadArray (mpTags mem) r2
                if t1 == TagInt && t2 == TagInt
                    then do
                        x <- unsafeReadArray (mpInts mem) r1
                        y <- unsafeReadArray (mpInts mem) r2
                        let !res = if y == 0 then 0 else x `rem` y
                        unsafeWriteArray (mpInts mem) rd res
                        unsafeWriteArray (mpTags mem) rd TagInt
                    else memReadWrite2 remValues r1 r2 rd mem
            OpPow -> emit3 resIdx next s1 s2 d (memReadWrite2 powValues)

            -- Typed Arithmetic - Int
            OpAddInt -> emitBinInt (+) TagInt
            OpSubInt -> emitBinInt (-) TagInt
            OpMulInt -> emitBinInt (*) TagInt
            OpDivInt -> emit3 resIdx next s1 s2 d (memDivInt TagInt)
            OpModInt -> emitBinInt (\x y -> if y == 0 then 0 else x `mod` y) TagInt
            OpRemInt -> emitBinInt (\x y -> if y == 0 then 0 else x `rem` y) TagInt
            OpPowInt -> emitBinInt (^) TagInt

            -- Typed Arithmetic - Real
            OpAddReal -> emitBinReal (+) TagReal
            OpSubReal -> emitBinReal (-) TagReal
            OpMulReal -> emitBinReal (*) TagReal
            OpDivReal -> emit3 resIdx next s1 s2 d (memDivReal TagReal)
            OpPowReal -> emitBinReal (**) TagReal
            OpPowRealInt -> emit3 resIdx next s1 s2 d (memReadWrite2 powValues)
            OpModReal -> emit3 resIdx next s1 s2 d (memReadWrite2 modValues)

            -- Typed Arithmetic - Time
            OpAddTime -> emitBinInt (+) TagTime
            OpSubTime -> emitBinInt (-) TagTime
            OpMulTimeInt -> emitBinInt (*) TagTime
            OpMulIntTime -> emitBinInt (*) TagTime
            OpMulTimeReal -> emit3 resIdx next s1 s2 d memMulTimeReal
            OpMulRealTime -> emit3 resIdx next s1 s2 d memMulRealTime
            OpDivTimeInt -> emit3 resIdx next s1 s2 d (memDivInt TagTime)
            OpDivTimeReal -> emit3 resIdx next s1 s2 d memDivTimeReal
            OpDivTime -> emit3 resIdx next s1 s2 d (memDivInt TagInt)

            -- Untyped Bitwise / Logical
            OpAnd -> case lookupType d of
                TyBool -> emitBinInt (\x y -> if x /= 0 && y /= 0 then 1 else 0) TagBool
                TyBit -> emitBinInt (.&.) TagBit
                TyLogic -> emitBinInt andLogicInt TagLogic
                TyInt -> emitBinInt (\x y -> if x /= 0 && y /= 0 then 1 else 0) TagInt
                _ ->
                    emitDynamicLogic
                        (\x y -> x /= 0 && y /= 0)
                        (\x y -> x == 1 && y == 1)
                        andLogicInt
                        andValues
            OpOr -> case lookupType d of
                TyBool -> emitBinInt (\x y -> if x /= 0 || y /= 0 then 1 else 0) TagBool
                TyBit -> emitBinInt (.|.) TagBit
                TyLogic -> emitBinInt orLogicInt TagLogic
                TyInt -> emitBinInt (\x y -> if x /= 0 || y /= 0 then 1 else 0) TagInt
                _ ->
                    emitDynamicLogic
                        (\x y -> x /= 0 || y /= 0)
                        (\x y -> x == 1 || y == 1)
                        orLogicInt
                        orValues
            OpXor -> case lookupType d of
                TyBool -> emitBinInt (\x y -> if (x /= 0) /= (y /= 0) then 1 else 0) TagBool
                TyBit -> emitBinInt (\x y -> if x /= y then 1 else 0) TagBit
                TyLogic -> emitBinInt xorLogicInt TagLogic
                TyInt -> emitBinInt (\x y -> if (x /= 0) /= (y /= 0) then 1 else 0) TagInt
                _ -> emitDynamicLogic (\x y -> (x /= 0) /= (y /= 0)) (/=) xorLogicInt xorValues

            -- Typed Bitwise and Logic
            OpAndBool -> emitBinInt (\x y -> if x /= 0 && y /= 0 then 1 else 0) TagBool
            OpOrBool -> emitBinInt (\x y -> if x /= 0 || y /= 0 then 1 else 0) TagBool
            OpXorBool -> emitBinInt (\x y -> if (x /= 0) /= (y /= 0) then 1 else 0) TagBool
            OpAndBit -> emitBinInt (\x y -> if x == 1 && y == 1 then 1 else 0) TagBit
            OpOrBit -> emitBinInt (\x y -> if x == 1 || y == 1 then 1 else 0) TagBit
            OpXorBit -> emitBinInt (\x y -> if x /= y then 1 else 0) TagBit
            OpAndLogic -> emitBinInt andLogicInt TagLogic
            OpOrLogic -> emitBinInt orLogicInt TagLogic
            OpXorLogic -> emitBinInt xorLogicInt TagLogic

            -- Untyped Relational
            OpEq -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2
                        || (t1 == TyBit && t2 == TyEnum)
                        || (t1 == TyEnum && t2 == TyBit)
                        || (t1 == TyHeapRef && t2 == TyHeapRef) ->
                        emitRInt (==)
                    | t1 == TyReal && t2 == TyReal ->
                        emitRReal (==)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3 resIdx next s1 s2 d (memRelVector (==) eqValues)
                    | otherwise ->
                        emit3 resIdx next s1 s2 d (memDynamicEq False)
            OpNeq -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2
                        || (t1 == TyBit && t2 == TyEnum)
                        || (t1 == TyEnum && t2 == TyBit)
                        || (t1 == TyHeapRef && t2 == TyHeapRef) ->
                        emitRInt (/=)
                    | t1 == TyReal && t2 == TyReal ->
                        emitRReal (/=)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memRelVector (/=) (\v1 v2 -> not (eqValues v1 v2)))
                    | otherwise ->
                        emit3 resIdx next s1 s2 d (memDynamicEq True)
            OpLt -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2 -> emitRInt (<)
                    | t1 == TyReal && t2 == TyReal -> emitRReal (<)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memRelVector (<) (\v1 v2 -> compareValues v1 v2 == LT))
                    | otherwise ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memDynamicRel (<) (<) (\v1 v2 -> compareValues v1 v2 == LT))
            OpLte -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2 -> emitRInt (<=)
                    | t1 == TyReal && t2 == TyReal -> emitRReal (<=)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memRelVector (<=) (\v1 v2 -> compareValues v1 v2 /= GT))
                    | otherwise ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memDynamicRel (<=) (<=) (\v1 v2 -> compareValues v1 v2 /= GT))
            OpGt -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2 -> emitRInt (>)
                    | t1 == TyReal && t2 == TyReal -> emitRReal (>)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memRelVector (>) (\v1 v2 -> compareValues v1 v2 == GT))
                    | otherwise ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memDynamicRel (>) (>) (\v1 v2 -> compareValues v1 v2 == GT))
            OpGte -> case (lookupType s1, lookupType s2) of
                (t1, t2)
                    | isComparableScalarType t1 t2 -> emitRInt (>=)
                    | t1 == TyReal && t2 == TyReal -> emitRReal (>=)
                    | (t1 == TyBitVector && t2 == TyBitVector)
                        || (t1 == TyLogicVector && t2 == TyLogicVector) ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memRelVector (>=) (\v1 v2 -> compareValues v1 v2 /= LT))
                    | otherwise ->
                        emit3
                            resIdx
                            next
                            s1
                            s2
                            d
                            (memDynamicRel (>=) (>=) (\v1 v2 -> compareValues v1 v2 /= LT))

            -- Typed Relational - Int / Time / Bit / Logic / Bool / Real
            OpEqInt -> emitRInt (==)
            OpNeqInt -> emitRInt (/=)
            OpLtInt -> emitRInt (<)
            OpLteInt -> emitRInt (<=)
            OpGtInt -> emitRInt (>)
            OpGteInt -> emitRInt (>=)
            OpEqReal -> emitRReal (==)
            OpNeqReal -> emitRReal (/=)
            OpLtReal -> emitRReal (<)
            OpLteReal -> emitRReal (<=)
            OpGtReal -> emitRReal (>)
            OpGteReal -> emitRReal (>=)
            OpEqTime -> emitRInt (==)
            OpNeqTime -> emitRInt (/=)
            OpLtTime -> emitRInt (<)
            OpLteTime -> emitRInt (<=)
            OpGtTime -> emitRInt (>)
            OpGteTime -> emitRInt (>=)
            OpEqBit -> emitRInt (==)
            OpNeqBit -> emitRInt (/=)
            OpLtBit -> emitRInt (<)
            OpLteBit -> emitRInt (<=)
            OpGtBit -> emitRInt (>)
            OpGteBit -> emitRInt (>=)
            OpEqLogic -> emitRInt (==)
            OpNeqLogic -> emitRInt (/=)
            OpLtLogic -> emitRInt (<)
            OpLteLogic -> emitRInt (<=)
            OpGtLogic -> emitRInt (>)
            OpGteLogic -> emitRInt (>=)
            OpEqBool -> emitRInt (==)
            OpNeqBool -> emitRInt (/=)

            -- Typed Relational - BitVector
            OpEqBitVec -> emit3 resIdx next s1 s2 d (memRelVec (==))
            OpNeqBitVec -> emit3 resIdx next s1 s2 d (memRelVec (/=))
            OpLtBitVec -> emit3 resIdx next s1 s2 d (memRelVec (<))
            OpLteBitVec -> emit3 resIdx next s1 s2 d (memRelVec (<=))
            OpGtBitVec -> emit3 resIdx next s1 s2 d (memRelVec (>))
            OpGteBitVec -> emit3 resIdx next s1 s2 d (memRelVec (>=))

            -- Typed Relational - LogicVector
            OpEqLogicVec -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                let !isEq = case (v1, v2) of
                        (VLogicVector b1, VLogicVector b2) -> b1 == b2
                        _ -> eqValues v1 v2
                unsafeWriteArray (mpInts mem) rd (if isEq then 1 else 0)
                unsafeWriteArray (mpTags mem) rd TagBool
            OpNeqLogicVec -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                let !isEq = case (v1, v2) of
                        (VLogicVector b1, VLogicVector b2) -> b1 == b2
                        _ -> eqValues v1 v2
                unsafeWriteArray (mpInts mem) rd (if not isEq then 1 else 0)
                unsafeWriteArray (mpTags mem) rd TagBool
            OpLtLogicVec -> emitLogicVecRel resIdx next s1 s2 d ltValues
            OpLteLogicVec -> emitLogicVecRel resIdx next s1 s2 d lteValues
            OpGtLogicVec -> emitLogicVecRel resIdx next s1 s2 d gtValues
            OpGteLogicVec -> emitLogicVecRel resIdx next s1 s2 d gteValues

            -- Typed Relational - String
            OpEqString -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                unsafeWriteArray (mpInts mem) rd (if eqValues v1 v2 then 1 else 0)
                unsafeWriteArray (mpTags mem) rd TagBool
            OpNeqString -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                unsafeWriteArray (mpInts mem) rd (if not (eqValues v1 v2) then 1 else 0)
                unsafeWriteArray (mpTags mem) rd TagBool
            OpLtString -> emit3 resIdx next s1 s2 d (memReadWrite2 ltValues)
            OpLteString -> emit3 resIdx next s1 s2 d (memReadWrite2 lteValues)
            OpGtString -> emit3 resIdx next s1 s2 d (memReadWrite2 gtValues)
            OpGteString -> emit3 resIdx next s1 s2 d (memReadWrite2 gteValues)

            -- Vector Bitwise
            OpAndBitVec -> emit3 resIdx next s1 s2 d (memBitVecBinOp andBitVecByteString)
            OpOrBitVec -> emit3 resIdx next s1 s2 d (memBitVecBinOp orBitVecByteString)
            OpXorBitVec -> emit3 resIdx next s1 s2 d (memBitVecBinOp xorBitVecByteString)
            OpAndLogicVec ->
                emit3 resIdx next s1 s2 d (memLogicVecBinOp (andLogicVecByteString andLogicWord8))
            OpOrLogicVec ->
                emit3 resIdx next s1 s2 d (memLogicVecBinOp (orLogicVecByteString orLogicWord8))
            OpXorLogicVec ->
                emit3 resIdx next s1 s2 d (memLogicVecBinOp (xorLogicVecByteString xorLogicWord8))

            -- Shifts and Rotates
            OpSll -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftLogical)
            OpSllLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftLogical)
            OpSllBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftLogical)
            OpSrl -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightLogical)
            OpSrlLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightLogical)
            OpSrlBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightLogical)
            OpSla -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftArithmetic)
            OpSlaLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftArithmetic)
            OpSlaBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftLeftArithmetic)
            OpSra -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightArithmetic)
            OpSraLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightArithmetic)
            OpSraBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 shiftRightArithmetic)
            OpRol -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateLeft)
            OpRolLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateLeft)
            OpRolBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateLeft)
            OpRor -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateRight)
            OpRorLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateRight)
            OpRorBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 rotateRight)

            -- Concat Operations
            OpConcatLogicVec -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                let !res = concatLogicVecVal v1 v2
                unsafeWriteArray (mpCompos mem) rd res
                unsafeWriteArray (mpTags mem) rd TagLogicVector
            OpConcatBitVec -> emit3 resIdx next s1 s2 d $ \r1 r2 rd mem -> do
                v1 <- readMemPool mem r1
                v2 <- readMemPool mem r2
                let !res = concatBitVecVal v1 v2
                unsafeWriteArray (mpCompos mem) rd res
                unsafeWriteArray (mpTags mem) rd TagBitVector
            OpConcatString -> emit3 resIdx next s1 s2 d (memReadWrite2 concatValues)
            OpConcat -> emit3 resIdx next s1 s2 d (memReadWrite2 concatValues)

            -- Matching Comparisons
            OpMatchEqBit -> emitBinInt (\x y -> if x == y then 1 else 0) TagBit
            OpMatchNeqBit -> emitBinInt (\x y -> if x /= y then 1 else 0) TagBit
            OpMatchEq -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchEq)
            OpMatchEqLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchEq)
            OpMatchEqBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchEq)
            OpMatchEqLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchEq)
            OpMatchNeq -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchNeq)
            OpMatchNeqLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchNeq)
            OpMatchNeqBitVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchNeq)
            OpMatchNeqLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchNeq)
            OpMatchLt -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLt)
            OpMatchLtLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLt)
            OpMatchLtLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLt)
            OpMatchLte -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLe)
            OpMatchLteLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLe)
            OpMatchLteLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchLe)
            OpMatchGt -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGt)
            OpMatchGtLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGt)
            OpMatchGtLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGt)
            OpMatchGte -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGe)
            OpMatchGteLogic -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGe)
            OpMatchGteLogicVec -> emit3 resIdx next s1 s2 d (memReadWrite2 evalMatchGe)

{-# SPECIALIZE compileUnOp
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> UnOpKind
    -> MemIndex
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compileUnOp
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> UnOpKind
    -> MemIndex
    -> MemIndex
    -> CombStep
    #-}
-- | Compile a unary scalar or reduction operation into a 'StepTarget' continuation.
compileUnOp
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> step
    -> UnOpKind
    -> MemIndex
    -> MemIndex
    -> step
compileUnOp resIdx lookupType !next op s d =
    let {-# INLINE emitUnInt #-}
        emitUnInt f tag = emit2 resIdx next s d (memUnaryInt f tag)
        {-# INLINE emitUnReal #-}
        emitUnReal f tag = emit2 resIdx next s d (memUnaryReal f tag)
        {-# INLINE emitAbsNegDynamic #-}
        emitAbsNegDynamic intFn realFn valFn =
            emit2 resIdx next s d $ \rs rd mem -> do
                t <- unsafeReadArray (mpTags mem) rs
                if t == TagInt
                    then do
                        x <- unsafeReadArray (mpInts mem) rs
                        unsafeWriteArray (mpInts mem) rd (intFn x)
                        unsafeWriteArray (mpTags mem) rd TagInt
                    else
                        if t == TagReal
                            then do
                                x <- unsafeReadArray (mpReals mem) rs
                                unsafeWriteArray (mpReals mem) rd (realFn x)
                                unsafeWriteArray (mpTags mem) rd TagReal
                            else do
                                v <- readMemPool mem rs
                                writeMemPool mem rd (valFn v)
     in case op of
            OpAbs -> case lookupType d of
                TyInt -> emitUnInt abs TagInt
                TyReal -> emitUnReal abs TagReal
                _ -> emitAbsNegDynamic abs abs absValue
            OpNeg -> case lookupType d of
                TyInt -> emitUnInt negate TagInt
                TyReal -> emitUnReal negate TagReal
                _ -> emitAbsNegDynamic negate negate negValue
            OpAbsInt -> emitUnInt abs TagInt
            OpNegInt -> emitUnInt negate TagInt
            OpAbsReal -> emitUnReal abs TagReal
            OpNegReal -> emitUnReal negate TagReal
            OpAbsTime -> emitUnInt abs TagTime
            OpNegTime -> emitUnInt negate TagTime
            OpNot -> case lookupType d of
                TyBool -> emitUnInt (\x -> if x == 0 then 1 else 0) TagBool
                TyBit -> emitUnInt (\x -> if x == 1 then 0 else 1) TagBit
                TyLogic -> emitUnInt notLogicInt TagLogic
                TyInt -> emitUnInt (\x -> if x == 0 then 1 else 0) TagInt
                _ -> emit2 resIdx next s d $ \rs rd mem -> do
                    t <- unsafeReadArray (mpTags mem) rs
                    case t of
                        TagBool -> do
                            x <- unsafeReadArray (mpInts mem) rs
                            unsafeWriteArray (mpInts mem) rd (if x == 0 then 1 else 0)
                            unsafeWriteArray (mpTags mem) rd TagBool
                        TagBit -> do
                            x <- unsafeReadArray (mpInts mem) rs
                            unsafeWriteArray (mpInts mem) rd (if x == 1 then 0 else 1)
                            unsafeWriteArray (mpTags mem) rd TagBit
                        TagLogic -> do
                            x <- unsafeReadArray (mpInts mem) rs
                            unsafeWriteArray (mpInts mem) rd (notLogicInt x)
                            unsafeWriteArray (mpTags mem) rd TagLogic
                        TagEnum -> do
                            x <- unsafeReadArray (mpInts mem) rs
                            unsafeWriteArray
                                (mpInts mem)
                                rd
                                (fromIntegral (notEnumVal (fromIntegral x)))
                            unsafeWriteArray (mpTags mem) rd TagEnum
                        TagInt -> do
                            x <- unsafeReadArray (mpInts mem) rs
                            unsafeWriteArray (mpInts mem) rd (if x == 0 then 1 else 0)
                            unsafeWriteArray (mpTags mem) rd TagInt
                        _ -> do
                            v <- readMemPool mem rs
                            writeMemPool mem rd (notValue v)
            OpNotBool -> emitUnInt (\x -> if x /= 0 then 0 else 1) TagBool
            OpNotBit -> emitUnInt (\x -> if x == 1 then 0 else 1) TagBit
            OpNotLogic -> emitUnInt notLogicInt TagLogic
            OpNotBitVec -> emit2 resIdx next s d (memBitVecNot notBitVecByteString)
            OpNotLogicVec ->
                emit2 resIdx next s d (memLogicVecNot (notLogicVecByteString notLogicWord8))
            OpConditionBit -> emitUnInt (\x -> if x == 1 then 1 else 0) TagBool
            OpConditionLogic -> emitUnInt (\x -> if x == 3 || x == 7 then 1 else 0) TagBool
            OpCondition -> case lookupType s of
                TyBool -> emitUnInt (\x -> if x /= 0 then 1 else 0) TagBool
                TyBit -> emitUnInt (\x -> if x == 1 then 1 else 0) TagBool
                TyLogic -> emitUnInt (\x -> if x == 3 || x == 7 then 1 else 0) TagBool
                _ -> emit2 resIdx next s d $ \rs rd mem -> do
                    condTrue <- isConditionTrueIO mem rs
                    unsafeWriteArray (mpInts mem) rd (if condTrue then 1 else 0)
                    unsafeWriteArray (mpTags mem) rd TagBool
            OpReduceAnd -> emit2 resIdx next s d $ \rs rd mem ->
                readMemPool mem rs >>= writeMemPool mem rd . reduceAndValue
            OpReduceOr -> emit2 resIdx next s d $ \rs rd mem ->
                readMemPool mem rs >>= writeMemPool mem rd . reduceOrValue
            OpReduceXor -> emit2 resIdx next s d $ \rs rd mem ->
                readMemPool mem rs >>= writeMemPool mem rd . reduceXorValue
            OpReduceAndBitVec ->
                emitBitVecReduce
                    resIdx
                    next
                    s
                    d
                    (\bs -> if BS.null bs || BS.all (== 1) bs then 1 else 0)
            OpReduceOrBitVec ->
                emitBitVecReduce resIdx next s d (\bs -> if BS.any (== 1) bs then 1 else 0)
            OpReduceXorBitVec ->
                emitBitVecReduce
                    resIdx
                    next
                    s
                    d
                    (\bs -> if BS.count 1 bs `rem` 2 /= 0 then 1 else 0)
            OpReduceAndLogicVec -> emitLogicVecReduce resIdx next s d 3 andLogicWord8
            OpReduceOrLogicVec -> emitLogicVecReduce resIdx next s d 2 orLogicWord8
            OpReduceXorLogicVec -> emitLogicVecReduce resIdx next s d 2 xorLogicWord8

{-# SPECIALIZE compilePureSubprogCall
    :: (MemIndex -> SlotRef)
    -> Step
    -> Subprogram
    -> MemIndex
    -> CombStep
    -> [MemIndex]
    -> MemIndex
    -> Step
    #-}
{-# SPECIALIZE compilePureSubprogCall
    :: (MemIndex -> SlotRef)
    -> CombStep
    -> Subprogram
    -> MemIndex
    -> CombStep
    -> [MemIndex]
    -> MemIndex
    -> CombStep
    #-}
-- | Compile a call to a pure non-recursive subprogram into a 'StepTarget' continuation.
compilePureSubprogCall
    :: StepTarget step
    => (MemIndex -> SlotRef)
    -> step
    -> Subprogram
    -> MemIndex
    -> CombStep
    -> [MemIndex]
    -> MemIndex
    -> step
compilePureSubprogCall resIdx !next targetSub !fBase !cStep actuals !retDest =
    let !retIdx = subReturnIdx targetSub
        !retCount = max 1 (subReturnCount targetSub)
        !hasRet = retIdx /= 0
        !retPhys = fBase + abs retIdx - 1
        copyRet mem rd =
            when hasRet $
                forM_ [0 .. retCount - 1] $ \i ->
                    copySlotIO mem (retPhys + i) (rd + i)
        outParamOffsets =
            [ idx
            | (idx, info) <- zip [0 ..] (subParamInfos targetSub)
            , not (piIsSignal info)
            , piMode info `elem` [ParamOut, ParamInOut]
            ]
     in case (outParamOffsets, hasRet, actuals) of
            ([], True, []) ->
                emit1 resIdx next retDest $ \rd mem -> do
                    runCombStep cStep mem
                    copyRet mem rd
            ([], True, [a0]) ->
                let !f0 = fBase
                 in emit2 resIdx next a0 retDest $ \r0 rd mem -> do
                        copySlotIO mem r0 f0
                        runCombStep cStep mem
                        copyRet mem rd
            ([], True, [a0, a1]) ->
                let !f0 = fBase
                    !f1 = fBase + 1
                 in emit3 resIdx next a0 a1 retDest $ \r0 r1 rd mem -> do
                        copySlotIO mem r0 f0
                        copySlotIO mem r1 f1
                        runCombStep cStep mem
                        copyRet mem rd
            ([], True, [a0, a1, a2]) ->
                let !f0 = fBase
                    !f1 = fBase + 1
                    !f2 = fBase + 2
                 in emit4 resIdx next a0 a1 a2 retDest $ \r0 r1 r2 rd mem -> do
                        copySlotIO mem r0 f0
                        copySlotIO mem r1 f1
                        copySlotIO mem r2 f2
                        runCombStep cStep mem
                        copyRet mem rd
            ([], True, [a0, a1, a2, a3]) ->
                let !f0 = fBase
                    !f1 = fBase + 1
                    !f2 = fBase + 2
                    !f3 = fBase + 3
                 in emit5 resIdx next a0 a1 a2 a3 retDest $ \r0 r1 r2 r3 rd mem -> do
                        copySlotIO mem r0 f0
                        copySlotIO mem r1 f1
                        copySlotIO mem r2 f2
                        copySlotIO mem r3 f3
                        runCombStep cStep mem
                        copyRet mem rd
            _ ->
                let !safeDest = if hasRet then retDest else 0
                    copyArg mem !idx !rAct = copySlotIO mem rAct (fBase + idx)
                    copyOut mem !rActs !idx
                        | (rAct : _) <- drop idx rActs = copySlotIO mem (fBase + idx) rAct
                        | otherwise = return ()
                 in emitList resIdx next actuals safeDest $ \rActs rd mem -> do
                        zipWithM_ (copyArg mem) [0 ..] rActs
                        runCombStep cStep mem
                        forM_ outParamOffsets (copyOut mem rActs)
                        copyRet mem rd

-- | Monomorphic 'Step' entry point for binary operations.
compileBinOpStep
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> BinOpKind
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Step
compileBinOpStep = compileBinOp

-- | Monomorphic 'CombStep' entry point for binary operations.
compileBinOpComb
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> BinOpKind
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> CombStep
compileBinOpComb = compileBinOp

-- | Monomorphic 'Step' entry point for unary operations.
compileUnOpStep
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> UnOpKind
    -> MemIndex
    -> MemIndex
    -> Step
compileUnOpStep = compileUnOp

-- | Monomorphic 'CombStep' entry point for unary operations.
compileUnOpComb
    :: (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> UnOpKind
    -> MemIndex
    -> MemIndex
    -> CombStep
compileUnOpComb = compileUnOp

-- | Monomorphic 'Step' entry point for pure subprogram calls.
compilePureSubprogCallStep
    :: (MemIndex -> SlotRef)
    -> Step
    -> Subprogram
    -> MemIndex
    -> CombStep
    -> [MemIndex]
    -> MemIndex
    -> Step
compilePureSubprogCallStep = compilePureSubprogCall

-- | Monomorphic 'CombStep' entry point for pure subprogram calls.
compilePureSubprogCallComb
    :: (MemIndex -> SlotRef)
    -> CombStep
    -> Subprogram
    -> MemIndex
    -> CombStep
    -> [MemIndex]
    -> MemIndex
    -> CombStep
compilePureSubprogCallComb = compilePureSubprogCall
