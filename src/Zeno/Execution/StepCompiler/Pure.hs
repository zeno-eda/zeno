{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.Pure
-- Description : Top-level pure instruction dispatchers for 'Step' and 'CombStep'.
module Zeno.Execution.StepCompiler.Pure
    ( compilePureStep
    , compilePureComb
    , compilePureSubprogCallStep
    , compilePureSubprogCallComb
    )
where

import Zeno.Elaboration.IR
import Zeno.Execution.LoweredDesign (SlotRef (..))
import Zeno.Execution.StepCompiler.PureArith
import Zeno.Execution.StepCompiler.PureMem
import Zeno.Execution.StepCompiler.PureVec
import Zeno.Execution.Types
import Zeno.Lowering.Vector (VecLayout)

{-# INLINE dispatchPure #-}
dispatchPure
    :: (BinOpKind -> MemIndex -> MemIndex -> MemIndex -> step)
    -> (UnOpKind -> MemIndex -> MemIndex -> step)
    -> (Instr -> step)
    -> Instr
    -> step
dispatchPure binFn unFn restFn inst = case inst of
    BinOp op s1 s2 d -> binFn op s1 s2 d
    UnOp op s d -> unFn op s d
    _ -> restFn inst

-- | Compile any pure instruction into a sequential 'Step' continuation.
compilePureStep
    :: VecLayout
    -> (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> Step
    -> Step
    -> Instr
    -> Step
compilePureStep !vl resSlot lookupType !next fallback inst =
    dispatchPure
        (compileBinOpStep resSlot lookupType next)
        (compileUnOpStep resSlot lookupType next)
        ( \i ->
            compilePureMemStep
                resSlot
                lookupType
                next
                (compilePureVecStep vl resSlot next fallback i)
                i
        )
        inst

-- | Compile any pure instruction into a combinatorial 'CombStep' continuation.
compilePureComb
    :: VecLayout
    -> (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> CombStep
    -> Instr
    -> CombStep
compilePureComb !vl resSlot lookupType !next fallback inst =
    dispatchPure
        (compileBinOpComb resSlot lookupType next)
        (compileUnOpComb resSlot lookupType next)
        ( \i ->
            compilePureMemComb
                resSlot
                lookupType
                next
                (compilePureVecComb vl resSlot next fallback i)
                i
        )
        inst
