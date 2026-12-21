{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Lowering.Design
-- Description : Pure backend-neutral handoff IR and structural lowering analyses
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines 'LoweredDesign', the pure, closure-free backend handoff
-- representation produced from elaborated VHDL/VHDL-AMS IR and consumed
-- uniformly by execution backends (the reference Haskell VM backend, as well
-- as C and WasmGC code generators).
--
-- == Runtime ABI Contract for Backends
--
-- A backend targeting Haskell VM, C, or WasmGC must supply implementations for:
--
-- 1. __Static Linear Memory & Init:__ Indexed registers
--    @[0 .. 'ldTotalMemSize' - 1]@ classified statically by 'RegTypeMap',
--    'RegWidthMap', and 'SlotRef'. Initial scalar\/composite values are
--    provided declaratively in 'ldInitValues', followed by optional sequential
--    startup instructions in 'ldInitProcess'. Slots in
--    @['ldStaticMemSize' .. 'ldTotalMemSize' - 1]@ hold dedicated non-recursive
--    pure subprogram scratch frames.
-- 2. __GC Heap:__ Reference-counted or GC-managed objects indexed by 'HeapRef'
--    (@0@ = @null@) backing 'AllocGC', 'LoadGCElem', 'StoreGCElem',
--    'LoadGCField', 'StoreGCField', and 'FreeGC'.
-- 3. __Host Call Boundary:__ External runtime callbacks for every host-boundary
--    instruction classified by 'isHostCallInstr' (@assert@, @report@,
--    @std.textio@, @std.env@, @std.reflection@).
-- 4. __Digital Event Loop & Signal Resolution:__ Topological 'LoweredCombDAG'
--    evaluation, 'ClockGatingInfo' guard\/rising-edge masks, static\/dynamic
--    'SignalFanout' wakeups, 'ResolveKind' resolution, and FST\/wave tracing.
-- 5. __VHDL-AMS Solver ('LoweredAMS'):__ Residual evaluation over
--    'lamsFusedInsts', differential\/algebraic Newton solving, trapezoidal
--    transient integration, threshold crossings ('lamsAboveTriples'),
--    breakpoints, slew\/ramp\/delay\/limit attributes, and normalized ZTF filters.
module Zeno.Lowering.Design
    ( -- * Register Metadata, Op Specialization & Slot Classification
      TypeTag (..)
    , RegTypeMap
    , RegWidthMap
    , inferTypes
    , inferRegMeta
    , specializeOps
    , SlotRef (..)
    , classifySlot
    , isStaticSlot
    , unwrapStaticSlot

      -- * Pure Closure-Free Backend CFG Types
    , LoweredProcess (..)
    , ParamPassKind (..)
    , ParamSlotSpec (..)
    , LoweredSubprogram (..)
    , LoweredCombNode (..)
    , LoweredCombDAG (..)

      -- * Pure Subprogram Static Analysis
    , PureSubprogAnalysis (..)
    , analyzePureSubprograms
    , lookupPureAnalysis
    , isPureAnalysisTarget

      -- * Lowered VHDL-AMS Program Descriptors
    , LoweredZtf (..)
    , LoweredAMS (..)
    , emptyLoweredAMS
    , buildLoweredAMS

      -- * Backend-Neutral Lowered Design Interface & Validation
    , LowerConfig (..)
    , defaultLowerConfig
    , VecSlotInfo (..)
    , VecArraySlotInfo (..)
    , VecLayout (..)
    , emptyVecLayout
    , LoweredDesign (..)
    , findSourceRegisterLowered
    , buildSignalFanout
    , computeTrackedSignals
    , buildLoweredDesign
    , buildLoweredDesignFromParts
    , buildLoweredDesignIO
    , validateLoweredDesign
    )
where

-- Standard Libraries
import Control.Applicative (liftA2, (<|>))
import Data.Array (Array, bounds, elems, listArray, (!))
-- External Libraries
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( AcSourceDesc (..)
    , BBTerminator (..)
    , BasicBlock (..)
    , BinOpKind (..)
    , BranchInfo (..)
    , CallTarget (..)
    , CastKind (..)
    , ClockGatingInfo (..)
    , ClockGuard (..)
    , CombNodeG (..)
    , CombinatorialDAGG (..)
    , ElabAMSData (..)
    , ElaboratedDesign (..)
    , FileInfoMap
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , ForeignTypeDesc (..)
    , HierarchicalName
    , IRProcess
    , IRSubprogram
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ParamInfo (..)
    , ParamMode (..)
    , PotentialMap
    , ProcessG (..)
    , ProcessID
    , ProcessState (..)
    , RampDesc (..)
    , RegTypeMap
    , RegWidthMap
    , SignalDriverMap
    , SignalFanout (..)
    , SlewDesc (..)
    , StepLimitDesc (..)
    , SubprogId (..)
    , SubprogramG (..)
    , TraceMap
    , TraceSignal (..)
    , TypeTag (..)
    , UnOpKind (..)
    , Value (..)
    , VectorOp (..)
    , ZtfDescriptor (..)
    , analyzeClockGuards
    , buildCombinatorialDAGWithSubprogs
    , collectInstsRegs
    , getDef
    , getUses
    , isHostCallInstr
    , lowerProcessBlocks
    , lowerSubprogramBlocks
    , renameInstr
    , renameUses
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , collectConstIntsWith
    , collectImmutableGlobalInts
    , collectStreamRegUses
    , emptyVecLayout
    , lowerDesignVectors
    , remapPureReg
    , validateVecLayout
    )

-- | Infer static register 'TypeTag' assignments for a list of IR instructions.
inferTypes :: [Instr] -> RegTypeMap
inferTypes = fst . inferRegMeta IM.empty IM.empty

-- | Infer static register 'TypeTag' and bit-width metadata from seed maps.
-- | Run fixed-point type and bitwidth propagation assuming empty non-logic enum set.
inferRegMeta :: RegTypeMap -> RegWidthMap -> [Instr] -> (RegTypeMap, RegWidthMap)
inferRegMeta = inferRegMetaWith IS.empty

-- | Run fixed-point type and bitwidth propagation with a set of known
-- non-@std_ulogic@ enum registers ('IntToEnum' or out-of-range 'VEnum').
inferRegMetaWith
    :: IS.IntSet
    -> RegTypeMap
    -> RegWidthMap
    -> [Instr]
    -> (RegTypeMap, RegWidthMap)
inferRegMetaWith nonLogic = inferRegMetaWithEnums nonLogic nonLogic

-- | Run fixed-point type and bitwidth propagation with separate non-logic (@> 8@)
-- and non-bit (@> 1@) enum register exclusion sets.
inferRegMetaWithEnums
    :: IS.IntSet
    -> IS.IntSet
    -> RegTypeMap
    -> RegWidthMap
    -> [Instr]
    -> (RegTypeMap, RegWidthMap)
inferRegMetaWithEnums nonLogic nonBit initTypes initWidths insts =
    go (3 :: Int) initTypes initWidths
    where
        go 0 m w = (m, w)
        go limit m w
            | m' == m && w' == w = (m, w)
            | otherwise = go (limit - 1) m' w'
            where
                (m', w') = foldl' propagatePair (m, w) insts

        mergeTag !r !prev !next
            | prev == next = prev
            | prev == TyGeneric || next == TyGeneric = TyGeneric
            | (prev == TyLogic && next == TyEnum || prev == TyEnum && next == TyLogic)
                && not (IS.member r nonLogic) =
                TyLogic
            | (prev == TyBit && next == TyEnum || prev == TyEnum && next == TyBit)
                && not (IS.member r nonBit) =
                TyBit
            | otherwise = TyGeneric

        insertT !r !tg = IM.insertWith (\new old -> mergeTag r old new) r tg

        propagatePair (!m, !w) inst = (propagate m inst, propagateWidth w inst)

        propagateWidth w inst = case inst of
            LoadConst val d -> maybe w (\bw -> IM.insert d bw w) (valWidth val)
            Move s d -> propW1 s d w
            BinOp op s1 s2 d | isWidthPreservingBinOp op -> propW2 s1 s2 d w
            UnOp op s d -> case op of
                OpNotBool -> IM.insert d 1 w
                OpNotBit -> IM.insert d 1 w
                OpNotLogic -> IM.insert d 1 w
                OpNotBitVec -> propW1 s d w
                OpNotLogicVec -> propW1 s d w
                OpReduceAndBitVec -> IM.insert d 1 w
                OpReduceOrBitVec -> IM.insert d 1 w
                OpReduceXorBitVec -> IM.insert d 1 w
                OpReduceAndLogicVec -> IM.insert d 1 w
                OpReduceOrLogicVec -> IM.insert d 1 w
                OpReduceXorLogicVec -> IM.insert d 1 w
                OpCondition -> IM.insert d 1 w
                OpConditionBit -> IM.insert d 1 w
                OpConditionLogic -> IM.insert d 1 w
                _ -> w
            LoadLastValue s d -> propW1 s d w
            LoadDrivingValue s d -> propW1 s d w
            LoadSlice _ sIdx eIdx _ _ _ d
                | Just sv <- IM.lookup sIdx initConst
                , Just ev <- IM.lookup eIdx initConst ->
                    IM.insert d (abs (sv - ev) + 1) w
                | otherwise -> w
            ScheduleAssign s tgt _ | tgt >= 0 -> propW1 s tgt w
            _ -> w

        initConst = IM.fromList [(d, x) | LoadConst (VInt x) d <- insts]

        valWidth val = case val of
            VInt _ -> Just 64
            VTime _ -> Just 64
            VReal _ -> Just 64
            VBool _ -> Just 1
            VBit _ -> Just 1
            VLogic _ -> Just 1
            VBitVector bs -> Just (BS.length bs)
            VLogicVector bs -> Just (BS.length bs)
            _ -> Nothing

        isWidthPreservingBinOp op = case op of
            OpAndBool -> True
            OpOrBool -> True
            OpXorBool -> True
            OpAndBitVec -> True
            OpOrBitVec -> True
            OpXorBitVec -> True
            OpSllBitVec -> True
            OpSrlBitVec -> True
            OpSlaBitVec -> True
            OpSraBitVec -> True
            OpRolBitVec -> True
            OpRorBitVec -> True
            OpAndLogicVec -> True
            OpOrLogicVec -> True
            OpXorLogicVec -> True
            OpSllLogicVec -> True
            OpSrlLogicVec -> True
            OpSlaLogicVec -> True
            OpSraLogicVec -> True
            OpRolLogicVec -> True
            OpRorLogicVec -> True
            OpAnd -> True
            OpOr -> True
            OpXor -> True
            _ -> False

        propW1 s d w
            | Just bw <- IM.lookup s w = IM.insert d bw w
            | otherwise = w

        propW2 s1 s2 d w
            | Just bw <- IM.lookup s1 w <|> IM.lookup s2 w = IM.insert d bw w
            | otherwise = w

        propagate m inst = case inst of
            AllocGC _ _ d -> insertT d TyHeapRef m
            LoadConst val dest -> insertT dest (valToTag val) m
            Move src dest -> propagateUnary src dest m
            ScheduleAssign src tgt _ | tgt >= 0 -> propagateUnary src tgt m
            BinOp op s1 s2 d -> case op of
                OpAdd -> propagateBinary s1 s2 d m
                OpSub -> propagateBinary s1 s2 d m
                OpMul -> propagateBinary s1 s2 d m
                OpDiv -> propagateBinary s1 s2 d m
                OpAnd -> propagateBinary s1 s2 d m
                OpOr -> propagateBinary s1 s2 d m
                OpXor -> propagateBinary s1 s2 d m
                OpEq -> IM.insert d TyBool m
                OpNeq -> IM.insert d TyBool m
                OpLt -> IM.insert d TyBool m
                OpLte -> IM.insert d TyBool m
                OpGt -> IM.insert d TyBool m
                OpGte -> IM.insert d TyBool m
                OpAddInt -> IM.insert d TyInt m
                OpSubInt -> IM.insert d TyInt m
                OpMulInt -> IM.insert d TyInt m
                OpDivInt -> IM.insert d TyInt m
                OpModInt -> IM.insert d TyInt m
                OpRemInt -> IM.insert d TyInt m
                OpPowInt -> IM.insert d TyInt m
                OpDivTime -> IM.insert d TyInt m
                OpAddReal -> IM.insert d TyReal m
                OpSubReal -> IM.insert d TyReal m
                OpMulReal -> IM.insert d TyReal m
                OpDivReal -> IM.insert d TyReal m
                OpPowReal -> IM.insert d TyReal m
                OpPowRealInt -> IM.insert d TyReal m
                OpModReal -> IM.insert d TyReal m
                OpAddTime -> IM.insert d TyTime m
                OpSubTime -> IM.insert d TyTime m
                OpMulTimeInt -> IM.insert d TyTime m
                OpMulIntTime -> IM.insert d TyTime m
                OpMulTimeReal -> IM.insert d TyTime m
                OpMulRealTime -> IM.insert d TyTime m
                OpDivTimeInt -> IM.insert d TyTime m
                OpDivTimeReal -> IM.insert d TyTime m
                OpAndBool -> IM.insert d TyBool m
                OpOrBool -> IM.insert d TyBool m
                OpXorBool -> IM.insert d TyBool m
                OpAndBit -> IM.insert d TyBit m
                OpOrBit -> IM.insert d TyBit m
                OpXorBit -> IM.insert d TyBit m
                OpAndLogic -> IM.insert d TyLogic m
                OpOrLogic -> IM.insert d TyLogic m
                OpXorLogic -> IM.insert d TyLogic m
                OpAndBitVec -> IM.insert d TyBitVector m
                OpOrBitVec -> IM.insert d TyBitVector m
                OpXorBitVec -> IM.insert d TyBitVector m
                OpSllBitVec -> IM.insert d TyBitVector m
                OpSrlBitVec -> IM.insert d TyBitVector m
                OpSlaBitVec -> IM.insert d TyBitVector m
                OpSraBitVec -> IM.insert d TyBitVector m
                OpRolBitVec -> IM.insert d TyBitVector m
                OpRorBitVec -> IM.insert d TyBitVector m
                OpAndLogicVec -> IM.insert d TyLogicVector m
                OpOrLogicVec -> IM.insert d TyLogicVector m
                OpXorLogicVec -> IM.insert d TyLogicVector m
                OpSllLogicVec -> IM.insert d TyLogicVector m
                OpSrlLogicVec -> IM.insert d TyLogicVector m
                OpSlaLogicVec -> IM.insert d TyLogicVector m
                OpSraLogicVec -> IM.insert d TyLogicVector m
                OpRolLogicVec -> IM.insert d TyLogicVector m
                OpRorLogicVec -> IM.insert d TyLogicVector m
                OpEqInt -> IM.insert d TyBool m
                OpNeqInt -> IM.insert d TyBool m
                OpLtInt -> IM.insert d TyBool m
                OpLteInt -> IM.insert d TyBool m
                OpGtInt -> IM.insert d TyBool m
                OpGteInt -> IM.insert d TyBool m
                OpEqReal -> IM.insert d TyBool m
                OpNeqReal -> IM.insert d TyBool m
                OpLtReal -> IM.insert d TyBool m
                OpLteReal -> IM.insert d TyBool m
                OpGtReal -> IM.insert d TyBool m
                OpGteReal -> IM.insert d TyBool m
                OpEqTime -> IM.insert d TyBool m
                OpNeqTime -> IM.insert d TyBool m
                OpLtTime -> IM.insert d TyBool m
                OpLteTime -> IM.insert d TyBool m
                OpGtTime -> IM.insert d TyBool m
                OpGteTime -> IM.insert d TyBool m
                OpEqBit -> IM.insert d TyBool m
                OpNeqBit -> IM.insert d TyBool m
                OpLtBit -> IM.insert d TyBool m
                OpLteBit -> IM.insert d TyBool m
                OpGtBit -> IM.insert d TyBool m
                OpGteBit -> IM.insert d TyBool m
                OpEqLogic -> IM.insert d TyBool m
                OpNeqLogic -> IM.insert d TyBool m
                OpLtLogic -> IM.insert d TyBool m
                OpLteLogic -> IM.insert d TyBool m
                OpGtLogic -> IM.insert d TyBool m
                OpGteLogic -> IM.insert d TyBool m
                OpEqBool -> IM.insert d TyBool m
                OpNeqBool -> IM.insert d TyBool m
                OpEqBitVec -> IM.insert d TyBool m
                OpNeqBitVec -> IM.insert d TyBool m
                OpLtBitVec -> IM.insert d TyBool m
                OpLteBitVec -> IM.insert d TyBool m
                OpGtBitVec -> IM.insert d TyBool m
                OpGteBitVec -> IM.insert d TyBool m
                OpEqLogicVec -> IM.insert d TyBool m
                OpNeqLogicVec -> IM.insert d TyBool m
                OpLtLogicVec -> IM.insert d TyBool m
                OpLteLogicVec -> IM.insert d TyBool m
                OpGtLogicVec -> IM.insert d TyBool m
                OpGteLogicVec -> IM.insert d TyBool m
                OpConcatString -> insertT d TyString m
                OpConcatBitVec -> insertT d TyBitVector m
                OpConcatLogicVec -> insertT d TyLogicVector m
                OpMatchEqBit -> insertT d TyBit m
                OpMatchNeqBit -> insertT d TyBit m
                OpMatchEqBitVec -> insertT d TyBit m
                OpMatchNeqBitVec -> insertT d TyBit m
                OpMatchEqLogic -> insertT d TyLogic m
                OpMatchNeqLogic -> insertT d TyLogic m
                OpMatchEqLogicVec -> insertT d TyLogic m
                OpMatchNeqLogicVec -> insertT d TyLogic m
                OpMatchLtLogic -> insertT d TyLogic m
                OpMatchLteLogic -> insertT d TyLogic m
                OpMatchGtLogic -> insertT d TyLogic m
                OpMatchGteLogic -> insertT d TyLogic m
                OpMatchLtLogicVec -> insertT d TyLogic m
                OpMatchLteLogicVec -> insertT d TyLogic m
                OpMatchGtLogicVec -> insertT d TyLogic m
                OpMatchGteLogicVec -> insertT d TyLogic m
                _ -> m
            UnOp op s d -> case op of
                OpAbs -> propagateUnary s d m
                OpNeg -> propagateUnary s d m
                OpNot -> propagateUnary s d m
                OpCondition -> IM.insert d TyBool m
                OpReduceAnd -> IM.insert d TyGeneric m
                OpReduceOr -> IM.insert d TyGeneric m
                OpReduceXor -> IM.insert d TyGeneric m
                OpAbsInt -> IM.insert d TyInt m
                OpNegInt -> IM.insert d TyInt m
                OpAbsReal -> IM.insert d TyReal m
                OpNegReal -> IM.insert d TyReal m
                OpAbsTime -> IM.insert d TyTime m
                OpNegTime -> IM.insert d TyTime m
                OpNotBool -> IM.insert d TyBool m
                OpNotBit -> IM.insert d TyBit m
                OpNotLogic -> IM.insert d TyLogic m
                OpNotBitVec -> IM.insert d TyBitVector m
                OpNotLogicVec -> IM.insert d TyLogicVector m
                OpReduceAndBitVec -> IM.insert d TyBit m
                OpReduceOrBitVec -> IM.insert d TyBit m
                OpReduceXorBitVec -> IM.insert d TyBit m
                OpReduceAndLogicVec -> IM.insert d TyLogic m
                OpReduceOrLogicVec -> IM.insert d TyLogic m
                OpReduceXorLogicVec -> IM.insert d TyLogic m
                OpConditionBit -> IM.insert d TyBool m
                OpConditionLogic -> IM.insert d TyBool m
            Call (NativeIntrinsic intrin) acts d ->
                case intrin of
                    IntrinNow -> IM.insert d TyTime m
                    IntrinMath1 _ -> IM.insert d TyReal m
                    IntrinMath2 _ -> IM.insert d TyReal m
                    IntrinMinMax _ ->
                        case acts of
                            (s : _) | Just t <- IM.lookup s m -> IM.insert d t m
                            _ -> m
                    IntrinUniform ->
                        case acts of
                            [s1, s2, x] ->
                                IM.insert x TyReal (IM.insert s2 TyInt (IM.insert s1 TyInt m))
                            _ -> m
                    IntrinVectorPkg vop -> case vop of
                        VecToInteger _ -> IM.insert d TyInt m
                        VecEq _ -> IM.insert d TyBool m
                        VecNeq _ -> IM.insert d TyBool m
                        VecLt _ -> IM.insert d TyBool m
                        VecLte _ -> IM.insert d TyBool m
                        VecGt _ -> IM.insert d TyBool m
                        VecGte _ -> IM.insert d TyBool m
                        VecAdd _ isBit -> vecTag isBit d m
                        VecSub _ isBit -> vecTag isBit d m
                        VecMul _ isBit _ -> vecTag isBit d m
                        VecDiv _ isBit -> vecTag isBit d m
                        VecRem _ isBit -> vecTag isBit d m
                        VecMod _ isBit -> vecTag isBit d m
                        VecToUnsigned isBit -> vecTag isBit d m
                        VecToSigned isBit -> vecTag isBit d m
                        VecResize _ isBit -> vecTag isBit d m
                        VecShiftLeft _ isBit -> vecTag isBit d m
                        VecShiftRight _ isBit -> vecTag isBit d m
                        VecRotLeft _ isBit -> vecTag isBit d m
                        VecRotRight _ isBit -> vecTag isBit d m
                        VecIsX -> IM.insert d TyBool m
                        VecToHString -> IM.insert d TyString m
                    IntrinForeign fSpec ->
                        let m1 = case fcRet fSpec of
                                Just FtInt -> IM.insert d TyInt m
                                Just FtReal -> IM.insert d TyReal m
                                Just (FtScalarEnum _) -> IM.insert d TyEnum m
                                _ -> m
                            addOutParam acc (fa, act)
                                | faMode fa == ParamIn = acc
                                | otherwise = case faType fa of
                                    FtInt -> IM.insert act TyInt acc
                                    FtReal -> IM.insert act TyReal acc
                                    FtScalarEnum _ -> IM.insert act TyEnum acc
                                    _ -> acc
                         in foldl' addOutParam m1 (zip (fcArgs fSpec) acts)
                    _ -> m
            LoadArray base _ _ _ d ->
                case IM.lookup base m of
                    Just TyLogicVector -> insertT d TyLogic m
                    Just TyBitVector -> insertT d TyBit m
                    Just TyString -> insertT d TyEnum m
                    _ -> m
            LoadSlice base _ _ _ _ _ d ->
                case IM.lookup base m of
                    Just t -> insertT d t m
                    Nothing -> m
            LoadArrayAttr _ _ _ d -> insertT d TyInt m
            LoadEvent _ d -> insertT d TyBool m
            LoadActive _ d -> insertT d TyBool m
            LoadLastValue s d -> propagateUnary s d m
            LoadLastEvent _ d -> insertT d TyTime m
            LoadLastActive _ d -> insertT d TyTime m
            LoadTransaction _ d -> insertT d TyInt m
            LoadQuiet _ _ d -> insertT d TyBool m
            LoadStable _ _ d -> insertT d TyBool m
            LoadDriving _ d -> insertT d TyBool m
            LoadDrivingValue s d -> propagateUnary s d m
            Equ _ _ d -> IM.insert d TyReal m
            Dot s d -> IM.insert d TyReal (IM.insert s TyReal m)
            Integ s d -> IM.insert d TyReal (IM.insert s TyReal m)
            Delayed _ _ d -> IM.insert d TyReal m
            Slew _ _ d -> IM.insert d TyReal m
            Laplace _ _ d -> IM.insert d TyReal m
            ZTransform _ _ d -> IM.insert d TyReal m
            Above _ _ d -> IM.insert d TyBool m
            EnumToInt _ d -> IM.insert d TyInt m
            IntToEnum _ d -> IM.insert d TyEnum m
            Cast CastToInt _ d -> IM.insert d TyInt m
            Cast CastToReal _ d -> IM.insert d TyReal m
            Cast CastToTime _ d -> IM.insert d TyTime m
            _ -> m

        vecTag isBit d m =
            IM.insert d (if isBit then TyBitVector else TyLogicVector) m

        valToTag val = case val of
            VInt _ -> TyInt
            VBool _ -> TyBool
            VReal _ -> TyReal
            VEnum _ -> TyEnum
            VTime _ -> TyTime
            VBit _ -> TyBit
            VLogic _ -> TyLogic
            VBitVector _ -> TyBitVector
            VLogicVector _ -> TyLogicVector
            VHeapRef _ -> TyHeapRef
            VRecordVal _ -> TyRecord
            VArray _ -> TyArray
            VString _ -> TyString
            VFile _ -> TyFile
            _ -> TyGeneric

        propagateUnary s d m
            | Just t <- IM.lookup s m = insertT d t m
            | otherwise = m

        propagateBinary s1 s2 d m
            | Just t <- IM.lookup s1 m <|> IM.lookup s2 m = insertT d t m
            | otherwise = m

-- | Specialize untyped 'BinOpKind' and 'UnOpKind' instructions using static 'RegTypeMap'.
specializeOps :: RegTypeMap -> Instr -> Instr
specializeOps = specializeOpsWith IS.empty

-- | Specialize untyped 'BinOpKind' and 'UnOpKind' instructions using static 'RegTypeMap'
-- and a set of non-@std_ulogic@ enum registers.
specializeOpsWith :: IS.IntSet -> RegTypeMap -> Instr -> Instr
specializeOpsWith nonLogic = specializeOpsWithEnums nonLogic nonLogic

-- | Specialize untyped 'BinOpKind' and 'UnOpKind' instructions using static 'RegTypeMap'
-- together with non-@std_ulogic@ (@> 8@) and non-@bit@ (@> 1@) enum sets.
specializeOpsWithEnums :: IS.IntSet -> IS.IntSet -> RegTypeMap -> Instr -> Instr
specializeOpsWithEnums nonLogic nonBit typeMap = \case
    BinOp op s1 s2 d -> BinOp (specBin op s1 s2 (tagOf s1) (tagOf s2)) s1 s2 d
    UnOp op s d -> UnOp (specUn op s (tagOf s)) s d
    other -> other
    where
        tagOf r = IM.findWithDefault TyGeneric r typeMap
        isSafeLogicEnum r = not (IS.member r nonLogic)
        isSafeBitEnum r = not (IS.member r nonBit)

        specBin op s1 s2 t1 t2 = case op of
            OpAdd -> case (t1, t2) of
                (TyInt, TyInt) -> OpAddInt
                (TyReal, TyReal) -> OpAddReal
                (TyTime, TyTime) -> OpAddTime
                _ -> op
            OpSub -> case (t1, t2) of
                (TyInt, TyInt) -> OpSubInt
                (TyReal, TyReal) -> OpSubReal
                (TyTime, TyTime) -> OpSubTime
                _ -> op
            OpMul -> case (t1, t2) of
                (TyInt, TyInt) -> OpMulInt
                (TyReal, TyReal) -> OpMulReal
                (TyTime, TyInt) -> OpMulTimeInt
                (TyInt, TyTime) -> OpMulIntTime
                (TyTime, TyReal) -> OpMulTimeReal
                (TyReal, TyTime) -> OpMulRealTime
                _ -> op
            OpDiv -> case (t1, t2) of
                (TyInt, TyInt) -> OpDivInt
                (TyReal, TyReal) -> OpDivReal
                (TyTime, TyInt) -> OpDivTimeInt
                (TyTime, TyTime) -> OpDivTime
                (TyTime, TyReal) -> OpDivTimeReal
                _ -> op
            OpMod -> case (t1, t2) of
                (TyInt, TyInt) -> OpModInt
                (TyReal, TyReal) -> OpModReal
                _ -> op
            OpRem -> case (t1, t2) of
                (TyInt, TyInt) -> OpRemInt
                _ -> op
            OpPow -> case (t1, t2) of
                (TyInt, TyInt) -> OpPowInt
                (TyReal, TyReal) -> OpPowReal
                (TyReal, TyInt) -> OpPowRealInt
                _ -> op
            OpConcat -> case (t1, t2) of
                (TyString, TyString) -> OpConcatString
                (TyBitVector, TyBitVector) -> OpConcatBitVec
                (TyLogicVector, TyLogicVector) -> OpConcatLogicVec
                _ -> op
            OpSll -> case t1 of
                TyBitVector -> OpSllBitVec
                TyLogicVector -> OpSllLogicVec
                _ -> op
            OpSrl -> case t1 of
                TyBitVector -> OpSrlBitVec
                TyLogicVector -> OpSrlLogicVec
                _ -> op
            OpSla -> case t1 of
                TyBitVector -> OpSlaBitVec
                TyLogicVector -> OpSlaLogicVec
                _ -> op
            OpSra -> case t1 of
                TyBitVector -> OpSraBitVec
                TyLogicVector -> OpSraLogicVec
                _ -> op
            OpRol -> case t1 of
                TyBitVector -> OpRolBitVec
                TyLogicVector -> OpRolLogicVec
                _ -> op
            OpRor -> case t1 of
                TyBitVector -> OpRorBitVec
                TyLogicVector -> OpRorLogicVec
                _ -> op
            OpAnd -> case (t1, t2) of
                (TyBool, TyBool) -> OpAndBool
                (TyBit, TyBit) -> OpAndBit
                (TyLogic, TyLogic) -> OpAndLogic
                (TyBitVector, TyBitVector) -> OpAndBitVec
                (TyLogicVector, TyLogicVector) -> OpAndLogicVec
                _ -> op
            OpOr -> case (t1, t2) of
                (TyBool, TyBool) -> OpOrBool
                (TyBit, TyBit) -> OpOrBit
                (TyLogic, TyLogic) -> OpOrLogic
                (TyBitVector, TyBitVector) -> OpOrBitVec
                (TyLogicVector, TyLogicVector) -> OpOrLogicVec
                _ -> op
            OpXor -> case (t1, t2) of
                (TyBool, TyBool) -> OpXorBool
                (TyBit, TyBit) -> OpXorBit
                (TyLogic, TyLogic) -> OpXorLogic
                (TyBitVector, TyBitVector) -> OpXorBitVec
                (TyLogicVector, TyLogicVector) -> OpXorLogicVec
                _ -> op
            OpEq -> case (t1, t2) of
                (TyInt, TyInt) -> OpEqInt
                (TyReal, TyReal) -> OpEqReal
                (TyTime, TyTime) -> OpEqTime
                (TyBool, TyBool) -> OpEqBool
                (TyBit, TyBit) -> OpEqBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpEqBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpEqBit
                (TyLogic, TyLogic) -> OpEqLogic
                (TyEnum, TyEnum) -> OpEqLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpEqLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpEqLogic
                (TyBitVector, TyBitVector) -> OpEqBitVec
                (TyLogicVector, TyLogicVector) -> OpEqLogicVec
                (TyString, TyString) -> OpEqString
                _ -> op
            OpNeq -> case (t1, t2) of
                (TyInt, TyInt) -> OpNeqInt
                (TyReal, TyReal) -> OpNeqReal
                (TyTime, TyTime) -> OpNeqTime
                (TyBool, TyBool) -> OpNeqBool
                (TyBit, TyBit) -> OpNeqBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpNeqBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpNeqBit
                (TyLogic, TyLogic) -> OpNeqLogic
                (TyEnum, TyEnum) -> OpNeqLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpNeqLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpNeqLogic
                (TyBitVector, TyBitVector) -> OpNeqBitVec
                (TyLogicVector, TyLogicVector) -> OpNeqLogicVec
                (TyString, TyString) -> OpNeqString
                _ -> op
            OpLt -> case (t1, t2) of
                (TyInt, TyInt) -> OpLtInt
                (TyReal, TyReal) -> OpLtReal
                (TyTime, TyTime) -> OpLtTime
                (TyBit, TyBit) -> OpLtBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpLtBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpLtBit
                (TyLogic, TyLogic) -> OpLtLogic
                (TyEnum, TyEnum) -> OpLtLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpLtLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpLtLogic
                (TyBitVector, TyBitVector) -> OpLtBitVec
                (TyLogicVector, TyLogicVector) -> OpLtLogicVec
                (TyString, TyString) -> OpLtString
                _ -> op
            OpLte -> case (t1, t2) of
                (TyInt, TyInt) -> OpLteInt
                (TyReal, TyReal) -> OpLteReal
                (TyTime, TyTime) -> OpLteTime
                (TyBit, TyBit) -> OpLteBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpLteBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpLteBit
                (TyLogic, TyLogic) -> OpLteLogic
                (TyEnum, TyEnum) -> OpLteLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpLteLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpLteLogic
                (TyBitVector, TyBitVector) -> OpLteBitVec
                (TyLogicVector, TyLogicVector) -> OpLteLogicVec
                (TyString, TyString) -> OpLteString
                _ -> op
            OpGt -> case (t1, t2) of
                (TyInt, TyInt) -> OpGtInt
                (TyReal, TyReal) -> OpGtReal
                (TyTime, TyTime) -> OpGtTime
                (TyBit, TyBit) -> OpGtBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpGtBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpGtBit
                (TyLogic, TyLogic) -> OpGtLogic
                (TyEnum, TyEnum) -> OpGtLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpGtLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpGtLogic
                (TyBitVector, TyBitVector) -> OpGtBitVec
                (TyLogicVector, TyLogicVector) -> OpGtLogicVec
                (TyString, TyString) -> OpGtString
                _ -> op
            OpGte -> case (t1, t2) of
                (TyInt, TyInt) -> OpGteInt
                (TyReal, TyReal) -> OpGteReal
                (TyTime, TyTime) -> OpGteTime
                (TyBit, TyBit) -> OpGteBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpGteBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpGteBit
                (TyLogic, TyLogic) -> OpGteLogic
                (TyEnum, TyEnum) -> OpGteLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpGteLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpGteLogic
                (TyBitVector, TyBitVector) -> OpGteBitVec
                (TyLogicVector, TyLogicVector) -> OpGteLogicVec
                (TyString, TyString) -> OpGteString
                _ -> op
            OpMatchEq -> case (t1, t2) of
                (TyBit, TyBit) -> OpMatchEqBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpMatchEqBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpMatchEqBit
                (TyLogic, TyLogic) -> OpMatchEqLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchEqLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchEqLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchEqLogic
                (TyBitVector, TyBitVector) -> OpMatchEqBitVec
                (TyLogicVector, TyLogicVector) -> OpMatchEqLogicVec
                _ -> op
            OpMatchNeq -> case (t1, t2) of
                (TyBit, TyBit) -> OpMatchNeqBit
                (TyBit, TyEnum) | isSafeBitEnum s2 -> OpMatchNeqBit
                (TyEnum, TyBit) | isSafeBitEnum s1 -> OpMatchNeqBit
                (TyLogic, TyLogic) -> OpMatchNeqLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchNeqLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchNeqLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchNeqLogic
                (TyBitVector, TyBitVector) -> OpMatchNeqBitVec
                (TyLogicVector, TyLogicVector) -> OpMatchNeqLogicVec
                _ -> op
            OpMatchLt -> case (t1, t2) of
                (TyLogic, TyLogic) -> OpMatchLtLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchLtLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchLtLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchLtLogic
                (TyLogicVector, TyLogicVector) -> OpMatchLtLogicVec
                _ -> op
            OpMatchLte -> case (t1, t2) of
                (TyLogic, TyLogic) -> OpMatchLteLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchLteLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchLteLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchLteLogic
                (TyLogicVector, TyLogicVector) -> OpMatchLteLogicVec
                _ -> op
            OpMatchGt -> case (t1, t2) of
                (TyLogic, TyLogic) -> OpMatchGtLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchGtLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchGtLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchGtLogic
                (TyLogicVector, TyLogicVector) -> OpMatchGtLogicVec
                _ -> op
            OpMatchGte -> case (t1, t2) of
                (TyLogic, TyLogic) -> OpMatchGteLogic
                (TyLogic, TyEnum) | isSafeLogicEnum s2 -> OpMatchGteLogic
                (TyEnum, TyLogic) | isSafeLogicEnum s1 -> OpMatchGteLogic
                (TyEnum, TyEnum) | isSafeLogicEnum s1 && isSafeLogicEnum s2 -> OpMatchGteLogic
                (TyLogicVector, TyLogicVector) -> OpMatchGteLogicVec
                _ -> op
            _ -> op

        specUn op s t = case op of
            OpAbs -> case t of
                TyInt -> OpAbsInt
                TyReal -> OpAbsReal
                TyTime -> OpAbsTime
                _ -> op
            OpNeg -> case t of
                TyInt -> OpNegInt
                TyReal -> OpNegReal
                TyTime -> OpNegTime
                _ -> op
            OpNot -> case t of
                TyBool -> OpNotBool
                TyBit -> OpNotBit
                TyLogic -> OpNotLogic
                TyEnum | isSafeLogicEnum s -> OpNotLogic
                TyBitVector -> OpNotBitVec
                TyLogicVector -> OpNotLogicVec
                _ -> op
            OpReduceAnd -> case t of
                TyBitVector -> OpReduceAndBitVec
                TyLogicVector -> OpReduceAndLogicVec
                _ -> op
            OpReduceOr -> case t of
                TyBitVector -> OpReduceOrBitVec
                TyLogicVector -> OpReduceOrLogicVec
                _ -> op
            OpReduceXor -> case t of
                TyBitVector -> OpReduceXorBitVec
                TyLogicVector -> OpReduceXorLogicVec
                _ -> op
            OpCondition -> case t of
                TyBit -> OpConditionBit
                TyLogic -> OpConditionLogic
                _ -> op
            _ -> op

-- | Statically classified register reference eliminating runtime lookups.
data SlotRef
    = -- | Global static memory slot (@idx >= 0@).
      StaticSlot !MemIndex
    | -- | Local variable or value parameter at 0-based frame offset.
      FrameSlot !Int
    | -- | Indirect signal parameter at 0-based frame offset.
      SignalParamSlot !Int
    deriving (Show, Eq)

-- | Classify an operand index at compile time into static, frame, or signal-param access.
{-# INLINE classifySlot #-}
classifySlot :: (MemIndex -> MemIndex) -> IS.IntSet -> MemIndex -> SlotRef
classifySlot resIdx sigParams s0
    | s >= 0 = StaticSlot s
    | IS.member (abs s) sigParams = SignalParamSlot (abs s - 1)
    | otherwise = FrameSlot (abs s - 1)
    where
        !s = resIdx s0

-- | Return 'True' when a classified 'SlotRef' targets a global static slot.
{-# INLINE isStaticSlot #-}
isStaticSlot :: SlotRef -> Bool
isStaticSlot (StaticSlot _) = True
isStaticSlot _ = False

-- | Extract the static register index from a 'SlotRef'.
{-# INLINE unwrapStaticSlot #-}
unwrapStaticSlot :: SlotRef -> MemIndex
unwrapStaticSlot (StaticSlot !r) = r
unwrapStaticSlot (FrameSlot _) = error "LoweredDesign: unexpected unlowered FrameSlot"
unwrapStaticSlot (SignalParamSlot _) = error "LoweredDesign: unexpected unlowered SignalParamSlot"

-- | Pure closure-free sequential process CFG for backend emission.
data LoweredProcess = LoweredProcess
    { lpID :: !ProcessID
    , lpPath :: ![T.Text]
    , lpInsts :: !(Array Int Instr)
    , lpBlocks :: !(Array Int BasicBlock)
    , lpFrameBase :: !MemIndex
    , lpNextDynMem :: !MemIndex
    , lpSubprog :: !(Maybe T.Text)
    , lpSignalParams :: !IS.IntSet
    , lpRegTypes :: !RegTypeMap
    , lpRegWidths :: !RegWidthMap
    }
    deriving (Show)

-- | How a subprogram parameter slot is passed across the call boundary.
data ParamPassKind
    = -- | Passed by value (copy-in; copy-out for @out@ / @inout@).
      PassByValue
    | -- | Passed by signal address ('MemIndex' written into frame slot).
      PassBySignalRef
    deriving (Show, Eq)

-- | Static contract for a single subprogram parameter slot inside the callee frame.
data ParamSlotSpec = ParamSlotSpec
    { pssLocalOffset :: !Int
      -- ^ Zero-based slot offset within the subprogram frame (@abs reg - 1@).
    , pssMode :: !ParamMode
      -- ^ VHDL parameter mode ('ParamIn', 'ParamOut', 'ParamInOut', etc.).
    , pssPassKind :: !ParamPassKind
      -- ^ Value vs indirect signal reference passing convention.
    , pssTypeTag :: !TypeTag
      -- ^ Inferred static 'TypeTag' for this parameter's virtual register.
    , pssBitWidth :: !(Maybe Int)
      -- ^ Inferred static bit width when known.
    }
    deriving (Show, Eq)

-- | Pure closure-free subprogram CFG and calling-convention metadata.
data LoweredSubprogram = LoweredSubprogram
    { lsubId :: !SubprogId
    , lsubName :: !T.Text
    , lsubRenderedName :: !T.Text
    , lsubInsts :: !(Array Int Instr)
    , lsubBlocks :: !(Array Int BasicBlock)
    , lsubParamInfos :: ![ParamInfo]
    , lsubParamSpecs :: ![ParamSlotSpec]
    , lsubLocalCount :: !Int
    , lsubReturnIdx :: !MemIndex
    , lsubReturnSlot :: !(Maybe Int)
    , lsubReturnCount :: !Int
    , lsubSpecText :: !T.Text
    , lsubRegTypes :: !RegTypeMap
    , lsubRegWidths :: !RegWidthMap
    , lsubIsPure :: !Bool
    , lsubStaticFrameBase :: !(Maybe MemIndex)
    }
    deriving (Show)

-- | Pure closure-free combinational DAG node.
data LoweredCombNode = LoweredCombNode
    { lcnID :: {-# UNPACK #-} !Int
    , lcnProcID :: {-# UNPACK #-} !ProcessID
    , lcnInputs :: ![MemIndex]
    , lcnTargets :: ![MemIndex]
    , lcnTarget :: {-# UNPACK #-} !MemIndex
    , lcnLevel :: {-# UNPACK #-} !Int
    , lcnInstrs :: ![Instr]
    , lcnIsTrigger :: !Bool
    , lcnProcess :: !LoweredProcess
    }
    deriving (Show)

-- | Pure closure-free topologically levelized combinational DAG.
data LoweredCombDAG = LoweredCombDAG
    { lcdNodes :: !(Array Int LoweredCombNode)
    , lcdOrder :: ![Int]
    , lcdLevels :: !(Array Int [Int])
    , lcdMaxLevel :: {-# UNPACK #-} !Int
    , lcdSignalDeps :: !(IM.IntMap [Int])
    , lcdSignalDepsArray :: !(Array MemIndex [Int])
    , lcdMaxSig :: {-# UNPACK #-} !Int
    , lcdCyclicPids :: !IS.IntSet
    }
    deriving (Show)

-- | Result of pure non-recursive subprogram classification and frame allocation.
data PureSubprogAnalysis = PureSubprogAnalysis
    { psaNextMem :: !Int
      -- ^ First free static memory slot after allocating pure subprogram frames.
    , psaOrderedNames :: ![T.Text]
      -- ^ Rendered names of pure subprograms in topological (callee-first) order.
    , psaById :: !(IM.IntMap (LoweredSubprogram, MemIndex))
      -- ^ Pure subprograms indexed by 'SubprogId' with their static frame bases.
    , psaByName :: !(Map.Map T.Text (LoweredSubprogram, MemIndex))
      -- ^ Pure subprograms indexed by rendered/canonical name and alias keys.
    , psaAllUnique :: !(Map.Map T.Text LoweredSubprogram)
      -- ^ All unique subprograms lowered with 'BasicBlock' CFGs and register metadata.
    , psaAllById :: !(IM.IntMap LoweredSubprogram)
      -- ^ Full subprogram lookup by 'SubprogId'.
    , psaAllByName :: !(Map.Map T.Text LoweredSubprogram)
      -- ^ Full subprogram lookup by rendered/short/alias name.
    }
    deriving (Show)

-- | Look up a pure subprogram static frame entry from 'PureSubprogAnalysis'.
lookupPureAnalysis :: PureSubprogAnalysis -> CallTarget -> Maybe (LoweredSubprogram, MemIndex)
lookupPureAnalysis psa (UserSubprog (SubprogId sid) name)
    | sid >= 0, Just entry <- IM.lookup sid (psaById psa) = Just entry
    | otherwise = Map.lookup name (psaByName psa)
lookupPureAnalysis _ _ = Nothing

-- | Predicate returning 'True' when a call target can execute in a pure context.
isPureAnalysisTarget :: PureSubprogAnalysis -> CallTarget -> Bool
isPureAnalysisTarget psa = isJust . lookupPureAnalysis psa

-- | Classify all subprograms, finalize their CFG blocks, parameter contracts,
-- register metadata, and allocate static frame bases for non-recursive pure subprograms.
analyzePureSubprograms :: Int -> Map.Map T.Text (SubprogramG step) -> PureSubprogAnalysis
analyzePureSubprograms startMem subprogMap =
    PureSubprogAnalysis
        { psaNextMem = finalMem
        , psaOrderedNames = orderedPureNames
        , psaById = pureById
        , psaByName = pureByNameFull
        , psaAllUnique = finalUnique
        , psaAllById = allById
        , psaAllByName = allByName
        }
    where
        rawUnique = Map.fromList [(subRenderedName s, s) | s <- Map.elems subprogMap]
        preparedRaw = Map.map prepareSubprog rawUnique

        nonEnumRegs maxOrd = \case
            LoadConst (VEnum n) d | n < 0 || n > maxOrd -> [d]
            IntToEnum _ d -> [d]
            _ -> []

        prepareSubprog sub =
            let rawInsts = elems (subInsts sub)
                nonLogicSub = IS.fromList (concatMap (nonEnumRegs 8) rawInsts)
                nonBitSub = IS.fromList (concatMap (nonEnumRegs 1) rawInsts)
                (tMap, wMap) =
                    inferRegMetaWithEnums
                        nonLogicSub
                        nonBitSub
                        (subRegTypes sub)
                        (subRegWidths sub)
                        rawInsts
                specInsts = map (specializeOpsWithEnums nonLogicSub nonBitSub tMap) rawInsts
                blks = lowerSubprogramBlocks specInsts
                instArr = listArray (0, length specInsts - 1) specInsts
                blkArr = listArray (0, length blks - 1) blks
                pInfos = subParamInfos sub
                pSpecs =
                    [ ParamSlotSpec
                        { pssLocalOffset = idx
                        , pssMode = piMode info
                        , pssPassKind = if piIsSignal info then PassBySignalRef else PassByValue
                        , pssTypeTag = IM.findWithDefault TyGeneric (-(idx + 1)) tMap
                        , pssBitWidth = IM.lookup (-(idx + 1)) wMap
                        }
                    | (idx, info) <- zip [0 ..] pInfos
                    ]
                retIdx = subReturnIdx sub
                retSlot = if retIdx /= 0 then Just (abs retIdx - 1) else Nothing
             in LoweredSubprogram
                    { lsubId = subId sub
                    , lsubName = subName sub
                    , lsubRenderedName = subRenderedName sub
                    , lsubInsts = instArr
                    , lsubBlocks = blkArr
                    , lsubParamInfos = pInfos
                    , lsubParamSpecs = pSpecs
                    , lsubLocalCount = subLocalCount sub
                    , lsubReturnIdx = retIdx
                    , lsubReturnSlot = retSlot
                    , lsubReturnCount = subReturnCount sub
                    , lsubSpecText = subSpecText sub
                    , lsubRegTypes = tMap
                    , lsubRegWidths = wMap
                    , lsubIsPure = False
                    , lsubStaticFrameBase = Nothing
                    }

        rawSubs = Map.elems preparedRaw
        rawById = IM.fromList [(sid, s) | s <- rawSubs, let SubprogId sid = lsubId s, sid >= 0]
        rawByName =
            Map.fromList
                ( [(lsubRenderedName s, s) | s <- rawSubs]
                    ++ [(lsubName s, s) | s <- rawSubs]
                    ++ [ (k, prepared)
                       | (k, v) <- Map.toList subprogMap
                       , Just prepared <- [Map.lookup (subRenderedName v) preparedRaw]
                       ]
                )

        lookupPrepared (UserSubprog (SubprogId sid) name)
            | sid >= 0, Just s <- IM.lookup sid rawById = Just s
            | otherwise = Map.lookup name rawByName
        lookupPrepared _ = Nothing

        isValidMod sub r
            | r >= 0 = False
            | idx >= length (lsubParamInfos sub) = True
            | (info : _) <- drop idx (lsubParamInfos sub) =
                piMode info `elem` [ParamOut, ParamInOut]
            | otherwise = False
            where
                idx = abs r - 1

        modifiedRegs inst = case inst of
            StoreArray a _ _ _ _ -> [a]
            StoreSlice a _ _ _ _ _ _ -> [a]
            StoreRecordField r _ _ -> [r]
            StoreGCField r _ _ -> [r]
            StoreGCElem r _ _ -> [r]
            FreeGC r -> [r]
            SetGCBounds r _ _ -> [r]
            CopyMem _ d count -> if count > 0 then [d .. d + count - 1] else [d]
            InitArray a _ _ -> [a]
            InitArrayDynamic a _ _ -> [a]
            Call (NativeIntrinsic IntrinUniform) acts _ -> acts
            Call (NativeIntrinsic (IntrinForeign fSpec)) acts rdest ->
                let outActs =
                        [ act
                        | (fa, act) <- zip (fcArgs fSpec) acts
                        , faMode fa /= ParamIn
                        ]
                 in [rdest | rdest >= 0] ++ outActs
            Call target@(UserSubprog{}) acts rdest
                | Just targetSub <- lookupPrepared target ->
                    let outActs =
                            [ act
                            | (info, act) <- zip (lsubParamInfos targetSub) acts
                            , piMode info `elem` [ParamOut, ParamInOut]
                            ]
                        retRegs = [rdest | lsubReturnIdx targetSub /= 0]
                     in outActs ++ retRegs
                | otherwise -> [0]
            _ -> maybe [] (: []) (getDef inst)

        isSupportedPureInstr sub inst =
            all (isValidMod sub) (modifiedRegs inst)
                && case inst of
                    Wait{} -> False
                    Halt -> False
                    Stop -> False
                    Break{} -> False
                    ScheduleAssign{} -> False
                    ScheduleSliceAssign{} -> False
                    ScheduleArrayAssign{} -> False
                    ScheduleArraySliceAssign{} -> False
                    Resolve{} -> False
                    AllocGC{} -> False
                    LoadGCElem{} -> False
                    StoreGCElem{} -> False
                    LoadGCField{} -> False
                    StoreGCField{} -> False
                    FreeGC{} -> False
                    SetGCBounds{} -> False
                    LoadEvent{} -> False
                    LoadLastValue{} -> False
                    LoadLastEvent{} -> False
                    LoadLastActive{} -> False
                    LoadActive{} -> False
                    LoadTransaction{} -> False
                    LoadQuiet{} -> False
                    LoadStable{} -> False
                    LoadDriving{} -> False
                    LoadDrivingValue{} -> False
                    Equ{} -> False
                    Above{} -> False
                    Dot{} -> False
                    Integ{} -> False
                    Delayed{} -> False
                    Tolerance{} -> False
                    Slew{} -> False
                    Laplace{} -> False
                    ZTransform{} -> False
                    Assert{} -> False
                    Report{} -> False
                    Image{} -> True
                    Value{} -> True
                    Call (NativeIntrinsic (IntrinTextio _)) _ _ -> False
                    Call (NativeIntrinsic (IntrinForeign _)) _ _ -> False
                    Call (NativeIntrinsic IntrinNow) _ _ -> False
                    Call (NativeIntrinsic (IntrinEnv _)) _ _ -> False
                    Call (NativeIntrinsic (IntrinReflection _)) _ _ -> False
                    Call (NativeIntrinsic (IntrinFixedPkg _)) _ _ -> True
                    Call target@(UserSubprog{}) _ _ -> isJust (lookupPrepared target)
                    _ -> True

        isDirectlyPure sub =
            not isImpureSpec
                && not hasSignalParam
                && all (isSupportedPureInstr sub) (elems (lsubInsts sub))
            where
                specTextLower = T.toLower (T.stripStart (lsubSpecText sub))
                isImpureSpec = "impure" `T.isPrefixOf` specTextLower
                hasSignalParam = any piIsSignal (lsubParamInfos sub)

        directPureNames = Set.fromList [lsubRenderedName s | s <- rawSubs, isDirectlyPure s]

        calleesOf sub =
            nub
                [ lsubRenderedName targetSub
                | Call target@(UserSubprog{}) _ _ <- elems (lsubInsts sub)
                , Just targetSub <- [lookupPrepared target]
                ]

        calleeMap = Map.fromList [(lsubRenderedName s, calleesOf s) | s <- rawSubs]

        canCompilePure = go Set.empty
            where
                go !vis curr
                    | not (Set.member curr directPureNames) = False
                    | Set.member curr vis = False
                    | otherwise =
                        all (go (Set.insert curr vis)) (Map.findWithDefault [] curr calleeMap)

        pureSubNames = Set.filter canCompilePure directPureNames

        topoSort names = reverse (snd (foldl' visit (Set.empty, []) (Set.toList names)))
            where
                visit (vis, acc) n
                    | Set.member n vis = (vis, acc)
                    | otherwise = (vis'', n : acc')
                    where
                        vis' = Set.insert n vis
                        cs = filter (`Set.member` pureSubNames) (Map.findWithDefault [] n calleeMap)
                        (vis'', acc') = foldl' visit (vis', acc) cs

        orderedPureNames = topoSort pureSubNames

        (finalMem, pureFrameMap) =
            foldl' allocPureFrame (startMem, Map.empty) orderedPureNames

        allocPureFrame (!curMem, !acc) rName
            | Just sub <- Map.lookup rName preparedRaw =
                let nextMem = curMem + max 1 (lsubLocalCount sub)
                 in (nextMem, Map.insert rName curMem acc)
            | otherwise = (curMem, acc)

        annotatePure sub = case Map.lookup (lsubRenderedName sub) pureFrameMap of
            Just fBase -> sub{lsubIsPure = True, lsubStaticFrameBase = Just fBase}
            Nothing -> sub

        finalUnique = Map.map annotatePure preparedRaw
        finalSubs = Map.elems finalUnique
        allById = IM.fromList [(sid, s) | s <- finalSubs, let SubprogId sid = lsubId s, sid >= 0]
        allByName =
            Map.fromList
                ( [(lsubRenderedName s, s) | s <- finalSubs]
                    ++ [(lsubName s, s) | s <- finalSubs]
                    ++ [ (k, s')
                       | (k, v) <- Map.toList subprogMap
                       , Just s' <- [Map.lookup (subRenderedName v) finalUnique]
                       ]
                )

        (pureById, pureByName) =
            foldl' collectPureEntries (IM.empty, Map.empty) orderedPureNames

        collectPureEntries (!accId, !accName) rName
            | Just sub <- Map.lookup rName finalUnique
            , Just fBase <- lsubStaticFrameBase sub =
                let entry = (sub, fBase)
                    accId' = case lsubId sub of
                        SubprogId sid | sid >= 0 -> IM.insert sid entry accId
                        _ -> accId
                    accName' =
                        Map.insert (lsubRenderedName sub) entry $
                            Map.insert (lsubName sub) entry accName
                 in (accId', accName')
            | otherwise = (accId, accName)

        pureByNameFull =
            foldl'
                ( \acc (k, s) ->
                    maybe
                        acc
                        (\entry -> Map.insert k entry acc)
                        (Map.lookup (subRenderedName s) pureByName)
                )
                pureByName
                (Map.toList subprogMap)

-- | Normalized Z-transform filter descriptor ready for runtime execution.
data LoweredZtf = LoweredZtf
    { lztfSrcReg :: !MemIndex
    , lztfDestReg :: !MemIndex
    , lztfPeriod :: !Int
    , lztfDelay :: !Int
    , lztfNumCoeffs :: ![Double]
    , lztfDenCoeffs :: ![Double]
    }
    deriving (Show, Eq)

-- | Pure backend-ready VHDL-AMS solver metadata extracted from elaboration.
data LoweredAMS = LoweredAMS
    { lamsActive :: !Bool
    , lamsFusedInsts :: !(Array Int Instr)
    , lamsFusedRegTypes :: !RegTypeMap
    , lamsFusedRegWidths :: !RegWidthMap
    , lamsStaticConsts :: ![(MemIndex, Value)]
    , lamsUniqueQuants :: ![MemIndex]
    , lamsDotCanon :: !(IM.IntMap MemIndex)
    , lamsAlgRegs :: ![MemIndex]
    , lamsDiffPairs :: ![(MemIndex, MemIndex)]
    , lamsEquResRegs :: ![MemIndex]
    , lamsIntegPairs :: ![(MemIndex, MemIndex)]
    , lamsDelayTriples :: ![(MemIndex, MemIndex, MemIndex)]
    , lamsSlewDescs :: ![SlewDesc]
    , lamsRampDescs :: ![RampDesc]
    , lamsZtfDescs :: ![LoweredZtf]
    , lamsAboveTriples :: ![(MemIndex, MemIndex, MemIndex)]
    , lamsLimitDescs :: ![StepLimitDesc]
    , lamsDomainReg :: !MemIndex
    , lamsFreqReg :: !MemIndex
    , lamsAcSources :: ![AcSourceDesc]
    , lamsNodePotentials :: !PotentialMap
    , lamsTerminals :: !(Map.Map HierarchicalName HierarchicalName)
    , lamsRefTerminals :: ![T.Text]
    , lamsBranches :: ![BranchInfo]
    }
    deriving (Show)

-- | Empty 'LoweredAMS' descriptor for purely digital designs.
emptyLoweredAMS :: LoweredAMS
emptyLoweredAMS =
    LoweredAMS
        { lamsActive = False
        , lamsFusedInsts = listArray (0, -1) []
        , lamsFusedRegTypes = IM.empty
        , lamsFusedRegWidths = IM.empty
        , lamsStaticConsts = []
        , lamsUniqueQuants = []
        , lamsDotCanon = IM.empty
        , lamsAlgRegs = []
        , lamsDiffPairs = []
        , lamsEquResRegs = []
        , lamsIntegPairs = []
        , lamsDelayTriples = []
        , lamsSlewDescs = []
        , lamsRampDescs = []
        , lamsZtfDescs = []
        , lamsAboveTriples = []
        , lamsLimitDescs = []
        , lamsDomainReg = -1
        , lamsFreqReg = -1
        , lamsAcSources = []
        , lamsNodePotentials = Map.empty
        , lamsTerminals = Map.empty
        , lamsRefTerminals = []
        , lamsBranches = []
        }

-- | Extract backend-ready 'LoweredAMS' descriptors from 'ElabAMSData'.
buildLoweredAMS
    :: ElabAMSData -> Map.Map HierarchicalName MemIndex -> [ProcessG step frame] -> LoweredAMS
buildLoweredAMS amsData globalSyms optProcs
    | not isActive = emptyLoweredAMS
    | otherwise =
        LoweredAMS
            { lamsActive = True
            , lamsFusedInsts = listArray (0, length specFused - 1) specFused
            , lamsFusedRegTypes = seededTypeMap
            , lamsFusedRegWidths = fusedWidths
            , lamsStaticConsts = staticConsts
            , lamsUniqueQuants = uniqueQuants
            , lamsDotCanon = dotCanon
            , lamsAlgRegs = algList
            , lamsDiffPairs = diffPairs
            , lamsEquResRegs = equResList
            , lamsIntegPairs = integPairs
            , lamsDelayTriples = delayTriples
            , lamsSlewDescs = slewQuads
            , lamsRampDescs = rampQuads
            , lamsZtfDescs = map normalizeZtf ztfDescs
            , lamsAboveTriples = aboveTriples
            , lamsLimitDescs = limitDescs
            , lamsDomainReg = domReg
            , lamsFreqReg = amsFreqReg amsData
            , lamsAcSources = amsAcSources amsData
            , lamsNodePotentials = amsNodePotentials amsData
            , lamsTerminals = amsTerminals amsData
            , lamsRefTerminals = amsRefTerminals amsData
            , lamsBranches = amsBranches amsData
            }
    where
        allRawDAEs = amsDAEs amsData ++ amsBranchDAEs amsData
        dotCanon = amsDotCanonical amsData
        rewriteDot (Dot src dst) = Dot (IM.findWithDefault src src dotCanon) dst
        rewriteDot inst = inst
        fusedInsts = map rewriteDot (concat allRawDAEs)

        rawProcInsts = concatMap (elems . procInsts) (amsRawProcesses amsData)
        optProcInsts = concatMap (elems . procInsts) optProcs
        allDesignInsts = fusedInsts ++ rawProcInsts ++ optProcInsts

        rawQuants =
            [ idx
            | qPath <- amsQuantities amsData
            , Just idx <- [Map.lookup qPath globalSyms]
            ]
                ++ Map.elems (amsNodePotentials amsData)
                ++ Map.elems (amsNodeContribs amsData)
                ++ IM.keys dotCanon
        uniqueQuants = IS.toList (IS.fromList (filter (>= 0) rawQuants))

        aboveTriples =
            nub
                [ (qIdx, thIdx, dstIdx)
                | Above qIdx thIdx dstIdx <- fusedInsts ++ rawProcInsts
                ]
        slewQuads = reverse (amsSlewDescs amsData)
        rampQuads = reverse (amsRampDescs amsData)
        ztfDescs = reverse (amsZtfDescs amsData)
        limitDescs = reverse (amsLimits amsData)
        domReg = amsDomainReg amsData

        isActive =
            not (null fusedInsts)
                || not (null uniqueQuants)
                || not (null slewQuads)
                || not (null rampQuads)
                || not (null ztfDescs)
                || not (null aboveTriples)
                || domReg >= 0

        staticConsts =
            [ (dst, val)
            | LoadConst val dst <- allDesignInsts
            , dst >= 0
            , isScalarConst val
            ]
        isScalarConst = \case
            VReal _ -> True
            VInt _ -> True
            VTime _ -> True
            VBool _ -> True
            VEnum _ -> True
            _ -> False

        (baseTypeMap, fusedWidths) = inferRegMeta IM.empty IM.empty fusedInsts
        realRegs =
            uniqueQuants
                ++ IM.elems dotCanon
                ++ [slewDest s | s <- slewQuads]
                ++ [rampDest r | r <- rampQuads]
                ++ [ztfDestReg z | z <- ztfDescs]
        seededTypeMap = foldl' (\m r -> IM.insert r TyReal m) baseTypeMap realRegs
        specFused = map (specializeOps seededTypeMap) fusedInsts

        diffPairs =
            [ (qReg, dReg)
            | qReg <- uniqueQuants
            , Just dReg <- [IM.lookup qReg dotCanon]
            ]
        algList = [qReg | qReg <- uniqueQuants, IM.notMember qReg dotCanon]
        equResList = [resIdx | Equ _ _ resIdx <- specFused]
        integPairs = nub [(src, dst) | Integ src dst <- specFused]
        delayTriples = nub [(src, dly, dst) | Delayed src dly dst <- specFused]

        normalizeZtf zd =
            let rawNum = if null (ztfNum zd) then [1.0] else ztfNum zd
                rawDen = if null (ztfDen zd) then [1.0] else ztfDen zd
                a0 = case rawDen of
                    (d0 : _) | abs d0 > 1.0e-30 -> d0
                    _ -> 1.0
             in LoweredZtf
                    { lztfSrcReg = ztfSrcReg zd
                    , lztfDestReg = ztfDestReg zd
                    , lztfPeriod = max 1 (ztfPeriod zd)
                    , lztfDelay = ztfDelay zd
                    , lztfNumCoeffs = map (/ a0) rawNum
                    , lztfDenCoeffs = map (/ a0) rawDen
                    }

-- | Configuration options controlling middle-end lowering into 'LoweredDesign'.
data LowerConfig = LowerConfig
    { lcCombDagLimit :: !(Maybe Int)
      -- ^ Optional maximum node limit for combinational DAG extraction.
    , lcMaxUnboxedVecWidth :: !Int
      -- ^ Maximum vector width (in elements) eligible for unboxed contiguous-@Word64@
      -- lowering (@0@ disables unboxed vector lowering).
    , lcMaxUnboxedVecArrayLen :: !Int
      -- ^ Maximum array length (in elements) eligible for unboxed 1D vector-array lowering.
    , lcMaxUnboxedVecArrayWords :: !Int
      -- ^ Maximum total @Word64@ words for a single unboxed 1D vector array.
    }
    deriving (Show, Eq)

-- | Default lowering configuration.
defaultLowerConfig :: LowerConfig
defaultLowerConfig =
    LowerConfig
        { lcCombDagLimit = Nothing
        , lcMaxUnboxedVecWidth = 1024
        , lcMaxUnboxedVecArrayLen = 16384
        , lcMaxUnboxedVecArrayWords = 65536
        }

-- | Complete backend-neutral lowered simulation program consumed by all backends.
data LoweredDesign = LoweredDesign
    { ldStaticMemSize :: !Int
      -- ^ Static register space size before pure subprogram scratch frames.
    , ldTotalMemSize :: !Int
      -- ^ Total static memory size including pure subprogram frames and cold scratch regs.
    , ldInitValues :: ![(MemIndex, Value)]
      -- ^ Pure declarative constant register initializations extracted from initialization.
    , ldInitVecValues :: ![(MemIndex, [Word64])]
      -- ^ Pre-packed @Word64@ initializations for lowered unboxed vector registers.
    , ldVecLayout :: !VecLayout
      -- ^ Whole-design unboxed contiguous-@Word64@ vector memory layout.
    , ldInitProcess :: !(Maybe LoweredProcess)
      -- ^ Optional sequential initialization process if non-constant init statements exist.
    , ldProcesses :: ![LoweredProcess]
      -- ^ Closure-free sequential processes lowered into 'BasicBlock' CFGs.
    , ldSubprogsById :: !(IM.IntMap LoweredSubprogram)
      -- ^ Closure-free lowered subprograms indexed by 'SubprogId'.
    , ldSubprogsByName :: !(Map.Map T.Text LoweredSubprogram)
      -- ^ Closure-free lowered subprograms indexed by rendered/short/alias name.
    , ldPureSubprograms :: !PureSubprogAnalysis
      -- ^ Pure non-recursive subprogram classification and scratch frame assignments.
    , ldCombDAG :: !LoweredCombDAG
      -- ^ Closure-free levelized combinational assignment DAG.
    , ldClockGuards :: !ClockGatingInfo
      -- ^ Analyzed clock guards, rising-edge masks, and always-active processes.
    , ldSignalFanout :: !(Array MemIndex SignalFanout)
      -- ^ Per-signal static/dynamic wakeup fanout table.
    , ldCombinedFanout :: !(IM.IntMap [ProcessID])
      -- ^ Combined signal -> listener PID map.
    , ldTrackedSignals :: !IS.IntSet
      -- ^ Signals whose event history ('last_value, 'last_event, etc.) is queried.
    , ldHasLoadEvent :: !Bool
      -- ^ Whether any instruction in the design queries 'event.
    , ldDrivers :: !SignalDriverMap
      -- ^ Multi-driver signal resolution map.
    , ldTraceMap :: !TraceMap
      -- ^ Observable signal trace metadata.
    , ldSymbolRegs :: !(Map.Map [T.Text] MemIndex)
      -- ^ Hierarchical signal/quantity symbol -> 'MemIndex' directory for tooling and analyses.
    , ldUsesDynamicArrays :: !Bool
      -- ^ Whether any lowered block/DAG uses unbounded dynamic array constructors.
    , ldUsesProtectedTypes :: !Bool
      -- ^ Whether any lowered register/constant uses VHDL protected type instances.
    , ldFileInfos :: !FileInfoMap
      -- ^ Initial VHDL file declaration descriptors.
    , ldAMS :: !LoweredAMS
      -- ^ Lowered VHDL-AMS DAE and solver descriptors.
    }
    deriving (Show)

-- | Resolve a hierarchical or leaf signal/quantity name to its 'MemIndex' from 'LoweredDesign'.
findSourceRegisterLowered :: LoweredDesign -> T.Text -> Maybe MemIndex
findSourceRegisterLowered lowered target =
    listToMaybe
        [ reg
        | (path, reg) <- Map.toList (ldSymbolRegs lowered)
        , target == T.intercalate "." path || Just target == listToMaybe (reverse path)
        ]

-- | Classify signal listeners into static sensitivity (direct wakeup without
-- wait check) and dynamic sensitivity (requiring runtime wait-state inspection).
buildSignalFanout
    :: IS.IntSet
    -> [ProcessG step frame]
    -> [SubprogramG step2]
    -> (IM.IntMap [ProcessID], Array MemIndex SignalFanout, IS.IntSet, Bool)
buildSignalFanout clockSigs processes subprogs =
    (combinedMap, fanoutArray, trackedSigSet, hasLoadEvent)
    where
        directSubWaits =
            Map.fromList
                [ (subRenderedName sub, [ws | Wait ws _ <- elems (subInsts sub)])
                | sub <- subprogs
                ]
        subCalls =
            Map.fromList
                [ ( subRenderedName sub
                  , [sName | Call (UserSubprog _ sName) _ _ <- elems (subInsts sub)]
                  )
                | sub <- subprogs
                ]
        reachableSubs subName = go Set.empty [subName]
            where
                go !visited [] = visited
                go !visited (curr : rest)
                    | Set.member curr visited = go visited rest
                    | otherwise =
                        let nexts = Map.findWithDefault [] curr subCalls
                         in go (Set.insert curr visited) (nexts ++ rest)

        reachableWaitMap =
            Map.fromList
                [ ( sName
                  , concat
                        [ Map.findWithDefault [] r directSubWaits
                        | r <- Set.toList (reachableSubs sName)
                        ]
                  )
                | sName <- Map.keys subCalls
                ]

        classifyProcess p =
            let insts = elems (procInsts p)
                pid = procID p
                directWaits = [w | w@(Wait _ _) <- insts]
                calledSubs = [sName | Call (UserSubprog _ sName) _ _ <- insts]
                allCalledWaits =
                    concat [Map.findWithDefault [] s reachableWaitMap | s <- calledSubs]
                hasSubWait = not (null allCalledWaits)
             in case directWaits of
                    [Wait sigs Nothing]
                        | all (>= 0) sigs && not (null sigs) && not hasSubWait ->
                            ([(s, pid) | s <- sigs], [])
                    _ ->
                        let allWaits =
                                [s | Wait ws _ <- directWaits, s <- ws, s >= 0]
                                    ++ [s | ws <- allCalledWaits, s <- ws, s >= 0]
                         in ([], [(s, pid) | s <- allWaits])

        (allStatics, allDynamics) = unzip [classifyProcess p | p <- processes, procID p >= 0]

        insertPid (sig, pid) m =
            IM.insertWith (\_ old -> if pid `elem` old then old else pid : old) sig [pid] m
        staticMap = foldl' (flip insertPid) IM.empty (concat allStatics)
        dynamicMap = foldl' (flip insertPid) IM.empty (concat allDynamics)

        allKeys = Set.toList (Set.fromList (IM.keys staticMap ++ IM.keys dynamicMap))
        maxSig = maximum (0 : allKeys)

        combinedMap =
            foldl'
                ( \m k ->
                    let st = IM.findWithDefault [] k staticMap
                        dy = IM.findWithDefault [] k dynamicMap
                     in IM.insert k (sort (nub (st ++ dy))) m
                )
                IM.empty
                allKeys

        fanoutArray =
            listArray
                (0, maxSig)
                [ SignalFanout
                    (sort (nub (IM.findWithDefault [] sig staticMap)))
                    (sort (nub (IM.findWithDefault [] sig dynamicMap)))
                    (IS.member sig clockSigs)
                | sig <- [0 .. maxSig]
                ]

        extractTracked = computeTrackedSignals subprogs (map (elems . procInsts) processes)
        (trackedSigSet, hasLoadEvent) = extractTracked

-- | Compute global signals requiring history tracking ('last_value',
-- 'last_event', 'last_active', etc.) and whether any instruction queries
-- @'event@, propagating 'PassBySignalRef' parameters through nested calls.
computeTrackedSignals :: [SubprogramG step] -> [[Instr]] -> (IS.IntSet, Bool)
computeTrackedSignals subprogs extraStreams =
    (trackedSigSet, hasLoadEvent)
    where
        extractTrackedSig (LoadLastValue s _) = [s]
        extractTrackedSig (LoadLastEvent s _) = [s]
        extractTrackedSig (LoadLastActive s _) = [s]
        extractTrackedSig (LoadTransaction s _) = [s]
        extractTrackedSig (LoadActive s _) = [s]
        extractTrackedSig (LoadQuiet s _ _) = [s]
        extractTrackedSig (LoadStable s _ _) = [s]
        extractTrackedSig (LoadLastValueVec _ _ s _) = [s]
        extractTrackedSig (LoadLastValueVecArray _ _ _ s _) = [s]
        extractTrackedSig _ = []

        isLoadEventInst (LoadEvent _ _) = True
        isLoadEventInst _ = False

        indexedSubs = zip [0 :: Int ..] subprogs

        subIdxById =
            IM.fromList
                [ (sid, i)
                | (i, s) <- indexedSubs
                , let SubprogId sid = subId s
                , sid >= 0
                ]
        subIdxByName =
            Map.fromList
                ( [(subName s, i) | (i, s) <- indexedSubs]
                    ++ [(subRenderedName s, i) | (i, s) <- indexedSubs]
                )

        resolveTarget (UserSubprog (SubprogId sid) name)
            | sid >= 0 = IM.lookup sid subIdxById <|> Map.lookup name subIdxByName
            | otherwise = Map.lookup name subIdxByName
        resolveTarget _ = Nothing

        formalParamOff sub r
            | r < 0 && off < paramLimit = Just off
            | otherwise = Nothing
            where
                off = abs r - 1
                paramLimit = max (subParamCount sub) (length (subParamInfos sub))

        directFormals =
            IM.fromList
                [ ( i
                  , IS.fromList
                        [ off
                        | inst <- elems (subInsts s)
                        , r <- extractTrackedSig inst
                        , Just off <- [formalParamOff s r]
                        ]
                  )
                | (i, s) <- indexedSubs
                ]

        trackedFormals = converge directFormals
            where
                converge cur =
                    let next = foldl' (stepSub cur) cur indexedSubs
                     in if next == cur then cur else converge next
                stepSub cur acc (i, s) =
                    let extra =
                            IS.fromList
                                [ callerOff
                                | Call target actuals _ <- elems (subInsts s)
                                , Just calleeIdx <- [resolveTarget target]
                                , Just cFormals <- [IM.lookup calleeIdx cur]
                                , calleeOff <- IS.toList cFormals
                                , Just act <- [listToMaybe (drop calleeOff actuals)]
                                , Just callerOff <- [formalParamOff s act]
                                ]
                     in if IS.null extra
                            then acc
                            else IM.insertWith IS.union i extra acc

        allStreams = extraStreams ++ map (elems . subInsts) subprogs

        streamTracked inst = direct ++ viaCall
            where
                direct = filter (>= 0) (extractTrackedSig inst)
                viaCall = case inst of
                    Call target actuals _
                        | Just calleeIdx <- resolveTarget target
                        , Just cFormals <- IM.lookup calleeIdx trackedFormals ->
                            [ act
                            | calleeOff <- IS.toList cFormals
                            , Just act <- [listToMaybe (drop calleeOff actuals)]
                            , act >= 0
                            ]
                    _ -> []

        trackedSigSet =
            IS.fromList
                [ s
                | stream <- allStreams
                , inst <- stream
                , s <- streamTracked inst
                ]

        hasLoadEvent = any (any isLoadEventInst) allStreams

-- | Mutable accumulator state threaded while cloning constant-specialized
-- pure subprogram variants.
data SpecState = SpecState
    { ssNextMem :: !Int
      -- ^ Next global constant register index
    , ssNextSid :: !Int
      -- ^ Next subprogram ID to allocate
    , ssConstCache :: !(IM.IntMap MemIndex)
      -- ^ Cached global constant Int slots
    , ssInitValsRev :: ![(MemIndex, Value)]
      -- ^ Newly allocated constant init values
    , ssCloneCache :: !(Map.Map (Int, [(Int, Int)]) (Int, T.Text))
      -- ^ Cache of @(origSid, constArgs) -> (cloneSid, cloneName)@
    , ssCloneCounts :: !(IM.IntMap Int)
      -- ^ Number of clones spawned per original subprogram
    , ssClonesByOrig :: !(IM.IntMap [LoweredSubprogram])
      -- ^ Original subprogram ID -> cloned variants
    , ssGlobalConsts :: !(IM.IntMap Int)
      -- ^ Design-wide immutable Int constants
    , ssPureById :: !(IM.IntMap (LoweredSubprogram, MemIndex))
      -- ^ Specialized pure subprograms by ID
    , ssPureByName :: !(Map.Map T.Text (LoweredSubprogram, MemIndex))
      -- ^ Specialized pure subprograms by name
    , ssAllUnique :: !(Map.Map T.Text LoweredSubprogram)
      -- ^ Unique subprograms after cloning
    , ssAllById :: !(IM.IntMap LoweredSubprogram)
      -- ^ All subprograms by ID after cloning
    , ssAllByName :: !(Map.Map T.Text LoweredSubprogram)
      -- ^ All subprograms by name after cloning
    }

-- | Clone and monomorphize small pure subprograms that contain vector or
-- size-dependent operations on constant @Int@ call arguments so fixed widths
-- and slice bounds become statically visible to 'lowerDesignVectors'.
specializePureSubprograms
    :: Int
    -> [(MemIndex, Value)]
    -> PureSubprogAnalysis
    -> Maybe LoweredProcess
    -> [LoweredProcess]
    -> LoweredCombDAG
    -> SignalDriverMap
    -> IS.IntSet
    -> ( Int
       , [(MemIndex, Value)]
       , PureSubprogAnalysis
       , Maybe LoweredProcess
       , [LoweredProcess]
       , LoweredCombDAG
       )
specializePureSubprograms totalMem0 initVals0 psa0 mInit0 procs0 dag0 drivers amsRegs =
    ( ssNextMem stFinal
    , initVals0 ++ reverse (ssInitValsRev stFinal)
    , finalPsa
    , mInit1
    , procs1
    , dag1
    )
    where
        maxBodyLen = 48 :: Int
        maxClonesPerSub = 16 :: Int
        unSubId (SubprogId sid) = sid

        coroGlobalUses =
            collectStreamRegUses
                [ elems (lsubInsts s)
                | (sid, s) <- IM.toList (psaAllById psa0)
                , not (IM.member sid (psaById psa0))
                ]

        pureModes0 =
            IM.fromList
                [ (sid, map pssMode (lsubParamSpecs s))
                | (sid, (s, _)) <- IM.toList (psaById psa0)
                ]

        allStreams0 =
            maybe [] ((: []) . elems . lpInsts) mInit0
                ++ map (elems . lpInsts) procs0
                ++ map lcnInstrs (elems (lcdNodes dag0))
                ++ [elems (lsubInsts s) | (s, _) <- IM.elems (psaById psa0)]

        globalConsts0 =
            collectImmutableGlobalInts
                initVals0
                allStreams0
                pureModes0
                drivers
                (IS.union amsRegs coroGlobalUses)

        st0 =
            SpecState
                { ssNextMem = totalMem0
                , ssNextSid = 1 + foldl' max 0 (IM.keys (psaAllById psa0))
                , ssConstCache = IM.empty
                , ssInitValsRev = []
                , ssCloneCache = Map.empty
                , ssCloneCounts = IM.empty
                , ssClonesByOrig = IM.empty
                , ssGlobalConsts = globalConsts0
                , ssPureById = psaById psa0
                , ssPureByName = psaByName psa0
                , ssAllUnique = psaAllUnique psa0
                , ssAllById = psaAllById psa0
                , ssAllByName = psaAllByName psa0
                }

        isSpecVecOp = \case
            InitArrayDynamic{} -> True
            InitArray{} -> True
            LoadSlice{} -> True
            StoreSlice{} -> True
            LoadArray{} -> True
            StoreArray{} -> True
            Call (NativeIntrinsic (IntrinVectorPkg _)) _ _ -> True
            Call (UserSubprog{}) _ _ -> True
            BinOp op _ _ _ -> op `elem` [OpConcatBitVec, OpConcatLogicVec, OpConcat]
            _ -> False

        isEligibleCallee lsub =
            let body = elems (lsubInsts lsub)
             in length body <= maxBodyLen && any isSpecVecOp body

        lookupCallee st = \case
            UserSubprog (SubprogId sid) name
                | sid >= 0 -> IM.lookup sid (ssPureById st)
                | otherwise -> Map.lookup name (ssPureByName st)
            _ -> Nothing

        allocConstReg !st !val = case IM.lookup val (ssConstCache st) of
            Just r -> (r, st)
            Nothing ->
                let !r = ssNextMem st
                    st' =
                        st
                            { ssNextMem = r + 1
                            , ssConstCache = IM.insert val r (ssConstCache st)
                            , ssInitValsRev = (r, VInt val) : ssInitValsRev st
                            , ssGlobalConsts = IM.insert r val (ssGlobalConsts st)
                            }
                 in (r, st')

        replaceFormalUses m inst = case getDef inst of
            Just d | Map.member d m -> inst
            _ -> renameUses inst m

        getOrCreateClone !st origLsub constArgs =
            let !origSid = unSubId (lsubId origLsub)
                key = (origSid, constArgs)
             in case Map.lookup key (ssCloneCache st) of
                    Just found -> (Just found, st)
                    Nothing
                        | IM.findWithDefault 0 origSid (ssCloneCounts st) >= maxClonesPerSub ->
                            (Nothing, st)
                        | otherwise ->
                            let (mappedRev, st1) =
                                    foldl'
                                        ( \(acc, !s) (off, val) ->
                                            let (cReg, !s') = allocConstReg s val
                                             in ((off, cReg) : acc, s')
                                        )
                                        ([], st)
                                        constArgs
                                formalMap =
                                    Map.fromList [(-(off + 1), cReg) | (off, cReg) <- mappedRev]
                                newBody =
                                    map (replaceFormalUses formalMap) (elems (lsubInsts origLsub))
                                newBlks = lowerSubprogramBlocks newBody
                                !newSid = ssNextSid st1
                                !newFBase = ssNextMem st1
                                !frameSize = max 1 (lsubLocalCount origLsub)
                                !newName =
                                    lsubRenderedName origLsub <> "__spec_" <> T.pack (show newSid)
                                cloneSub =
                                    origLsub
                                        { lsubId = SubprogId newSid
                                        , lsubName = newName
                                        , lsubRenderedName = newName
                                        , lsubInsts = listArray (0, length newBody - 1) newBody
                                        , lsubBlocks = listArray (0, length newBlks - 1) newBlks
                                        , lsubIsPure = True
                                        , lsubStaticFrameBase = Just newFBase
                                        }
                                !cnt = IM.findWithDefault 0 origSid (ssCloneCounts st1)
                                st2 =
                                    st1
                                        { ssNextMem = newFBase + frameSize
                                        , ssNextSid = newSid + 1
                                        , ssCloneCache =
                                            Map.insert key (newSid, newName) (ssCloneCache st1)
                                        , ssCloneCounts =
                                            IM.insert origSid (cnt + 1) (ssCloneCounts st1)
                                        , ssClonesByOrig =
                                            IM.insertWith
                                                (++)
                                                origSid
                                                [cloneSub]
                                                (ssClonesByOrig st1)
                                        , ssPureById =
                                            IM.insert newSid (cloneSub, newFBase) (ssPureById st1)
                                        , ssPureByName =
                                            Map.insert
                                                newName
                                                (cloneSub, newFBase)
                                                (ssPureByName st1)
                                        , ssAllUnique =
                                            Map.insert newName cloneSub (ssAllUnique st1)
                                        , ssAllById = IM.insert newSid cloneSub (ssAllById st1)
                                        , ssAllByName =
                                            Map.insert newName cloneSub (ssAllByName st1)
                                        }
                             in (Just (newSid, newName), st2)

        rewriteInsts !st0' insts =
            let cInts = collectConstIntsWith (ssGlobalConsts st0') insts
                step (accRev, !ch, !st) inst = case inst of
                    Call target acts d
                        | Just (origLsub, _) <- lookupCallee st target
                        , isEligibleCallee origLsub
                        , let constArgs =
                                [ (pssLocalOffset spec, val)
                                | (act, spec) <- zip acts (lsubParamSpecs origLsub)
                                , pssMode spec == ParamIn
                                , pssPassKind spec == PassByValue
                                , Just val <- [IM.lookup act cInts]
                                ]
                        , not (null constArgs) ->
                            case getOrCreateClone st origLsub constArgs of
                                (Just (newSid, newName), !st') ->
                                    let inst' = Call (UserSubprog (SubprogId newSid) newName) acts d
                                     in (inst' : accRev, True, st')
                                (Nothing, !st') -> (inst : accRev, ch, st')
                    _ -> (inst : accRev, ch, st)
                (revOut, changed, stEnd) = foldl' step ([], False, st0') insts
             in (reverse revOut, changed, stEnd)

        rewriteProc !st p =
            let (newIns, changed, !st') = rewriteInsts st (elems (lpInsts p))
                p'
                    | changed =
                        let blks = lowerProcessBlocks newIns
                         in p
                                { lpInsts = listArray (0, length newIns - 1) newIns
                                , lpBlocks = listArray (0, length blks - 1) blks
                                }
                    | otherwise = p
             in (p', st')

        (mInit1, st1) = case mInit0 of
            Nothing -> (Nothing, st0)
            Just p ->
                let (p', !st') = rewriteProc st0 p
                 in (Just p', st')

        (procsRev, st2) =
            foldl'
                ( \(acc, !s) p ->
                    let (p', !s') = rewriteProc s p
                     in (p' : acc, s')
                )
                ([], st1)
                procs0
        procs1 = reverse procsRev

        (dagNodesRev, st3) =
            foldl'
                ( \(acc, !s) n ->
                    let (newIns, changed, !s') = rewriteInsts s (lcnInstrs n)
                        n' = if changed then n{lcnInstrs = newIns} else n
                     in (n' : acc, s')
                )
                ([], st2)
                (elems (lcdNodes dag0))
        (dagLo, dagHi) = bounds (lcdNodes dag0)
        dag1 = dag0{lcdNodes = listArray (dagLo, dagHi) (reverse dagNodesRev)}

        updateSubInState updatedSub fBase !st =
            let !sid = unSubId (lsubId updatedSub)
                !rName = lsubRenderedName updatedSub
                sameId s = lsubId s == lsubId updatedSub
             in st
                    { ssPureById = IM.insert sid (updatedSub, fBase) (ssPureById st)
                    , ssPureByName =
                        Map.map
                            (\(s, fb) -> if sameId s then (updatedSub, fBase) else (s, fb))
                            (ssPureByName st)
                    , ssAllUnique = Map.insert rName updatedSub (ssAllUnique st)
                    , ssAllById = IM.insert sid updatedSub (ssAllById st)
                    , ssAllByName =
                        Map.map (\s -> if sameId s then updatedSub else s) (ssAllByName st)
                    }

        rewriteSubIfChanged !st (sub, fBase) =
            let (newIns, changed, !st') = rewriteInsts st (elems (lsubInsts sub))
             in if changed
                    then
                        let blks = lowerSubprogramBlocks newIns
                            sub' =
                                sub
                                    { lsubInsts = listArray (0, length newIns - 1) newIns
                                    , lsubBlocks = listArray (0, length blks - 1) blks
                                    }
                         in updateSubInState sub' fBase st'
                    else st'

        -- Walk pure subprograms caller-first (reverse topological order) so
        -- transitive constant chains through wrappers specialize in a single sweep.
        stFinal = foldl' visitOrigAndClones st3 (reverse (psaOrderedNames psa0))
            where
                visitOrigAndClones !st origName = case Map.lookup origName (ssPureByName st) of
                    Nothing -> st
                    Just origEntry@(origLsub, _) ->
                        let !st' = rewriteSubIfChanged st origEntry
                            clones =
                                IM.findWithDefault
                                    []
                                    (unSubId (lsubId origLsub))
                                    (ssClonesByOrig st')
                         in foldl'
                                ( \s c -> case IM.lookup (unSubId (lsubId c)) (ssPureById s) of
                                    Just entry -> rewriteSubIfChanged s entry
                                    Nothing -> s
                                )
                                st'
                                clones

        newOrderedNames =
            concatMap
                ( \nm -> case Map.lookup nm (ssPureByName stFinal) of
                    Just (origLsub, _) ->
                        let clones =
                                reverse
                                    ( map
                                        lsubRenderedName
                                        ( IM.findWithDefault
                                            []
                                            (unSubId (lsubId origLsub))
                                            (ssClonesByOrig stFinal)
                                        )
                                    )
                         in nm : clones
                    Nothing -> [nm]
                )
                (psaOrderedNames psa0)

        finalPsa =
            psa0
                { psaNextMem = ssNextMem stFinal
                , psaOrderedNames = newOrderedNames
                , psaById = ssPureById stFinal
                , psaByName = ssPureByName stFinal
                , psaAllUnique = ssAllUnique stFinal
                , psaAllById = ssAllById stFinal
                , psaAllByName = ssAllByName stFinal
                }

-- | Collapse trivial single-target combinational wire-copy (@dst <= src@) and
-- | Environment constraints passed to 'collapsePassthroughCombNodes'.
data CollapseCombEnv = CollapseCombEnv
    { cceTraceSet :: !IS.IntSet
    , cceClockSigs :: !IS.IntSet
    , cceDrivers :: !SignalDriverMap
    , cceAms :: !LoweredAMS
    }

-- | Design state threaded through 'collapsePassthroughCombNodes'.
data CollapseCombState = CollapseCombState
    { ccsTotalMem :: !Int
    , ccsInitVals :: ![(MemIndex, Value)]
    , ccsPureAnalysis :: !PureSubprogAnalysis
    , ccsInitProc :: !(Maybe LoweredProcess)
    , ccsSeqProcs :: ![LoweredProcess]
    , ccsDag :: !LoweredCombDAG
    }

-- | Collect signal/register indices that must not be eliminated or redirected
-- by combinational passthrough collapsing.
collectCombForbiddenRegs
    :: CollapseCombEnv
    -> PureSubprogAnalysis
    -> Maybe LoweredProcess
    -> [LoweredProcess]
    -> [LoweredCombNode]
    -> IS.IntSet
collectCombForbiddenRegs env psa mInitProc seqProcs origNodes =
    IS.unions [cceTraceSet env, cceClockSigs env, driverForbidden, amsForbidden, instrForbidden]
    where
        ams = cceAms env
        drivers = cceDrivers env
        amsForbidden =
            IS.union (collectInstsRegs (elems (lamsFusedInsts ams)))
                $ IS.fromList
                $ [lamsDomainReg ams, lamsFreqReg ams]
                    ++ concatMap (\(q, t, d) -> [q, t, d]) (lamsAboveTriples ams)
        driverForbidden =
            IS.unions
                [ IM.keysSet drivers
                , IS.fromList (concatMap IM.elems (IM.elems drivers))
                ]
        instrForbidden =
            foldl' scanForbiddenInsts IS.empty $
                map (elems . lpInsts) (maybe id (:) mInitProc seqProcs)
                    ++ map lcnInstrs origNodes
                    ++ map (elems . lsubInsts) (Map.elems (psaAllUnique psa))
        scanForbiddenInsts = foldl' step
            where
                step !acc inst = case inst of
                    LoadEvent s _ -> IS.insert s acc
                    LoadActive s _ -> IS.insert s acc
                    LoadLastValue s _ -> IS.insert s acc
                    LoadLastEvent s _ -> IS.insert s acc
                    LoadLastActive s _ -> IS.insert s acc
                    LoadDrivingValue s _ -> IS.insert s acc
                    LoadArrayAttr r _ _ _ -> IS.insert r acc
                    Resolve _ drvs d -> foldl' (flip IS.insert) (IS.insert d acc) drvs
                    Call (NativeIntrinsic (IntrinForeign _)) acts d ->
                        IS.insert d (foldl' (flip IS.insert) acc acts)
                    Call (UserSubprog sid nm) acts _ ->
                        case lookupPureAnalysis psa (UserSubprog sid nm) of
                            Just _ -> acc
                            Nothing -> case Map.lookup nm (psaAllByName psa) of
                                Just lsub ->
                                    foldl'
                                        ( \a (arg, spec) ->
                                            if pssPassKind spec == PassBySignalRef
                                                then IS.insert arg a
                                                else a
                                        )
                                        acc
                                        (zip acts (lsubParamSpecs lsub))
                                Nothing -> foldl' (flip IS.insert) acc acts
                    _ -> acc

-- | Count non-init writes per register across sequential processes and DAG nodes.
countNonInitWrites :: [LoweredProcess] -> [LoweredCombNode] -> IM.IntMap Int
countNonInitWrites seqProcs origNodes =
    foldl' addWritesFromInsts procWriteCounts (map lcnInstrs origNodes)
    where
        procWriteCounts = foldl' addWritesFromInsts IM.empty (map (elems . lpInsts) seqProcs)
        addTgt m r | r >= 0 = IM.insertWith (+) r 1 m | otherwise = m
        addWritesFromInsts = foldl' step
            where
                step !m inst = case inst of
                    ScheduleAssign _ t _ -> addTgt m t
                    ScheduleSliceAssign _ _ _ _ _ _ t _ -> addTgt m t
                    ScheduleArrayAssign _ _ t _ -> addTgt m t
                    ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> addTgt m t
                    Resolve _ _ d -> addTgt m d
                    StoreArray a _ _ _ _ -> addTgt m a
                    StoreSlice a _ _ _ _ _ _ -> addTgt m a
                    StoreRecordField r _ _ -> addTgt m r
                    CopyMem _ d cnt -> foldl' addTgt m [d .. d + cnt - 1]
                    _ -> maybe m (addTgt m) (getDef inst)

-- | Symbolically inspect a single-target node to check if it is a pure
-- unconditional copy (@Left src@) or constant assignment (@Right val@).
extractTrivialCombNode
    :: IS.IntSet
    -> IM.IntMap Int
    -> LoweredCombNode
    -> Maybe (Int, MemIndex, Either MemIndex Value)
extractTrivialCombNode forbidden dagWriteCounts node = case lcnTargets node of
    [dst]
        | dst >= 0
        , lcnTarget node == dst
        , IS.notMember dst forbidden
        , IM.findWithDefault 0 dst dagWriteCounts == 1 ->
            go IM.empty Nothing (lcnInstrs node) >>= \case
                Left src | src >= 0 && src /= dst -> Just (lcnID node, dst, Left src)
                Right val -> Just (lcnID node, dst, Right val)
                _ -> Nothing
    _ -> Nothing
    where
        go _ mWrite [] = mWrite
        go env mWrite (inst : rest) = case inst of
            LoadConst v d | d >= 0 -> go (IM.insert d (Right v) env) mWrite rest
            Move s d
                | d >= 0 ->
                    let !bound = IM.findWithDefault (Left s) s env
                     in go (IM.insert d bound env) mWrite rest
            ScheduleAssign src t 0
                | t == lcnTarget node
                , isNothing mWrite ->
                    let !bound = IM.findWithDefault (Left src) src env
                     in go env (Just bound) rest
            Wait _ Nothing -> go env mWrite rest
            Jump _ | null rest -> go env mWrite rest
            _ -> Nothing

-- | Update or synthesize 'ldInitProcess' when passthrough constants are hoisted.
rewriteCombInitProc
    :: Int
    -> RegTypeMap
    -> RegWidthMap
    -> IS.IntSet
    -> [(MemIndex, Value)]
    -> (Instr -> Instr)
    -> Maybe LoweredProcess
    -> Maybe LoweredProcess
rewriteCombInitProc
    totalMem
    preTypes
    preWidths
    droppedInitRegs
    resolvedConstList
    rewriteInstUses
    mInitProc =
        case (mInitProc, resolvedConstList) of
            (Nothing, []) -> Nothing
            (Just ip, _) ->
                let rawIns = elems (lpInsts ip)
                    (bodyRev, termRev) = spanEndTerm (reverse rawIns)
                    filteredBody =
                        [ rewriteInstUses i
                        | i <- reverse bodyRev
                        , case i of
                            LoadConst _ d | IS.member d droppedInitRegs -> False
                            _ -> True
                        ]
                    extraInits = [LoadConst v d | (d, v) <- resolvedConstList]
                    newIns = filteredBody ++ extraInits ++ reverse termRev
                    newBlks = lowerProcessBlocks newIns
                 in Just
                        ip
                            { lpInsts = listArray (0, length newIns - 1) newIns
                            , lpBlocks = listArray (0, length newBlks - 1) newBlks
                            }
            (Nothing, _ : _) ->
                let newIns = [LoadConst v d | (d, v) <- resolvedConstList] ++ [Wait [] Nothing]
                    newBlks = lowerProcessBlocks newIns
                 in Just
                        LoweredProcess
                            { lpID = 0
                            , lpPath = ["initialization"]
                            , lpInsts = listArray (0, length newIns - 1) newIns
                            , lpBlocks = listArray (0, length newBlks - 1) newBlks
                            , lpFrameBase = 0
                            , lpNextDynMem = totalMem
                            , lpSubprog = Nothing
                            , lpSignalParams = IS.empty
                            , lpRegTypes =
                                IM.fromList
                                    [ (d, IM.findWithDefault TyGeneric d preTypes)
                                    | (d, _) <- resolvedConstList
                                    ]
                            , lpRegWidths =
                                IM.fromList
                                    [ (d, w)
                                    | (d, _) <- resolvedConstList
                                    , Just w <- [IM.lookup d preWidths]
                                    ]
                            }
        where
            spanEndTerm (w@(Wait _ _) : xs) = (xs, [w])
            spanEndTerm (h@Halt : xs) = (xs, [h])
            spanEndTerm xs = (xs, [])

-- | Rewrite global signal reads inside all subprograms after passthrough collapsing.
rewriteCombSubprogs :: Map.Map MemIndex MemIndex -> PureSubprogAnalysis -> PureSubprogAnalysis
rewriteCombSubprogs copySubstMap psa
    | Map.null copySubstMap = psa
    | otherwise =
        psa
            { psaById = IM.map (\(s, fb) -> (rewriteSub s, fb)) (psaById psa)
            , psaByName = Map.map (\(s, fb) -> (rewriteSub s, fb)) (psaByName psa)
            , psaAllUnique = Map.map rewriteSub (psaAllUnique psa)
            , psaAllById = IM.map rewriteSub (psaAllById psa)
            , psaAllByName = Map.map rewriteSub (psaAllByName psa)
            }
    where
        posCopyMap = Map.fromAscList [(k, v) | (k, v) <- Map.toAscList copySubstMap, k >= 0]
        rewriteSub s =
            let newIns = map (`renameUses` posCopyMap) (elems (lsubInsts s))
                blks = lowerSubprogramBlocks newIns
             in s
                    { lsubInsts = listArray (0, length newIns - 1) newIns
                    , lsubBlocks = listArray (0, length blks - 1) blks
                    }

-- | Collapse trivial single-target combinational wire-copy (@dst <= src@) and
-- constant-driver (@dst <= constVal@) nodes from 'LoweredCombDAG'. Wire copies
-- are transitively redirected to their upstream root source across all processes,
-- remaining combinational nodes, and subprogram IR; constant drivers are moved to
-- the initialization process so they never execute during delta cycles.
collapsePassthroughCombNodes :: CollapseCombEnv -> CollapseCombState -> CollapseCombState
collapsePassthroughCombNodes env st
    | IS.null removedNodeIds = st
    | otherwise =
        st
            { ccsInitVals = initVals'
            , ccsPureAnalysis = rewriteCombSubprogs copySubstMap psa
            , ccsInitProc = mInitProc'
            , ccsSeqProcs = map rewriteProc seqProcs
            , ccsDag = rebuildLoweredCombDAG survivingNodes (lcdCyclicPids dag)
            }
    where
        totalMem = ccsTotalMem st
        initVals = ccsInitVals st
        psa = ccsPureAnalysis st
        mInitProc = ccsInitProc st
        seqProcs = ccsSeqProcs st
        dag = ccsDag st

        origNodes = elems (lcdNodes dag)
        allProcsAndNodes = maybe id (:) mInitProc seqProcs ++ map lcnProcess origNodes
        preTypes = IM.unions (map lpRegTypes allProcsAndNodes)
        preWidths = IM.unions (map lpRegWidths allProcsAndNodes)

        forbidden = collectCombForbiddenRegs env psa mInitProc seqProcs origNodes
        dagWriteCounts = countNonInitWrites seqProcs origNodes
        candidates = mapMaybe (extractTrivialCombNode forbidden dagWriteCounts) origNodes

        candCopyMap :: IM.IntMap (Int, MemIndex)
        candCopyMap = IM.fromList [(dst, (nid, src)) | (nid, dst, Left src) <- candidates]

        candConstMap :: IM.IntMap (Int, Value)
        candConstMap = IM.fromList [(dst, (nid, val)) | (nid, dst, Right val) <- candidates]

        sameStaticMeta dst src =
            IM.lookup dst preTypes == IM.lookup src preTypes
                && IM.lookup dst preWidths == IM.lookup src preWidths

        resolveRoot visited cur
            | IS.member cur visited = Nothing
            | Just (_, val) <- IM.lookup cur candConstMap = Just (Right val)
            | Just (_, src) <- IM.lookup cur candCopyMap
            , sameStaticMeta cur src =
                resolveRoot (IS.insert cur visited) src <|> Just (Left src)
            | otherwise = Just (Left cur)

        (resolvedCopyList, resolvedConstList, removedIdList) =
            foldl' classifyCand ([], [], []) candidates
            where
                classifyCand (!copies, !consts, !nids) (nid, dst, _) =
                    case resolveRoot IS.empty dst of
                        Just (Right val) -> (copies, (dst, val) : consts, nid : nids)
                        Just (Left rootSrc)
                            | rootSrc /= dst && sameStaticMeta dst rootSrc ->
                                ((dst, rootSrc) : copies, consts, nid : nids)
                        _ -> (copies, consts, nids)

        removedNodeIds = IS.fromList removedIdList
        copySubstIM = IM.fromList resolvedCopyList
        copySubstMap = Map.fromDistinctAscList (IM.toAscList copySubstIM)
        constMap = IM.fromList resolvedConstList
        droppedInitRegs = IS.union (IM.keysSet copySubstIM) (IM.keysSet constMap)

        repReg :: MemIndex -> MemIndex
        repReg r = IM.findWithDefault r r copySubstIM

        rewriteInstUses :: Instr -> Instr
        rewriteInstUses inst
            | Map.null copySubstMap = inst
            | otherwise = renameInstr inst copySubstMap

        initVals' =
            filter (\(d, _) -> IS.notMember d droppedInitRegs) initVals
                ++ resolvedConstList

        mInitProc' =
            rewriteCombInitProc
                totalMem
                preTypes
                preWidths
                droppedInitRegs
                resolvedConstList
                rewriteInstUses
                mInitProc

        rewriteProc :: LoweredProcess -> LoweredProcess
        rewriteProc p
            | Map.null copySubstMap = p
            | otherwise =
                let newIns = map rewriteInstUses (elems (lpInsts p))
                    newBlks = lowerProcessBlocks newIns
                 in p
                        { lpInsts = listArray (0, length newIns - 1) newIns
                        , lpBlocks = listArray (0, length newBlks - 1) newBlks
                        }

        survivingNodes =
            [ let newIns = map rewriteInstUses (lcnInstrs n)
                  newInps = IS.toList (IS.fromList (map repReg (lcnInputs n)))
               in n
                    { lcnInputs = newInps
                    , lcnInstrs = newIns
                    , lcnProcess = rewriteProc (lcnProcess n)
                    }
            | n <- origNodes
            , IS.notMember (lcnID n) removedNodeIds
            ]

-- | Recompute topological levelization, evaluation order, and signal dependency
-- tables for a filtered list of 'LoweredCombNode's.
rebuildLoweredCombDAG :: [LoweredCombNode] -> IS.IntSet -> LoweredCombDAG
rebuildLoweredCombDAG [] cyc =
    LoweredCombDAG
        { lcdNodes = listArray (0, -1) []
        , lcdOrder = []
        , lcdLevels = listArray (0, -1) []
        , lcdMaxLevel = -1
        , lcdSignalDeps = IM.empty
        , lcdSignalDepsArray = listArray (0, -1) []
        , lcdMaxSig = -1
        , lcdCyclicPids = cyc
        }
rebuildLoweredCombDAG nodes cyc =
    LoweredCombDAG
        { lcdNodes = finalNodesArr
        , lcdOrder = concat levelsList
        , lcdLevels = listArray (0, maxLvl) levelsList
        , lcdMaxLevel = maxLvl
        , lcdSignalDeps = sigDeps
        , lcdSignalDepsArray =
            listArray (0, max 0 maxSig) [IM.findWithDefault [] s sigDeps | s <- [0 .. max 0 maxSig]]
        , lcdMaxSig = maxSig
        , lcdCyclicPids = cyc
        }
    where
        numNodes = length nodes
        reindexed = [n{lcnID = i} | (i, n) <- zip [0 .. numNodes - 1] nodes]
        targetMap =
            foldl'
                (\m n -> foldl' (\m' tgt -> IM.insertWith (++) tgt [lcnID n] m') m (lcnTargets n))
                IM.empty
                reindexed
        predsMap =
            IM.fromList
                [ ( lcnID n
                  , IS.toList $
                        IS.fromList
                            [ u
                            | inp <- lcnInputs n
                            , Just us <- [IM.lookup inp targetMap]
                            , u <- us
                            , u /= lcnID n
                            ]
                  )
                | n <- reindexed
                ]
        succsMap =
            foldl'
                (\m (v, ps) -> foldl' (\m' u -> IM.insertWith (++) u [v] m') m ps)
                IM.empty
                (IM.toList predsMap)
        initDeg = IM.map length predsMap
        initialFrontier = [i | (i, 0) <- IM.toList initDeg]

        buildLevels !lvl !degMap !frontier
            | null frontier = []
            | otherwise =
                let (degNext, nextRaw) = foldl' stepNode (degMap, []) frontier
                    nextFrontier = IS.toList (IS.fromList nextRaw)
                 in (lvl, frontier) : buildLevels (lvl + 1) degNext nextFrontier
            where
                stepNode (!dm, !nxt) u =
                    foldl'
                        ( \(!dm', !nxt') v ->
                            let !d = IM.findWithDefault 0 v dm' - 1
                                !dm'' = IM.insert v d dm'
                             in if d == 0 then (dm'', v : nxt') else (dm'', nxt')
                        )
                        (dm, nxt)
                        (IM.findWithDefault [] u succsMap)

        levelsPairs = buildLevels 0 initDeg initialFrontier
        levelsList = map snd levelsPairs
        maxLvl = max 0 (length levelsList - 1)
        levelMap =
            IM.fromList [(i, lvl) | (lvl, ns) <- levelsPairs, i <- ns]
        finalNodesArr =
            listArray
                (0, numNodes - 1)
                [n{lcnLevel = IM.findWithDefault 0 (lcnID n) levelMap} | n <- reindexed]
        sigDeps =
            IM.map (IS.toList . IS.fromList) $
                foldl'
                    ( \m n ->
                        foldl' (\m' inp -> IM.insertWith (++) inp [lcnID n] m') m (lcnInputs n)
                    )
                    IM.empty
                    reindexed
        maxSig
            | IM.null sigDeps = -1
            | otherwise = fst (IM.findMax sigDeps)

-- | Construct a pure 'LoweredDesign' directly from elaborated design parts.
buildLoweredDesignFromParts
    :: LowerConfig
    -> Int
    -> [ProcessG step frame]
    -> Map.Map T.Text (SubprogramG step2)
    -> FileInfoMap
    -> SignalDriverMap
    -> TraceMap
    -> LoweredAMS
    -> LoweredDesign
buildLoweredDesignFromParts cfg memSize processes subprogs fileInfos drivers traceMap loweredAms =
    buildLoweredDesignWithSymbols
        cfg
        memSize
        processes
        subprogs
        fileInfos
        drivers
        traceMap
        traceSymbols
        loweredAms
    where
        traceSymbols = Map.fromList [(tsPath t, tsIndex t) | t <- traceMap]

-- | Internal builder accepting a pre-populated symbol register directory.
buildLoweredDesignWithSymbols
    :: LowerConfig
    -> Int
    -> [ProcessG step frame]
    -> Map.Map T.Text (SubprogramG step2)
    -> FileInfoMap
    -> SignalDriverMap
    -> TraceMap
    -> Map.Map [T.Text] MemIndex
    -> LoweredAMS
    -> LoweredDesign
buildLoweredDesignWithSymbols
    cfg
    memSize
    processes
    subprogs
    fileInfos
    drivers
    traceMap
    symRegs
    loweredAms =
        LoweredDesign
            { ldStaticMemSize = memSize
            , ldTotalMemSize = finalTotalMem
            , ldInitValues = finalInitVals
            , ldInitVecValues = finalInitVecVals
            , ldVecLayout = finalVecLayout
            , ldInitProcess = finalInitProc
            , ldProcesses = finalSeqProcs
            , ldSubprogsById = finalSubprogsById
            , ldSubprogsByName = finalSubprogsByName
            , ldPureSubprograms = finalPureAnalysis
            , ldCombDAG = finalDag
            , ldClockGuards = cgi
            , ldSignalFanout = fanoutArray
            , ldCombinedFanout = combinedFanout
            , ldTrackedSignals = trackedSigs
            , ldHasLoadEvent = hasLoadEv
            , ldDrivers = drivers
            , ldTraceMap = traceMap
            , ldSymbolRegs = symRegs
            , ldUsesDynamicArrays = any isDynArrInst allLoweredInsts
            , ldUsesProtectedTypes = any isProtInst allLoweredInsts
            , ldFileInfos = fileInfos
            , ldAMS = loweredAms
            }
        where
            cgi = analyzeClockGuards processes
            triggerSigs =
                IS.fromList (map cgClockSig (cgiGuards cgi) ++ IM.keys (cgiRisingEdge cgi))
            multiDriverSigs = IS.fromList (IM.keys drivers)

            pureAnalysis = analyzePureSubprograms memSize subprogs
            totalMem = psaNextMem pureAnalysis
            isPureCall = isPureAnalysisTarget pureAnalysis

            (rawDag, seqProcs) =
                buildCombinatorialDAGWithSubprogs
                    isPureCall
                    (lcCombDagLimit cfg)
                    triggerSigs
                    multiDriverSigs
                    processes

            allProcInsts = concatMap (elems . procInsts) processes

            isNonLogicEnumInstr = \case
                LoadConst (VEnum n) d | d >= 0 && (n < 0 || n > 8) -> [d]
                IntToEnum _ d | d >= 0 -> [d]
                _ -> []

            isNonBitEnumInstr = \case
                LoadConst (VEnum n) d | d >= 0 && (n < 0 || n > 1) -> [d]
                IntToEnum _ d | d >= 0 -> [d]
                _ -> []

            nonLogicSeedSet = IS.fromList (concatMap isNonLogicEnumInstr allProcInsts)
            nonBitSeedSet = IS.fromList (concatMap isNonBitEnumInstr allProcInsts)

            seedProcTypes = IM.unions (map procRegTypes processes)
            seedProcWidths = IM.unions (map procRegWidths processes)

            (globalTypesRaw, globalWidthsRaw) =
                inferRegMetaWithEnums
                    nonLogicSeedSet
                    nonBitSeedSet
                    seedProcTypes
                    seedProcWidths
                    allProcInsts

            !globalTypes = snd (IM.split (-1) globalTypesRaw)
            !globalWidths = snd (IM.split (-1) globalWidthsRaw)

            prepareLoweredProc p =
                let rawInsts = elems (procInsts p)
                    !usedRegs = collectInstsRegs rawInsts
                    procNonLogic =
                        foldl'
                            (flip IS.insert)
                            nonLogicSeedSet
                            (concatMap isNonLogicEnumInstr rawInsts)
                    procNonBit =
                        foldl' (flip IS.insert) nonBitSeedSet (concatMap isNonBitEnumInstr rawInsts)
                    baseTypes = IM.union (procRegTypes p) (IM.restrictKeys globalTypes usedRegs)
                    baseWidths = IM.union (procRegWidths p) (IM.restrictKeys globalWidths usedRegs)
                    (tMap, wMap) =
                        inferRegMetaWithEnums procNonLogic procNonBit baseTypes baseWidths rawInsts
                    specInsts = map (specializeOpsWithEnums procNonLogic procNonBit tMap) rawInsts
                    blks = lowerProcessBlocks specInsts
                 in LoweredProcess
                        { lpID = procID p
                        , lpPath = procPath p
                        , lpInsts = listArray (0, length specInsts - 1) specInsts
                        , lpBlocks = listArray (0, length blks - 1) blks
                        , lpFrameBase = procFrameBase p
                        , lpNextDynMem = procNextDynMem p
                        , lpSubprog = procSubprog p
                        , lpSignalParams = procSignalParams p
                        , lpRegTypes = tMap
                        , lpRegWidths = wMap
                        }

            allLoweredSeqProcs = map prepareLoweredProc seqProcs

            -- Partition declarative constant writes from Process 0 ("initialization").
            (initValues, mInitProc, loweredSeqProcs) = case partitionInitProcess allLoweredSeqProcs of
                (vals, mInit, rest) -> (vals, mInit, rest)

            partitionInitProcess [] = ([], Nothing, [])
            partitionInitProcess (p : ps)
                | lpPath p == ["initialization"] =
                    let instsList = elems (lpInsts p)
                        (consts, remInsts) = splitLeadingConsts instsList
                        cleanRem = stripTrailingWaitHalt remInsts
                        mInit
                            | null cleanRem = Nothing
                            | otherwise =
                                let blks = lowerProcessBlocks (cleanRem ++ [Wait [] Nothing])
                                    instArr =
                                        listArray
                                            (0, length cleanRem)
                                            (cleanRem ++ [Wait [] Nothing])
                                 in Just $
                                        p
                                            { lpInsts = instArr
                                            , lpBlocks = listArray (0, length blks - 1) blks
                                            }
                     in (consts, mInit, ps)
                | otherwise =
                    let (vals, mInit, rest) = partitionInitProcess ps
                     in (vals, mInit, p : rest)

            splitLeadingConsts (LoadConst v r : rest)
                | r >= 0 =
                    let (more, tailInsts) = splitLeadingConsts rest
                     in ((r, v) : more, tailInsts)
            splitLeadingConsts other = ([], other)

            stripTrailingWaitHalt instsList = case reverse instsList of
                (Wait [] Nothing : revBody) -> reverse revBody
                (Halt : revBody) -> reverse revBody
                _ -> instsList

            lowerNode n =
                let lp = prepareLoweredProc (nodeProcess n)
                    specInstrs =
                        map
                            (specializeOpsWithEnums nonLogicSeedSet nonBitSeedSet (lpRegTypes lp))
                            (nodeInstrs n)
                 in LoweredCombNode
                        { lcnID = nodeID n
                        , lcnProcID = nodeProcID n
                        , lcnInputs = nodeInputs n
                        , lcnTargets = nodeTargets n
                        , lcnTarget = nodeTarget n
                        , lcnLevel = nodeLevel n
                        , lcnInstrs = specInstrs
                        , lcnIsTrigger = nodeIsTrigger n
                        , lcnProcess = lp
                        }

            loweredDag =
                LoweredCombDAG
                    { lcdNodes = fmap lowerNode (dagNodes rawDag)
                    , lcdOrder = dagOrder rawDag
                    , lcdLevels = dagLevels rawDag
                    , lcdMaxLevel = dagMaxLevel rawDag
                    , lcdSignalDeps = dagSignalDeps rawDag
                    , lcdSignalDepsArray = dagSignalDepsArray rawDag
                    , lcdMaxSig = dagMaxSig rawDag
                    , lcdCyclicPids = dagCyclicPids rawDag
                    }

            amsRegSet =
                IS.fromList
                    $ filter (>= 0)
                    $ lamsUniqueQuants loweredAms
                        ++ lamsAlgRegs loweredAms
                        ++ concatMap (\(q, d) -> [q, d]) (lamsDiffPairs loweredAms)
                        ++ lamsEquResRegs loweredAms
                        ++ concatMap (\(a, b, c) -> [a, b, c]) (lamsAboveTriples loweredAms)
                        ++ [lamsDomainReg loweredAms, lamsFreqReg loweredAms]

            ( rawSpecTotalMem
              , rawSpecInitValues
              , rawSpecPureAnalysis
              , rawSpecInitProc
              , rawSpecSeqProcs
              , rawSpecDag
                )
                | lcMaxUnboxedVecWidth cfg > 0 =
                    specializePureSubprograms
                        totalMem
                        initValues
                        pureAnalysis
                        mInitProc
                        loweredSeqProcs
                        loweredDag
                        drivers
                        amsRegSet
                | otherwise =
                    (totalMem, initValues, pureAnalysis, mInitProc, loweredSeqProcs, loweredDag)

            clockGatedSigs = IS.fromList (map cgClockSig (cgiGuards cgi))
            risingClockSigs = IM.keysSet (cgiRisingEdge cgi)
            clockSigs = IS.union clockGatedSigs risingClockSigs
            traceSet = IS.fromList (map tsIndex traceMap)

            collapsed =
                collapsePassthroughCombNodes
                    CollapseCombEnv
                        { cceTraceSet = traceSet
                        , cceClockSigs = clockSigs
                        , cceDrivers = drivers
                        , cceAms = loweredAms
                        }
                    CollapseCombState
                        { ccsTotalMem = rawSpecTotalMem
                        , ccsInitVals = rawSpecInitValues
                        , ccsPureAnalysis = rawSpecPureAnalysis
                        , ccsInitProc = rawSpecInitProc
                        , ccsSeqProcs = rawSpecSeqProcs
                        , ccsDag = rawSpecDag
                        }
            specTotalMem = ccsTotalMem collapsed
            specInitValues = ccsInitVals collapsed
            specPureAnalysis = ccsPureAnalysis collapsed
            specInitProc = ccsInitProc collapsed
            specSeqProcs = ccsSeqProcs collapsed
            specDag = ccsDag collapsed

            irProcsForFanout = map toIRProc (maybe id (:) specInitProc specSeqProcs)
            irSubsForFanout = map toIRSub (Map.elems (psaAllUnique specPureAnalysis))
            toIRProc :: LoweredProcess -> IRProcess
            toIRProc lp =
                Process
                    { procID = lpID lp
                    , procPath = lpPath lp
                    , procState = ProcRunning
                    , procPC = 0
                    , procInsts = lpInsts lp
                    , procSteps = listArray (0, -1) []
                    , procBlocks = lpBlocks lp
                    , procBlockSteps = listArray (0, -1) []
                    , procCallStack = []
                    , procFrameBase = lpFrameBase lp
                    , procNextDynMem = lpNextDynMem lp
                    , procSubprog = lpSubprog lp
                    , procSignalParams = lpSignalParams lp
                    , procRegTypes = lpRegTypes lp
                    , procRegWidths = lpRegWidths lp
                    }
            toIRSub :: LoweredSubprogram -> IRSubprogram
            toIRSub ls =
                Subprogram
                    { subId = lsubId ls
                    , subName = lsubName ls
                    , subInsts = lsubInsts ls
                    , subBlocks = lsubBlocks ls
                    , subSteps = listArray (0, -1) []
                    , subParamCount = length (lsubParamInfos ls)
                    , subParamInfos = lsubParamInfos ls
                    , subLocalCount = lsubLocalCount ls
                    , subReturnIdx = lsubReturnIdx ls
                    , subReturnCount = lsubReturnCount ls
                    , subSpecText = lsubSpecText ls
                    , subRenderedName = lsubRenderedName ls
                    , subRegTypes = lsubRegTypes ls
                    , subRegWidths = lsubRegWidths ls
                    }
            (combinedFanout, fanoutArray, procTrackedSigs, procHasLoadEv) =
                buildSignalFanout clockSigs irProcsForFanout irSubsForFanout
            (combTrackedSigs, combHasLoadEv) =
                computeTrackedSignals irSubsForFanout (map lcnInstrs combNodesList)
            trackedSigs = IS.union procTrackedSigs combTrackedSigs
            hasLoadEv = procHasLoadEv || combHasLoadEv

            allLoweredInsts =
                concatMap (elems . lpInsts) (maybe id (:) specInitProc specSeqProcs)
                    ++ concatMap (elems . lsubInsts) (Map.elems (psaAllUnique specPureAnalysis))
                    ++ concatMap lcnInstrs (elems (lcdNodes specDag))

            isDynArrInst (InitArrayDynamic{}) = True
            isDynArrInst (ConstructArray{}) = True
            isDynArrInst _ = False

            isProtInst (LoadConst (VProtectedVal _) _) = True
            isProtInst _ = False

            pureSubSpecsForVec =
                [ ( sid
                  , fBase
                  , [(pssLocalOffset s, pssMode s) | s <- lsubParamSpecs lsub]
                  , lsubReturnIdx lsub
                  , lsubReturnCount lsub
                  , elems (lsubInsts lsub)
                  )
                | (sid, (lsub, fBase)) <- IM.toAscList (psaById specPureAnalysis)
                ]

            coroSubInstsForVec =
                [ (sid, map pssMode (lsubParamSpecs lsub), elems (lsubInsts lsub))
                | (sid, lsub) <- IM.toList (psaAllById specPureAnalysis)
                , not (IM.member sid (psaById specPureAnalysis))
                ]

            combNodesList = elems (lcdNodes specDag)
            combSpecsForVec = [(lcnTargets n, lcnInstrs n) | n <- combNodesList]

            vecEnabled = lcMaxUnboxedVecWidth cfg > 0

            ( finalTotalMem
              , finalVecLayout
              , finalInitVecVals
              , finalInitVals
              , finalInitProc
              , finalSeqProcs
              , finalDag
              , finalPureAnalysis
                )
                | not vecEnabled =
                    ( specTotalMem
                    , emptyVecLayout
                    , []
                    , specInitValues
                    , specInitProc
                    , specSeqProcs
                    , specDag
                    , specPureAnalysis
                    )
                | otherwise =
                    let ( mInit'
                          , vLayout
                          , vInitVec
                          , vInitBox
                          , mInitInsVec
                          , seqInsVec
                          , combInsVec
                          , pureInsVec
                            ) =
                            lowerDesignVectors
                                (lcMaxUnboxedVecWidth cfg)
                                (lcMaxUnboxedVecArrayLen cfg)
                                (lcMaxUnboxedVecArrayWords cfg)
                                specTotalMem
                                specInitValues
                                (fmap (elems . lpInsts) specInitProc)
                                (map (elems . lpInsts) specSeqProcs)
                                combSpecsForVec
                                pureSubSpecsForVec
                                coroSubInstsForVec
                                drivers
                                trackedSigs
                                amsRegSet
                        pureMap = IM.fromList pureInsVec
                        rebuildSub sid lsub = case IM.lookup sid pureMap of
                            Just ins ->
                                let blks = lowerSubprogramBlocks ins
                                 in lsub
                                        { lsubInsts = listArray (0, length ins - 1) ins
                                        , lsubBlocks = listArray (0, length blks - 1) blks
                                        }
                            Nothing -> lsub
                        subById' = IM.mapWithKey rebuildSub (psaAllById specPureAnalysis)
                        subByName' =
                            Map.map
                                (\s -> IM.findWithDefault s (unSubId (lsubId s)) subById')
                                (psaAllByName specPureAnalysis)
                        pureAnalysis' =
                            specPureAnalysis
                                { psaById =
                                    IM.mapWithKey
                                        (\sid (s, fb) -> (rebuildSub sid s, fb))
                                        (psaById specPureAnalysis)
                                , psaByName =
                                    Map.map
                                        (\(s, fb) -> (rebuildSub (unSubId (lsubId s)) s, fb))
                                        (psaByName specPureAnalysis)
                                , psaAllById = subById'
                                , psaAllByName = subByName'
                                , psaAllUnique =
                                    Map.map
                                        (\s -> rebuildSub (unSubId (lsubId s)) s)
                                        (psaAllUnique specPureAnalysis)
                                }
                        (dLo, dHi) = bounds (lcdNodes specDag)
                        dag' =
                            specDag
                                { lcdNodes =
                                    listArray
                                        (dLo, dHi)
                                        ( zipWith
                                            (\n ins -> n{lcnInstrs = ins})
                                            combNodesList
                                            combInsVec
                                        )
                                }
                        rebuildProc p newInsts =
                            let blks = lowerProcessBlocks newInsts
                             in p
                                    { lpInsts = listArray (0, length newInsts - 1) newInsts
                                    , lpBlocks = listArray (0, length blks - 1) blks
                                    }
                     in ( mInit'
                        , vLayout
                        , vInitVec
                        , vInitBox
                        , liftA2 rebuildProc specInitProc mInitInsVec
                        , zipWith rebuildProc specSeqProcs seqInsVec
                        , dag'
                        , pureAnalysis'
                        )

            finalSubprogsById = psaAllById finalPureAnalysis
            finalSubprogsByName = psaAllByName finalPureAnalysis

            unSubId (SubprogId sid) = sid

-- | Build a pure 'LoweredDesign' from an 'ElaboratedDesign'.
buildLoweredDesign
    :: LowerConfig
    -> ElaboratedDesign
    -> LoweredDesign
buildLoweredDesign cfg ed =
    buildLoweredDesignWithSymbols
        cfg
        (edMemSize ed)
        (edProcesses ed)
        (edSubprograms ed)
        (edFileInfos ed)
        (edDrivers ed)
        (edTraceMap ed)
        symRegs
        (buildLoweredAMS (edAMS ed) (edGlobalSyms ed) (edProcesses ed))
    where
        traceSyms = Map.fromList [(tsPath t, tsIndex t) | t <- edTraceMap ed]
        symRegs = Map.union traceSyms (edGlobalSyms ed)

-- | Build a 'LoweredDesign' reading optional environment lowering limits (@ZENO_DAG_LIMIT@).
buildLoweredDesignIO
    :: ElaboratedDesign
    -> IO LoweredDesign
buildLoweredDesignIO ed = do
    mDagLimitStr <- lookupEnv "ZENO_DAG_LIMIT"
    mMaxVecStr <- lookupEnv "ZENO_MAX_VEC_WIDTH"
    let cfg =
            defaultLowerConfig
                { lcCombDagLimit = mDagLimitStr >>= readMaybe
                , lcMaxUnboxedVecWidth =
                    fromMaybe (lcMaxUnboxedVecWidth defaultLowerConfig) (mMaxVecStr >>= readMaybe)
                }
    return (buildLoweredDesign cfg ed)

-- | Validate structural invariants expected by any backend consuming 'LoweredDesign'.
-- Returns an empty list on success or human-readable violation descriptions.
validateLoweredDesign :: LoweredDesign -> [String]
validateLoweredDesign ld =
    concatMap validateProc (maybe id (:) (ldInitProcess ld) (ldProcesses ld))
        ++ concatMap validateSub (IM.elems (ldSubprogsById ld))
        ++ concatMap validateCombNode (elems (lcdNodes (ldCombDAG ld)))
        ++ validatePureFrames
        ++ validateVecLayout (ldVecLayout ld) vecStreams
    where
        vecStreams =
            [(id, elems (lpInsts p)) | p <- maybe id (:) (ldInitProcess ld) (ldProcesses ld)]
                ++ [(id, lcnInstrs n) | n <- elems (lcdNodes (ldCombDAG ld))]
                ++ [ (remapPureReg fBase, elems (lsubInsts s))
                   | (s, fBase) <- IM.elems (psaById (ldPureSubprograms ld))
                   ]
        isControlOrPseudo = \case
            Jump{} -> True
            JumpIf{} -> True
            JumpIfNot{} -> True
            JumpBlock{} -> True
            JumpIfBlock{} -> True
            JumpIfBlockOnly{} -> True
            JumpIfNotBlock{} -> True
            Phi{} -> True
            Wait{} -> True
            Halt -> True
            Stop -> True
            Return -> True
            LoopNext{} -> True
            LoopExit{} -> True
            _ -> False

        validateCFG label blksArr =
            let (lo, hi) = bounds blksArr
                blks = elems blksArr
                rangeErr = ["Invalid block bounds in " ++ label | lo /= 0 || hi < 0]
                idErr = ["Non-contiguous bbId in " ++ label | map bbId blks /= [0 .. hi]]
                instErrs =
                    [ "Disallowed control/pseudo instruction in "
                        ++ label
                        ++ " bb "
                        ++ show (bbId b)
                        ++ ": "
                        ++ show inst
                    | b <- blks
                    , inst <- bbInsts b
                    , isControlOrPseudo inst
                    ]
                validTgt t = t >= 0 && t <= hi
                termErrs =
                    [ "Out-of-bounds terminator target in " ++ label ++ " bb " ++ show (bbId b)
                    | b <- blks
                    , let bad = case bbTerm b of
                            TermWait _ _ r -> not (validTgt r)
                            TermJump t -> not (validTgt t)
                            TermBranch _ t f -> not (validTgt t && validTgt f)
                            TermHalt -> False
                            TermStop -> False
                            TermReturn -> False
                    , bad
                    ]
             in rangeErr ++ idErr ++ instErrs ++ termErrs

        validateProc p =
            validateCFG ("process " ++ show (lpID p)) (lpBlocks p)

        validateSub s =
            validateCFG ("subprogram " ++ T.unpack (lsubRenderedName s)) (lsubBlocks s)
                ++ [ "Parameter spec length mismatch in " ++ T.unpack (lsubRenderedName s)
                   | length (lsubParamInfos s) /= length (lsubParamSpecs s)
                   ]

        validateCombNode n =
            [ "Negative/non-static register in CombNode " ++ show (lcnID n) ++ ": " ++ show inst
            | inst <- lcnInstrs n
            , let regs = getUses inst ++ maybe [] (: []) (getDef inst)
            , any (< 0) regs
            ]
                ++ [ "Host call inside CombNode " ++ show (lcnID n) ++ ": " ++ show inst
                   | inst <- lcnInstrs n
                   , isHostCallInstr inst
                   ]

        validatePureFrames =
            [ "Pure subprogram frame out of range for " ++ T.unpack (lsubRenderedName s)
            | (s, fBase) <- IM.elems (psaById (ldPureSubprograms ld))
            , not (lsubIsPure s)
                || fBase < ldStaticMemSize ld
                || fBase >= ldTotalMemSize ld
            ]
