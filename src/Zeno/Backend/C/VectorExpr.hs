{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.VectorExpr
-- Description : C99 codegen for lowered unboxed vector and vector-array IR instructions
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Emits C99 statements for unboxed bit/logic vectors and fixed-size arrays of
-- unboxed vectors ('LoadConstVec', 'VecBinOp', 'VecArith', slice/element access,
-- resolution, and signal scheduling).
module Zeno.Backend.C.VectorExpr
    ( emitVectorInstr
    )
where

-- Standard Library
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Text as T
import qualified Data.Text.Lazy.Builder as TB

-- Zeno Modules
import Zeno.Backend.C.RegAccess
    ( CEmitMode (..)
    , cBool
    , curPidExpr
    , emitReadI64
    , emitReadSlotMode
    , emitWriteI64
    , emitWriteSlotMode
    , line
    , regLocAt
    , vecArrayBankInfo
    )
import Zeno.Backend.C.Types (CRegLoc (..), CStoragePlan (..), showT)
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , Instr (..)
    , MemIndex
    , TypeTag (..)
    , UnOpKind (..)
    , VecElemIndex (..)
    , VecRepKind (..)
    , VecSliceBounds (..)
    , VectorOp (..)
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , vecWordCount
    )

-- | Precomputed C expressions and direction flags for a 'VecSliceBounds' slice.
data SliceBoundsInfo = SliceBoundsInfo
    { sbiBinds :: !T.Text
    , sbiAStart :: !T.Text
    , sbiStep :: !T.Text
    , sbiSv :: !T.Text
    , sbiEv :: !T.Text
    , sbiBv :: !T.Text
    , sbiArrDw :: !Bool
    , sbiSlDw :: !Bool
    }

-- | Emit C99 code for an unboxed vector or vector-array IR instruction.
-- Returns 'Nothing' for scalar/composite/control instructions handled elsewhere.
emitVectorInstr :: CStoragePlan -> CEmitMode -> Instr -> Maybe TB.Builder
emitVectorInstr plan mode = \case
    LoadConstVec _ _ ws dest ->
        Just (emitStoreConstWords (vecOffOf dest) ws)
    MoveVec kind width src dest ->
        Just (emitCopyVec (vecOffOf src) (vecOffOf dest) (vecWordCount kind width))
    LoadDrivingValueVec kind width sig dest ->
        Just (emitCopyVec (vecOffOf sig) (vecOffOf dest) (vecWordCount kind width))
    LoadLastValueVec kind width sig dest ->
        Just (emitLoadLast (vecOffOf sig) (vecOffOf dest) sig (vecWordCount kind width))
    ScheduleAssignVec kind width src tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            emitCombVecCopy (vecOffOf src) tgt (vecWordCount kind width) False pid multiSigs
        _
            | tgt >= 0
            , delay <= 0
            , not (IS.member tgt (cspMultiDriverSigs plan))
            , Just info <- IM.lookup tgt (vlRegs (cspVecLayout plan))
            , Just noff <- IM.lookup tgt (vlNextOff (cspVecLayout plan)) ->
                line $
                    "zeno_schedule_assign_vec_direct(sim, "
                        <> showT (vecOffOf src)
                        <> "U, "
                        <> showT (vsiWordOff info)
                        <> "U, "
                        <> showT noff
                        <> ", "
                        <> showT tgt
                        <> ", "
                        <> showT (vecWordCount kind width)
                        <> "U);"
            | otherwise ->
                line $
                    "zeno_schedule_assign_vec(sim, "
                        <> showT (vecOffOf src)
                        <> "U, "
                        <> showT tgt
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT width
                        <> "U, INT64_C("
                        <> showT delay
                        <> "), "
                        <> curPidExpr mode
                        <> ");"
    ScheduleSliceAssignVec kind dw sw src bnds tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            let dstPtrExpr
                    | tgt >= 0 && not (IS.member tgt multiSigs) =
                        "sim->g_vec + " <> showT (vecOffOf tgt) <> "U"
                    | otherwise =
                        "sim->g_vec + zeno_reg_loc(zeno_resolve_driver("
                            <> showT tgt
                            <> ", "
                            <> showT pid
                            <> ")).idx"
             in emitCombVecSliceStore kind dw sw (vecOffOf src) src bnds dstPtrExpr ""
        _
            | tgt >= 0
            , delay <= 0
            , not (IS.member tgt (cspMultiDriverSigs plan))
            , Just info <- IM.lookup tgt (vlRegs (cspVecLayout plan))
            , Just noff <- IM.lookup tgt (vlNextOff (cspVecLayout plan)) ->
                let nw = vecWordCount kind dw
                 in if sw == 0
                        then
                            line $
                                "zeno_schedule_vec_elem_direct(sim, (uint8_t)("
                                    <> emitReadI64 plan mode src
                                    <> "), "
                                    <> showT (vsiWordOff info)
                                    <> "U, "
                                    <> showT noff
                                    <> ", "
                                    <> showT tgt
                                    <> ", "
                                    <> cBool (kind == VecLogic)
                                    <> ", "
                                    <> showT dw
                                    <> "U, "
                                    <> showT nw
                                    <> "U, "
                                    <> sliceDynStartExpr bnds
                                    <> ");"
                        else
                            let sbi = buildSliceBounds bnds
                             in line $
                                    "{ "
                                        <> sbiBinds sbi
                                        <> "zeno_schedule_vec_slice_direct(sim, "
                                        <> showT (vecOffOf src)
                                        <> "U, "
                                        <> showT (vsiWordOff info)
                                        <> "U, "
                                        <> showT noff
                                        <> ", "
                                        <> showT tgt
                                        <> ", "
                                        <> cBool (kind == VecLogic)
                                        <> ", "
                                        <> showT dw
                                        <> "U, "
                                        <> showT sw
                                        <> "U, "
                                        <> showT nw
                                        <> "U, "
                                        <> sbiAStart sbi
                                        <> ", "
                                        <> sbiStep sbi
                                        <> "); }"
            | otherwise ->
                emitSchedVecSlice
                    kind
                    dw
                    sw
                    src
                    bnds
                    ( "zeno_schedule_slice_assign_vec_scalar(sim, (uint8_t)("
                        <> emitReadI64 plan mode src
                        <> "), "
                        <> showT tgt
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT dw
                        <> "U, "
                    )
                    ( "zeno_schedule_slice_assign_vec(sim, "
                        <> showT (vecOffOf src)
                        <> "U, "
                        <> showT tgt
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT dw
                        <> "U, "
                        <> showT sw
                        <> "U, "
                    )
                    delay
    ResolveVec kind width drvs tgt ->
        let isLog = kind == VecLogic
            tOff = vecOffOf tgt
            nW = vecWordCount kind width
            drvOffs = map vecOffOf drvs
            accLoop dstExpr = case drvOffs of
                [] -> mempty
                (d0 : rest) ->
                    line
                        ( "zeno_vec_copy("
                            <> dstExpr
                            <> ", sim->g_vec + "
                            <> showT d0
                            <> "U, "
                            <> showT nW
                            <> "U);"
                        )
                        <> mconcat
                            [ line
                                ( "zeno_vec_resolve_acc("
                                    <> dstExpr
                                    <> ", sim->g_vec + "
                                    <> showT dk
                                    <> "U, "
                                    <> cBool isLog
                                    <> ", "
                                    <> showT width
                                    <> "U);"
                                )
                            | dk <- rest
                            ]
         in Just $ case mode of
                ModeCombNode{} -> accLoop ("sim->g_vec + " <> showT tOff <> "U")
                _ ->
                    TB.fromText "        {\n"
                        <> line ("uint64_t _z_rv[" <> showT nW <> "];")
                        <> accLoop "_z_rv"
                        <> line
                            ( "if (!zeno_vec_eq(sim->g_vec + "
                                <> showT tOff
                                <> "U, _z_rv, "
                                <> showT nW
                                <> "U)) {"
                            )
                        <> line ("    int32_t _z_lo = zeno_vec_last_off(" <> showT tgt <> ");")
                        <> line
                            ( "    if (_z_lo >= 0) zeno_vec_copy(sim->sig_last_vec + _z_lo, sim->g_vec + "
                                <> showT tOff
                                <> "U, "
                                <> showT nW
                                <> "U);"
                            )
                        <> line
                            ( "    zeno_vec_copy(sim->g_vec + "
                                <> showT tOff
                                <> "U, _z_rv, "
                                <> showT nW
                                <> "U);"
                            )
                        <> line
                            ( "    zeno_record_comb_change_vec(sim, "
                                <> showT tgt
                                <> ", _z_rv, 0U);"
                            )
                        <> line "} else {"
                        <> line
                            ("    sim->sig_active_seq[" <> showT tgt <> "] = sim->sim_cycle_seq;")
                        <> line
                            ( "    if (zeno_is_tracked("
                                <> showT tgt
                                <> ")) { sim->sig_last_active["
                                <> showT tgt
                                <> "] = sim->sim_time; sim->sig_last_trans["
                                <> showT tgt
                                <> "] ^= 1; }"
                            )
                        <> line "}"
                        <> TB.fromText "        }\n"
    VecUnOp op kind width src dest -> Just $ emitVecUnOp op kind width src dest
    VecBinOp op kind w1 w2 s1 s2 dest -> Just $ emitVecBinOp op kind w1 w2 s1 s2 dest
    VecLoadElem kind width arrIdx elemIdx dest ->
        let isLog = kind == VecLogic
            getter = if isLog then "zeno_vec_get_logic" else "zeno_vec_get_bit"
         in Just $
                emitWriteI64
                    plan
                    mode
                    dest
                    (if isLog then TyLogic else TyBit)
                    ( "(int64_t)"
                        <> getter
                        <> "(sim->g_vec + "
                        <> showT (vecOffOf arrIdx)
                        <> "U, "
                        <> showT width
                        <> "U, "
                        <> elemIdxExpr elemIdx
                        <> ")"
                    )
    VecStoreElem kind width arrIdx elemIdx src ->
        let setter = if kind == VecLogic then "zeno_vec_set_logic" else "zeno_vec_set_bit"
         in Just
                $ line
                $ setter
                    <> "(sim->g_vec + "
                    <> showT (vecOffOf arrIdx)
                    <> "U, "
                    <> showT width
                    <> "U, "
                    <> elemIdxExpr elemIdx
                    <> ", (uint8_t)("
                    <> emitReadI64 plan mode src
                    <> "));"
    VecLoadSlice kind sw dw arrIdx bnds dest ->
        let sbi = buildSliceBounds bnds
         in Just
                $ line
                $ "{ "
                    <> sbiBinds sbi
                    <> "zeno_vec_load_slice(sim->g_vec + "
                    <> showT (vecOffOf dest)
                    <> "U, sim->g_vec + "
                    <> showT (vecOffOf arrIdx)
                    <> "U, "
                    <> cBool (kind == VecLogic)
                    <> ", "
                    <> showT sw
                    <> "U, "
                    <> showT dw
                    <> "U, "
                    <> sbiAStart sbi
                    <> ", "
                    <> sbiStep sbi
                    <> "); }"
    VecReduceSlice op kind sw arrIdx bnds dest ->
        let sbi = buildSliceBounds bnds
            modeInt :: Int
            modeInt = case op of
                OpReduceAndBitVec -> 0
                OpReduceAndLogicVec -> 0
                OpReduceAnd -> 0
                OpReduceOrBitVec -> 1
                OpReduceOrLogicVec -> 1
                OpReduceOr -> 1
                _ -> 2
            resTag = if kind == VecBit then TyBit else TyLogic
            lenExpr = case bnds of
                SliceConst _ aLen _ -> "INT64_C(" <> showT aLen <> ")"
                SliceDyn _ _ _ _ slDw ->
                    if slDw
                        then "((_z_sv >= _z_ev) ? ((_z_sv - _z_ev) + INT64_C(1)) : INT64_C(0))"
                        else "((_z_ev >= _z_sv) ? ((_z_ev - _z_sv) + INT64_C(1)) : INT64_C(0))"
            writeStmt =
                emitWriteI64 plan mode dest resTag $
                    "(int64_t)zeno_uvec_reduce_slice(sim->g_vec + "
                        <> showT (vecOffOf arrIdx)
                        <> "U, "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT sw
                        <> "U, "
                        <> showT modeInt
                        <> "U, "
                        <> sbiAStart sbi
                        <> ", "
                        <> sbiStep sbi
                        <> ", "
                        <> lenExpr
                        <> ")"
         in Just $
                if T.null (sbiBinds sbi)
                    then writeStmt
                    else line ("{ " <> sbiBinds sbi) <> writeStmt <> line "}"
    VecStoreSlice kind dw sw arrIdx bnds src ->
        Just $
            emitCombVecSliceStore
                kind
                dw
                sw
                (vecOffOf src)
                src
                bnds
                ("sim->g_vec + " <> showT (vecOffOf arrIdx) <> "U")
                ""
    VecArith vop kind w1 w2 dw args dest -> Just $ emitVecArith vop kind w1 w2 dw args dest
    VecSplatElem kind width src dest ->
        Just
            $ line
            $ "zeno_vec_splat_elem(sim->g_vec + "
                <> showT (vecOffOf dest)
                <> "U, "
                <> cBool (kind == VecLogic)
                <> ", "
                <> showT width
                <> "U, (uint8_t)("
                <> emitReadI64 plan mode src
                <> "));"
    BoxVec kind width src dest ->
        Just $
            emitWriteSlotMode
                plan
                mode
                dest
                ( "zeno_vec_box(sim, sim->g_vec + "
                    <> showT (vecOffOf src)
                    <> "U, "
                    <> cBool (kind == VecLogic)
                    <> ", "
                    <> showT width
                    <> "U)"
                )
    UnboxVec kind width src dest ->
        Just
            $ line
            $ "{ ZenoSlot _z_uv = "
                <> emitReadSlotMode plan mode src
                <> "; zeno_vec_unbox(sim->g_vec + "
                <> showT (vecOffOf dest)
                <> "U, &_z_uv, "
                <> cBool (kind == VecLogic)
                <> ", "
                <> showT width
                <> "U); }"
    LoadConstVecArray _ _ _ ws dest ->
        Just (emitStoreConstWords (vecArrOff dest) ws)
    InitVecArrayConst kind elemW arrLen elemWords dest ->
        let dOff = vecArrOff dest
            eNW = vecWordCount kind elemW
         in Just $ case elemWords of
                [w0] ->
                    line $
                        "{ uint32_t _z_i; for (_z_i = 0; _z_i < "
                            <> showT arrLen
                            <> "U; _z_i++) sim->g_vec["
                            <> showT dOff
                            <> "U + _z_i] = UINT64_C("
                            <> showT w0
                            <> "); }"
                _ ->
                    line $
                        "{ static const uint64_t _z_ew["
                            <> showT eNW
                            <> "] = { "
                            <> T.intercalate
                                ", "
                                (map (\w -> "UINT64_C(" <> showT w <> ")") elemWords)
                            <> " }; uint32_t _z_i; for (_z_i = 0; _z_i < "
                            <> showT arrLen
                            <> "U; _z_i++) zeno_vec_copy(sim->g_vec + "
                            <> showT dOff
                            <> "U + _z_i * "
                            <> showT eNW
                            <> "U, _z_ew, "
                            <> showT eNW
                            <> "U); }"
    InitVecArraySplat kind elemW arrLen srcVec dest ->
        let sOff = vecOffOf srcVec
            dOff = vecArrOff dest
            eNW = vecWordCount kind elemW
         in Just
                $ line
                $ "{ uint32_t _z_i; for (_z_i = 0; _z_i < "
                    <> showT arrLen
                    <> "U; _z_i++) zeno_vec_copy(sim->g_vec + "
                    <> showT dOff
                    <> "U + _z_i * "
                    <> showT eNW
                    <> "U, sim->g_vec + "
                    <> showT sOff
                    <> "U, "
                    <> showT eNW
                    <> "U); }"
    ConstructVecArray kind elemW srcs dest ->
        let dOff = vecArrOff dest
            eNW = vecWordCount kind elemW
         in Just $
                mconcat
                    [ emitCopyVec (vecOffOf s) (dOff + i * eNW) eNW
                    | (i, s) <- zip [0 ..] srcs
                    ]
    MoveVecArray kind elemW arrLen src dest ->
        Just (emitCopyVec (vecArrOff src) (vecArrOff dest) (arrLen * vecWordCount kind elemW))
    LoadDrivingValueVecArray kind elemW arrLen sig dest ->
        Just (emitCopyVec (vecArrOff sig) (vecArrOff dest) (arrLen * vecWordCount kind elemW))
    LoadLastValueVecArray kind elemW arrLen sig dest ->
        Just (emitLoadLast (vecArrOff sig) (vecArrOff dest) sig (arrLen * vecWordCount kind elemW))
    LoadVecArrayElem kind elemW arrLen arrReg elemIdx dest ->
        let aOff = vecArrOff arrReg
            dOff = vecOffOf dest
            eNW = vecWordCount kind elemW
         in Just
                $ line
                $ "{ int64_t _z_idx = "
                    <> elemIdxExpr elemIdx
                    <> "; if (_z_idx >= 0 && (uint64_t)_z_idx < UINT64_C("
                    <> showT arrLen
                    <> ")) zeno_vec_copy(sim->g_vec + "
                    <> showT dOff
                    <> "U, sim->g_vec + "
                    <> showT aOff
                    <> "U + (uint32_t)_z_idx * "
                    <> showT eNW
                    <> "U, "
                    <> showT eNW
                    <> "U); else { uint32_t _z_k; for (_z_k = 0; _z_k < "
                    <> showT eNW
                    <> "U; _z_k++) sim->g_vec["
                    <> showT dOff
                    <> "U + _z_k] = 0ULL; } }"
    StoreVecArrayElem kind elemW arrLen arrReg elemIdx srcVec ->
        let aOff = vecArrOff arrReg
            sOff = vecOffOf srcVec
            eNW = vecWordCount kind elemW
         in Just
                $ line
                $ "{ int64_t _z_idx = "
                    <> elemIdxExpr elemIdx
                    <> "; if (_z_idx >= 0 && (uint64_t)_z_idx < UINT64_C("
                    <> showT arrLen
                    <> ")) zeno_vec_copy(sim->g_vec + "
                    <> showT aOff
                    <> "U + (uint32_t)_z_idx * "
                    <> showT eNW
                    <> "U, sim->g_vec + "
                    <> showT sOff
                    <> "U, "
                    <> showT eNW
                    <> "U); }"
    ScheduleAssignVecArray kind elemW arrLen src tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            emitCombVecCopy
                (vecArrOff src)
                tgt
                (arrLen * vecWordCount kind elemW)
                True
                pid
                multiSigs
        _ ->
            line $
                "zeno_schedule_assign_vec_array(sim, "
                    <> showT (vecArrIdx src)
                    <> "U, "
                    <> showT tgt
                    <> ", INT64_C("
                    <> showT delay
                    <> "), "
                    <> curPidExpr mode
                    <> ");"
    ScheduleVecElem kind width src idx tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            let dstPtrExpr
                    | tgt >= 0 && not (IS.member tgt multiSigs) =
                        "sim->g_vec + " <> showT (vecOffOf tgt) <> "U"
                    | otherwise =
                        "sim->g_vec + zeno_reg_loc(zeno_resolve_driver("
                            <> showT tgt
                            <> ", "
                            <> showT pid
                            <> ")).idx"
             in line $
                    "zeno_vec_set_elem("
                        <> dstPtrExpr
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT width
                        <> "U, "
                        <> emitReadI64 plan mode idx
                        <> ", (uint8_t)("
                        <> emitReadI64 plan mode src
                        <> "));"
        _
            | tgt >= 0
            , delay <= 0
            , not (IS.member tgt (cspMultiDriverSigs plan))
            , Just info <- IM.lookup tgt (vlRegs (cspVecLayout plan))
            , Just noff <- IM.lookup tgt (vlNextOff (cspVecLayout plan)) ->
                line $
                    "zeno_schedule_vec_elem_direct(sim, (uint8_t)("
                        <> emitReadI64 plan mode src
                        <> "), "
                        <> showT (vsiWordOff info)
                        <> "U, "
                        <> showT noff
                        <> ", "
                        <> showT tgt
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT width
                        <> "U, "
                        <> showT (vecWordCount kind width)
                        <> "U, "
                        <> emitReadI64 plan mode idx
                        <> ");"
            | otherwise ->
                line $
                    "zeno_schedule_slice_assign_vec_scalar(sim, (uint8_t)("
                        <> emitReadI64 plan mode src
                        <> "), "
                        <> showT tgt
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT width
                        <> "U, "
                        <> emitReadI64 plan mode idx
                        <> ", INT64_C("
                        <> showT delay
                        <> "), "
                        <> curPidExpr mode
                        <> ");"
    ScheduleVecArrayElem kind elemW arrLen src offsetIdx tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            let eNW = vecWordCount kind elemW
                (drvBind, elemPtr) = combArrElemPtr tgt eNW pid multiSigs
             in line $
                    "{ int64_t _z_idx = ("
                        <> emitReadI64 plan mode offsetIdx
                        <> "); "
                        <> drvBind
                        <> "if (_z_idx >= 0 && (uint64_t)_z_idx < UINT64_C("
                        <> showT arrLen
                        <> ")) zeno_vec_copy("
                        <> elemPtr
                        <> ", sim->g_vec + "
                        <> showT (vecOffOf src)
                        <> "U, "
                        <> showT eNW
                        <> "U); }"
        _ ->
            line $
                "zeno_schedule_vec_array_elem(sim, "
                    <> showT (vecOffOf src)
                    <> "U, "
                    <> emitReadI64 plan mode offsetIdx
                    <> ", "
                    <> showT tgt
                    <> ", INT64_C("
                    <> showT delay
                    <> "), "
                    <> curPidExpr mode
                    <> ");"
    ScheduleVecArraySlice kind elemW sw arrLen src offsetIdx bnds tgt delay -> Just $ case mode of
        ModeCombNode pid multiSigs _ ->
            let eNW = vecWordCount kind elemW
                (drvBind, elemPtr) = combArrElemPtr tgt eNW pid multiSigs
                idxBind = "int64_t _z_idx = (" <> emitReadI64 plan mode offsetIdx <> "); "
                guard =
                    "if (_z_idx >= 0 && (uint64_t)_z_idx < UINT64_C("
                        <> showT arrLen
                        <> ")) "
             in emitCombVecSliceStoreWithPrefix
                    kind
                    elemW
                    sw
                    (vecOffOf src)
                    src
                    bnds
                    idxBind
                    (drvBind <> guard)
                    elemPtr
        _ ->
            if sw == 0
                then
                    line $
                        "zeno_schedule_vec_array_slice_scalar(sim, (uint8_t)("
                            <> emitReadI64 plan mode src
                            <> "), "
                            <> emitReadI64 plan mode offsetIdx
                            <> ", "
                            <> sliceDynStartExpr bnds
                            <> ", "
                            <> showT tgt
                            <> ", INT64_C("
                            <> showT delay
                            <> "), "
                            <> curPidExpr mode
                            <> ");"
                else
                    let sbi = buildSliceBounds bnds
                     in line $
                            "{ "
                                <> sbiBinds sbi
                                <> "zeno_schedule_vec_array_slice(sim, "
                                <> showT (vecOffOf src)
                                <> "U, "
                                <> showT sw
                                <> "U, "
                                <> emitReadI64 plan mode offsetIdx
                                <> ", "
                                <> sbiAStart sbi
                                <> ", "
                                <> sbiStep sbi
                                <> ", "
                                <> sbiSv sbi
                                <> ", "
                                <> sbiEv sbi
                                <> ", "
                                <> sbiBv sbi
                                <> ", "
                                <> cBool (sbiArrDw sbi)
                                <> ", "
                                <> cBool (sbiSlDw sbi)
                                <> ", "
                                <> showT tgt
                                <> ", INT64_C("
                                <> showT delay
                                <> "), "
                                <> curPidExpr mode
                                <> "); }"
    _ -> Nothing
    where
        vecOffOf r = maybe 0 vsiWordOff (IM.lookup r (vlRegs (cspVecLayout plan)))
        vecArrOff r = maybe 0 vaiWordOff (IM.lookup r (vlVecArrays (cspVecLayout plan)))
        vecArrIdx r = case regLocAt plan r of
            Just (CRegLoc b idx _) | Just _ <- vecArrayBankInfo b -> idx
            _ -> 0

        emitStoreConstWords off ws =
            mconcat
                [ line ("sim->g_vec[" <> showT (off + k) <> "U] = UINT64_C(" <> showT w <> ");")
                | (k, w) <- zip [0 ..] ws
                ]

        emitCopyVec sOff dOff nW =
            line
                ( "zeno_vec_copy(sim->g_vec + "
                    <> showT dOff
                    <> "U, sim->g_vec + "
                    <> showT sOff
                    <> "U, "
                    <> showT nW
                    <> "U);"
                )

        emitLoadLast sigOff dOff sig nW =
            case IM.lookup sig (vlLastOff (cspVecLayout plan)) of
                Just lOff ->
                    line
                        ( "zeno_vec_copy(sim->g_vec + "
                            <> showT dOff
                            <> "U, sim->sig_last_vec + "
                            <> showT lOff
                            <> "U, "
                            <> showT nW
                            <> "U);"
                        )
                Nothing -> emitCopyVec sigOff dOff nW

        emitCombVecCopy sOff tgt nW isArr pid multiSigs
            | tgt >= 0 && not (IS.member tgt multiSigs) =
                emitCopyVec sOff (if isArr then vecArrOff tgt else vecOffOf tgt) nW
            | otherwise =
                let drvLocExpr =
                        if isArr
                            then "g_vec_arrays[zeno_reg_loc(_z_dv).idx].word_off"
                            else "zeno_reg_loc(_z_dv).idx"
                 in line $
                        "{ int32_t _z_dv = zeno_resolve_driver("
                            <> showT tgt
                            <> ", "
                            <> showT pid
                            <> "); if (_z_dv >= 0) zeno_vec_copy(sim->g_vec + "
                            <> drvLocExpr
                            <> ", sim->g_vec + "
                            <> showT sOff
                            <> "U, "
                            <> showT nW
                            <> "U); }"

        combArrElemPtr tgt eNW pid multiSigs
            | tgt >= 0 && not (IS.member tgt multiSigs) =
                ( ""
                , "sim->g_vec + "
                    <> showT (vecArrOff tgt)
                    <> "U + (uint32_t)_z_idx * "
                    <> showT eNW
                    <> "U"
                )
            | otherwise =
                ( "int32_t _z_dv = zeno_resolve_driver("
                    <> showT tgt
                    <> ", "
                    <> showT pid
                    <> "); if (_z_dv >= 0) "
                , "sim->g_vec + g_vec_arrays[zeno_reg_loc(_z_dv).idx].word_off"
                    <> " + (uint32_t)_z_idx * "
                    <> showT eNW
                    <> "U"
                )

        emitCombVecSliceStore kind dw sw sOff src bnds dstPtrExpr extraPrefix =
            emitCombVecSliceStoreWithPrefix kind dw sw sOff src bnds "" extraPrefix dstPtrExpr

        emitCombVecSliceStoreWithPrefix kind dw sw sOff src bnds idxBind guardPrefix dstPtrExpr
            | sw == 0 =
                line $
                    "{ "
                        <> idxBind
                        <> guardPrefix
                        <> "zeno_vec_set_elem("
                        <> dstPtrExpr
                        <> ", "
                        <> cBool (kind == VecLogic)
                        <> ", "
                        <> showT dw
                        <> "U, "
                        <> sliceDynStartExpr bnds
                        <> ", (uint8_t)("
                        <> emitReadI64 plan mode src
                        <> ")); }"
            | otherwise =
                let sbi = buildSliceBounds bnds
                 in line $
                        "{ "
                            <> idxBind
                            <> sbiBinds sbi
                            <> guardPrefix
                            <> "zeno_vec_store_slice("
                            <> dstPtrExpr
                            <> ", sim->g_vec + "
                            <> showT sOff
                            <> "U, "
                            <> cBool (kind == VecLogic)
                            <> ", "
                            <> showT dw
                            <> "U, "
                            <> showT sw
                            <> "U, "
                            <> sbiAStart sbi
                            <> ", "
                            <> sbiStep sbi
                            <> "); }"

        emitSchedVecSlice kind dw sw src bnds scalarPrefix slicePrefix delay
            | sw == 0 =
                line $
                    scalarPrefix
                        <> sliceDynStartExpr bnds
                        <> ", INT64_C("
                        <> showT delay
                        <> "), "
                        <> curPidExpr mode
                        <> ");"
            | otherwise =
                let sbi = buildSliceBounds bnds
                 in line $
                        "{ "
                            <> sbiBinds sbi
                            <> slicePrefix
                            <> sbiAStart sbi
                            <> ", "
                            <> sbiStep sbi
                            <> ", "
                            <> sbiSv sbi
                            <> ", "
                            <> sbiEv sbi
                            <> ", "
                            <> sbiBv sbi
                            <> ", "
                            <> cBool (sbiArrDw sbi)
                            <> ", "
                            <> cBool (sbiSlDw sbi)
                            <> ", INT64_C("
                            <> showT delay
                            <> "), "
                            <> curPidExpr mode
                            <> "); }"

        elemIdxExpr = \case
            ElemConst actual -> "INT64_C(" <> showT actual <> ")"
            ElemDyn iIdx bIdx isDownto ->
                let iv = emitReadI64 plan mode iIdx
                    bv = emitReadI64 plan mode bIdx
                 in if isDownto
                        then "((" <> bv <> ") - (" <> iv <> "))"
                        else "((" <> iv <> ") - (" <> bv <> "))"

        sliceDynStartExpr = \case
            SliceConst aStart _ _ -> "INT64_C(" <> showT aStart <> ")"
            SliceDyn sIdx _ bIdx arrDw _ ->
                let sv = emitReadI64 plan mode sIdx
                    bv = emitReadI64 plan mode bIdx
                 in if arrDw
                        then "((" <> bv <> ") - (" <> sv <> "))"
                        else "((" <> sv <> ") - (" <> bv <> "))"

        buildSliceBounds = \case
            SliceConst aStart aLen isRev ->
                let stepVal :: Int
                    stepVal = if isRev then -1 else 1
                    eVal = if isRev then aStart - aLen + 1 else aStart + aLen - 1
                 in SliceBoundsInfo
                        ""
                        ("INT64_C(" <> showT aStart <> ")")
                        (showT stepVal)
                        ("INT64_C(" <> showT aStart <> ")")
                        ("INT64_C(" <> showT eVal <> ")")
                        "INT64_C(0)"
                        False
                        isRev
            SliceDyn sIdx eIdx bIdx arrDw slDw ->
                let sv = emitReadI64 plan mode sIdx
                    ev = emitReadI64 plan mode eIdx
                    bv = emitReadI64 plan mode bIdx
                    nullCond =
                        if slDw then "(_z_sv < _z_ev)" else "(_z_sv > _z_ev)"
                    binds =
                        "int64_t _z_sv = ("
                            <> sv
                            <> "), _z_ev = ("
                            <> ev
                            <> "), _z_bv = ("
                            <> bv
                            <> "); int64_t _z_as = "
                            <> (if arrDw then "(_z_bv - _z_sv)" else "(_z_sv - _z_bv)")
                            <> "; "
                            <> if arrDw == slDw
                                then "int32_t _z_st = (" <> nullCond <> " ? 0 : 1); "
                                else
                                    "int64_t _z_ae = "
                                        <> (if arrDw then "(_z_bv - _z_ev)" else "(_z_ev - _z_bv)")
                                        <> "; int32_t _z_st = ("
                                        <> nullCond
                                        <> " ? 0 : ((_z_ae >= _z_as) ? 1 : -1)); "
                 in SliceBoundsInfo binds "_z_as" "_z_st" "_z_sv" "_z_ev" "_z_bv" arrDw slDw

        emitVecUnOp op kind width src dest = case op of
            OpNotBitVec -> notStmt False
            OpNotLogicVec -> notStmt True
            OpNot -> notStmt isLog
            OpReduceAndBitVec -> reduceStmt TyBit False 0
            OpReduceOrBitVec -> reduceStmt TyBit False 1
            OpReduceXorBitVec -> reduceStmt TyBit False 2
            OpReduceAndLogicVec -> reduceStmt TyLogic True 0
            OpReduceOrLogicVec -> reduceStmt TyLogic True 1
            OpReduceXorLogicVec -> reduceStmt TyLogic True 2
            _ -> emitWriteI64 plan mode dest resTag "0"
            where
                sOff = vecOffOf src
                dOff = vecOffOf dest
                isLog = kind == VecLogic
                resTag = if isLog then TyLogic else TyBit
                notStmt l =
                    line $
                        "zeno_vec_not(sim->g_vec + "
                            <> showT dOff
                            <> "U, sim->g_vec + "
                            <> showT sOff
                            <> "U, "
                            <> cBool l
                            <> ", "
                            <> showT width
                            <> "U);"
                reduceStmt tg l code =
                    emitWriteI64 plan mode dest tg $
                        "(int64_t)zeno_uvec_reduce(sim->g_vec + "
                            <> showT sOff
                            <> "U, "
                            <> cBool l
                            <> ", "
                            <> showT width
                            <> "U, "
                            <> showT (code :: Int)
                            <> "U)"

        emitVecBinOp op kind w1 w2 s1 s2 dest = case op of
            OpAndBitVec -> emitBitwise 0
            OpAndLogicVec -> emitBitwise 0
            OpAnd -> emitBitwise 0
            OpOrBitVec -> emitBitwise 1
            OpOrLogicVec -> emitBitwise 1
            OpOr -> emitBitwise 1
            OpXorBitVec -> emitBitwise 2
            OpXorLogicVec -> emitBitwise 2
            OpXor -> emitBitwise 2
            OpConcatBitVec -> emitConcat isLog
            OpConcatLogicVec -> emitConcat isLog
            OpConcat -> emitConcat isLog
            OpSllBitVec -> emitShift 0
            OpSllLogicVec -> emitShift 0
            OpSrlBitVec -> emitShift 1
            OpSrlLogicVec -> emitShift 1
            OpSlaBitVec -> emitShift 2
            OpSlaLogicVec -> emitShift 2
            OpSraBitVec -> emitShift 3
            OpSraLogicVec -> emitShift 3
            OpRolBitVec -> emitShift 4
            OpRolLogicVec -> emitShift 4
            OpRorBitVec -> emitShift 5
            OpRorLogicVec -> emitShift 5
            OpEq -> emitEq True
            OpEqBitVec -> emitEq True
            OpEqLogicVec -> emitEq True
            OpNeq -> emitEq False
            OpNeqBitVec -> emitEq False
            OpNeqLogicVec -> emitEq False
            OpLt -> emitLex "<"
            OpLtBitVec -> emitLex "<"
            OpLtLogicVec -> emitLex "<"
            OpLte -> emitLex "<="
            OpLteBitVec -> emitLex "<="
            OpLteLogicVec -> emitLex "<="
            OpGt -> emitLex ">"
            OpGtBitVec -> emitLex ">"
            OpGtLogicVec -> emitLex ">"
            OpGte -> emitLex ">="
            OpGteBitVec -> emitLex ">="
            OpGteLogicVec -> emitLex ">="
            OpMatchEq -> emitMatch isLog False
            OpMatchEqBitVec -> emitMatch False False
            OpMatchEqLogicVec -> emitMatch True False
            OpMatchNeq -> emitMatch isLog True
            OpMatchNeqBitVec -> emitMatch False True
            OpMatchNeqLogicVec -> emitMatch True True
            _ -> mempty
            where
                o1 = vecOffOf s1
                o2 = vecOffOf s2
                od = vecOffOf dest
                isLog = kind == VecLogic
                nW1 = vecWordCount kind w1
                vecPtr off = "sim->g_vec + " <> showT off <> "U"
                emitBitwise code =
                    line $
                        "zeno_vec_bitwise("
                            <> vecPtr od
                            <> ", "
                            <> vecPtr o1
                            <> ", "
                            <> vecPtr o2
                            <> ", "
                            <> cBool isLog
                            <> ", "
                            <> showT w1
                            <> "U, "
                            <> showT (code :: Int)
                            <> "U);"
                emitShift mCode =
                    line $
                        "zeno_uvec_shift("
                            <> vecPtr od
                            <> ", "
                            <> vecPtr o1
                            <> ", "
                            <> cBool isLog
                            <> ", "
                            <> showT w1
                            <> "U, "
                            <> emitReadI64 plan mode s2
                            <> ", "
                            <> showT (mCode :: Int)
                            <> "U);"
                emitEq expectEq =
                    emitWriteI64 plan mode dest TyBool $
                        "zeno_vec_eq("
                            <> vecPtr o1
                            <> ", "
                            <> vecPtr o2
                            <> ", "
                            <> showT nW1
                            <> "U) ? "
                            <> (if expectEq then "1 : 0" else "0 : 1")
                emitLex cmpOp =
                    emitWriteI64 plan mode dest TyBool $
                        "(zeno_vec_lex_cmp("
                            <> vecPtr o1
                            <> ", "
                            <> vecPtr o2
                            <> ", "
                            <> cBool isLog
                            <> ", "
                            <> showT w1
                            <> "U) "
                            <> cmpOp
                            <> " 0) ? 1 : 0"
                emitMatch mLog neg =
                    emitWriteI64 plan mode dest (if mLog then TyLogic else TyBit) $
                        "(int64_t)zeno_vec_match_cmp("
                            <> vecPtr o1
                            <> ", "
                            <> vecPtr o2
                            <> ", "
                            <> cBool mLog
                            <> ", "
                            <> showT w1
                            <> "U, "
                            <> cBool neg
                            <> ")"
                emitConcat cLog
                    | w1 == 0 && w2 == 0 =
                        let (maskExpr, shiftExpr) =
                                if cLog then ("0xF", "4") else ("1", "1")
                         in line $
                                "sim->g_vec["
                                    <> showT od
                                    <> "U] = (((uint64_t)("
                                    <> emitReadI64 plan mode s1
                                    <> ")) & UINT64_C("
                                    <> maskExpr
                                    <> ")) | ((((uint64_t)("
                                    <> emitReadI64 plan mode s2
                                    <> ")) & UINT64_C("
                                    <> maskExpr
                                    <> ")) << "
                                    <> shiftExpr
                                    <> ");"
                    | w1 == 0 = concatScalar True s1 o2 w2 cLog
                    | w2 == 0 = concatScalar False s2 o1 w1 cLog
                    | otherwise =
                        line $
                            "zeno_vec_concat("
                                <> vecPtr od
                                <> ", "
                                <> vecPtr o1
                                <> ", "
                                <> vecPtr o2
                                <> ", "
                                <> cBool cLog
                                <> ", "
                                <> showT w1
                                <> "U, "
                                <> showT w2
                                <> "U);"
                concatScalar isLeft sReg vOff vw cLog =
                    line $
                        "zeno_vec_concat_scalar("
                            <> vecPtr od
                            <> ", "
                            <> cBool isLeft
                            <> ", (uint8_t)("
                            <> emitReadI64 plan mode sReg
                            <> "), "
                            <> vecPtr vOff
                            <> ", "
                            <> cBool cLog
                            <> ", "
                            <> showT vw
                            <> "U);"

        emitVecArith vop kind w1 w2 dw args dest = case vop of
            VecToInteger isSigned ->
                emitWriteI64 plan mode dest TyInt $
                    "zeno_uvec_to_i64(sim->g_vec + "
                        <> showT o1
                        <> "U, "
                        <> cBool isLog
                        <> ", "
                        <> showT w1
                        <> "U, "
                        <> cBool isSigned
                        <> ")"
            VecToUnsigned _ -> fromU64 False
            VecToSigned _ -> fromU64 True
            VecResize isSigned _ ->
                line $
                    "zeno_vec_resize(sim->g_vec + "
                        <> showT od
                        <> "U, sim->g_vec + "
                        <> showT o1
                        <> "U, "
                        <> cBool isLog
                        <> ", "
                        <> cBool isSigned
                        <> ", "
                        <> showT w1
                        <> "U, "
                        <> showT dw
                        <> "U);"
            VecAdd isSigned _ -> emitArithBin isSigned 0
            VecSub isSigned _ -> case args of
                [_] ->
                    line $
                        "zeno_vec_arith_neg(sim->g_vec + "
                            <> showT od
                            <> "U, sim->g_vec + "
                            <> showT o1
                            <> "U, "
                            <> cBool isLog
                            <> ", "
                            <> cBool isSigned
                            <> ", "
                            <> showT w1
                            <> "U, "
                            <> showT dw
                            <> "U);"
                _ -> emitArithBin isSigned 1
            VecMul isSigned _ _ -> emitArithBin isSigned 2
            VecEq isSigned -> emitArithCmp isSigned "=="
            VecNeq isSigned -> emitArithCmp isSigned "!="
            VecLt isSigned -> emitArithCmp isSigned "<"
            VecLte isSigned -> emitArithCmp isSigned "<="
            VecGt isSigned -> emitArithCmp isSigned ">"
            VecGte isSigned -> emitArithCmp isSigned ">="
            VecShiftLeft _ _ -> emitArithShift 0
            VecShiftRight isSigned _ -> emitArithShift (if isSigned then 3 else 1)
            VecRotLeft _ _ -> emitArithShift 4
            VecRotRight _ _ -> emitArithShift 5
            VecIsX ->
                if kind == VecBit
                    then emitWriteI64 plan mode dest TyBool "INT64_C(0)"
                    else
                        emitWriteI64 plan mode dest TyBool $
                            "(zeno_vec_is_x(sim->g_vec + "
                                <> showT o1
                                <> "U, "
                                <> showT w1
                                <> "U) ? INT64_C(1) : INT64_C(0))"
            VecToHString ->
                emitWriteSlotMode plan mode dest $
                    "zeno_vec_to_hstring(sim, sim->g_vec + "
                        <> showT o1
                        <> "U, "
                        <> cBool isLog
                        <> ", "
                        <> showT w1
                        <> "U)"
            _ -> mempty
            where
                isLog = kind == VecLogic
                a0 = case args of (x : _) -> x; [] -> 0
                a1 = case args of (_ : y : _) -> y; _ -> 0
                o1 = vecOffOf a0
                o2 = vecOffOf a1
                od = vecOffOf dest
                fromU64 isSigned =
                    line $
                        "zeno_vec_from_u64(sim->g_vec + "
                            <> showT od
                            <> "U, "
                            <> cBool isLog
                            <> ", "
                            <> showT dw
                            <> "U, (uint64_t)("
                            <> emitReadI64 plan mode a0
                            <> "), "
                            <> cBool isSigned
                            <> ");"
                emitArithBin isSigned code
                    | w1 == 0 = arithBinInt a0 o2 False w2 isSigned code
                    | w2 == 0 = arithBinInt a1 o1 True w1 isSigned code
                    | otherwise =
                        line $
                            "zeno_vec_arith_bin(sim->g_vec + "
                                <> showT od
                                <> "U, sim->g_vec + "
                                <> showT o1
                                <> "U, sim->g_vec + "
                                <> showT o2
                                <> "U, "
                                <> cBool isLog
                                <> ", "
                                <> cBool isSigned
                                <> ", "
                                <> showT w1
                                <> "U, "
                                <> showT w2
                                <> "U, "
                                <> showT dw
                                <> "U, "
                                <> showT (code :: Int)
                                <> "U);"
                arithBinInt sReg vOff isRhs w isSigned code =
                    line $
                        "zeno_vec_arith_bin_int(sim->g_vec + "
                            <> showT od
                            <> "U, sim->g_vec + "
                            <> showT vOff
                            <> "U, "
                            <> emitReadI64 plan mode sReg
                            <> ", "
                            <> cBool isRhs
                            <> ", "
                            <> cBool isLog
                            <> ", "
                            <> cBool isSigned
                            <> ", "
                            <> showT w
                            <> "U, "
                            <> showT dw
                            <> "U, "
                            <> showT (code :: Int)
                            <> "U);"
                emitArithCmp isSigned cmpOp =
                    let cmpValExpr
                            | w1 == 0 = arithCmpInt a0 o2 False w2 isSigned
                            | w2 == 0 = arithCmpInt a1 o1 True w1 isSigned
                            | otherwise =
                                "zeno_vec_arith_cmp(sim->g_vec + "
                                    <> showT o1
                                    <> "U, sim->g_vec + "
                                    <> showT o2
                                    <> "U, "
                                    <> cBool isLog
                                    <> ", "
                                    <> cBool isSigned
                                    <> ", "
                                    <> showT w1
                                    <> "U, "
                                    <> showT w2
                                    <> "U)"
                     in emitWriteI64
                            plan
                            mode
                            dest
                            TyBool
                            ("(" <> cmpValExpr <> " " <> cmpOp <> " 0) ? 1 : 0")
                arithCmpInt sReg vOff isRhs w isSigned =
                    "zeno_vec_arith_cmp_int(sim->g_vec + "
                        <> showT vOff
                        <> "U, "
                        <> emitReadI64 plan mode sReg
                        <> ", "
                        <> cBool isRhs
                        <> ", "
                        <> cBool isLog
                        <> ", "
                        <> cBool isSigned
                        <> ", "
                        <> showT w
                        <> "U)"
                emitArithShift mCode =
                    line $
                        "zeno_uvec_shift(sim->g_vec + "
                            <> showT od
                            <> "U, sim->g_vec + "
                            <> showT o1
                            <> "U, "
                            <> cBool isLog
                            <> ", "
                            <> showT w1
                            <> "U, "
                            <> emitReadI64 plan mode a1
                            <> ", "
                            <> showT (mCode :: Int)
                            <> "U);"
