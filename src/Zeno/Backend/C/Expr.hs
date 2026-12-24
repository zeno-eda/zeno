{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.Expr
-- Description : C99 statement and expression emission for Zeno IR instructions
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Emits C99 code for scalar and composite operations, constant loading, signal
-- attribute queries, complex signal scheduling, resolution, pure/coroutine
-- subprogram calls, IEEE packages, and host assertions. Delegates constant-pool
-- interning to "Zeno.Backend.C.ConstPool", storage access to
-- "Zeno.Backend.C.RegAccess", and unboxed vectors to "Zeno.Backend.C.VectorExpr".
module Zeno.Backend.C.Expr
    ( CEmitMode (..)
    , CBlobEntry (..)
    , CCompSlot (..)
    , CCompKey (..)
    , CCompEntry (..)
    , CConstPool (..)
    , emptyConstPool
    , internConstBlob
    , lookupConstComp
    , internFixedBounds
    , internEnumFmt
    , collectDesignBlobs
    , regLocAt
    , emitReadSlotExpr
    , emitReadSlotMode
    , emitCondExpr
    , emitCondMode
    , emitWriteSlotMode
    , emitLoadConst
    , emitInstr
    , escapeCLiteral
    , formatCDouble
    , cTagConst
    )
where

-- Standard Library
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Text.Lazy.Builder as TB

-- Zeno Modules
import Zeno.Backend.C.ConstPool
    ( CBlobEntry (..)
    , CCompEntry (..)
    , CCompKey (..)
    , CCompSlot (..)
    , CConstPool (..)
    , collectDesignBlobs
    , emptyConstPool
    , escapeCLiteral
    , fixedBoundsOf
    , formatCDouble
    , internConstBlob
    , internEnumFmt
    , internFixedBounds
    , lookupConstComp
    , scalarBlobSpec
    )
import Zeno.Backend.C.RegAccess
    ( CEmitMode (..)
    , RegRef (..)
    , bankScalarLValue
    , cBool
    , cTagConst
    , classifyRegRef
    , curPidExpr
    , curPidxExpr
    , emitCondExpr
    , emitCondMode
    , emitInlineWriteF64Var
    , emitInlineWriteI64Var
    , emitInlineWriteVar
    , emitReadF64
    , emitReadI64
    , emitReadSlotExpr
    , emitReadSlotMode
    , emitWriteF64
    , emitWriteI64
    , emitWriteSlotMode
    , emitWriteStaticSlotMode
    , line
    , regLocAt
    , sigIdxExpr
    , vecArrayBankInfo
    , vecBankInfo
    , withSlotPtrMode
    )
import Zeno.Backend.C.Types
    ( CRegBank (..)
    , CRegLoc (..)
    , CStoragePlan (..)
    , CSubEntry (..)
    , CSubRegistry
    , cInt64Lit
    , foreignRetCType
    , lookupSubEntry
    , showT
    )
import Zeno.Backend.C.VectorExpr (emitVectorInstr)
import Zeno.Elaboration.IR
    ( ArrayAttrKind (..)
    , BinOpKind (..)
    , CallTarget (..)
    , CastKind (..)
    , EnvOp (..)
    , FixedOp (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , ForeignTypeDesc (..)
    , Instr (..)
    , Intrinsic (..)
    , MathOp1 (..)
    , MathOp2 (..)
    , MemIndex
    , MinMaxOp (..)
    , ParamInfo (..)
    , ParamMode (..)
    , ReflectionOp (..)
    , ResolveKind (..)
    , ScalarFormat (..)
    , TextioOp (..)
    , TypeTag (..)
    , UnOpKind (..)
    , Value (..)
    , VecRepKind (..)
    , VectorOp (..)
    , logic9ToWord8
    )
import Zeno.Lowering.Design
    ( LoweredSubprogram (..)
    , ParamPassKind (..)
    , ParamSlotSpec (..)
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , vecWordCount
    )

-- | Emit a single straight-line IR instruction inside a basic block, pure
-- subprogram, coroutine subprogram, or comb node.
emitInstr :: CStoragePlan -> CConstPool -> CSubRegistry -> CEmitMode -> Instr -> TB.Builder
emitInstr plan pool subReg mode instr
    | Just vecCode <- emitVectorInstr plan mode instr = vecCode
    | otherwise = emitScalarOrCtrlInstr plan pool subReg mode instr

emitScalarOrCtrlInstr
    :: CStoragePlan -> CConstPool -> CSubRegistry -> CEmitMode -> Instr -> TB.Builder
emitScalarOrCtrlInstr plan pool subReg mode = \case
    LoadConst val rd -> emitLoadConst plan pool mode val rd
    Move rs rd -> emitMove plan mode rs rd
    BinOp op s1 s2 rd -> emitBinOp plan mode op s1 s2 rd
    UnOp op s rd -> emitUnOp plan mode op s rd
    Cast CastToInt s rd -> emitCastToInt plan mode TyInt s rd
    Cast CastToTime s rd -> emitCastToInt plan mode TyTime s rd
    Cast CastToReal s rd -> emitCastToReal plan mode s rd
    EnumToInt s rd -> emitWriteI64 plan mode rd TyInt (emitReadI64 plan mode s)
    IntToEnum s rd -> emitWriteI64 plan mode rd TyEnum (emitReadI64 plan mode s)
    LoadEvent sig rd -> loadSigBool "zeno_load_event" TyBool sig rd
    LoadActive sig rd -> loadSigBool "zeno_load_active" TyBool sig rd
    LoadLastEvent sig rd -> loadSigBool "zeno_load_last_event" TyTime sig rd
    LoadLastActive sig rd -> loadSigBool "zeno_load_last_active" TyTime sig rd
    LoadTransaction sig rd -> loadSigBool "zeno_load_transaction" TyEnum sig rd
    LoadLastValue sig rd ->
        emitWriteSlotMode plan mode rd ("zeno_load_last_value(sim, " <> sigIdxExpr mode sig <> ")")
    LoadQuiet sig tReg rd -> loadTimedAttr "zeno_load_last_active" sig tReg rd
    LoadStable sig tReg rd -> loadTimedAttr "zeno_load_last_event" sig tReg rd
    LoadDriving _ rd -> emitWriteI64 plan mode rd TyBool "1"
    LoadDrivingValue sig rd -> emitMove plan mode sig rd
    ScheduleAssign src tgt delay -> emitScheduleScalar src tgt delay
    ScheduleArrayAssign src idx tgt delay -> emitScheduleArrayAssign src idx tgt delay
    ScheduleSliceAssign src sIdx eIdx bIdx arrDw slDw tgt delay ->
        emitScheduleSliceAssign src sIdx eIdx bIdx arrDw slDw tgt delay
    ScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx arrDw slDw tgt delay ->
        emitScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx arrDw slDw tgt delay
    Resolve resKind drivers tgt -> emitResolve resKind drivers tgt
    LoadArray arrIdx idxReg baseReg isDownto dest ->
        line $
            "{ ZenoSlot _z_la = "
                <> emitReadSlotMode plan mode arrIdx
                <> "; ZenoSlot _z_li = "
                <> emitReadSlotMode plan mode idxReg
                <> "; ZenoSlot _z_lb = "
                <> emitReadSlotMode plan mode baseReg
                <> "; ZenoSlot _z_lr = zeno_load_array(&_z_la, &_z_li, &_z_lb, "
                <> cBool isDownto
                <> "); "
                <> emitInlineWriteVar plan mode dest "_z_lr"
                <> " }"
    StoreArray arrIdx idxReg baseReg isDownto src ->
        withSlotPtrMode plan mode arrIdx
            $ line
            $ "ZenoSlot _z_si = "
                <> emitReadSlotMode plan mode idxReg
                <> "; ZenoSlot _z_sb = "
                <> emitReadSlotMode plan mode baseReg
                <> "; ZenoSlot _z_ss = "
                <> emitReadSlotMode plan mode src
                <> "; zeno_store_array(sim, _z_hp, &_z_si, &_z_sb, "
                <> cBool isDownto
                <> ", &_z_ss);"
    LoadSlice baseIdx sIdx eIdx bIdx arrDw slDw dest ->
        line $
            "{ ZenoSlot _z_la = "
                <> emitReadSlotMode plan mode baseIdx
                <> "; ZenoSlot _z_ls = "
                <> emitReadSlotMode plan mode sIdx
                <> "; ZenoSlot _z_le = "
                <> emitReadSlotMode plan mode eIdx
                <> "; ZenoSlot _z_lb = "
                <> emitReadSlotMode plan mode bIdx
                <> "; ZenoSlot _z_lr = zeno_load_slice(sim, &_z_la, &_z_ls, &_z_le, &_z_lb, "
                <> cBool arrDw
                <> ", "
                <> cBool slDw
                <> "); "
                <> emitInlineWriteVar plan mode dest "_z_lr"
                <> " }"
    StoreSlice baseIdx sIdx eIdx bIdx arrDw slDw src ->
        withSlotPtrMode plan mode baseIdx
            $ line
            $ "ZenoSlot _z_ls = "
                <> emitReadSlotMode plan mode sIdx
                <> "; ZenoSlot _z_le = "
                <> emitReadSlotMode plan mode eIdx
                <> "; ZenoSlot _z_lb = "
                <> emitReadSlotMode plan mode bIdx
                <> "; ZenoSlot _z_lv = "
                <> emitReadSlotMode plan mode src
                <> "; zeno_store_slice(sim, _z_hp, &_z_ls, &_z_le, &_z_lb, "
                <> cBool arrDw
                <> ", "
                <> cBool slDw
                <> ", &_z_lv);"
    LoadArrayAttr arrIdx attrKind isDownto dest -> emitLoadArrayAttr arrIdx attrKind isDownto dest
    InitArray arrIdx sizeIdx defVal ->
        emitInitArrayWith arrIdx sizeIdx (emitConstSlotExpr pool defVal)
    InitArrayDynamic arrIdx sizeIdx valIdx ->
        emitInitArrayWith arrIdx sizeIdx (emitReadSlotMode plan mode valIdx)
    ConstructArray idxs dest -> emitConstructArray idxs dest
    LoadRecordField recIdx fieldOrd dest ->
        line $
            "{ ZenoSlot _z_rc = "
                <> emitReadSlotMode plan mode recIdx
                <> "; ZenoSlot _z_rf = zeno_load_rec_field(&_z_rc, "
                <> showT fieldOrd
                <> "); "
                <> emitInlineWriteVar plan mode dest "_z_rf"
                <> " }"
    StoreRecordField recIdx fieldOrd src ->
        withSlotPtrMode plan mode recIdx
            $ line
            $ "ZenoSlot _z_sv = "
                <> emitReadSlotMode plan mode src
                <> "; zeno_store_rec_field(sim, _z_hp, "
                <> showT fieldOrd
                <> ", &_z_sv);"
    CopyMem src dest count ->
        foldMap (\k -> emitMove plan mode (offsetReg src k) (offsetReg dest k)) [0 .. count - 1]
    AllocGC src count dest -> emitAllocGC src count dest
    LoadGCField recIdx off dest -> emitGCLoad recIdx off dest
    LoadGCElem ptrIdx off dest -> emitGCLoad ptrIdx off dest
    StoreGCField recIdx off src -> emitGCStore recIdx off src
    StoreGCElem ptrIdx off src -> emitGCStore ptrIdx off src
    FreeGC ptrIdx ->
        line $
            "{ ZenoSlot _z_gp = "
                <> emitReadSlotMode plan mode ptrIdx
                <> "; zeno_gc_free_heap(sim, &_z_gp); "
                <> emitInlineWriteVar plan mode ptrIdx "_z_gp"
                <> " }"
    SetGCBounds ptrIdx leftIdx isDownto ->
        line $
            "{ ZenoSlot _z_bp = "
                <> emitReadSlotMode plan mode ptrIdx
                <> "; ZenoSlot _z_bl = "
                <> emitReadSlotMode plan mode leftIdx
                <> "; bool _z_ok = false; int64_t _z_lv = zeno_slot_to_int(&_z_bl, &_z_ok); "
                <> "if (_z_ok) zeno_gc_set_bounds(sim, &_z_bp, _z_lv, "
                <> cBool isDownto
                <> "); }"
    Image fmt src dest -> emitFormatAttr plan pool mode "zeno_image_attr" fmt src dest
    Value fmt src dest -> emitFormatAttr plan pool mode "zeno_value_attr" fmt src dest
    Assert condIdx eMsg sev ->
        line $
            "if (!"
                <> emitCondMode plan mode condIdx
                <> ") { "
                <> emitDiagCall plan mode "false" eMsg sev (curPidxExpr mode)
                <> " }"
    Report eMsg sev -> line $ emitDiagCall plan mode "true" eMsg sev (curPidxExpr mode)
    Call (NativeIntrinsic intrin) actuals retDest ->
        emitIntrinsicCall plan pool mode intrin actuals retDest
    Call target@(UserSubprog{}) actuals retDest
        | Just entry <- lookupSubEntry subReg target
        , cseIsPure entry
        , Just fBase <- cseStaticBase entry ->
            emitPureSubCall plan mode entry fBase actuals retDest
    Equ lIdx rIdx destIdx ->
        emitWriteF64
            plan
            mode
            destIdx
            (emitReadF64 plan mode lIdx <> " - " <> emitReadF64 plan mode rIdx)
    Above qIdx thIdx destIdx ->
        emitWriteI64
            plan
            mode
            destIdx
            TyBool
            ( "("
                <> emitReadF64 plan mode qIdx
                <> " > "
                <> emitReadF64 plan mode thIdx
                <> ") ? 1 : 0"
            )
    Dot srcIdx destIdx ->
        emitWriteF64 plan mode destIdx (emitReadF64 plan mode srcIdx)
    Integ _ _ -> mempty
    Delayed _ _ _ -> mempty
    Slew _ _ _ -> mempty
    Tolerance _ _ -> mempty
    Laplace srcIdx argIdx destIdx -> emitLinTransfer srcIdx argIdx destIdx
    ZTransform srcIdx argIdx destIdx -> emitLinTransfer srcIdx argIdx destIdx
    Break _ assigns mCond ->
        let body =
                foldMap (\(rq, rv) -> emitWriteF64 plan mode rq (emitReadF64 plan mode rv)) assigns
                    <> line "sim->ams_break_pending = 1;"
         in case mCond of
                Nothing -> body
                Just cReg ->
                    line ("if (" <> emitCondMode plan mode cReg <> ") {") <> body <> line "}"
    other -> emitUnimplemented ("Instruction " ++ show other)
    where
        loadSigBool fn tg sig rd =
            emitWriteI64 plan mode rd tg (fn <> "(sim, " <> sigIdxExpr mode sig <> ")")

        loadTimedAttr fn sig tReg rd =
            emitWriteI64 plan mode rd TyBool $
                "("
                    <> fn
                    <> "(sim, "
                    <> sigIdxExpr mode sig
                    <> ") >= ("
                    <> emitReadI64 plan mode tReg
                    <> ")) ? 1 : 0"

        emitLinTransfer srcIdx argIdx destIdx
            | argIdx < 0 = mempty
            | otherwise =
                emitWriteF64
                    plan
                    mode
                    destIdx
                    (emitReadF64 plan mode srcIdx <> " * " <> emitReadF64 plan mode argIdx)

        emitScheduleScalar src tgt delay = case mode of
            ModeCombNode pid multiSigs _
                | tgt >= 0 && not (IS.member tgt multiSigs) -> emitMove plan mode src tgt
                | otherwise ->
                    line $
                        "{ ZenoSlot _z_sv = "
                            <> emitReadSlotMode plan mode src
                            <> "; zeno_comb_write_slot(sim, &_z_sv, "
                            <> showT tgt
                            <> ", "
                            <> showT pid
                            <> "); }"
            _
                | tgt >= 0 && delay <= 0 && not (IS.member tgt (cspMultiDriverSigs plan)) ->
                    case regLocAt plan tgt of
                        Just (CRegLoc BankU8 idx ttag) ->
                            line $
                                "zeno_schedule_assign_u8_direct(sim, (uint8_t)("
                                    <> emitReadI64 plan mode src
                                    <> "), "
                                    <> showT idx
                                    <> "U, "
                                    <> showT tgt
                                    <> ", "
                                    <> cTagConst ttag
                                    <> ");"
                        Just (CRegLoc BankI64 idx ttag) ->
                            line $
                                "zeno_schedule_assign_i64_direct(sim, "
                                    <> emitReadI64 plan mode src
                                    <> ", "
                                    <> showT idx
                                    <> "U, "
                                    <> showT tgt
                                    <> ", "
                                    <> cTagConst ttag
                                    <> ");"
                        Just (CRegLoc BankI32 idx _) ->
                            line $
                                "zeno_schedule_assign_i32_direct(sim, (int32_t)("
                                    <> emitReadI64 plan mode src
                                    <> "), "
                                    <> showT idx
                                    <> "U, "
                                    <> showT tgt
                                    <> ");"
                        Just (CRegLoc BankF64 idx _) ->
                            line $
                                "zeno_schedule_assign_f64_direct(sim, "
                                    <> emitReadF64 plan mode src
                                    <> ", "
                                    <> showT idx
                                    <> "U, "
                                    <> showT tgt
                                    <> ");"
                        _ -> emitSchedSlotFallback
                | otherwise -> emitSchedSlotFallback
            where
                emitSchedSlotFallback =
                    line $
                        "{ ZenoSlot _z_sv = "
                            <> emitReadSlotMode plan mode src
                            <> "; zeno_schedule_assign_slot(sim, &_z_sv, "
                            <> sigIdxExpr mode tgt
                            <> ", "
                            <> cInt64Lit delay
                            <> ", "
                            <> curPidExpr mode
                            <> "); }"

        emitCombCowWrite tgt pid multiSigs extraDecls mutateStmt =
            let tgtExpr
                    | tgt >= 0 && not (IS.member tgt multiSigs) = showT tgt
                    | otherwise = "zeno_resolve_driver(" <> showT tgt <> ", " <> showT pid <> ")"
             in line $
                    "{ int32_t _z_t = "
                        <> tgtExpr
                        <> "; ZenoSlot _z_hv = zeno_read_slot(sim, _z_t); "
                        <> extraDecls
                        <> "if (zeno_tag_is_gc(_z_hv.tag)) zeno_gc_retain_cow(_z_hv.v.gc); "
                        <> mutateStmt
                        <> " zeno_write_slot(sim, _z_t, &_z_hv); "
                        <> "if (zeno_tag_is_gc(_z_hv.tag)) zeno_gc_release_cow(_z_hv.v.gc); }"

        emitScheduleArrayAssign src idx tgt delay = case mode of
            ModeCombNode pid multiSigs _ ->
                emitCombCowWrite
                    tgt
                    pid
                    multiSigs
                    ( "ZenoSlot _z_av = "
                        <> emitReadSlotMode plan mode src
                        <> "; ZenoSlot _z_iv = "
                        <> emitReadSlotMode plan mode idx
                        <> "; ZenoSlot _z_zero = zeno_mk_i64(ZENO_TAG_INT, 0); "
                    )
                    "zeno_store_array(sim, &_z_hv, &_z_iv, &_z_zero, false, &_z_av);"
            _ ->
                line $
                    "{ ZenoSlot _z_sv = "
                        <> emitReadSlotMode plan mode src
                        <> "; ZenoSlot _z_iv = "
                        <> emitReadSlotMode plan mode idx
                        <> "; zeno_schedule_array_assign(sim, &_z_sv, &_z_iv, "
                        <> sigIdxExpr mode tgt
                        <> ", "
                        <> cInt64Lit delay
                        <> ", "
                        <> curPidExpr mode
                        <> "); }"

        emitScheduleSliceAssign src sIdx eIdx bIdx arrDw slDw tgt delay = case mode of
            ModeCombNode pid multiSigs _ ->
                emitCombCowWrite
                    tgt
                    pid
                    multiSigs
                    ( "ZenoSlot _z_av = "
                        <> emitReadSlotMode plan mode src
                        <> "; ZenoSlot _z_ss = "
                        <> emitReadSlotMode plan mode sIdx
                        <> "; ZenoSlot _z_es = "
                        <> emitReadSlotMode plan mode eIdx
                        <> "; ZenoSlot _z_bs = "
                        <> emitReadSlotMode plan mode bIdx
                        <> "; "
                    )
                    ( "zeno_store_slice(sim, &_z_hv, &_z_ss, &_z_es, &_z_bs, "
                        <> cBool arrDw
                        <> ", "
                        <> cBool slDw
                        <> ", &_z_av);"
                    )
            _ ->
                line $
                    "{ ZenoSlot _z_sv = "
                        <> emitReadSlotMode plan mode src
                        <> "; ZenoSlot _z_ss = "
                        <> emitReadSlotMode plan mode sIdx
                        <> "; ZenoSlot _z_es = "
                        <> emitReadSlotMode plan mode eIdx
                        <> "; ZenoSlot _z_bs = "
                        <> emitReadSlotMode plan mode bIdx
                        <> "; zeno_schedule_slice_assign(sim, &_z_sv, &_z_ss, &_z_es, &_z_bs, "
                        <> cBool arrDw
                        <> ", "
                        <> cBool slDw
                        <> ", "
                        <> sigIdxExpr mode tgt
                        <> ", "
                        <> cInt64Lit delay
                        <> ", "
                        <> curPidExpr mode
                        <> "); }"

        emitScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx arrDw slDw tgt delay = case mode of
            ModeCombNode pid multiSigs _ ->
                let tgtExpr
                        | tgt >= 0 && not (IS.member tgt multiSigs) = showT tgt
                        | otherwise =
                            "zeno_resolve_driver(" <> showT tgt <> ", " <> showT pid <> ")"
                 in line $
                        "{ int32_t _z_t = "
                            <> tgtExpr
                            <> "; ZenoSlot _z_hv = zeno_read_slot(sim, _z_t); bool _z_ok = false; ZenoSlot _z_ais = "
                            <> emitReadSlotMode plan mode arrIdx
                            <> "; int64_t _z_ai = zeno_slot_to_int(&_z_ais, &_z_ok); "
                            <> "if (_z_ok && _z_ai >= 0) { "
                            <> "if (zeno_tag_is_gc(_z_hv.tag)) zeno_gc_retain_cow(_z_hv.v.gc); "
                            <> "ZenoGCArray *_z_arr = zeno_cow_array_ensure(sim, &_z_hv, (uint32_t)(_z_ai + 1)); "
                            <> "ZenoSlot _z_av = "
                            <> emitReadSlotMode plan mode src
                            <> "; ZenoSlot _z_ss = "
                            <> emitReadSlotMode plan mode sIdx
                            <> "; ZenoSlot _z_es = "
                            <> emitReadSlotMode plan mode eIdx
                            <> "; ZenoSlot _z_bs = "
                            <> emitReadSlotMode plan mode bIdx
                            <> "; zeno_store_slice(sim, &_z_arr->elems[_z_ai], &_z_ss, &_z_es, &_z_bs, "
                            <> cBool arrDw
                            <> ", "
                            <> cBool slDw
                            <> ", &_z_av); zeno_write_slot(sim, _z_t, &_z_hv); "
                            <> "if (zeno_tag_is_gc(_z_hv.tag)) zeno_gc_release_cow(_z_hv.v.gc); } }"
            _ ->
                line $
                    "{ ZenoSlot _z_sv = "
                        <> emitReadSlotMode plan mode src
                        <> "; ZenoSlot _z_ais = "
                        <> emitReadSlotMode plan mode arrIdx
                        <> "; ZenoSlot _z_ss = "
                        <> emitReadSlotMode plan mode sIdx
                        <> "; ZenoSlot _z_es = "
                        <> emitReadSlotMode plan mode eIdx
                        <> "; ZenoSlot _z_bs = "
                        <> emitReadSlotMode plan mode bIdx
                        <> "; zeno_schedule_array_slice_assign(sim, &_z_sv, &_z_ais, &_z_ss, &_z_es, &_z_bs, "
                        <> cBool arrDw
                        <> ", "
                        <> cBool slDw
                        <> ", "
                        <> sigIdxExpr mode tgt
                        <> ", "
                        <> cInt64Lit delay
                        <> ", "
                        <> curPidExpr mode
                        <> "); }"

        emitResolve resKind drivers tgt =
            let isBitLit = cBool (case resKind of ResolveBit -> True; _ -> False)
                recHist = cBool (case mode of ModeCombNode{} -> False; _ -> True)
                drvList = T.intercalate ", " (map (sigIdxExpr mode) drivers)
                arrDecl
                    | null drivers = "const int32_t *_z_drvs = NULL;"
                    | otherwise =
                        "int32_t _z_drvs[" <> showT (length drivers) <> "] = {" <> drvList <> "};"
             in line $
                    "{ "
                        <> arrDecl
                        <> " zeno_resolve_signals(sim, "
                        <> isBitLit
                        <> ", _z_drvs, "
                        <> showT (length drivers)
                        <> "U, "
                        <> sigIdxExpr mode tgt
                        <> ", "
                        <> recHist
                        <> "); }"

        emitLoadArrayAttr arrIdx attrKind isDownto dest =
            case classifyRegRef mode arrIdx of
                RegGlobal g
                    | Just (CRegLoc bank _ _) <- regLocAt plan g
                    , Just w <- vecWidthOfBank bank ->
                        let resVal = case attrKind of
                                AttrLength -> w
                                AttrLeft -> if isDownto then w - 1 else 0
                                AttrRight -> if isDownto then 0 else w - 1
                                AttrHigh -> w - 1
                                AttrLow -> 0
                         in emitWriteI64 plan mode dest TyInt (cInt64Lit resVal)
                _ ->
                    let akInt :: Int
                        akInt = case attrKind of
                            AttrLength -> 0
                            AttrLeft -> 1
                            AttrRight -> 2
                            AttrHigh -> 3
                            AttrLow -> 4
                     in line $
                            "{ ZenoSlot _z_aa = "
                                <> emitReadSlotMode plan mode arrIdx
                                <> "; int64_t _z_av = zeno_load_array_attr(sim, &_z_aa, "
                                <> showT akInt
                                <> ", "
                                <> cBool isDownto
                                <> "); "
                                <> emitInlineWriteI64Var plan mode dest "ZENO_TAG_INT" "_z_av"
                                <> " }"
            where
                vecWidthOfBank bank
                    | Just (_, w) <- vecBankInfo bank = Just w
                    | Just (_, n, _) <- vecArrayBankInfo bank = Just n
                    | otherwise = Nothing

        emitInitArrayWith arrIdx sizeIdx defExpr =
            line $
                "{ ZenoSlot _z_sz = "
                    <> emitReadSlotMode plan mode sizeIdx
                    <> "; bool _z_ok = false; int64_t _z_n = zeno_slot_to_int(&_z_sz, &_z_ok); "
                    <> "ZenoSlot _z_def = "
                    <> defExpr
                    <> "; ZenoSlot _z_ar = zeno_init_array_val(sim, _z_ok ? _z_n : 0, &_z_def); "
                    <> emitInlineWriteVar plan mode arrIdx "_z_ar"
                    <> " }"

        emitConstructArray idxs dest
            | null idxs =
                emitWriteSlotMode
                    plan
                    mode
                    dest
                    "zeno_mk_gc(ZENO_TAG_ARRAY, &zeno_gc_alloc_array(sim, ZENO_GC_ARRAY, 0)->hdr)"
            | otherwise =
                line $
                    "{ ZenoSlot _z_ca["
                        <> showT (length idxs)
                        <> "] = {"
                        <> T.intercalate ", " (map (emitReadSlotMode plan mode) idxs)
                        <> "}; ZenoSlot _z_cr = zeno_construct_array(sim, _z_ca, "
                        <> showT (length idxs)
                        <> "U); "
                        <> emitInlineWriteVar plan mode dest "_z_cr"
                        <> " }"

        emitAllocGC src count dest
            | count <= 0 =
                line $
                    "{ ZenoSlot _z_gr = zeno_gc_alloc_heap(sim, NULL, 0U); "
                        <> emitInlineWriteVar plan mode dest "_z_gr"
                        <> " }"
            | otherwise =
                TB.fromText ("        { ZenoSlot _z_ga[" <> showT count <> "];\n")
                    <> mconcat
                        [ line
                            ( "_z_ga["
                                <> showT k
                                <> "] = "
                                <> emitReadSlotMode plan mode (offsetReg src k)
                                <> ";"
                            )
                        | k <- [0 .. count - 1]
                        ]
                    <> line
                        ( "ZenoSlot _z_gr = zeno_gc_alloc_heap(sim, _z_ga, "
                            <> showT count
                            <> "U); "
                            <> emitInlineWriteVar plan mode dest "_z_gr"
                            <> " }"
                        )

        emitGCLoad rObj off dest =
            line $
                "{ ZenoSlot _z_go = "
                    <> emitReadSlotMode plan mode rObj
                    <> "; int32_t _z_grg = "
                    <> sigIdxExpr mode rObj
                    <> "; ZenoSlot _z_gv = zeno_gc_load_field(sim, &_z_go, _z_grg, "
                    <> showT (max 0 off)
                    <> "U); "
                    <> emitInlineWriteVar plan mode dest "_z_gv"
                    <> " }"

        emitGCStore rObj off src =
            line $
                "{ ZenoSlot _z_go = "
                    <> emitReadSlotMode plan mode rObj
                    <> "; int32_t _z_grg = "
                    <> sigIdxExpr mode rObj
                    <> "; ZenoSlot _z_gv = "
                    <> emitReadSlotMode plan mode src
                    <> "; zeno_gc_store_field(sim, &_z_go, _z_grg, "
                    <> showT (max 0 off)
                    <> "U, &_z_gv); }"

        offsetReg r k = if r < 0 then r - k else r + k

emitMove :: CStoragePlan -> CEmitMode -> MemIndex -> MemIndex -> TB.Builder
emitMove plan mode rs rd = case ( staticRef (classifyRegRef mode rs)
                                , staticRef (classifyRegRef mode rd)
                                ) of
    (Just (isStkS, gs), Just (isStkD, gd)) -> case (regLocAt plan gs, regLocAt plan gd) of
        (Just (CRegLoc b1 i1 _), Just (CRegLoc b2 i2 _))
            | b1 == b2
            , b1 `elem` [BankI64, BankF64, BankU8, BankI32] ->
                let srcLVal = bankScalarLValue isStkS b1 i1 gs
                    dstLVal = bankScalarLValue isStkD b2 i2 gd
                 in if srcLVal == dstLVal
                        then mempty
                        else line $ dstLVal <> " = " <> srcLVal <> ";"
        _ -> emitWriteSlotMode plan mode rd (emitReadSlotMode plan mode rs)
    _ -> emitWriteSlotMode plan mode rd (emitReadSlotMode plan mode rs)
    where
        staticRef = \case
            RegGlobal g -> Just (False, g)
            RegStack g -> Just (True, g)
            _ -> Nothing

emitCastToInt :: CStoragePlan -> CEmitMode -> TypeTag -> MemIndex -> MemIndex -> TB.Builder
emitCastToInt plan mode dstTag s rd =
    line $
        "{ ZenoSlot _z_cs = "
            <> emitReadSlotMode plan mode s
            <> "; int64_t _z_ci = (_z_cs.tag == ZENO_TAG_REAL) ? (int64_t)llrint(_z_cs.v.d) : _z_cs.v.i; "
            <> emitInlineWriteI64Var plan mode rd (cTagConst dstTag) "_z_ci"
            <> " }"

emitCastToReal :: CStoragePlan -> CEmitMode -> MemIndex -> MemIndex -> TB.Builder
emitCastToReal plan mode s rd =
    line $
        "{ ZenoSlot _z_cs = "
            <> emitReadSlotMode plan mode s
            <> "; double _z_cd = (_z_cs.tag == ZENO_TAG_REAL) ? _z_cs.v.d : (double)_z_cs.v.i; "
            <> emitInlineWriteF64Var plan mode rd "_z_cd"
            <> " }"

-- | Emit code loading an arbitrary IR 'Value' constant into register @rd@.
emitLoadConst :: CStoragePlan -> CConstPool -> CEmitMode -> Value -> MemIndex -> TB.Builder
emitLoadConst plan pool mode val rd = case val of
    VInt v -> emitWriteI64 plan mode rd TyInt (cInt64Lit v)
    VTime v -> emitWriteI64 plan mode rd TyTime (cInt64Lit v)
    VBool b -> emitWriteI64 plan mode rd TyBool (if b then "1" else "0")
    VBit b -> emitWriteI64 plan mode rd TyBit (showT (fromEnum b))
    VLogic l -> emitWriteI64 plan mode rd TyLogic (showT (logic9ToWord8 l))
    VEnum n -> emitWriteI64 plan mode rd TyEnum (showT n)
    VFile f -> emitWriteSlotMode plan mode rd ("zeno_mk_i64(ZENO_TAG_FILE, " <> showT f <> ")")
    VHeapRef h ->
        emitWriteSlotMode plan mode rd ("zeno_mk_i64(ZENO_TAG_HEAP_REF, " <> showT h <> ")")
    VReal d -> emitWriteF64 plan mode rd (formatCDouble d)
    VNull -> emitWriteSlotMode plan mode rd "zeno_mk_i64(ZENO_TAG_NULL, 0)"
    VProtectedVal _ -> emitWriteSlotMode plan mode rd "zeno_mk_i64(ZENO_TAG_PROTECTED, 0)"
    _
        | Just (subTag, bs, tagName) <- scalarBlobSpec val ->
            emitLoadBlob plan pool mode subTag bs tagName rd
    v@(VArray _) -> emitCompOrDyn v
    v@(VRecordVal _) -> emitCompOrDyn v
    v@(VMirrorVal _) -> emitLoadComposite plan pool mode v rd
    where
        emitCompOrDyn v = case lookupConstComp v pool of
            Just (tagName, cid) ->
                emitWriteStaticSlotMode
                    plan
                    mode
                    rd
                    ("zeno_mk_gc(" <> tagName <> ", g_const_comp_objs[" <> showT cid <> "])")
            Nothing -> emitLoadComposite plan pool mode v rd

emitLoadComposite :: CStoragePlan -> CConstPool -> CEmitMode -> Value -> MemIndex -> TB.Builder
emitLoadComposite plan pool mode topVal rd =
    TB.fromText "        {\n"
        <> line "ZenoSlot _z_top = zeno_mk_i64(ZENO_TAG_NULL, 0);"
        <> topStmts
        <> line (emitInlineWriteVar plan mode rd "_z_top")
        <> line "zeno_slot_clear(&_z_top);"
        <> TB.fromText "        }\n"
    where
        (topStmts, _) = emitSlotWrite "&_z_top" 0 topVal

        emitSlotWrite :: T.Text -> Int -> Value -> (TB.Builder, Int)
        emitSlotWrite dstPtr !uid = \case
            VArray vs ->
                let n = length vs
                    arrVar = "_z_a" <> showT uid
                    runs = groupRuns vs
                    allocStmt =
                        line $
                            "ZenoGCArray *"
                                <> arrVar
                                <> " = zeno_gc_alloc_array(sim, ZENO_GC_ARRAY, "
                                <> showT n
                                <> "U);"
                    elemDst offTxt = "&" <> arrVar <> "->elems[" <> offTxt <> "]"
                    emitRuns !u !off [] = (mempty, u)
                    emitRuns !u !off ((cnt, el) : rest)
                        | cnt >= 4 && isScalarConst el =
                            let idxVar = "_z_i" <> showT u
                                (setStmt, u1) =
                                    emitSlotWrite
                                        (elemDst (showT off <> "U + " <> idxVar))
                                        (u + 1)
                                        el
                                loopStmt =
                                    line
                                        ( "for (uint32_t "
                                            <> idxVar
                                            <> " = 0; "
                                            <> idxVar
                                            <> " < "
                                            <> showT cnt
                                            <> "U; "
                                            <> idxVar
                                            <> "++) {"
                                        )
                                        <> setStmt
                                        <> line "}"
                                (more, u2) = emitRuns u1 (off + cnt) rest
                             in (loopStmt <> more, u2)
                        | cnt >= 4 =
                            let tmpVar = "_z_rle" <> showT u
                                idxVar = "_z_i" <> showT (u + 1)
                                (initTmp, u1) = emitSlotWrite ("&" <> tmpVar) (u + 2) el
                                loopStmt =
                                    line
                                        ( "{ ZenoSlot "
                                            <> tmpVar
                                            <> " = zeno_mk_i64(ZENO_TAG_NULL, 0);"
                                        )
                                        <> initTmp
                                        <> line
                                            ( "for (uint32_t "
                                                <> idxVar
                                                <> " = 0; "
                                                <> idxVar
                                                <> " < "
                                                <> showT cnt
                                                <> "U; "
                                                <> idxVar
                                                <> "++) { zeno_slot_copy("
                                                <> elemDst (showT off <> "U + " <> idxVar)
                                                <> ", &"
                                                <> tmpVar
                                                <> "); } zeno_slot_clear(&"
                                                <> tmpVar
                                                <> "); }"
                                            )
                                (more, u2) = emitRuns u1 (off + cnt) rest
                             in (loopStmt <> more, u2)
                        | otherwise =
                            let stepOne !u1 !o [] = (mempty, u1)
                                stepOne !u1 !o (e : es) =
                                    let (st, u2) = emitSlotWrite (elemDst (showT o <> "U")) u1 e
                                        (moreSt, u3) = stepOne u2 (o + 1) es
                                     in (st <> moreSt, u3)
                                (segStmts, u1) = stepOne u off (replicate cnt el)
                                (more, u2) = emitRuns u1 (off + cnt) rest
                             in (segStmts <> more, u2)
                    (fillStmts, uidAfter) = emitRuns (uid + 1) 0 runs
                    finishStmt =
                        line $
                            "zeno_slot_set_gc("
                                <> dstPtr
                                <> ", ZENO_TAG_ARRAY, &"
                                <> arrVar
                                <> "->hdr);"
                 in (line "{" <> allocStmt <> fillStmts <> finishStmt <> line "}", uidAfter)
            VRecordVal m ->
                let pairs = sortBy (\(a, _) (b, _) -> compare a b) (IM.toList m)
                    n = length pairs
                    recVar = "_z_r" <> showT uid
                    allocStmt =
                        line $
                            "ZenoGCRecord *"
                                <> recVar
                                <> " = zeno_gc_alloc_record(sim, "
                                <> showT n
                                <> "U); "
                                <> recVar
                                <> "->hdr.len = "
                                <> showT n
                                <> "U;"
                    stepField !u _ [] = (mempty, u)
                    stepField !u !idx ((k, v) : rest) =
                        let keyStmt =
                                line $
                                    recVar
                                        <> "->fields["
                                        <> showT idx
                                        <> "].key = "
                                        <> showT k
                                        <> ";"
                            (valStmt, u1) =
                                emitSlotWrite
                                    ("&" <> recVar <> "->fields[" <> showT idx <> "].val")
                                    u
                                    v
                            (more, u2) = stepField u1 (idx + 1) rest
                         in (keyStmt <> valStmt <> more, u2)
                    (fillStmts, uidAfter) = stepField (uid + 1) 0 pairs
                    finishStmt =
                        line $
                            "zeno_slot_set_gc("
                                <> dstPtr
                                <> ", ZENO_TAG_RECORD, &"
                                <> recVar
                                <> "->hdr);"
                 in (line "{" <> allocStmt <> fillStmts <> finishStmt <> line "}", uidAfter)
            VMirrorVal m ->
                let pairs = Map.toAscList m
                    n = length pairs
                    mVar = "_z_m" <> showT uid
                    tvVar = "_z_mv" <> showT uid
                    allocStmt =
                        line $
                            "ZenoGCMirror *"
                                <> mVar
                                <> " = zeno_gc_alloc_mirror(sim, "
                                <> showT (max 1 n)
                                <> "U);"
                    stepPair !u [] = (mempty, u)
                    stepPair !u ((k, v) : rest) =
                        let (valStmt, u1) = emitSlotWrite ("&" <> tvVar) u v
                            st =
                                line ("{ ZenoSlot " <> tvVar <> " = zeno_mk_i64(ZENO_TAG_NULL, 0);")
                                    <> valStmt
                                    <> line
                                        ( "zeno_mirror_set("
                                            <> mVar
                                            <> ", \""
                                            <> escapeCLiteral k
                                            <> "\", &"
                                            <> tvVar
                                            <> "); zeno_slot_clear(&"
                                            <> tvVar
                                            <> "); }"
                                        )
                            (more, u2) = stepPair u1 rest
                         in (st <> more, u2)
                    (fillStmts, uidAfter) = stepPair (uid + 1) pairs
                    finishStmt =
                        line $
                            "zeno_slot_set_gc("
                                <> dstPtr
                                <> ", ZENO_TAG_MIRROR, &"
                                <> mVar
                                <> "->hdr);"
                 in (line "{" <> allocStmt <> fillStmts <> finishStmt <> line "}", uidAfter)
            other -> (emitScalarAssignStmt pool dstPtr other, uid)

        isScalarConst = \case
            VArray _ -> False
            VRecordVal _ -> False
            VMirrorVal _ -> False
            _ -> True

        groupRuns [] = []
        groupRuns (x : xs) =
            let (same, rest) = span (== x) xs
             in (1 + length same, x) : groupRuns rest

emitScalarAssignStmt :: CConstPool -> T.Text -> Value -> TB.Builder
emitScalarAssignStmt pool dstPtr = \case
    VInt v -> setI64 "ZENO_TAG_INT" (cInt64Lit v)
    VTime v -> setI64 "ZENO_TAG_TIME" (cInt64Lit v)
    VBool b -> setI64 "ZENO_TAG_BOOL" (if b then "1" else "0")
    VBit b -> setI64 "ZENO_TAG_BIT" (showT (fromEnum b))
    VLogic l -> setI64 "ZENO_TAG_LOGIC" (showT (logic9ToWord8 l))
    VEnum n -> setI64 "ZENO_TAG_ENUM" (showT n)
    VFile f -> setI64 "ZENO_TAG_FILE" (showT f)
    VHeapRef h -> setI64 "ZENO_TAG_HEAP_REF" (showT h)
    VProtectedVal _ -> setI64 "ZENO_TAG_PROTECTED" "0"
    VReal d -> line $ "zeno_slot_set_f64(" <> dstPtr <> ", " <> formatCDouble d <> ");"
    val | Just (st, bs, tag) <- scalarBlobSpec val -> case Map.lookup (st, bs) (ccpMap pool) of
        Just bid ->
            line $
                "zeno_slot_set_gc("
                    <> dstPtr
                    <> ", "
                    <> tag
                    <> ", (ZenoGC *)g_const_blob_objs["
                    <> showT bid
                    <> "]);"
        Nothing -> line $ "zeno_slot_clear(" <> dstPtr <> ");"
    _ -> line $ "zeno_slot_clear(" <> dstPtr <> ");"
    where
        setI64 tag valExpr =
            line $ "zeno_slot_set_i64(" <> dstPtr <> ", " <> tag <> ", " <> valExpr <> ");"

emitConstSlotExpr :: CConstPool -> Value -> T.Text
emitConstSlotExpr pool = \case
    VInt v -> "zeno_mk_i64(ZENO_TAG_INT, " <> cInt64Lit v <> ")"
    VTime v -> "zeno_mk_i64(ZENO_TAG_TIME, " <> cInt64Lit v <> ")"
    VBool b -> "zeno_mk_i64(ZENO_TAG_BOOL, " <> (if b then "1" else "0") <> ")"
    VBit b -> "zeno_mk_i64(ZENO_TAG_BIT, " <> showT (fromEnum b) <> ")"
    VLogic l -> "zeno_mk_i64(ZENO_TAG_LOGIC, " <> showT (logic9ToWord8 l) <> ")"
    VEnum n -> "zeno_mk_i64(ZENO_TAG_ENUM, " <> showT n <> ")"
    VReal d -> "zeno_mk_f64(" <> formatCDouble d <> ")"
    val | Just (st, bs, tag) <- scalarBlobSpec val -> case Map.lookup (st, bs) (ccpMap pool) of
        Just bid -> "zeno_mk_gc(" <> tag <> ", (ZenoGC *)g_const_blob_objs[" <> showT bid <> "])"
        Nothing -> "zeno_mk_i64(ZENO_TAG_NULL, 0)"
    v@(VArray _) -> compSlot v
    v@(VRecordVal _) -> compSlot v
    _ -> "zeno_mk_i64(ZENO_TAG_NULL, 0)"
    where
        compSlot v = case lookupConstComp v pool of
            Just (tag, cid) -> "zeno_mk_gc(" <> tag <> ", g_const_comp_objs[" <> showT cid <> "])"
            Nothing -> "zeno_mk_i64(ZENO_TAG_NULL, 0)"

emitFormatAttr
    :: CStoragePlan
    -> CConstPool
    -> CEmitMode
    -> T.Text
    -> ScalarFormat
    -> MemIndex
    -> MemIndex
    -> TB.Builder
emitFormatAttr plan pool mode fnName fmt src dest =
    line $
        "{ ZenoSlot _z_fs = "
            <> emitReadSlotMode plan mode src
            <> "; ZenoSlot _z_fr = "
            <> fnName
            <> "(sim, "
            <> showT fmtKind
            <> ", "
            <> litsExpr
            <> ", "
            <> cntExpr
            <> ", &_z_fs); "
            <> emitInlineWriteVar plan mode dest "_z_fr"
            <> " }"
    where
        (fmtKind, litsExpr, cntExpr) = case fmt of
            FmtInt -> (0 :: Int, "NULL", "0U")
            FmtReal -> (1, "NULL", "0U")
            FmtTime -> (2, "NULL", "0U")
            FmtEnum lits -> case Map.lookup lits (ccpEnumMap pool) of
                Just eid ->
                    ( 3
                    , "&g_enum_fmt_lits[g_enum_fmts[" <> showT eid <> "].off]"
                    , "g_enum_fmts[" <> showT eid <> "].len"
                    )
                Nothing -> (3, "NULL", "0U")
            FmtGeneric -> (4, "NULL", "0U")

-- | Shared wrapper for intrinsics taking an array of @ZenoSlot@ actuals.
emitPackedIntrinsic
    :: CStoragePlan
    -> CEmitMode
    -> TB.Builder
    -> [MemIndex]
    -> (T.Text -> T.Text -> T.Text)
    -> [Int]
    -> Maybe MemIndex
    -> TB.Builder
emitPackedIntrinsic plan mode prefixDecls actuals mkCallExpr wbIdxs mRetDest =
    TB.fromText "        {\n"
        <> prefixDecls
        <> packDecls
        <> callLine
        <> writeBacks
        <> writeRet
        <> TB.fromText "        }\n"
    where
        n = length actuals
        packDecls
            | n == 0 = line "ZenoSlot _z_pa[1]; (void)_z_pa;"
            | otherwise =
                line ("ZenoSlot _z_pa[" <> showT n <> "];")
                    <> mconcat
                        [ line
                            ("_z_pa[" <> showT i <> "] = " <> emitReadSlotMode plan mode a <> ";")
                        | (i, a) <- zip [0 ..] actuals
                        ]
        callLine = line $ "ZenoSlot _z_pr = " <> mkCallExpr "_z_pa" (showT n <> "U") <> ";"
        writeBacks =
            mconcat
                [ case actuals !!? i of
                    Just a -> line (emitInlineWriteVar plan mode a ("_z_pa[" <> showT i <> "]"))
                    Nothing -> mempty
                | i <- wbIdxs
                ]
        writeRet = case mRetDest of
            Just rd -> line (emitInlineWriteVar plan mode rd "_z_pr")
            Nothing -> line "(void)_z_pr;"

emitIntrinsicCall
    :: CStoragePlan -> CConstPool -> CEmitMode -> Intrinsic -> [MemIndex] -> MemIndex -> TB.Builder
emitIntrinsicCall plan pool mode intrin actuals retDest = case intrin of
    IntrinNow ->
        emitWriteI64 plan mode retDest TyTime "sim->sim_time"
    IntrinMath1 mop -> case actuals of
        [s] ->
            line $
                "{ ZenoSlot _z_ms = "
                    <> emitReadSlotMode plan mode s
                    <> "; double _z_mx = (_z_ms.tag == ZENO_TAG_REAL) ? _z_ms.v.d : (double)_z_ms.v.i; "
                    <> "double _z_mr = zeno_math1("
                    <> showT (math1Id mop)
                    <> ", _z_mx); "
                    <> emitInlineWriteF64Var plan mode retDest "_z_mr"
                    <> " }"
        _ -> emitUnimplemented "IntrinMath1 arity"
    IntrinMath2 mop -> case actuals of
        [s1, s2] ->
            let mid = case mop of MathAtan2 -> 0 :: Int; MathRealMax -> 1; MathRealMin -> 2
             in line $
                    "{ ZenoSlot _z_m1 = "
                        <> emitReadSlotMode plan mode s1
                        <> "; ZenoSlot _z_m2 = "
                        <> emitReadSlotMode plan mode s2
                        <> "; double _z_x1 = (_z_m1.tag == ZENO_TAG_REAL) ? _z_m1.v.d : (double)_z_m1.v.i; "
                        <> "double _z_x2 = (_z_m2.tag == ZENO_TAG_REAL) ? _z_m2.v.d : (double)_z_m2.v.i; "
                        <> "double _z_mr = zeno_math2("
                        <> showT mid
                        <> ", _z_x1, _z_x2); "
                        <> emitInlineWriteF64Var plan mode retDest "_z_mr"
                        <> " }"
        _ -> emitUnimplemented "IntrinMath2 arity"
    IntrinMinMax mop -> case actuals of
        [a1, a2] ->
            line $
                "{ ZenoSlot _z_ma = "
                    <> emitReadSlotMode plan mode a1
                    <> "; ZenoSlot _z_mb = "
                    <> emitReadSlotMode plan mode a2
                    <> "; ZenoSlot _z_mr = zeno_minmax("
                    <> (if mop == MaxOp then "1" else "0")
                    <> ", &_z_ma, &_z_mb); "
                    <> emitInlineWriteVar plan mode retDest "_z_mr"
                    <> " }"
        _ -> emitUnimplemented "IntrinMinMax arity"
    IntrinUniform -> case actuals of
        [a0, a1, a2] ->
            line $
                "{ int64_t _z_s1 = "
                    <> emitReadI64 plan mode a0
                    <> "; int64_t _z_s2 = "
                    <> emitReadI64 plan mode a1
                    <> "; double _z_ux = 0.0; zeno_uniform(&_z_s1, &_z_s2, &_z_ux); "
                    <> emitInlineWriteI64Var plan mode a0 "ZENO_TAG_INT" "_z_s1"
                    <> " "
                    <> emitInlineWriteI64Var plan mode a1 "ZENO_TAG_INT" "_z_s2"
                    <> " "
                    <> emitInlineWriteF64Var plan mode a2 "_z_ux"
                    <> " }"
        _ -> emitUnimplemented "IntrinUniform arity"
    -- Fast-path statically known scalar is_x; generic/boxed slots fall through
    -- to zeno_vec_pkg_call below.
    IntrinVectorPkg VecIsX
        | [a0] <- actuals
        , Just (CRegLoc _ _ ttag) <- regLocAt plan a0
        , ttag == TyBit || ttag == TyBool ->
            emitWriteI64 plan mode retDest TyBool "INT64_C(0)"
        | [a0] <- actuals
        , Just (CRegLoc _ _ ttag) <- regLocAt plan a0
        , ttag == TyLogic || ttag == TyEnum ->
            let argE = emitReadI64 plan mode a0
                condE =
                    "((zeno_norm_std_logic_byte((uint8_t)("
                        <> argE
                        <> ")) & 0xAU) != 2U ? INT64_C(1) : INT64_C(0))"
             in emitWriteI64 plan mode retDest TyBool condE
    IntrinVectorPkg vop ->
        let (vCode, isS, isB) = vectorOpSpec vop
         in emitPackedIntrinsic
                plan
                mode
                mempty
                actuals
                ( \pa nExpr ->
                    "zeno_vec_pkg_call(sim, "
                        <> showT vCode
                        <> ", "
                        <> cBool isS
                        <> ", "
                        <> cBool isB
                        <> ", "
                        <> pa
                        <> ", "
                        <> nExpr
                        <> ")"
                )
                []
                (Just retDest)
    IntrinFixedPkg fop ->
        let (fCode, isS) = fixedOpSpec fop
            (bExpr, bLenExpr) = case fixedBoundsOf fop >>= (`Map.lookup` ccpFixedMap pool) of
                Just fid ->
                    ( "&g_fixed_bounds_data[g_fixed_bounds[" <> showT fid <> "].off]"
                    , "g_fixed_bounds[" <> showT fid <> "].len"
                    )
                Nothing -> ("NULL", "0U")
         in emitPackedIntrinsic
                plan
                mode
                mempty
                actuals
                ( \pa nExpr ->
                    "zeno_fixed_pkg_call(sim, "
                        <> showT fCode
                        <> ", "
                        <> bExpr
                        <> ", "
                        <> bLenExpr
                        <> ", "
                        <> cBool isS
                        <> ", "
                        <> pa
                        <> ", "
                        <> nExpr
                        <> ")"
                )
                []
                (Just retDest)
    IntrinEnv eop -> emitEnvIntrinsicCall plan mode eop actuals retDest
    IntrinTextio tio -> emitTextioIntrinsicCall plan mode tio actuals retDest
    IntrinReflection rop -> emitReflectionIntrinsicCall plan mode rop actuals retDest
    IntrinForeign fSpec -> emitForeignIntrinsicCall plan mode fSpec actuals retDest

-- | Emit a marshaled C99 call block for a @VHPIDIRECT@ foreign subprogram.
emitForeignIntrinsicCall
    :: CStoragePlan
    -> CEmitMode
    -> ForeignCallSpec
    -> [MemIndex]
    -> MemIndex
    -> TB.Builder
emitForeignIntrinsicCall plan mode fSpec actuals retDest =
    line "{"
        <> mconcat preDecls
        <> callLine
        <> retWriteback
        <> mconcat postDecls
        <> line "}"
    where
        builtArgs = zipWith (emitForeignArg plan mode) [0 :: Int ..] (zip (fcArgs fSpec) actuals)
        preDecls = [d | (d, _, _) <- builtArgs]
        callArgs = [c | (_, c, _) <- builtArgs]
        postDecls = [p | (_, _, p) <- builtArgs]
        callExprRaw = fcSymbol fSpec <> "(" <> T.intercalate ", " callArgs <> ")"
        (callLine, retWriteback) = emitForeignRet plan mode (fcRet fSpec) callExprRaw retDest

-- | Resolve the scalar 'TypeTag' for a register, defaulting generic slots to 'TyEnum'.
foreignScalarTag :: CStoragePlan -> MemIndex -> TypeTag
foreignScalarTag plan r = case regLocAt plan r of
    Just loc | crlTypeTag loc /= TyGeneric -> crlTypeTag loc
    _ -> TyEnum

-- | Look up unboxed vector metadata for an argument or return register.
foreignUnboxedVec :: CStoragePlan -> CEmitMode -> MemIndex -> Maybe VecSlotInfo
foreignUnboxedVec plan mode act = case classifyRegRef mode act of
    RegGlobal r -> IM.lookup r (vlRegs (cspVecLayout plan))
    _ -> Nothing

-- | Emit C99 pack statement writing @srcPtr@ into an unboxed @g_vec@ slot.
emitForeignPackVec :: VecSlotInfo -> T.Text -> TB.Builder
emitForeignPackVec vsi srcPtr =
    line
        ( "zeno_vhpi_pack_vec(sim->g_vec + "
            <> showT (vsiWordOff vsi)
            <> "U, "
            <> cBool (vsiKind vsi == VecLogic)
            <> ", "
            <> showT (max 1 (vsiWidth vsi))
            <> "U, "
            <> srcPtr
            <> ");"
        )

-- | Marshal a single scalar foreign argument (in, out, or inout).
emitForeignScalarArg
    :: ParamMode
    -> Int
    -> T.Text
    -> T.Text
    -> T.Text
    -> (T.Text -> TB.Builder)
    -> (TB.Builder, T.Text, TB.Builder)
emitForeignScalarArg aMode idx cTy zeroLit readExpr writeBack =
    (decl, callExpr, post)
    where
        vName = "_z_va_" <> showT idx
        initExpr = if aMode == ParamOut then zeroLit else readExpr
        decl = line (cTy <> " " <> vName <> " = " <> initExpr <> ";")
        callExpr = if aMode == ParamIn then vName else "&" <> vName
        post = if aMode == ParamIn then mempty else writeBack vName

-- | Marshal a single foreign call argument into C99 declarations, call arg, and writeback.
emitForeignArg
    :: CStoragePlan
    -> CEmitMode
    -> Int
    -> (ForeignArgSpec, MemIndex)
    -> (TB.Builder, T.Text, TB.Builder)
emitForeignArg plan mode idx (ForeignArgSpec aMode aType, act) = case aType of
    FtInt ->
        emitForeignScalarArg
            aMode
            idx
            "int32_t"
            "0"
            ("(int32_t)(" <> emitReadI64 plan mode act <> ")")
            (emitWriteI64 plan mode act TyInt . ("(int64_t)" <>))
    FtReal ->
        emitForeignScalarArg
            aMode
            idx
            "double"
            "0.0"
            (emitReadF64 plan mode act)
            (emitWriteF64 plan mode act)
    FtScalarEnum n ->
        let cTy = if n <= 256 then "uint8_t" else "int32_t"
         in emitForeignScalarArg
                aMode
                idx
                cTy
                "0"
                ("(" <> cTy <> ")(" <> emitReadI64 plan mode act <> ")")
                (emitWriteI64 plan mode act (foreignScalarTag plan act) . ("(int64_t)" <>))
    FtVec kind w -> emitForeignVecArg plan mode idx aMode kind (Just w) act
    FtOpenVec kind -> emitForeignVecArg plan mode idx aMode kind Nothing act
    FtString ->
        let idxT = showT idx
            bName = "_z_fb_" <> idxT
            fpName = "_z_fp_" <> idxT
            bufName = "_z_fs_" <> idxT
            slotName = "_z_fss_" <> idxT
            dynName = "_z_fdyn_" <> idxT
            decl =
                line
                    ( "ZenoVhpiBounds "
                        <> bName
                        <> "; ZenoVhpiFatPtr "
                        <> fpName
                        <> "; char "
                        <> bufName
                        <> "[512];"
                    )
                    <> line
                        ("ZenoSlot " <> slotName <> " = " <> emitReadSlotMode plan mode act <> ";")
                    <> line
                        ( "char *"
                            <> dynName
                            <> " = zeno_vhpi_slot_to_fat_ptr(&"
                            <> slotName
                            <> ", &"
                            <> fpName
                            <> ", &"
                            <> bName
                            <> ", "
                            <> bufName
                            <> ", (uint32_t)sizeof("
                            <> bufName
                            <> "));"
                        )
            post =
                ( if aMode == ParamIn
                    then mempty
                    else
                        let outSlot = "_z_fsout_" <> idxT
                         in line
                                ( "ZenoSlot "
                                    <> outSlot
                                    <> " = zeno_vhpi_fat_ptr_to_slot(sim, &"
                                    <> fpName
                                    <> ");"
                                )
                                <> emitWriteSlotMode plan mode act outSlot
                )
                    <> line ("if (" <> dynName <> ") free(" <> dynName <> ");")
         in (decl, "&" <> fpName, post)

-- | Marshal a constrained or open bit/logic vector foreign argument.
emitForeignVecArg
    :: CStoragePlan
    -> CEmitMode
    -> Int
    -> ParamMode
    -> VecRepKind
    -> Maybe Int
    -> MemIndex
    -> (TB.Builder, T.Text, TB.Builder)
emitForeignVecArg plan mode idx aMode fallbackKind mStaticW act =
    case foreignUnboxedVec plan mode act of
        Just vsi ->
            let wEff = max 1 (vsiWidth vsi)
                isLog = vsiKind vsi == VecLogic
                wOff = vsiWordOff vsi
                declBuf
                    | wEff <= 4096 = line ("uint8_t " <> bPtr <> "[" <> showT wEff <> "] = {0};")
                    | otherwise =
                        line
                            ( "uint8_t *"
                                <> bPtr
                                <> " = (uint8_t *)calloc("
                                <> showT wEff
                                <> "U, 1U);"
                            )
                unpackStmt
                    | aMode == ParamOut = mempty
                    | otherwise =
                        line
                            ( "zeno_vhpi_unpack_vec(sim->g_vec + "
                                <> showT wOff
                                <> "U, "
                                <> cBool isLog
                                <> ", "
                                <> showT wEff
                                <> "U, "
                                <> bPtr
                                <> ");"
                            )
                packStmt
                    | aMode == ParamIn = mempty
                    | otherwise = emitForeignPackVec vsi bPtr
                freeStmt
                    | wEff <= 4096 = mempty
                    | otherwise = line ("free(" <> bPtr <> ");")
             in (declBuf <> unpackStmt, bPtr, packStmt <> freeStmt)
        Nothing ->
            let isLog = fallbackKind == VecLogic
                needReadSlot = aMode /= ParamOut || isNothing mStaticW
                slotDecl
                    | needReadSlot =
                        line
                            ("ZenoSlot " <> vsVar <> " = " <> emitReadSlotMode plan mode act <> ";")
                    | otherwise =
                        line
                            ( "ZenoSlot "
                                <> vsVar
                                <> "; memset(&"
                                <> vsVar
                                <> ", 0, sizeof("
                                <> vsVar
                                <> "));"
                            )
                lenExpr = case mStaticW of
                    Just w -> showT (max 1 w) <> "U"
                    Nothing -> "zeno_vhpi_slot_vec_len(&" <> vsVar <> ")"
                bufDecl =
                    line ("uint32_t " <> vwVar <> " = " <> lenExpr <> ";")
                        <> line ("uint8_t " <> sBuf <> "[256] = {0};")
                        <> line
                            ( "uint8_t *"
                                <> bPtr
                                <> " = ("
                                <> vwVar
                                <> " <= 256U) ? "
                                <> sBuf
                                <> " : (uint8_t *)calloc("
                                <> vwVar
                                <> " ? "
                                <> vwVar
                                <> " : 1U, 1U);"
                            )
                unpackStmt
                    | aMode == ParamOut = mempty
                    | otherwise =
                        line
                            ( "zeno_vhpi_unpack_slot_vec(&"
                                <> vsVar
                                <> ", "
                                <> vwVar
                                <> ", "
                                <> bPtr
                                <> ");"
                            )
                packStmt
                    | aMode == ParamIn = mempty
                    | otherwise =
                        line
                            ( vsVar
                                <> " = zeno_vhpi_pack_slot_vec(sim, "
                                <> cBool isLog
                                <> ", "
                                <> vwVar
                                <> ", "
                                <> bPtr
                                <> ");"
                            )
                            <> emitWriteSlotMode plan mode act vsVar
                freeStmt = line ("if (" <> bPtr <> " != " <> sBuf <> ") free(" <> bPtr <> ");")
             in (slotDecl <> bufDecl <> unpackStmt, bPtr, packStmt <> freeStmt)
    where
        idxT = showT idx
        bPtr = "_z_vb_" <> idxT
        sBuf = "_z_vsb_" <> idxT
        vwVar = "_z_vw_" <> idxT
        vsVar = "_z_vslot_" <> idxT

-- | Emit the C99 call expression and return-value writeback for a foreign call.
emitForeignRet
    :: CStoragePlan
    -> CEmitMode
    -> Maybe ForeignTypeDesc
    -> T.Text
    -> MemIndex
    -> (TB.Builder, TB.Builder)
emitForeignRet _ _ Nothing callExprRaw _ = (line (callExprRaw <> ";"), mempty)
emitForeignRet plan mode (Just rDesc) callExprRaw retDest =
    (cLine, wb)
    where
        rCTy = foreignRetCType rDesc
        cLine = line (rCTy <> " _z_fret = (" <> rCTy <> ")" <> callExprRaw <> ";")
        wb = case rDesc of
            FtInt -> emitWriteI64 plan mode retDest TyInt "(int64_t)_z_fret"
            FtReal -> emitWriteF64 plan mode retDest "_z_fret"
            FtScalarEnum _ ->
                emitWriteI64 plan mode retDest (foreignScalarTag plan retDest) "(int64_t)_z_fret"
            FtString ->
                line "ZenoSlot _z_frslot = zeno_vhpi_fat_ptr_to_slot(sim, _z_fret);"
                    <> emitWriteSlotMode plan mode retDest "_z_frslot"
            FtVec kind w -> writeVecRet kind (Just w)
            FtOpenVec kind -> writeVecRet kind Nothing
        writeVecRet kind mW = case foreignUnboxedVec plan mode retDest of
            Just vsi -> emitForeignPackVec vsi "_z_fret"
            Nothing -> case mW of
                Just w ->
                    line
                        ( "ZenoSlot _z_frslot = zeno_vhpi_pack_slot_vec(sim, "
                            <> cBool (kind == VecLogic)
                            <> ", "
                            <> showT (max 1 w)
                            <> "U, _z_fret);"
                        )
                        <> emitWriteSlotMode plan mode retDest "_z_frslot"
                Nothing -> line "(void)_z_fret;"

emitTextioIntrinsicCall
    :: CStoragePlan -> CEmitMode -> TextioOp -> [MemIndex] -> MemIndex -> TB.Builder
emitTextioIntrinsicCall plan mode tio actuals retDest =
    emitPackedIntrinsic
        plan
        mode
        mempty
        actuals
        ( \pa nExpr ->
            "zeno_textio_call(sim, "
                <> showT opCode
                <> ", "
                <> cBool b1
                <> ", "
                <> cBool b2
                <> ", "
                <> pa
                <> ", "
                <> nExpr
                <> ")"
        )
        wbIdxs
        (if hasRet then Just retDest else Nothing)
    where
        n = length actuals
        (opCode, b1, b2, wbIdxs, hasRet) = case tio of
            TioReadLine -> (0 :: Int, False, False, [1], False)
            TioWriteLine -> (1, False, False, [1], False)
            TioRead s b -> (2, s, b, if n >= 3 then [0, 1, 2] else [0, 1], False)
            TioWrite s b -> (3, s, b, [0], False)
            TioHRead b -> (4, b, False, if n >= 3 then [0, 1, 2] else [0, 1], False)
            TioHWrite b -> (5, b, False, [0], False)
            TioORead b -> (6, b, False, if n >= 3 then [0, 1, 2] else [0, 1], False)
            TioOWrite b -> (7, b, False, [0], False)
            TioEndFile -> (8, False, False, [], True)
            TioFileOpen -> (9, False, False, if n >= 4 then [0, 1] else [0], False)
            TioFileClose -> (10, False, False, [0], False)
            TioFileState -> (11, False, False, [], True)
            TioFileMode -> (12, False, False, [], True)
            TioFilePosition -> (13, False, False, [], True)
            TioFileSize -> (14, False, False, [], True)
            TioFileCanSeek -> (15, False, False, [], True)
            TioFileSeek -> (16, False, False, [], False)
            TioFileRewind -> (17, False, False, [], False)
            TioFileTruncate -> (18, False, False, [], False)

emitEnvIntrinsicCall :: CStoragePlan -> CEmitMode -> EnvOp -> [MemIndex] -> MemIndex -> TB.Builder
emitEnvIntrinsicCall plan mode eop actuals retDest
    | EnvToString <- eop = case actuals of
        [a, d] ->
            line $
                "{ ZenoSlot _z_es = "
                    <> emitReadSlotMode plan mode a
                    <> "; ZenoSlot _z_ed = "
                    <> emitReadSlotMode plan mode d
                    <> "; int64_t _z_dig = (_z_ed.tag == ZENO_TAG_INT || _z_ed.tag == ZENO_TAG_ENUM) ? _z_ed.v.i : -1; "
                    <> "ZenoSlot _z_er = zeno_env_to_string(sim, &_z_es, _z_dig); "
                    <> emitInlineWriteVar plan mode retDest "_z_er"
                    <> " }"
        (a : _) ->
            line $
                "{ ZenoSlot _z_es = "
                    <> emitReadSlotMode plan mode a
                    <> "; ZenoSlot _z_er = zeno_env_to_string(sim, &_z_es, -1); "
                    <> emitInlineWriteVar plan mode retDest "_z_er"
                    <> " }"
        [] -> emitUnimplemented "IntrinEnv EnvToString arity"
    | otherwise =
        emitPackedIntrinsic
            plan
            mode
            mempty
            actuals
            ( \pa nExpr ->
                "zeno_env_call(sim, "
                    <> showT opCode
                    <> ", "
                    <> cBool flag
                    <> ", "
                    <> pa
                    <> ", "
                    <> nExpr
                    <> ", \"tb\", \"design.vhd\")"
            )
            wbIdxs
            (if hasRet then Just retDest else Nothing)
            <> emitStopReturn
    where
        emitStopReturn = case eop of
            EnvStop -> returnNow
            EnvFinish -> returnNow
            _ -> mempty
        returnNow = case mode of
            ModeCoroSub{} -> line "return false;"
            _ -> line "return;"
        n = length actuals
        (opCode, flag, wbIdxs, hasRet) = case eop of
            EnvStop -> (0 :: Int, False, [], False)
            EnvFinish -> (1, False, [], False)
            EnvResolutionLimit -> (2, False, [], True)
            EnvEpoch -> (3, False, [], True)
            EnvTimeToEpoch -> (4, False, [], True)
            EnvEpochToTime -> (5, False, [], True)
            EnvGetEnv isLine -> (6, isLine, [], True)
            EnvLocalTime -> (7, False, [], True)
            EnvGmTime -> (8, False, [], True)
            EnvGetCallPath -> (9, False, [], True)
            EnvIsAssertFailed -> (10, False, [], True)
            EnvGetAssertCount -> (11, False, [], True)
            EnvClearAssert -> (12, False, [], False)
            EnvSetAssertEnable -> (13, False, [], False)
            EnvGetAssertEnable -> (14, False, [], True)
            EnvSetAssertFormat -> (15, False, [2 | n >= 3], False)
            EnvGetAssertFormat -> (16, False, [], True)
            EnvSetReadSeverity -> (17, False, [], False)
            EnvGetReadSeverity -> (18, False, [], True)
            EnvToString -> (0, False, [], True)

emitReflectionIntrinsicCall
    :: CStoragePlan -> CEmitMode -> ReflectionOp -> [MemIndex] -> MemIndex -> TB.Builder
emitReflectionIntrinsicCall plan mode rop actuals retDest =
    emitPackedIntrinsic
        plan
        mode
        keyDecl
        actuals
        ( \pa nExpr ->
            "zeno_refl_call(sim, "
                <> showT opCode
                <> ", "
                <> keyPtr
                <> ", "
                <> keyLen
                <> ", "
                <> pa
                <> ", "
                <> nExpr
                <> ")"
        )
        []
        (Just retDest)
    where
        (opCode, mKeys) = case rop of
            ReflValueMirror -> (0 :: Int, Nothing)
            ReflGetSimpleName -> (1, Nothing)
            ReflGetValueString -> (2, Nothing)
            ReflGetSubtype -> (3, Nothing)
            ReflGetSubtypeMirror -> (4, Nothing)
            ReflToInteger -> (5, Nothing)
            ReflToEnumeration -> (6, Nothing)
            ReflToFloating -> (7, Nothing)
            ReflToPhysical -> (8, Nothing)
            ReflToArray -> (9, Nothing)
            ReflToRecord -> (10, Nothing)
            ReflToAccess -> (11, Nothing)
            ReflGetValueClass -> (12, Nothing)
            ReflGetImage -> (13, Nothing)
            ReflValueOf -> (14, Nothing)
            ReflValue -> (15, Nothing)
            ReflPos -> (16, Nothing)
            ReflImage -> (17, Nothing)
            ReflLength -> (18, Nothing)
            ReflElement -> (19, Nothing)
            ReflGet -> (20, Nothing)
            ReflFieldCount -> (21, Nothing)
            ReflFieldName -> (22, Nothing)
            ReflFieldValue -> (23, Nothing)
            ReflLeft -> (24, Nothing)
            ReflAscending -> (25, Nothing)
            ReflDimensions -> (26, Nothing)
            ReflElementName -> (27, Nothing)
            ReflSimpleName -> (28, Nothing)
            ReflSetSubtypeBounds -> (29, Nothing)
            ReflSetSubtype -> (30, Nothing)
            ReflPackRecord fs -> (31, Just fs)
            ReflSetValue -> (32, Nothing)
        (keyDecl, keyPtr, keyLen) = case mKeys of
            Just fs
                | not (null fs) ->
                    ( line $
                        "static const char *const _z_pk["
                            <> showT (length fs)
                            <> "] = {"
                            <> T.intercalate ", " ["\"" <> escapeCLiteral f <> "\"" | f <- fs]
                            <> "};"
                    , "_z_pk"
                    , showT (length fs) <> "U"
                    )
            _ -> (mempty, "NULL", "0U")

emitPureSubCall
    :: CStoragePlan -> CEmitMode -> CSubEntry -> MemIndex -> [MemIndex] -> MemIndex -> TB.Builder
emitPureSubCall plan mode entry !fBase actuals retDest =
    copyIn <> callStmt <> copyOuts <> copyRet
    where
        lsub = cseSub entry
        specs
            | not (null (lsubParamSpecs lsub)) = lsubParamSpecs lsub
            | otherwise =
                [ ParamSlotSpec idx (piMode p) PassByValue TyGeneric Nothing
                | (idx, p) <- zip [0 ..] (lsubParamInfos lsub)
                ]
        paramMeta = [(i, pssLocalOffset spec, pssMode spec) | (i, spec) <- zip [0 ..] specs]

        copyRegDirect sMode sReg dMode dReg =
            case (classifyRegRef sMode sReg, classifyRegRef dMode dReg) of
                (RegGlobal sg, RegGlobal dg)
                    | Just (CRegLoc sb si _) <- regLocAt plan sg
                    , Just (CRegLoc db di _) <- regLocAt plan dg
                    , sb == db ->
                        case (vecBankInfo sb, vecArrayBankInfo sb) of
                            (Just (isLog, w), _) ->
                                let k = if isLog then VecLogic else VecBit
                                 in vecCopy di si (vecWordCount k w)
                            (_, Just (isLog, n, ew)) ->
                                let k = if isLog then VecLogic else VecBit
                                    sOff =
                                        maybe
                                            0
                                            vaiWordOff
                                            (IM.lookup sg (vlVecArrays (cspVecLayout plan)))
                                    dOff =
                                        maybe
                                            0
                                            vaiWordOff
                                            (IM.lookup dg (vlVecArrays (cspVecLayout plan)))
                                 in vecCopy dOff sOff (n * vecWordCount k ew)
                            _ ->
                                emitWriteSlotMode plan dMode dReg (emitReadSlotMode plan sMode sReg)
                _ -> emitWriteSlotMode plan dMode dReg (emitReadSlotMode plan sMode sReg)
        vecCopy dOff sOff nw =
            line
                ( "zeno_vec_copy(sim->g_vec + "
                    <> showT dOff
                    <> "U, sim->g_vec + "
                    <> showT sOff
                    <> "U, "
                    <> showT nw
                    <> "U);"
                )

        copyIn =
            mconcat
                [ copyRegDirect mode a ModePureSub (fBase + off)
                | (i, off, _) <- paramMeta
                , Just a <- [actuals !!? i]
                ]
        callStmt = line $ "sub_pure_" <> showT (cseIndex entry) <> "(sim);"
        copyOuts =
            mconcat
                [ copyRegDirect ModePureSub (fBase + off) mode a
                | (i, off, md) <- paramMeta
                , md == ParamOut || md == ParamInOut
                , Just a <- [actuals !!? i]
                ]
        retIdx = lsubReturnIdx lsub
        retCnt = max 1 (lsubReturnCount lsub)
        copyRet
            | retIdx == 0 = mempty
            | otherwise =
                let srcBase = fBase + abs retIdx - 1
                    step rOff =
                        let dReg = if retDest < 0 then retDest - rOff else retDest + rOff
                         in copyRegDirect ModePureSub (srcBase + rOff) mode dReg
                 in mconcat (map step [0 .. retCnt - 1])

(!!?) :: [a] -> Int -> Maybe a
xs !!? i
    | i < 0 = Nothing
    | x : _ <- drop i xs = Just x
    | otherwise = Nothing

math1Id :: MathOp1 -> Int
math1Id = \case
    MathSin -> 0
    MathCos -> 1
    MathTan -> 2
    MathAsin -> 3
    MathAcos -> 4
    MathAtan -> 5
    MathSinh -> 6
    MathCosh -> 7
    MathTanh -> 8
    MathAsinh -> 9
    MathAcosh -> 10
    MathAtanh -> 11
    MathExp -> 12
    MathLog -> 13
    MathLog10 -> 14
    MathLog2 -> 15
    MathSqrt -> 16
    MathCbrt -> 17
    MathCeil -> 18
    MathFloor -> 19
    MathRound -> 20
    MathTrunc -> 21
    MathSign -> 22

vectorOpSpec :: VectorOp -> (Int, Bool, Bool)
vectorOpSpec = \case
    VecToInteger s -> (0, s, False)
    VecToUnsigned b -> (1, False, b)
    VecToSigned b -> (2, True, b)
    VecResize s b -> (22, s, b)
    VecAdd s b -> (3, s, b)
    VecSub s b -> (4, s, b)
    VecMul s b True -> (5, s, b)
    VecMul s b False -> (19, s, b)
    VecDiv s b -> (6, s, b)
    VecRem s b -> (7, s, b)
    VecMod s b -> (8, s, b)
    VecEq s -> (9, s, False)
    VecNeq s -> (10, s, False)
    VecLt s -> (11, s, False)
    VecLte s -> (12, s, False)
    VecGt s -> (13, s, False)
    VecGte s -> (14, s, False)
    VecShiftLeft s b -> (15, s, b)
    VecShiftRight s b -> (16, s, b)
    VecRotLeft s b -> (17, s, b)
    VecRotRight s b -> (18, s, b)
    VecIsX -> (20, False, False)
    VecToHString -> (21, False, False)

fixedOpSpec :: FixedOp -> (Int, Bool)
fixedOpSpec = \case
    FixedAdd _ s -> (0, s)
    FixedSub _ s -> (1, s)
    FixedMul _ s -> (2, s)
    FixedDiv _ s -> (3, s)
    FixedRem _ s -> (4, s)
    FixedMod _ s -> (5, s)
    FixedEq _ s -> (6, s)
    FixedNeq _ s -> (7, s)
    FixedLt _ s -> (8, s)
    FixedLte _ s -> (9, s)
    FixedGt _ s -> (10, s)
    FixedGte _ s -> (11, s)
    FixedAbs _ s -> (12, s)
    FixedResize _ s -> (13, s)
    FixedToReal _ s -> (14, s)
    FixedToInteger _ s -> (15, s)
    FixedToUnsigned _ s -> (16, s)
    FixedToSigned _ s -> (17, s)
    FixedToUFixed _ -> (18, False)
    FixedToSFixed _ -> (19, True)
    FixedToString _ s -> (20, s)
    FixedToHString _ s -> (21, s)
    FixedToOString _ s -> (22, s)
    FixedAddCarry _ s -> (23, s)
    FixedMac _ s -> (24, s)
    FixedFindLeftmost _ s -> (25, s)
    FixedFindRightmost _ s -> (26, s)
    FixedToSlv -> (27, False)
    FixedToSuv -> (28, False)
    FixedUFixedHigh -> (29, False)
    FixedUFixedLow -> (30, False)
    FixedSFixedHigh -> (31, True)
    FixedSFixedLow -> (32, True)
    FixedGeneric _ _ -> (27, False)

emitDiagCall
    :: CStoragePlan -> CEmitMode -> T.Text -> Either T.Text MemIndex -> Int -> T.Text -> T.Text
emitDiagCall _ _ allowPassed (Left txt) sev pidxLit =
    "zeno_emit_diagnostic(sim, "
        <> allowPassed
        <> ", false, \""
        <> escapeCLiteral txt
        <> "\", -1, "
        <> showT sev
        <> ", "
        <> pidxLit
        <> ");"
emitDiagCall plan mode allowPassed (Right msgReg) sev pidxLit =
    "{ ZenoSlot _z_ds = "
        <> emitReadSlotMode plan mode msgReg
        <> "; zeno_emit_diagnostic_slot(sim, "
        <> allowPassed
        <> ", true, \"\", _z_ds, "
        <> showT sev
        <> ", "
        <> pidxLit
        <> "); }"

emitLoadBlob
    :: CStoragePlan
    -> CConstPool
    -> CEmitMode
    -> Int
    -> BS.ByteString
    -> T.Text
    -> MemIndex
    -> TB.Builder
emitLoadBlob plan pool mode subTag bs tagName rd = case Map.lookup (subTag, bs) (ccpMap pool) of
    Just bid ->
        emitWriteStaticSlotMode
            plan
            mode
            rd
            ("zeno_mk_gc(" <> tagName <> ", (ZenoGC *)g_const_blob_objs[" <> showT bid <> "])")
    Nothing -> emitUnimplemented "Missing interned const blob"

emitUnimplemented :: String -> TB.Builder
emitUnimplemented msg =
    line $
        "fprintf(stderr, \"Zeno C backend unsupported: "
            <> escapeCLiteral (T.pack msg)
            <> "\\n\"); exit(2);"

emitBinOp
    :: CStoragePlan -> CEmitMode -> BinOpKind -> MemIndex -> MemIndex -> MemIndex -> TB.Builder
emitBinOp plan mode op s1 s2 rd = case op of
    OpAddInt -> wI64 TyInt $ rI s1 <> " + " <> rI s2
    OpSubInt -> wI64 TyInt $ rI s1 <> " - " <> rI s2
    OpMulInt -> wI64 TyInt $ rI s1 <> " * " <> rI s2
    OpDivInt -> wI64 TyInt $ "zeno_div_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpModInt -> wI64 TyInt $ "zeno_mod_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpRemInt -> wI64 TyInt $ "zeno_rem_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpPowInt -> wI64 TyInt $ "zeno_pow_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpAddReal -> wF64 $ rF s1 <> " + " <> rF s2
    OpSubReal -> wF64 $ rF s1 <> " - " <> rF s2
    OpMulReal -> wF64 $ rF s1 <> " * " <> rF s2
    OpDivReal -> wF64 $ "zeno_div_f64(" <> rF s1 <> ", " <> rF s2 <> ")"
    OpModReal -> wF64 $ "zeno_mod_f64(" <> rF s1 <> ", " <> rF s2 <> ")"
    OpPowReal -> wF64 $ "pow(" <> rF s1 <> ", " <> rF s2 <> ")"
    OpPowRealInt -> wF64 $ "pow(" <> rF s1 <> ", (double)(" <> rI s2 <> "))"
    OpAddTime -> wI64 TyTime $ rI s1 <> " + " <> rI s2
    OpSubTime -> wI64 TyTime $ rI s1 <> " - " <> rI s2
    OpMulTimeInt -> wI64 TyTime $ rI s1 <> " * " <> rI s2
    OpMulIntTime -> wI64 TyTime $ rI s1 <> " * " <> rI s2
    OpMulTimeReal -> wI64 TyTime $ "(int64_t)llrint((double)(" <> rI s1 <> ") * (" <> rF s2 <> "))"
    OpMulRealTime -> wI64 TyTime $ "(int64_t)llrint((" <> rF s1 <> ") * (double)(" <> rI s2 <> "))"
    OpDivTimeInt -> wI64 TyTime $ "zeno_div_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpDivTimeReal -> wI64 TyTime $ "(int64_t)llrint((double)(" <> rI s1 <> ") / (" <> rF s2 <> "))"
    OpDivTime -> wI64 TyInt $ "zeno_div_i64(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpAndBool -> wI64 TyBool $ "((" <> rI s1 <> " != 0) && (" <> rI s2 <> " != 0)) ? 1 : 0"
    OpOrBool -> wI64 TyBool $ "((" <> rI s1 <> " != 0) || (" <> rI s2 <> " != 0)) ? 1 : 0"
    OpXorBool -> wI64 TyBool $ "((" <> rI s1 <> " != 0) != (" <> rI s2 <> " != 0)) ? 1 : 0"
    OpAndBit -> wI64 TyBit $ "((" <> rI s1 <> " == 1) && (" <> rI s2 <> " == 1)) ? 1 : 0"
    OpOrBit -> wI64 TyBit $ "((" <> rI s1 <> " == 1) || (" <> rI s2 <> " == 1)) ? 1 : 0"
    OpXorBit ->
        if s1 == s2
            then wI64 TyBit "0"
            else wI64 TyBit $ "((" <> rI s1 <> ") != (" <> rI s2 <> ")) ? 1 : 0"
    OpAndLogic -> wI64 TyLogic $ "(int64_t)zeno_enum_and(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpOrLogic -> wI64 TyLogic $ "(int64_t)zeno_enum_or(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpXorLogic -> wI64 TyLogic $ "(int64_t)zeno_enum_xor(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpAndBitVec -> vecCall "zeno_vec_bit_bin" "0"
    OpOrBitVec -> vecCall "zeno_vec_bit_bin" "1"
    OpXorBitVec -> vecCall "zeno_vec_bit_bin" "2"
    OpAndLogicVec -> vecCall "zeno_vec_logic_bin" "0"
    OpOrLogicVec -> vecCall "zeno_vec_logic_bin" "1"
    OpXorLogicVec -> vecCall "zeno_vec_logic_bin" "2"
    _ | Just sc <- shiftCode op -> vecCall "zeno_vec_shift" sc
    OpConcatLogicVec -> concatCall "zeno_concat_logic_vec"
    OpConcatBitVec -> concatCall "zeno_concat_bit_vec"
    OpConcatString -> concatCall "zeno_concat_generic"
    OpConcat -> concatCall "zeno_concat_generic"
    _ | Just (sym, sameRes) <- intCmpOp op -> cmpI sym sameRes
    OpEqReal -> cmpF "=="
    OpNeqReal -> cmpF "!="
    OpLtReal -> cmpF "<"
    OpLteReal -> cmpF "<="
    OpGtReal -> cmpF ">"
    OpGteReal -> cmpF ">="
    OpEqBool ->
        if s1 == s2
            then wI64 TyBool "1"
            else wBool $ "((" <> rI s1 <> ") != 0) == ((" <> rI s2 <> ") != 0)"
    OpNeqBool ->
        if s1 == s2
            then wI64 TyBool "0"
            else wBool $ "((" <> rI s1 <> ") != 0) != ((" <> rI s2 <> ") != 0)"
    _
        | op `elem` [OpEq, OpNeq] ->
            let staticIdx = \case
                    RegGlobal g -> Just g
                    RegStack g -> Just g
                    _ -> Nothing
             in case (staticIdx (classifyRegRef mode s1), staticIdx (classifyRegRef mode s2)) of
                    (Just g1, Just g2) -> case (regLocAt plan g1, regLocAt plan g2) of
                        (Just (CRegLoc BankF64 _ _), Just (CRegLoc BankF64 _ _)) ->
                            cmpF (if op == OpEq then "==" else "!=")
                        (Just (CRegLoc b1 _ t1), Just (CRegLoc b2 _ t2))
                            | b1 == b2
                            , t1 == t2
                            , b1 `elem` [BankI64, BankI32, BankU8] ->
                                if t1 == TyBool
                                    then
                                        let eqSym = if op == OpEq then "==" else "!="
                                         in wBool $
                                                "(("
                                                    <> rI s1
                                                    <> ") != 0) "
                                                    <> eqSym
                                                    <> " (("
                                                    <> rI s2
                                                    <> ") != 0)"
                                    else cmpI (if op == OpEq then "==" else "!=") (op == OpEq)
                        _ -> eqSlot (op == OpNeq)
                    _ -> eqSlot (op == OpNeq)
    _ | op `elem` [OpEqBitVec, OpEqLogicVec, OpEqString] -> eqSlot False
    _ | op `elem` [OpNeqBitVec, OpNeqLogicVec, OpNeqString] -> eqSlot True
    _ | Just kc <- dynCmpCode op -> dynCmp kc
    OpMatchEqBit ->
        if s1 == s2
            then wI64 TyBit "1"
            else wI64 TyBit $ "((" <> rI s1 <> ") == (" <> rI s2 <> ")) ? 1 : 0"
    OpMatchNeqBit ->
        if s1 == s2
            then wI64 TyBit "0"
            else wI64 TyBit $ "((" <> rI s1 <> ") != (" <> rI s2 <> ")) ? 1 : 0"
    OpMatchEqLogic ->
        wI64 TyLogic $ "(int64_t)zeno_match_eq_logic(" <> rI s1 <> ", " <> rI s2 <> ")"
    OpMatchNeqLogic ->
        wI64 TyLogic $ "(int64_t)zeno_match_neq_logic(" <> rI s1 <> ", " <> rI s2 <> ")"
    _
        | op `elem` [OpMatchEq, OpMatchEqBitVec, OpMatchEqLogicVec] ->
            slotPairCall "zeno_eval_match_eq"
    _
        | op `elem` [OpMatchNeq, OpMatchNeqBitVec, OpMatchNeqLogicVec] ->
            slotPairCall "zeno_eval_match_neq"
    _ | Just kc <- matchRelCode op -> matchRel kc
    OpAdd -> dynCall "zeno_dyn_add"
    OpSub -> dynCall "zeno_dyn_sub"
    OpMul -> dynCall "zeno_dyn_mul"
    OpDiv -> dynCall "zeno_dyn_div"
    OpMod -> dynCall "zeno_dyn_mod"
    OpRem -> dynCall "zeno_dyn_rem"
    OpPow -> dynCall "zeno_dyn_pow"
    OpAnd -> dynLogic "0"
    OpOr -> dynLogic "1"
    OpXor -> dynLogic "2"
    where
        rS = emitReadSlotMode plan mode
        rI = emitReadI64 plan mode
        rF = emitReadF64 plan mode
        wI64 = emitWriteI64 plan mode rd
        wF64 = emitWriteF64 plan mode rd
        wBool condExpr = wI64 TyBool ("(" <> condExpr <> ") ? 1 : 0")

        shiftCode = \case
            OpSll -> Just "0"
            OpSllLogicVec -> Just "0"
            OpSllBitVec -> Just "0"
            OpSrl -> Just "1"
            OpSrlLogicVec -> Just "1"
            OpSrlBitVec -> Just "1"
            OpSla -> Just "2"
            OpSlaLogicVec -> Just "2"
            OpSlaBitVec -> Just "2"
            OpSra -> Just "3"
            OpSraLogicVec -> Just "3"
            OpSraBitVec -> Just "3"
            OpRol -> Just "4"
            OpRolLogicVec -> Just "4"
            OpRolBitVec -> Just "4"
            OpRor -> Just "5"
            OpRorLogicVec -> Just "5"
            OpRorBitVec -> Just "5"
            _ -> Nothing

        intCmpOp = \case
            o | o `elem` [OpEqInt, OpEqTime, OpEqBit, OpEqLogic] -> Just ("==", True)
            o | o `elem` [OpNeqInt, OpNeqTime, OpNeqBit, OpNeqLogic] -> Just ("!=", False)
            o | o `elem` [OpLtInt, OpLtTime, OpLtBit, OpLtLogic] -> Just ("<", False)
            o | o `elem` [OpLteInt, OpLteTime, OpLteBit, OpLteLogic] -> Just ("<=", True)
            o | o `elem` [OpGtInt, OpGtTime, OpGtBit, OpGtLogic] -> Just (">", False)
            o | o `elem` [OpGteInt, OpGteTime, OpGteBit, OpGteLogic] -> Just (">=", True)
            _ -> Nothing

        dynCmpCode = \case
            o | o `elem` [OpLtBitVec, OpLtLogicVec, OpLtString, OpLt] -> Just "0"
            o | o `elem` [OpLteBitVec, OpLteLogicVec, OpLteString, OpLte] -> Just "1"
            o | o `elem` [OpGtBitVec, OpGtLogicVec, OpGtString, OpGt] -> Just "2"
            o | o `elem` [OpGteBitVec, OpGteLogicVec, OpGteString, OpGte] -> Just "3"
            _ -> Nothing

        matchRelCode = \case
            o | o `elem` [OpMatchLt, OpMatchLtLogic, OpMatchLtLogicVec] -> Just "0"
            o | o `elem` [OpMatchLte, OpMatchLteLogic, OpMatchLteLogicVec] -> Just "1"
            o | o `elem` [OpMatchGt, OpMatchGtLogic, OpMatchGtLogicVec] -> Just "2"
            o | o `elem` [OpMatchGte, OpMatchGteLogic, OpMatchGteLogicVec] -> Just "3"
            _ -> Nothing

        cmpI sym sameRes
            | s1 == s2 = wI64 TyBool (if sameRes then "1" else "0")
            | otherwise = wBool $ "(" <> rI s1 <> ") " <> sym <> " (" <> rI s2 <> ")"
        cmpF sym
            | s1 == s2 = wBool $ "(" <> rF s1 <> ") " <> sym <> " ((" <> rF s2 <> ") + 0.0)"
            | otherwise = wBool $ "(" <> rF s1 <> ") " <> sym <> " (" <> rF s2 <> ")"
        eqSlot neg =
            wI64 TyBool $ "zeno_dyn_eq_bool(" <> cBool neg <> ", " <> rS s1 <> ", " <> rS s2 <> ")"
        dynCall fn = emitWriteSlotMode plan mode rd $ fn <> "(" <> rS s1 <> ", " <> rS s2 <> ")"
        dynLogic k =
            emitWriteSlotMode plan mode rd $
                "zeno_dyn_logic(sim, " <> k <> ", " <> rS s1 <> ", " <> rS s2 <> ")"
        dynCmp k =
            emitWriteSlotMode plan mode rd $
                "zeno_dyn_cmp(" <> k <> ", " <> rS s1 <> ", " <> rS s2 <> ")"

        slotPair fn kArg =
            line $
                "{ ZenoSlot _z_a = "
                    <> rS s1
                    <> "; ZenoSlot _z_b = "
                    <> rS s2
                    <> "; ZenoSlot _z_r = "
                    <> fn
                    <> "("
                    <> kArg
                    <> "&_z_a, &_z_b); "
                    <> emitInlineWriteVar plan mode rd "_z_r"
                    <> " }"
        vecCall fn k = slotPair fn ("sim, " <> k <> ", ")
        concatCall fn = slotPair fn "sim, "
        slotPairCall fn = slotPair fn "sim, "
        matchRel k = slotPair "zeno_eval_match_rel" (k <> ", ")

emitUnOp :: CStoragePlan -> CEmitMode -> UnOpKind -> MemIndex -> MemIndex -> TB.Builder
emitUnOp plan mode op s rd = case op of
    OpAbsInt -> wI64 TyInt $ "zeno_abs_i64(" <> rI s <> ")"
    OpAbsTime -> wI64 TyTime $ "zeno_abs_i64(" <> rI s <> ")"
    OpAbsReal -> wF64 $ "fabs(" <> rF s <> ")"
    OpNegInt -> wI64 TyInt $ "-(" <> rI s <> ")"
    OpNegTime -> wI64 TyTime $ "-(" <> rI s <> ")"
    OpNegReal -> wF64 $ "-(" <> rF s <> ")"
    OpNotBool -> wI64 TyBool $ "(" <> rI s <> " != 0) ? 0 : 1"
    OpNotBit -> wI64 TyBit $ "(" <> rI s <> " == 1) ? 0 : 1"
    OpNotLogic -> wI64 TyLogic $ "(int64_t)zeno_enum_not(" <> rI s <> ")"
    OpNotBitVec -> slotUnary "zeno_vec_bit_not"
    OpNotLogicVec -> slotUnary "zeno_vec_logic_not"
    OpConditionBit -> wI64 TyBool $ "(" <> rI s <> " == 1) ? 1 : 0"
    OpConditionLogic -> wI64 TyBool $ "((" <> rI s <> " == 3) || (" <> rI s <> " == 7)) ? 1 : 0"
    OpReduceAndBitVec -> redCall "0" (Just False)
    OpReduceOrBitVec -> redCall "1" (Just False)
    OpReduceXorBitVec -> redCall "2" (Just False)
    OpReduceAndLogicVec -> redCall "0" (Just True)
    OpReduceOrLogicVec -> redCall "1" (Just True)
    OpReduceXorLogicVec -> redCall "2" (Just True)
    OpReduceAnd -> redCall "0" Nothing
    OpReduceOr -> redCall "1" Nothing
    OpReduceXor -> redCall "2" Nothing
    OpAbs -> emitWriteSlotMode plan mode rd $ "zeno_dyn_abs(" <> rS s <> ")"
    OpNeg -> emitWriteSlotMode plan mode rd $ "zeno_dyn_neg(" <> rS s <> ")"
    OpNot ->
        line $
            "{ ZenoSlot _z_uv = "
                <> rS s
                <> "; ZenoSlot _z_ur = zeno_dyn_not(sim, _z_uv); "
                <> emitInlineWriteVar plan mode rd "_z_ur"
                <> " }"
    OpCondition -> wI64 TyBool $ emitCondMode plan mode s <> " ? 1 : 0"
    where
        rS = emitReadSlotMode plan mode
        rI = emitReadI64 plan mode
        rF = emitReadF64 plan mode
        wI64 = emitWriteI64 plan mode rd
        wF64 = emitWriteF64 plan mode rd
        slotUnary fn =
            line $
                "{ ZenoSlot _z_ua = "
                    <> rS s
                    <> "; ZenoSlot _z_ur = "
                    <> fn
                    <> "(sim, &_z_ua); "
                    <> emitInlineWriteVar plan mode rd "_z_ur"
                    <> " }"
        redCall k mIsLogic =
            let (bindLog, logExpr) = case mIsLogic of
                    Nothing -> ("bool _z_l = (_z_ua.tag != ZENO_TAG_BIT_VECTOR); ", "_z_l")
                    Just isL -> ("", cBool isL)
             in line $
                    "{ ZenoSlot _z_ua = "
                        <> rS s
                        <> "; "
                        <> bindLog
                        <> "ZenoSlot _z_ur = zeno_vec_reduce("
                        <> k
                        <> ", "
                        <> logExpr
                        <> ", &_z_ua); "
                        <> emitInlineWriteVar plan mode rd "_z_ur"
                        <> " }"
