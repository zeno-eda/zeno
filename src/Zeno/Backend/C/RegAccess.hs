{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.RegAccess
-- Description : Mode-aware C99 storage reads, writes, and register classification
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Classifies register operands across global banks, coroutine frame slots, and
-- pass-by-signal-ref parameters, and generates C99 expressions/statements to
-- read and write scalars, booleans, and boxed/unboxed 'ZenoSlot' values.
module Zeno.Backend.C.RegAccess
    ( CEmitMode (..)
    , RegRef (..)
    , classifyRegRef
    , regLocAt
    , sigIdxExpr
    , stackLocalName
    , bankScalarLValue
    , cTagConst
    , emitReadSlotExpr
    , emitReadSlotMode
    , emitCondExpr
    , emitCondMode
    , emitReadI64
    , emitReadF64
    , emitWriteI64
    , emitWriteF64
    , emitWriteSlotMode
    , emitWriteStaticSlotMode
    , withSlotPtrMode
    , emitInlineWriteVar
    , emitInlineWriteI64Var
    , emitInlineWriteF64Var
    , line
    , cBool
    , curPidExpr
    , curPidxExpr
    , vecBankInfo
    , vecArrayBankInfo
    )
where

-- Standard Library
import Data.Array (bounds, (!))
import qualified Data.IntSet as IS
import qualified Data.Text as T
import qualified Data.Text.Lazy.Builder as TB

-- Zeno Modules
import Zeno.Backend.C.Types
    ( CRegBank (..)
    , CRegLoc (..)
    , CStoragePlan (..)
    , showT
    )
import Zeno.Elaboration.IR (MemIndex, ProcessID, TypeTag (..))

-- | Execution context in which an instruction is emitted.
data CEmitMode
    = -- | Sequential process carrying original 'ProcessID', dense table index, and stack locals.
      ModeProcess !ProcessID !Int !IS.IntSet
    | -- | Combinational DAG node carrying owner 'ProcessID', multi-driver set, and stack locals.
      ModeCombNode !ProcessID !IS.IntSet !IS.IntSet
    | -- | Pure non-recursive subprogram operating on static remapped global storage.
      ModePureSub
    | -- | Coroutine subprogram carrying zero-based offsets of 'PassBySignalRef' params.
      ModeCoroSub !IS.IntSet
    deriving (Show, Eq)

-- | Classified storage class of an IR 'MemIndex' operand in a given 'CEmitMode'.
data RegRef
    = -- | Static global register index into 'CStoragePlan'.
      RegGlobal !MemIndex
    | -- | Function-local C stack variable (@_zl_<r>@).
      RegStack !MemIndex
    | -- | Coroutine frame local value slot (@frame->dyn_slots[off]@).
      RegLocal !Int
    | -- | Coroutine frame by-reference signal index slot.
      RegSigParam !Int
    deriving (Show, Eq)

-- | Stack-promoted register set active in the current emission context.
modeStackLocals :: CEmitMode -> IS.IntSet
modeStackLocals = \case
    ModeProcess _ _ locs -> locs
    ModeCombNode _ _ locs -> locs
    _ -> IS.empty

-- | C99 identifier for a stack-promoted local register.
stackLocalName :: MemIndex -> T.Text
stackLocalName r = "_zl_" <> showT r

-- | C99 lvalue for a static scalar bank location (global array slot or C stack local).
bankScalarLValue :: Bool -> CRegBank -> Int -> MemIndex -> T.Text
bankScalarLValue True _ _ r = stackLocalName r
bankScalarLValue False bank idx _ = case bank of
    BankI64 -> "sim->g_i64[" <> showT idx <> "]"
    BankF64 -> "sim->g_f64[" <> showT idx <> "]"
    BankU8 -> "sim->g_u8[" <> showT idx <> "]"
    BankI32 -> "sim->g_i32[" <> showT idx <> "]"
    _ -> "sim->g_slots[" <> showT idx <> "]"

-- | Classify a 'MemIndex' as global, stack-local, coroutine-local, or signal-ref parameter.
classifyRegRef :: CEmitMode -> MemIndex -> RegRef
classifyRegRef mode r
    | r >= 0 =
        if IS.member r (modeStackLocals mode)
            then RegStack r
            else RegGlobal r
    | ModeCoroSub sigSet <- mode =
        let off = abs r - 1
         in if IS.member off sigSet then RegSigParam off else RegLocal off
    | otherwise = RegGlobal r

-- | Total lookup of a static register location in 'CStoragePlan'.
regLocAt :: CStoragePlan -> MemIndex -> Maybe CRegLoc
regLocAt plan r
    | r >= lo && r <= hi = Just (arr ! r)
    | otherwise = Nothing
    where
        arr = cspLocations plan
        (lo, hi) = bounds arr

-- | Extract @(isLogic, width)@ if a 'CRegBank' is an unboxed single vector.
vecBankInfo :: CRegBank -> Maybe (Bool, Int)
vecBankInfo = \case
    BankVecBit w -> Just (False, w)
    BankVecLogic w -> Just (True, w)
    _ -> Nothing

-- | Extract @(isLogic, arrLen, elemWidth)@ if a 'CRegBank' is an unboxed vector array.
vecArrayBankInfo :: CRegBank -> Maybe (Bool, Int, Int)
vecArrayBankInfo = \case
    BankVecArrayBit n ew -> Just (False, n, ew)
    BankVecArrayLogic n ew -> Just (True, n, ew)
    _ -> Nothing

-- | C expression yielding the runtime signal ID for a signal operand.
sigIdxExpr :: CEmitMode -> MemIndex -> T.Text
sigIdxExpr mode r = case classifyRegRef mode r of
    RegSigParam off -> "(int32_t)frame->dyn_slots[" <> showT off <> "].v.i"
    RegLocal off -> "(int32_t)frame->dyn_slots[" <> showT off <> "].v.i"
    RegStack g -> showT g
    RegGlobal g -> showT g

-- | C99 enum constant name for a 'TypeTag'.
cTagConst :: TypeTag -> T.Text
cTagConst = \case
    TyInt -> "ZENO_TAG_INT"
    TyBool -> "ZENO_TAG_BOOL"
    TyReal -> "ZENO_TAG_REAL"
    TyEnum -> "ZENO_TAG_ENUM"
    TyTime -> "ZENO_TAG_TIME"
    TyString -> "ZENO_TAG_STRING"
    TyArray -> "ZENO_TAG_ARRAY"
    TyRecord -> "ZENO_TAG_RECORD"
    TyBit -> "ZENO_TAG_BIT"
    TyLogic -> "ZENO_TAG_LOGIC"
    TyBitVector -> "ZENO_TAG_BIT_VECTOR"
    TyLogicVector -> "ZENO_TAG_LOGIC_VECTOR"
    _ -> "ZENO_TAG_NULL"

-- | Format an indented C99 statement line inside a function body.
line :: T.Text -> TB.Builder
line t = TB.fromText ("        " <> t <> "\n")

-- | Render a Haskell 'Bool' as C99 @true@ / @false@.
cBool :: Bool -> T.Text
cBool b = if b then "true" else "false"

-- | C expression yielding the current VHDL 'ProcessID'.
curPidExpr :: CEmitMode -> T.Text
curPidExpr = \case
    ModeProcess pid _ _ -> showT pid
    ModeCombNode pid _ _ -> showT pid
    ModePureSub -> "-1"
    ModeCoroSub _ -> "g_proc_pids[pidx]"

-- | C expression yielding the dense runtime process index (or @UINT32_MAX@).
curPidxExpr :: CEmitMode -> T.Text
curPidxExpr = \case
    ModeProcess _ pidx _ -> showT pidx
    ModeCombNode{} -> "UINT32_MAX"
    ModePureSub -> "UINT32_MAX"
    ModeCoroSub _ -> "pidx"

-- | C expression yielding a 'ZenoSlot' value for a static global register @r@.
emitReadSlotExpr :: CStoragePlan -> MemIndex -> T.Text
emitReadSlotExpr = emitReadSlotStatic False

emitReadSlotStatic :: Bool -> CStoragePlan -> MemIndex -> T.Text
emitReadSlotStatic isStack plan r = case regLocAt plan r of
    Just (CRegLoc BankI64 idx tt) ->
        "zeno_mk_i64(" <> cTagConst tt <> ", " <> bankScalarLValue isStack BankI64 idx r <> ")"
    Just (CRegLoc BankF64 idx _) ->
        "zeno_mk_f64(" <> bankScalarLValue isStack BankF64 idx r <> ")"
    Just (CRegLoc BankU8 idx tt) ->
        "zeno_mk_i64("
            <> cTagConst tt
            <> ", (int64_t)"
            <> bankScalarLValue isStack BankU8 idx r
            <> ")"
    Just (CRegLoc BankI32 idx tt) ->
        "zeno_mk_i64("
            <> cTagConst tt
            <> ", (int64_t)"
            <> bankScalarLValue isStack BankI32 idx r
            <> ")"
    Just (CRegLoc BankSlot idx _) ->
        "sim->g_slots[" <> showT idx <> "]"
    Just (CRegLoc b idx _)
        | Just (isLog, w) <- vecBankInfo b ->
            "zeno_vec_box(sim, sim->g_vec + "
                <> showT idx
                <> "U, "
                <> cBool isLog
                <> ", "
                <> showT w
                <> "U)"
    Just (CRegLoc b idx _)
        | Just _ <- vecArrayBankInfo b ->
            "zeno_vec_array_box(sim, " <> showT idx <> "U)"
    _ -> "zeno_mk_i64(ZENO_TAG_NULL, 0)"

-- | Mode-aware C expression yielding a 'ZenoSlot' for @r@.
emitReadSlotMode :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text
emitReadSlotMode plan mode r = case classifyRegRef mode r of
    RegGlobal g -> emitReadSlotStatic False plan g
    RegStack g -> emitReadSlotStatic True plan g
    RegLocal off -> "frame->dyn_slots[" <> showT off <> "]"
    RegSigParam off ->
        "zeno_read_slot(sim, (int32_t)frame->dyn_slots[" <> showT off <> "].v.i)"

-- | Fast boolean C condition expression for static register @r@.
emitCondExpr :: CStoragePlan -> MemIndex -> T.Text
emitCondExpr = emitCondStatic False

emitCondStatic :: Bool -> CStoragePlan -> MemIndex -> T.Text
emitCondStatic isStack plan r = case regLocAt plan r of
    Just (CRegLoc BankI64 idx _) -> "(" <> bankScalarLValue isStack BankI64 idx r <> " != 0)"
    Just (CRegLoc BankU8 idx TyBool) -> "(" <> bankScalarLValue isStack BankU8 idx r <> " != 0)"
    Just (CRegLoc BankU8 idx TyBit) -> "(" <> bankScalarLValue isStack BankU8 idx r <> " == 1)"
    Just (CRegLoc BankU8 idx TyLogic) ->
        let v = bankScalarLValue isStack BankU8 idx r
         in "(" <> v <> " == 3 || " <> v <> " == 7)"
    Just (CRegLoc BankU8 idx TyEnum) ->
        let v = bankScalarLValue isStack BankU8 idx r
         in "(" <> v <> " == 1 || " <> v <> " == 3 || " <> v <> " == 7)"
    Just (CRegLoc BankI32 idx TyEnum) ->
        let v = bankScalarLValue isStack BankI32 idx r
         in "(" <> v <> " == 1 || " <> v <> " == 3 || " <> v <> " == 7)"
    _ -> "zeno_cond_true_reg(sim, " <> showT r <> ")"

-- | Mode-aware boolean condition expression for @TermBranch@ / @Assert@.
emitCondMode :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text
emitCondMode plan mode r = case classifyRegRef mode r of
    RegGlobal g -> emitCondStatic False plan g
    RegStack g -> emitCondStatic True plan g
    RegLocal off -> "zeno_cond_true(&frame->dyn_slots[" <> showT off <> "])"
    RegSigParam off ->
        "zeno_cond_true_reg(sim, (int32_t)frame->dyn_slots[" <> showT off <> "].v.i)"

-- | Mode-aware C expression reading an @int64_t@ scalar from @r@.
emitReadI64 :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text
emitReadI64 plan mode r = case classifyRegRef mode r of
    RegGlobal g -> readStaticI64 False g
    RegStack g -> readStaticI64 True g
    RegLocal off -> "frame->dyn_slots[" <> showT off <> "].v.i"
    RegSigParam off ->
        "zeno_read_slot(sim, (int32_t)frame->dyn_slots[" <> showT off <> "].v.i).v.i"
    where
        readStaticI64 isStack g = case regLocAt plan g of
            Just (CRegLoc BankI64 idx _) -> bankScalarLValue isStack BankI64 idx g
            Just (CRegLoc BankU8 idx _) -> "(int64_t)" <> bankScalarLValue isStack BankU8 idx g
            Just (CRegLoc BankI32 idx _) -> "(int64_t)" <> bankScalarLValue isStack BankI32 idx g
            Just (CRegLoc BankSlot idx _) -> "sim->g_slots[" <> showT idx <> "].v.i"
            Just (CRegLoc BankF64 idx _) -> "(int64_t)" <> bankScalarLValue isStack BankF64 idx g
            _ -> "0"

-- | Mode-aware C expression reading a @double@ scalar from @r@.
emitReadF64 :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text
emitReadF64 plan mode r = case classifyRegRef mode r of
    RegGlobal g -> readStaticF64 False g
    RegStack g -> readStaticF64 True g
    RegLocal off -> "frame->dyn_slots[" <> showT off <> "].v.d"
    RegSigParam off ->
        "zeno_read_slot(sim, (int32_t)frame->dyn_slots[" <> showT off <> "].v.i).v.d"
    where
        readStaticF64 isStack g = case regLocAt plan g of
            Just (CRegLoc BankF64 idx _) -> bankScalarLValue isStack BankF64 idx g
            Just (CRegLoc BankSlot idx _) -> "sim->g_slots[" <> showT idx <> "].v.d"
            Just (CRegLoc BankI64 idx _) -> "(double)" <> bankScalarLValue isStack BankI64 idx g
            Just (CRegLoc BankU8 idx _) -> "(double)" <> bankScalarLValue isStack BankU8 idx g
            Just (CRegLoc BankI32 idx _) -> "(double)" <> bankScalarLValue isStack BankI32 idx g
            _ -> "0.0"

-- | Mode-aware statement storing an integer expression @expr@ into @r@.
emitWriteI64 :: CStoragePlan -> CEmitMode -> MemIndex -> TypeTag -> T.Text -> TB.Builder
emitWriteI64 plan mode r fallbackTag expr = case classifyRegRef mode r of
    RegGlobal g -> writeStaticI64 False g
    RegStack g -> writeStaticI64 True g
    RegLocal off ->
        line $
            "zeno_slot_set_i64(&frame->dyn_slots["
                <> showT off
                <> "], "
                <> cTagConst fallbackTag
                <> ", ("
                <> expr
                <> "));"
    RegSigParam off ->
        line $
            "{ ZenoSlot _z_tmp = zeno_mk_i64("
                <> cTagConst fallbackTag
                <> ", ("
                <> expr
                <> ")); zeno_write_slot(sim, (int32_t)frame->dyn_slots["
                <> showT off
                <> "].v.i, &_z_tmp); }"
    where
        writeStaticI64 isStack g = case regLocAt plan g of
            Just (CRegLoc BankI64 idx _) ->
                line $ bankScalarLValue isStack BankI64 idx g <> " = (" <> expr <> ");"
            Just (CRegLoc BankU8 idx _) ->
                line $ bankScalarLValue isStack BankU8 idx g <> " = (uint8_t)(" <> expr <> ");"
            Just (CRegLoc BankI32 idx _) ->
                line $ bankScalarLValue isStack BankI32 idx g <> " = (int32_t)(" <> expr <> ");"
            Just (CRegLoc BankSlot idx _) ->
                line $
                    "zeno_slot_set_i64(&sim->g_slots["
                        <> showT idx
                        <> "], "
                        <> cTagConst fallbackTag
                        <> ", ("
                        <> expr
                        <> "));"
                        <> if fallbackTag == TyGeneric || fallbackTag == TyHeapRef
                            then " zeno_mark_gslot_dirty(sim, " <> showT idx <> "U);"
                            else ""
            Just (CRegLoc BankF64 idx _) ->
                line $ bankScalarLValue isStack BankF64 idx g <> " = (double)(" <> expr <> ");"
            _ -> mempty

-- | Mode-aware statement storing a @double@ expression @expr@ into @r@.
emitWriteF64 :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> TB.Builder
emitWriteF64 plan mode r expr = case classifyRegRef mode r of
    RegGlobal g -> writeStaticF64 False g
    RegStack g -> writeStaticF64 True g
    RegLocal off ->
        line $ "zeno_slot_set_f64(&frame->dyn_slots[" <> showT off <> "], (" <> expr <> "));"
    RegSigParam off ->
        line $
            "{ ZenoSlot _z_tmp = zeno_mk_f64("
                <> expr
                <> "); zeno_write_slot(sim, (int32_t)frame->dyn_slots["
                <> showT off
                <> "].v.i, &_z_tmp); }"
    where
        writeStaticF64 isStack g = case regLocAt plan g of
            Just (CRegLoc BankF64 idx _) ->
                line $ bankScalarLValue isStack BankF64 idx g <> " = (" <> expr <> ");"
            Just (CRegLoc BankSlot idx _) ->
                line $ "zeno_slot_set_f64(&sim->g_slots[" <> showT idx <> "], (" <> expr <> "));"
            _ -> emitWriteI64 plan mode r TyInt ("(int64_t)(" <> expr <> ")")

-- | Mode-aware write of a 'ZenoSlot' expression into @d@, marking GC dirty roots.
emitWriteSlotMode :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> TB.Builder
emitWriteSlotMode = emitWriteSlotCore True

-- | Mode-aware write of an immutable static 'ZenoSlot' expression (no dirty-root marking).
emitWriteStaticSlotMode :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> TB.Builder
emitWriteStaticSlotMode = emitWriteSlotCore False

emitWriteSlotCore :: Bool -> CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> TB.Builder
emitWriteSlotCore markDirty plan mode d slotExpr = case classifyRegRef mode d of
    RegGlobal g -> writeSlotStatic False g
    RegStack g -> writeSlotStatic True g
    RegLocal off ->
        wrapTmp $ "zeno_slot_copy(&frame->dyn_slots[" <> showT off <> "], &_z_tmp);"
    RegSigParam off ->
        wrapTmp $
            "zeno_write_slot(sim, (int32_t)frame->dyn_slots[" <> showT off <> "].v.i, &_z_tmp);"
    where
        wrapTmp stmt = line $ "{ ZenoSlot _z_tmp = (" <> slotExpr <> "); " <> stmt <> " }"
        writeSlotStatic isStack g = case regLocAt plan g of
            Just (CRegLoc BankI64 idx _) ->
                line $ bankScalarLValue isStack BankI64 idx g <> " = (" <> slotExpr <> ").v.i;"
            Just (CRegLoc BankF64 idx _) ->
                line $ bankScalarLValue isStack BankF64 idx g <> " = (" <> slotExpr <> ").v.d;"
            Just (CRegLoc BankU8 idx _) ->
                line $
                    bankScalarLValue isStack BankU8 idx g <> " = (uint8_t)(" <> slotExpr <> ").v.i;"
            Just (CRegLoc BankI32 idx _) ->
                line $
                    bankScalarLValue isStack BankI32 idx g
                        <> " = (int32_t)("
                        <> slotExpr
                        <> ").v.i;"
            Just (CRegLoc BankSlot idx _) ->
                wrapTmp $
                    "zeno_slot_copy(&sim->g_slots["
                        <> showT idx
                        <> "], &_z_tmp);"
                        <> if markDirty
                            then " zeno_mark_gslot_dirty(sim, " <> showT idx <> "U);"
                            else ""
            Just (CRegLoc b idx _)
                | Just (isLog, w) <- vecBankInfo b ->
                    wrapTmp $
                        "zeno_vec_unbox(sim->g_vec + "
                            <> showT idx
                            <> "U, &_z_tmp, "
                            <> cBool isLog
                            <> ", "
                            <> showT w
                            <> "U);"
            Just (CRegLoc b idx _)
                | Just _ <- vecArrayBankInfo b ->
                    wrapTmp $ "zeno_vec_array_unbox(sim, " <> showT idx <> "U, &_z_tmp);"
            _ -> mempty

-- | Run an in-place mutator body with @_z_hp@ pointing to the target 'ZenoSlot'.
withSlotPtrMode :: CStoragePlan -> CEmitMode -> MemIndex -> TB.Builder -> TB.Builder
withSlotPtrMode plan mode r body = case classifyRegRef mode r of
    RegGlobal g -> withStatic False g
    RegStack g -> withStatic True g
    RegLocal off ->
        TB.fromText ("        { ZenoSlot *_z_hp = &frame->dyn_slots[" <> showT off <> "];\n")
            <> body
            <> TB.fromText "        }\n"
    RegSigParam off ->
        let sExpr = "(int32_t)frame->dyn_slots[" <> showT off <> "].v.i"
         in TB.fromText
                ( "        { int32_t _z_sg = "
                    <> sExpr
                    <> "; ZenoSlot _z_hv = zeno_read_slot(sim, _z_sg); ZenoSlot *_z_hp = &_z_hv;\n"
                )
                <> body
                <> line "zeno_write_slot(sim, _z_sg, &_z_hv);"
                <> TB.fromText "        }\n"
    where
        withStatic isStack g = case regLocAt plan g of
            Just (CRegLoc BankSlot idx _) ->
                TB.fromText
                    ( "        { ZenoSlot *_z_hp = &sim->g_slots["
                        <> showT idx
                        <> "]; zeno_mark_gslot_dirty(sim, "
                        <> showT idx
                        <> "U);\n"
                    )
                    <> body
                    <> TB.fromText "        }\n"
            _ ->
                TB.fromText
                    ( "        { ZenoSlot _z_hv = "
                        <> emitReadSlotStatic isStack plan g
                        <> "; ZenoSlot *_z_hp = &_z_hv;\n"
                    )
                    <> body
                    <> emitWriteSlotMode plan mode g "_z_hv"
                    <> TB.fromText "        }\n"

-- | Inline C statement copying a 'ZenoSlot' variable @varName@ into destination register @d@.
emitInlineWriteVar :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> T.Text
emitInlineWriteVar plan mode d varName = case classifyRegRef mode d of
    RegGlobal g -> writeVarStatic False g
    RegStack g -> writeVarStatic True g
    RegLocal off ->
        "zeno_slot_copy(&frame->dyn_slots[" <> showT off <> "], &" <> varName <> ");"
    RegSigParam off ->
        "zeno_write_slot(sim, (int32_t)frame->dyn_slots["
            <> showT off
            <> "].v.i, &"
            <> varName
            <> ");"
    where
        writeVarStatic isStack g = case regLocAt plan g of
            Just (CRegLoc BankI64 idx _) ->
                bankScalarLValue isStack BankI64 idx g <> " = " <> varName <> ".v.i;"
            Just (CRegLoc BankF64 idx _) ->
                bankScalarLValue isStack BankF64 idx g <> " = " <> varName <> ".v.d;"
            Just (CRegLoc BankU8 idx _) ->
                bankScalarLValue isStack BankU8 idx g <> " = (uint8_t)" <> varName <> ".v.i;"
            Just (CRegLoc BankI32 idx _) ->
                bankScalarLValue isStack BankI32 idx g <> " = (int32_t)" <> varName <> ".v.i;"
            Just (CRegLoc BankSlot idx _) ->
                "zeno_slot_copy(&sim->g_slots["
                    <> showT idx
                    <> "], &"
                    <> varName
                    <> "); zeno_mark_gslot_dirty(sim, "
                    <> showT idx
                    <> "U);"
            Just (CRegLoc b idx _)
                | Just (isLog, w) <- vecBankInfo b ->
                    "zeno_vec_unbox(sim->g_vec + "
                        <> showT idx
                        <> "U, &"
                        <> varName
                        <> ", "
                        <> cBool isLog
                        <> ", "
                        <> showT w
                        <> "U);"
            Just (CRegLoc b idx _)
                | Just _ <- vecArrayBankInfo b ->
                    "zeno_vec_array_unbox(sim, " <> showT idx <> "U, &" <> varName <> ");"
            _ -> "(void)" <> varName <> ";"

-- | Inline C statement storing an @int64_t@ variable @varName@ with C tag @tagName@ into @d@.
emitInlineWriteI64Var :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> T.Text -> T.Text
emitInlineWriteI64Var plan mode d tagName varName = case classifyRegRef mode d of
    RegGlobal g -> writeI64Static False g
    RegStack g -> writeI64Static True g
    RegLocal off ->
        "zeno_slot_set_i64(&frame->dyn_slots["
            <> showT off
            <> "], "
            <> tagName
            <> ", "
            <> varName
            <> ");"
    RegSigParam off ->
        "ZenoSlot _z_tmpw = zeno_mk_i64("
            <> tagName
            <> ", "
            <> varName
            <> "); zeno_write_slot(sim, (int32_t)frame->dyn_slots["
            <> showT off
            <> "].v.i, &_z_tmpw);"
    where
        writeI64Static isStack g = case regLocAt plan g of
            Just (CRegLoc BankI64 idx _) ->
                bankScalarLValue isStack BankI64 idx g <> " = " <> varName <> ";"
            Just (CRegLoc BankU8 idx _) ->
                bankScalarLValue isStack BankU8 idx g <> " = (uint8_t)" <> varName <> ";"
            Just (CRegLoc BankI32 idx _) ->
                bankScalarLValue isStack BankI32 idx g <> " = (int32_t)" <> varName <> ";"
            Just (CRegLoc BankSlot idx _) ->
                "zeno_slot_set_i64(&sim->g_slots["
                    <> showT idx
                    <> "], "
                    <> tagName
                    <> ", "
                    <> varName
                    <> ");"
                    <> if tagName == "ZENO_TAG_HEAP_REF"
                        then " zeno_mark_gslot_dirty(sim, " <> showT idx <> "U);"
                        else ""
            Just (CRegLoc BankF64 idx _) ->
                bankScalarLValue isStack BankF64 idx g <> " = (double)" <> varName <> ";"
            _ -> "(void)" <> varName <> ";"

-- | Inline C statement storing a @double@ variable @varName@ into @d@.
emitInlineWriteF64Var :: CStoragePlan -> CEmitMode -> MemIndex -> T.Text -> T.Text
emitInlineWriteF64Var plan mode d varName = case classifyRegRef mode d of
    RegGlobal g -> writeF64Static False g
    RegStack g -> writeF64Static True g
    RegLocal off -> "zeno_slot_set_f64(&frame->dyn_slots[" <> showT off <> "], " <> varName <> ");"
    RegSigParam off ->
        "ZenoSlot _z_tmpw = zeno_mk_f64("
            <> varName
            <> "); zeno_write_slot(sim, (int32_t)frame->dyn_slots["
            <> showT off
            <> "].v.i, &_z_tmpw);"
    where
        writeF64Static isStack g = case regLocAt plan g of
            Just (CRegLoc BankF64 idx _) ->
                bankScalarLValue isStack BankF64 idx g <> " = " <> varName <> ";"
            Just (CRegLoc BankSlot idx _) ->
                "zeno_slot_set_f64(&sim->g_slots[" <> showT idx <> "], " <> varName <> ");"
            _ -> emitInlineWriteI64Var plan mode d "ZENO_TAG_INT" ("(int64_t)" <> varName)
