{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.AMS
-- Description : VHDL-AMS mixed-signal DAE solver codegen for C99 backend
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Emits static solver descriptor tables, residual evaluation kernel
-- ('zeno_ams_eval_daes'), and the damped Newton-Raphson / TR-BDF2 adaptive
-- mixed-signal DAE runtime for 'LoweredAMS'.
module Zeno.Backend.C.AMS
    ( emitCAMSTables
    , emitCAMSEvalFn
    , emitCAMSRuntime
    )
where

-- Standard Library
import Data.Array (bounds, elems)
-- External Libraries
import qualified Data.IntMap.Strict as IM
import qualified Data.Text as T
import qualified Data.Text.Lazy.Builder as TB

-- Zeno Modules
import Zeno.Backend.C.ControlFlow
    ( cScalarConstVal
    , cTagFromId
    , emitLinearBlockFn
    )
import Zeno.Backend.C.Expr (CConstPool, formatCDouble)
import Zeno.Backend.C.Types
    ( CStoragePlan
    , CSubRegistry
    , cInt64Lit
    , chunkRows
    , showT
    )
import Zeno.Elaboration.IR
    ( Instr (..)
    , RampDesc (..)
    , SlewDesc (..)
    , StepLimitDesc (..)
    )
import Zeno.Lowering.Design
    ( LoweredAMS (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , LoweredZtf (..)
    )

-- | Emit static VHDL-AMS descriptor tables and process waiter flags.
emitCAMSTables :: [LoweredProcess] -> LoweredDesign -> TB.Builder
emitCAMSTables procs ld
    | not (lamsActive ams) =
        TB.fromText $
            T.unlines
                [ "#define G_AMS_ACTIVE 0"
                , "#define G_AMS_NUM_ABOVES 0"
                , ""
                ]
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "#define G_AMS_ACTIVE 1"
              , "#define G_AMS_TOTAL_MEM " <> showT (ldTotalMemSize ld)
              , "#define G_AMS_NUM_STATIC_CONSTS " <> showT (length scEntries)
              , "#define G_AMS_NUM_UNIQUE_QUANTS " <> showT (length uqRegs)
              , "#define G_AMS_NUM_DOT_CANONS " <> showT (length dotCanonRegs)
              , "#define G_AMS_NUM_ALG " <> showT (length algRegs)
              , "#define G_AMS_NUM_DIFF " <> showT (length diffPairs)
              , "#define G_AMS_NUM_EQUS " <> showT (length equRegs)
              , "#define G_AMS_NUM_INTEGS " <> showT (length integPairs)
              , "#define G_AMS_NUM_DELAYS " <> showT (length delayTriples)
              , "#define G_AMS_NUM_SLEWS " <> showT (length slewDescs)
              , "#define G_AMS_NUM_RAMPS " <> showT (length rampDescs)
              , "#define G_AMS_NUM_ZTFS " <> showT (length ztfDescs)
              , "#define G_AMS_NUM_ABOVES " <> showT (length aboveTriples)
              , "#define G_AMS_NUM_LIMITS " <> showT (length limitDescs)
              , "#define G_AMS_DOMAIN_REG " <> showT (lamsDomainReg ams)
              , "typedef struct { int32_t reg; uint8_t tag; int64_t val_i; double val_d; } ZenoAmsConst;"
              , "typedef struct { int32_t src; int32_t dest; int64_t period_fs; int64_t delay_fs;"
                    <> " uint32_t num_off; uint32_t num_len; uint32_t den_off; uint32_t den_len; } ZenoAmsZtfMeta;"
              , "#ifndef ZENO_HDR_ONLY"
              ]
                ++ emitConstArray scEntries
                ++ emitNumArray "int32_t" "g_ams_unique_quants" 16 (-1) uqRegs
                ++ emitNumArray "int32_t" "g_ams_dot_canons" 16 (-1) dotCanonRegs
                ++ emitNumArray "int32_t" "g_ams_alg_regs" 16 (-1) algRegs
                ++ emitNumArray "int32_t" "g_ams_diff_q_regs" 16 (-1) (map fst diffPairs)
                ++ emitNumArray "int32_t" "g_ams_diff_dot_regs" 16 (-1) (map snd diffPairs)
                ++ emitNumArray "int32_t" "g_ams_equ_res_regs" 16 (-1) equRegs
                ++ emitNumArray "int32_t" "g_ams_integ_src_regs" 16 (-1) (map fst integPairs)
                ++ emitNumArray "int32_t" "g_ams_integ_dst_regs" 16 (-1) (map snd integPairs)
                ++ emitNumArray
                    "int32_t"
                    "g_ams_delay_regs"
                    16
                    (-1)
                    (concatMap (\(a, b, c) -> [a, b, c]) delayTriples)
                ++ emitNumArray
                    "int32_t"
                    "g_ams_slew_regs"
                    16
                    (-1)
                    (concatMap (\s -> [slewSrc s, slewRise s, slewFall s, slewDest s]) slewDescs)
                ++ emitNumArray
                    "int32_t"
                    "g_ams_ramp_regs"
                    16
                    (-1)
                    (concatMap (\r -> [rampSig r, rampTr r, rampTf r, rampDest r]) rampDescs)
                ++ emitNumArray
                    "int32_t"
                    "g_ams_above_regs"
                    16
                    (-1)
                    (concatMap (\(a, b, c) -> [a, b, c]) aboveTriples)
                ++ emitNumArray
                    "int32_t"
                    "g_ams_limit_regs"
                    16
                    (-1)
                    (concatMap (\l -> [sldQuantity l, sldLimit l]) limitDescs)
                ++ emitZtfTables ztfDescs
                ++ emitNumArray
                    "uint8_t"
                    "g_ams_waiter_cand"
                    32
                    0
                    (map (\p -> if isWaiterCand p then (1 :: Int) else 0) procs)
                ++ ["#endif", ""]
    where
        ams = ldAMS ld
        uqRegs = lamsUniqueQuants ams
        dotCanonRegs = filter (>= 0) (IM.elems (lamsDotCanon ams))
        algRegs = lamsAlgRegs ams
        diffPairs = lamsDiffPairs ams
        equRegs = lamsEquResRegs ams
        integPairs = lamsIntegPairs ams
        delayTriples = lamsDelayTriples ams
        slewDescs = lamsSlewDescs ams
        rampDescs = lamsRampDescs ams
        ztfDescs = lamsZtfDescs ams
        aboveTriples = lamsAboveTriples ams
        limitDescs = lamsLimitDescs ams

        scEntries =
            [ (r, tId, iv, dv)
            | (r, v) <- lamsStaticConsts ams
            , Right (tId, iv, dv) <- [cScalarConstVal v]
            ]

        isWaiterCand p =
            let insts = elems (lpInsts p)
                waits = [w | w@(Wait _ _) <- insts]
             in lpID p > 0 && (length waits > 1 || any isTermOrTimed insts)
        isTermOrTimed (Wait [] Nothing) = True
        isTermOrTimed (Wait _ (Just _)) = True
        isTermOrTimed Halt = True
        isTermOrTimed Stop = True
        isTermOrTimed _ = False

        commaIf i n = if i + 1 < n then "," else ""

        emitNumArray :: Show a => T.Text -> T.Text -> Int -> a -> [a] -> [T.Text]
        emitNumArray cTy nm perLine fallback xs =
            ("static const " <> cTy <> " " <> nm <> "[" <> showT n <> "] = {")
                : chunkRows perLine (zipWith fmt [0 ..] vals)
                ++ ["};"]
            where
                vals = if null xs then [fallback] else xs
                n = length vals
                fmt i v = showT v <> commaIf i n

        emitConstArray xs =
            ("static const ZenoAmsConst g_ams_static_consts[" <> showT n <> "] = {")
                : zipWith fmt [0 ..] vals
                ++ ["};"]
            where
                vals = if null xs then [(-1, 0, 0, 0.0)] else xs
                n = length vals
                fmt i (r, tId, iv, dv) =
                    "    {"
                        <> showT r
                        <> ", "
                        <> cTagFromId tId
                        <> ", "
                        <> cInt64Lit iv
                        <> ", "
                        <> formatCDouble dv
                        <> "}"
                        <> commaIf i n

        emitZtfTables zs =
            ("static const ZenoAmsZtfMeta g_ams_ztf_meta[" <> showT nMeta <> "] = {")
                : zipWith fmtMeta [0 ..] mVals
                ++ ["};", "static const double g_ams_ztf_nums[" <> showT nNums <> "] = {"]
                ++ chunkRows 8 (zipWith (fmtDbl nNums) [0 ..] numVals)
                ++ ["};", "static const double g_ams_ztf_dens[" <> showT nDens <> "] = {"]
                ++ chunkRows 8 (zipWith (fmtDbl nDens) [0 ..] denVals)
                ++ ["};"]
            where
                (metas, nums, dens) = buildZtf 0 0 zs
                mVals = if null metas then [(-1, -1, 0, 0, 0, 0, 0, 0)] else metas
                numVals = if null nums then [0.0] else nums
                denVals = if null dens then [0.0] else dens
                nMeta = length mVals
                nNums = length numVals
                nDens = length denVals
                fmtMeta i (s, d, per, dly, no, nl, dof, dl) =
                    "    {"
                        <> showT s
                        <> ", "
                        <> showT d
                        <> ", "
                        <> cInt64Lit per
                        <> ", "
                        <> cInt64Lit dly
                        <> ", "
                        <> showT no
                        <> "U, "
                        <> showT nl
                        <> "U, "
                        <> showT dof
                        <> "U, "
                        <> showT dl
                        <> "U}"
                        <> commaIf i nMeta
                fmtDbl n i x = formatCDouble x <> commaIf i n

        buildZtf _ _ [] = ([], [], [])
        buildZtf nOff dOff (z : zs) =
            let nl = length (lztfNumCoeffs z)
                dl = length (lztfDenCoeffs z)
                (ms, ns, ds) = buildZtf (nOff + nl) (dOff + dl) zs
                m =
                    ( lztfSrcReg z
                    , lztfDestReg z
                    , lztfPeriod z
                    , lztfDelay z
                    , nOff
                    , nl
                    , dOff
                    , dl
                    )
             in (m : ms, lztfNumCoeffs z ++ ns, lztfDenCoeffs z ++ ds)

-- | Emit the fused DAE residual evaluation function @zeno_ams_eval_daes@.
emitCAMSEvalFn :: CStoragePlan -> CConstPool -> CSubRegistry -> LoweredDesign -> TB.Builder
emitCAMSEvalFn plan pool subReg ld
    | not (lamsActive ams) = mempty
    | hi < lo = TB.fromText "static void zeno_ams_eval_daes(ZenoSim *sim) { (void)sim; }\n\n"
    | otherwise =
        emitLinearBlockFn plan pool subReg "static void zeno_ams_eval_daes" (elems arr ++ [Halt])
    where
        ams = ldAMS ld
        arr = lamsFusedInsts ams
        (lo, hi) = bounds arr

-- | Emit the C99 damped Newton-Raphson and TR-BDF2 adaptive VHDL-AMS DAE runtime.
emitCAMSRuntime :: TB.Builder
emitCAMSRuntime =
    TB.fromText $
        T.unlines
            [ "#if G_AMS_ACTIVE"
            , "#define ZENO_AMS_DELAY_CAP 4096U"
            , ""
            , "typedef struct {"
            , "    int64_t next_sample;"
            , "    double *u_hist;"
            , "    double *y_hist;"
            , "} ZenoAmsZtfRt;"
            , ""
            , "typedef struct {"
            , "    bool initialized;"
            , "    int64_t last_time;"
            , "    double adaptive_h;"
            , "    double *committed_q;"
            , "    double *committed_dot;"
            , "    double *stage_q;"
            , "    double *stage_dot;"
            , "    double *integ_state;"
            , "    double *slew_state;"
            , "    double *ramp_y;"
            , "    double *ramp_last;"
            , "    double *ramp_slope;"
            , "    int32_t *delay_wpos;"
            , "    int32_t *delay_cnt;"
            , "    int64_t *delay_times;"
            , "    double *delay_vals;"
            , "    uint8_t *above_prev;"
            , "    ZenoAmsZtfRt *ztfs;"
            , "    int32_t *work_active;"
            , "    double *work_x;"
            , "    double *work_f;"
            , "    double *work_dx;"
            , "    double *work_jac;"
            , "    double *work_sys_a;"
            , "    double *work_sys_b;"
            , "    double *saved_active;"
            , "    double *saved_ramp;"
            , "    double *saved_integ;"
            , "    double *saved_slew;"
            , "} ZenoAmsCtx;"
            , ""
            , "static inline double zeno_ams_read_f64(const ZenoSim *sim, int32_t reg) {"
            , "    if (reg < 0 || (uint32_t)reg >= (uint32_t)G_AMS_TOTAL_MEM) return 0.0;"
            , "    ZenoRegLoc loc = zeno_reg_loc(reg);"
            , "    if (loc.bank == ZENO_BANK_F64) return sim->g_f64[loc.idx];"
            , "    if (loc.bank == ZENO_BANK_SLOT) {"
            , "        const ZenoSlot *s = &sim->g_slots[loc.idx];"
            , "        return (s->tag == ZENO_TAG_REAL) ? s->v.d : (double)s->v.i;"
            , "    }"
            , "    if (loc.bank == ZENO_BANK_I64) return (double)sim->g_i64[loc.idx];"
            , "    if (loc.bank == ZENO_BANK_U8) return (double)sim->g_u8[loc.idx];"
            , "    return (double)sim->g_i32[loc.idx];"
            , "}"
            , ""
            , "static inline void zeno_ams_write_f64(ZenoSim *sim, int32_t reg, double val) {"
            , "    if (reg < 0 || (uint32_t)reg >= (uint32_t)G_AMS_TOTAL_MEM) return;"
            , "    ZenoRegLoc loc = zeno_reg_loc(reg);"
            , "    if (loc.bank == ZENO_BANK_F64) { sim->g_f64[loc.idx] = val; return; }"
            , "    ZenoSlot sl = zeno_mk_f64(val);"
            , "    zeno_write_slot(sim, reg, &sl);"
            , "}"
            , ""
            , "static inline int64_t zeno_ams_read_time_fs(const ZenoSim *sim, int32_t reg) {"
            , "    if (reg < 0 || (uint32_t)reg >= (uint32_t)G_AMS_TOTAL_MEM) return 0;"
            , "    ZenoRegLoc loc = zeno_reg_loc(reg);"
            , "    if (loc.bank == ZENO_BANK_F64) return (int64_t)llround(sim->g_f64[loc.idx] * 1.0e15);"
            , "    if (loc.bank == ZENO_BANK_I64) return sim->g_i64[loc.idx];"
            , "    ZenoSlot s = zeno_read_slot(sim, reg);"
            , "    return (s.tag == ZENO_TAG_REAL) ? (int64_t)llround(s.v.d * 1.0e15) : s.v.i;"
            , "}"
            , ""
            , "static void zeno_ams_init(ZenoSim *sim) {"
            , "    ZenoAmsCtx *ctx = (ZenoAmsCtx *)calloc(1, sizeof(ZenoAmsCtx));"
            , "    ctx->adaptive_h = 1.0e-9;"
            , "    size_t n_diff = (size_t)(G_AMS_NUM_DIFF > 0 ? G_AMS_NUM_DIFF : 1);"
            , "    size_t n_act = (size_t)(G_AMS_NUM_ALG + G_AMS_NUM_DIFF > 0 ? G_AMS_NUM_ALG + G_AMS_NUM_DIFF : 1);"
            , "    size_t n_equ = (size_t)(G_AMS_NUM_EQUS > 0 ? G_AMS_NUM_EQUS : 1);"
            , "    size_t n_int = (size_t)(G_AMS_NUM_INTEGS > 0 ? G_AMS_NUM_INTEGS : 1);"
            , "    size_t n_slw = (size_t)(G_AMS_NUM_SLEWS > 0 ? G_AMS_NUM_SLEWS : 1);"
            , "    size_t n_rmp = (size_t)(G_AMS_NUM_RAMPS > 0 ? G_AMS_NUM_RAMPS : 1);"
            , "    size_t n_abv = (size_t)(G_AMS_NUM_ABOVES > 0 ? G_AMS_NUM_ABOVES : 1);"
            , "    ctx->committed_q = (double *)calloc(n_diff, sizeof(double));"
            , "    ctx->committed_dot = (double *)calloc(n_diff, sizeof(double));"
            , "    ctx->stage_q = (double *)calloc(n_diff, sizeof(double));"
            , "    ctx->stage_dot = (double *)calloc(n_diff, sizeof(double));"
            , "    ctx->integ_state = (double *)calloc(n_int, sizeof(double));"
            , "    ctx->slew_state = (double *)calloc(n_slw, sizeof(double));"
            , "    ctx->ramp_y = (double *)calloc(n_rmp, sizeof(double));"
            , "    ctx->ramp_last = (double *)calloc(n_rmp, sizeof(double));"
            , "    ctx->ramp_slope = (double *)calloc(n_rmp, sizeof(double));"
            , "#if G_AMS_NUM_DELAYS > 0"
            , "    size_t n_dly = (size_t)G_AMS_NUM_DELAYS;"
            , "    ctx->delay_wpos = (int32_t *)calloc(n_dly, sizeof(int32_t));"
            , "    ctx->delay_cnt = (int32_t *)calloc(n_dly, sizeof(int32_t));"
            , "    ctx->delay_times = (int64_t *)calloc(n_dly * ZENO_AMS_DELAY_CAP, sizeof(int64_t));"
            , "    ctx->delay_vals = (double *)calloc(n_dly * ZENO_AMS_DELAY_CAP, sizeof(double));"
            , "#endif"
            , "    ctx->above_prev = (uint8_t *)calloc(n_abv, 1);"
            , "#if G_AMS_NUM_ZTFS > 0"
            , "    ctx->ztfs = (ZenoAmsZtfRt *)calloc((size_t)G_AMS_NUM_ZTFS, sizeof(ZenoAmsZtfRt));"
            , "    {"
            , "        int k;"
            , "        for (k = 0; k < G_AMS_NUM_ZTFS; k++) {"
            , "            const ZenoAmsZtfMeta *zm = &g_ams_ztf_meta[k];"
            , "            ctx->ztfs[k].next_sample = zm->delay_fs;"
            , "            ctx->ztfs[k].u_hist = (double *)calloc((size_t)(zm->num_len > 0 ? zm->num_len : 1U), sizeof(double));"
            , "            ctx->ztfs[k].y_hist = (double *)calloc((size_t)(zm->den_len > 0 ? zm->den_len : 1U), sizeof(double));"
            , "        }"
            , "    }"
            , "#endif"
            , "    ctx->work_active = (int32_t *)calloc(n_act, sizeof(int32_t));"
            , "    ctx->work_x = (double *)calloc(n_act, sizeof(double));"
            , "    ctx->work_f = (double *)calloc(n_equ, sizeof(double));"
            , "    ctx->work_dx = (double *)calloc(n_act, sizeof(double));"
            , "    ctx->work_jac = (double *)calloc(n_equ * n_act, sizeof(double));"
            , "    ctx->work_sys_a = (double *)calloc(n_act * n_act, sizeof(double));"
            , "    ctx->work_sys_b = (double *)calloc(n_act, sizeof(double));"
            , "    ctx->saved_active = (double *)calloc(n_act, sizeof(double));"
            , "    ctx->saved_ramp = (double *)calloc(3U * n_rmp, sizeof(double));"
            , "    ctx->saved_integ = (double *)calloc(n_int, sizeof(double));"
            , "    ctx->saved_slew = (double *)calloc(n_slw, sizeof(double));"
            , "    sim->ams_ctx = ctx;"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_STATIC_CONSTS; k++) {"
            , "        const ZenoAmsConst *c = &g_ams_static_consts[k];"
            , "        ZenoSlot sl;"
            , "        memset(&sl, 0, sizeof(sl));"
            , "        sl.tag = c->tag;"
            , "        if (c->tag == ZENO_TAG_REAL) sl.v.d = c->val_d; else sl.v.i = c->val_i;"
            , "        zeno_write_slot(sim, c->reg, &sl);"
            , "    }"
            , "    for (k = 0; k < G_AMS_NUM_UNIQUE_QUANTS; k++) {"
            , "        zeno_ams_write_f64(sim, g_ams_unique_quants[k], zeno_ams_read_f64(sim, g_ams_unique_quants[k]));"
            , "    }"
            , "    for (k = 0; k < G_AMS_NUM_DOT_CANONS; k++) {"
            , "        zeno_ams_write_f64(sim, g_ams_dot_canons[k], zeno_ams_read_f64(sim, g_ams_dot_canons[k]));"
            , "    }"
            , "    if (G_AMS_DOMAIN_REG >= 0) {"
            , "        ZenoSlot ds = zeno_mk_i64(ZENO_TAG_ENUM, 0);"
            , "        zeno_write_slot(sim, G_AMS_DOMAIN_REG, &ds);"
            , "    }"
            , "}"
            , ""
            , "static void zeno_ams_destroy(ZenoSim *sim) {"
            , "    ZenoAmsCtx *ctx = (ZenoAmsCtx *)sim->ams_ctx;"
            , "    if (!ctx) return;"
            , "    free(ctx->committed_q); free(ctx->committed_dot);"
            , "    free(ctx->stage_q); free(ctx->stage_dot);"
            , "    free(ctx->integ_state); free(ctx->slew_state);"
            , "    free(ctx->ramp_y); free(ctx->ramp_last); free(ctx->ramp_slope);"
            , "    free(ctx->delay_wpos); free(ctx->delay_cnt);"
            , "    free(ctx->delay_times); free(ctx->delay_vals);"
            , "    free(ctx->above_prev);"
            , "    if (ctx->ztfs) {"
            , "        int k;"
            , "        for (k = 0; k < G_AMS_NUM_ZTFS; k++) { free(ctx->ztfs[k].u_hist); free(ctx->ztfs[k].y_hist); }"
            , "        free(ctx->ztfs);"
            , "    }"
            , "    free(ctx->work_active); free(ctx->work_x); free(ctx->work_f);"
            , "    free(ctx->work_dx); free(ctx->work_jac);"
            , "    free(ctx->work_sys_a); free(ctx->work_sys_b);"
            , "    free(ctx->saved_active); free(ctx->saved_ramp);"
            , "    free(ctx->saved_integ); free(ctx->saved_slew);"
            , "    free(ctx);"
            , "    sim->ams_ctx = NULL;"
            , "}"
            , ""
            , "static void zeno_ams_step_slews(ZenoSim *sim, ZenoAmsCtx *ctx, double step_h) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_SLEWS; k++) {"
            , "        int32_t src = g_ams_slew_regs[4 * k + 0];"
            , "        int32_t rreg = g_ams_slew_regs[4 * k + 1];"
            , "        int32_t freg = g_ams_slew_regs[4 * k + 2];"
            , "        int32_t dst = g_ams_slew_regs[4 * k + 3];"
            , "        double sv = zeno_ams_read_f64(sim, src);"
            , "        double rr = zeno_ams_read_f64(sim, rreg);"
            , "        double fr = zeno_ams_read_f64(sim, freg);"
            , "        double prev = ctx->slew_state[k];"
            , "        double eff_f = (fr > 0.0) ? -fr : fr;"
            , "        double dv = sv - prev;"
            , "        double hi = rr * step_h, lo = eff_f * step_h;"
            , "        double clamped = (dv > hi) ? hi : (dv < lo) ? lo : dv;"
            , "        zeno_ams_write_f64(sim, dst, prev + clamped);"
            , "    }"
            , "}"
            , ""
            , "static void zeno_ams_step_ramps(ZenoSim *sim, ZenoAmsCtx *ctx, double h) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_RAMPS; k++) {"
            , "        int32_t sig = g_ams_ramp_regs[4 * k + 0];"
            , "        int32_t tr_r = g_ams_ramp_regs[4 * k + 1];"
            , "        int32_t tf_r = g_ams_ramp_regs[4 * k + 2];"
            , "        int32_t dst = g_ams_ramp_regs[4 * k + 3];"
            , "        double vt = zeno_ams_read_f64(sim, sig);"
            , "        double tr = zeno_ams_read_f64(sim, tr_r);"
            , "        double tf = zeno_ams_read_f64(sim, tf_r);"
            , "        double yc = ctx->ramp_y[k], lt = ctx->ramp_last[k], sl = ctx->ramp_slope[k];"
            , "        if (fabs(vt - lt) > 1.0e-15) {"
            , "            double diff = vt - yc;"
            , "            double dur = (diff >= 0.0) ? tr : tf;"
            , "            sl = (dur <= 1.0e-18) ? (diff / ((h > 1.0e-18) ? h : 1.0e-18)) : (diff / dur);"
            , "            lt = vt;"
            , "        }"
            , "        double yn = vt;"
            , "        if (fabs(vt - yc) > 1.0e-15) {"
            , "            if (sl > 0.0) { yn = yc + sl * h; if (yn > vt) yn = vt; }"
            , "            else if (sl < 0.0) { yn = yc + sl * h; if (yn < vt) yn = vt; }"
            , "        }"
            , "        ctx->ramp_y[k] = yn; ctx->ramp_last[k] = lt; ctx->ramp_slope[k] = sl;"
            , "        zeno_ams_write_f64(sim, dst, yn);"
            , "    }"
            , "}"
            , ""
            , "static double zeno_ams_interp_delay(const ZenoAmsCtx *ctx, int k, int64_t t_query) {"
            , "    int32_t wpos = ctx->delay_wpos[k];"
            , "    int32_t cnt = ctx->delay_cnt[k];"
            , "    if (cnt <= 0) return 0.0;"
            , "    size_t base = (size_t)k * ZENO_AMS_DELAY_CAP;"
            , "    int32_t old_idx = (cnt < (int32_t)ZENO_AMS_DELAY_CAP) ? 0 : (int32_t)(((uint32_t)wpos + 1U) % ZENO_AMS_DELAY_CAP);"
            , "    int64_t t_old = ctx->delay_times[base + (size_t)old_idx];"
            , "    if (t_query <= t_old) return ctx->delay_vals[base + (size_t)old_idx];"
            , "    int64_t t_new = ctx->delay_times[base + (size_t)wpos];"
            , "    if (t_query >= t_new) return ctx->delay_vals[base + (size_t)wpos];"
            , "    int32_t idx = wpos, rem = cnt;"
            , "    while (rem > 1) {"
            , "        int32_t prev = (idx == 0) ? (int32_t)(ZENO_AMS_DELAY_CAP - 1U) : (idx - 1);"
            , "        int64_t t1 = ctx->delay_times[base + (size_t)prev];"
            , "        int64_t t2 = ctx->delay_times[base + (size_t)idx];"
            , "        if (t_query >= t1 && t_query <= t2) {"
            , "            double v1 = ctx->delay_vals[base + (size_t)prev];"
            , "            double v2 = ctx->delay_vals[base + (size_t)idx];"
            , "            if (t2 <= t1) return v2;"
            , "            double alpha = (double)(t_query - t1) / (double)(t2 - t1);"
            , "            return v1 + alpha * (v2 - v1);"
            , "        }"
            , "        idx = prev; rem--;"
            , "    }"
            , "    return ctx->delay_vals[base + (size_t)idx];"
            , "}"
            , ""
            , "static void zeno_ams_update_delays(ZenoSim *sim, ZenoAmsCtx *ctx, int64_t cur_t) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_DELAYS; k++) {"
            , "        int32_t dreg = g_ams_delay_regs[3 * k + 1];"
            , "        int32_t dst = g_ams_delay_regs[3 * k + 2];"
            , "        int64_t dfs = zeno_ams_read_time_fs(sim, dreg);"
            , "        int64_t tq = cur_t - (dfs > 0 ? dfs : 0);"
            , "        zeno_ams_write_f64(sim, dst, zeno_ams_interp_delay(ctx, k, tq));"
            , "    }"
            , "}"
            , ""
            , "static void zeno_ams_record_delays(const ZenoSim *sim, ZenoAmsCtx *ctx, int64_t cur_t) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_DELAYS; k++) {"
            , "        double val = zeno_ams_read_f64(sim, g_ams_delay_regs[3 * k + 0]);"
            , "        int32_t wp = ctx->delay_wpos[k], cnt = ctx->delay_cnt[k];"
            , "        size_t base = (size_t)k * ZENO_AMS_DELAY_CAP;"
            , "        if (cnt > 0 && ctx->delay_times[base + (size_t)wp] == cur_t) {"
            , "            ctx->delay_vals[base + (size_t)wp] = val;"
            , "        } else {"
            , "            int32_t np = (int32_t)(((uint32_t)wp + 1U) % ZENO_AMS_DELAY_CAP);"
            , "            int32_t nc = (cnt + 1 < (int32_t)ZENO_AMS_DELAY_CAP) ? (cnt + 1) : (int32_t)ZENO_AMS_DELAY_CAP;"
            , "            ctx->delay_times[base + (size_t)np] = cur_t;"
            , "            ctx->delay_vals[base + (size_t)np] = val;"
            , "            ctx->delay_wpos[k] = np; ctx->delay_cnt[k] = nc;"
            , "        }"
            , "    }"
            , "}"
            , ""
            , "static bool zeno_ams_eval_ztfs(ZenoSim *sim, ZenoAmsCtx *ctx, int64_t cur_t) {"
            , "    bool any = false;"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_ZTFS; k++) {"
            , "        ZenoAmsZtfRt *z = &ctx->ztfs[k];"
            , "        const ZenoAmsZtfMeta *zm = &g_ams_ztf_meta[k];"
            , "        if (cur_t >= z->next_sample) {"
            , "            any = true;"
            , "            uint32_t i;"
            , "            for (i = zm->num_len; i > 1U; i--) z->u_hist[i - 1U] = z->u_hist[i - 2U];"
            , "            if (zm->num_len > 0U) z->u_hist[0] = zeno_ams_read_f64(sim, zm->src);"
            , "            double num_p = 0.0, den_p = 0.0;"
            , "            for (i = 0U; i < zm->num_len; i++) num_p += g_ams_ztf_nums[zm->num_off + i] * z->u_hist[i];"
            , "            for (i = 1U; i < zm->den_len; i++) den_p += g_ams_ztf_dens[zm->den_off + i] * z->y_hist[i - 1U];"
            , "            double yn = num_p - den_p;"
            , "            if (zm->den_len > 1U) {"
            , "                for (i = zm->den_len - 1U; i > 1U; i--) z->y_hist[i - 1U] = z->y_hist[i - 2U];"
            , "                z->y_hist[0] = yn;"
            , "            }"
            , "            zeno_ams_write_f64(sim, zm->dest, yn);"
            , "            int64_t per = zm->period_fs > 0 ? zm->period_fs : 1;"
            , "            while (z->next_sample <= cur_t) z->next_sample += per;"
            , "        }"
            , "    }"
            , "    return any;"
            , "}"
            , ""
            , "static size_t zeno_ams_update_aboves(ZenoSim *sim, ZenoAmsCtx *ctx, bool is_first, int32_t *out_regs) {"
            , "    size_t n_chg = 0;"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_ABOVES; k++) {"
            , "        double qv = zeno_ams_read_f64(sim, g_ams_above_regs[3 * k + 0]);"
            , "        double th = zeno_ams_read_f64(sim, g_ams_above_regs[3 * k + 1]);"
            , "        int32_t dst = g_ams_above_regs[3 * k + 2];"
            , "        uint8_t nw = (qv > th) ? 1U : 0U;"
            , "        ZenoSlot bs = zeno_mk_i64(ZENO_TAG_BOOL, nw ? 1 : 0);"
            , "        zeno_write_slot(sim, dst, &bs);"
            , "        uint8_t pw = ctx->above_prev[k];"
            , "        ctx->above_prev[k] = nw;"
            , "        if (is_first || nw != pw) out_regs[n_chg++] = dst;"
            , "    }"
            , "    return n_chg;"
            , "}"
            , ""
            , "static bool zeno_ams_gaussian_solve(int n, double *a, double *b, double *x, bool strict) {"
            , "    int i, j, k;"
            , "    for (k = 0; k < n; k++) {"
            , "        int piv = k;"
            , "        double pabs = fabs(a[k * n + k]);"
            , "        for (i = k + 1; i < n; i++) {"
            , "            double v = fabs(a[i * n + k]);"
            , "            if (v > pabs) { pabs = v; piv = i; }"
            , "        }"
            , "        if (strict && pabs <= 1.0e-30) return false;"
            , "        if (piv != k) {"
            , "            for (j = k; j < n; j++) {"
            , "                double t = a[k * n + j]; a[k * n + j] = a[piv * n + j]; a[piv * n + j] = t;"
            , "            }"
            , "            double tb = b[k]; b[k] = b[piv]; b[piv] = tb;"
            , "        }"
            , "        if (pabs > 1.0e-30) {"
            , "            double pv = a[k * n + k];"
            , "            for (i = k + 1; i < n; i++) {"
            , "                double aik = a[i * n + k];"
            , "                if (aik == 0.0) continue;"
            , "                double f = aik / pv;"
            , "                for (j = k + 1; j < n; j++) {"
            , "                    double akj = a[k * n + j];"
            , "                    if (akj != 0.0) a[i * n + j] -= f * akj;"
            , "                }"
            , "                b[i] -= f * b[k];"
            , "            }"
            , "        }"
            , "    }"
            , "    for (i = n - 1; i >= 0; i--) {"
            , "        double s = 0.0;"
            , "        for (j = i + 1; j < n; j++) s += a[i * n + j] * x[j];"
            , "        double aii = a[i * n + i];"
            , "        if (strict) {"
            , "            if (fabs(aii) <= 1.0e-30) return false;"
            , "            double xi = (b[i] - s) / aii;"
            , "            if (isnan(xi) || isinf(xi)) return false;"
            , "            x[i] = xi;"
            , "        } else {"
            , "            x[i] = (fabs(aii) > 1.0e-30) ? ((b[i] - s) / aii) : 0.0;"
            , "        }"
            , "    }"
            , "    return true;"
            , "}"
            , ""
            , "static void zeno_ams_solve_linear(int n, double *a, double *b, double *x) {"
            , "    (void)zeno_ams_gaussian_solve(n, a, b, x, false);"
            , "}"
            , ""
            , "static bool zeno_ams_solve_direct(int n, const double *J, const double *F, double *a, double *b, double *x) {"
            , "    int i, j;"
            , "    for (i = 0; i < n; i++) {"
            , "        b[i] = -F[i];"
            , "        for (j = 0; j < n; j++) a[i * n + j] = J[i * n + j];"
            , "    }"
            , "    return zeno_ams_gaussian_solve(n, a, b, x, true);"
            , "}"
            , ""
            , "typedef void (*ZenoAmsPreHook)(ZenoSim *sim, ZenoAmsCtx *ctx, double h, double p1, double p2, double p3);"
            , ""
            , "static void zeno_ams_step_dynamic_ops(ZenoSim *sim, ZenoAmsCtx *ctx, double h) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_INTEGS; k++) {"
            , "        double sv = zeno_ams_read_f64(sim, g_ams_integ_src_regs[k]);"
            , "        zeno_ams_write_f64(sim, g_ams_integ_dst_regs[k], ctx->integ_state[k] + h * sv);"
            , "    }"
            , "    zeno_ams_step_slews(sim, ctx, h);"
            , "}"
            , ""
            , "static void zeno_ams_hook_none(ZenoSim *sim, ZenoAmsCtx *ctx, double h, double p1, double p2, double p3) {"
            , "    (void)sim; (void)ctx; (void)h; (void)p1; (void)p2; (void)p3;"
            , "}"
            , ""
            , "static void zeno_ams_hook_alg(ZenoSim *sim, ZenoAmsCtx *ctx, double h, double p1, double p2, double p3) {"
            , "    (void)p1; (void)p2; (void)p3;"
            , "    zeno_ams_step_dynamic_ops(sim, ctx, h);"
            , "}"
            , ""
            , "static void zeno_ams_hook_stage1(ZenoSim *sim, ZenoAmsCtx *ctx, double hg, double alpha1, double p2, double p3) {"
            , "    (void)p2; (void)p3;"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "        double qt = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "        double dt = alpha1 * (qt - ctx->committed_q[k]) - ctx->committed_dot[k];"
            , "        zeno_ams_write_f64(sim, g_ams_diff_dot_regs[k], dt);"
            , "    }"
            , "    zeno_ams_step_dynamic_ops(sim, ctx, hg);"
            , "}"
            , ""
            , "static void zeno_ams_hook_stage2(ZenoSim *sim, ZenoAmsCtx *ctx, double h, double a2, double cg, double c0) {"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "        double qt = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "        double dt = a2 * qt - cg * ctx->stage_q[k] + c0 * ctx->committed_q[k];"
            , "        zeno_ams_write_f64(sim, g_ams_diff_dot_regs[k], dt);"
            , "    }"
            , "    zeno_ams_step_dynamic_ops(sim, ctx, h);"
            , "}"
            , ""
            , "static void zeno_ams_eval_sys(ZenoSim *sim, ZenoAmsCtx *ctx, ZenoAmsPreHook hook, double h, double p1, double p2, double p3,"
            , "                              bool rec_f, bool *out_bad, double *out_max, double *out_n2) {"
            , "    int i;"
            , "    for (i = 0; i < G_AMS_NUM_EQUS; i++) zeno_ams_write_f64(sim, g_ams_equ_res_regs[i], 0.0);"
            , "    hook(sim, ctx, h, p1, p2, p3);"
            , "    zeno_ams_eval_daes(sim);"
            , "    bool bad = false; double ma = 0.0, n2 = 0.0;"
            , "    for (i = 0; i < G_AMS_NUM_EQUS; i++) {"
            , "        double fv = zeno_ams_read_f64(sim, g_ams_equ_res_regs[i]);"
            , "        if (rec_f) ctx->work_f[i] = fv;"
            , "        if (isnan(fv) || isinf(fv)) { bad = true; }"
            , "        else { double af = fabs(fv); if (af > ma) ma = af; n2 += fv * fv; }"
            , "    }"
            , "    *out_bad = bad; *out_max = ma; *out_n2 = n2;"
            , "}"
            , ""
            , "static bool zeno_ams_solve_newton(ZenoSim *sim, ZenoAmsCtx *ctx, int n_act, ZenoAmsPreHook hook,"
            , "                                  double h, double p1, double p2, double p3) {"
            , "    if (n_act <= 0 || G_AMS_NUM_EQUS <= 0) {"
            , "        hook(sim, ctx, h, p1, p2, p3); zeno_ams_eval_daes(sim); return true;"
            , "    }"
            , "    int m = G_AMS_NUM_EQUS, iter;"
            , "    for (iter = 0; iter < 80; iter++) {"
            , "        int j, i, r, c;"
            , "        for (j = 0; j < n_act; j++) ctx->work_x[j] = zeno_ams_read_f64(sim, ctx->work_active[j]);"
            , "        bool bad0 = false; double ma0 = 0.0, normF2 = 0.0;"
            , "        zeno_ams_eval_sys(sim, ctx, hook, h, p1, p2, p3, true, &bad0, &ma0, &normF2);"
            , "        if (!bad0 && ma0 < 1.0e-13) return true;"
            , "        for (j = 0; j < n_act; j++) {"
            , "            int32_t reg = ctx->work_active[j];"
            , "            double xj = ctx->work_x[j];"
            , "            double ax = fabs(xj);"
            , "            double eps = 1.0e-7 * (ax > 1.0 ? ax : 1.0);"
            , "            zeno_ams_write_f64(sim, reg, xj + eps);"
            , "            for (i = 0; i < m; i++) zeno_ams_write_f64(sim, g_ams_equ_res_regs[i], 0.0);"
            , "            hook(sim, ctx, h, p1, p2, p3); zeno_ams_eval_daes(sim);"
            , "            for (i = 0; i < m; i++) {"
            , "                double fp = zeno_ams_read_f64(sim, g_ams_equ_res_regs[i]);"
            , "                double df = (fp - ctx->work_f[i]) / eps;"
            , "                ctx->work_jac[i * n_act + j] = (isnan(df) || isinf(df)) ? 0.0 : df;"
            , "            }"
            , "            zeno_ams_write_f64(sim, reg, xj);"
            , "        }"
            , "        bool used_direct = false;"
            , "        if (m == n_act && zeno_ams_solve_direct(n_act, ctx->work_jac, ctx->work_f, ctx->work_sys_a, ctx->work_sys_b, ctx->work_dx)) {"
            , "            used_direct = true;"
            , "            for (r = 0; r < n_act; r++) {"
            , "                double cap = 1.0e12 * (1.0 + fabs(ctx->work_x[r]));"
            , "                if (fabs(ctx->work_dx[r]) > cap) { used_direct = false; break; }"
            , "            }"
            , "        }"
            , "        if (!used_direct) {"
            , "            const double lambda = 1.0e-12;"
            , "            for (r = 0; r < n_act; r++) {"
            , "                double rhs = 0.0;"
            , "                for (i = 0; i < m; i++) {"
            , "                    double jir = ctx->work_jac[i * n_act + r];"
            , "                    if (jir != 0.0) rhs -= jir * ctx->work_f[i];"
            , "                }"
            , "                ctx->work_sys_b[r] = rhs;"
            , "                for (c = r; c < n_act; c++) {"
            , "                    double sum = 0.0;"
            , "                    for (i = 0; i < m; i++) {"
            , "                        double jir = ctx->work_jac[i * n_act + r];"
            , "                        if (jir != 0.0) sum += jir * ctx->work_jac[i * n_act + c];"
            , "                    }"
            , "                    double entry = (r == c) ? (sum + lambda) : sum;"
            , "                    ctx->work_sys_a[r * n_act + c] = entry;"
            , "                    if (r != c) ctx->work_sys_a[c * n_act + r] = entry;"
            , "                }"
            , "            }"
            , "            zeno_ams_solve_linear(n_act, ctx->work_sys_a, ctx->work_sys_b, ctx->work_dx);"
            , "        }"
            , "        double lim_sc = 1.0;"
            , "        for (i = 0; i < G_AMS_NUM_LIMITS; i++) {"
            , "            int32_t qr = g_ams_limit_regs[2 * i + 0];"
            , "            double lv = zeno_ams_read_f64(sim, g_ams_limit_regs[2 * i + 1]);"
            , "            if (lv > 0.0) {"
            , "                for (j = 0; j < n_act; j++) {"
            , "                    if (ctx->work_active[j] == qr) {"
            , "                        double adx = fabs(ctx->work_dx[j]);"
            , "                        if (adx > lv) { double s = lv / adx; if (s < lim_sc) lim_sc = s; }"
            , "                    }"
            , "                }"
            , "            }"
            , "        }"
            , "        if (lim_sc < 1.0) { for (j = 0; j < n_act; j++) ctx->work_dx[j] *= lim_sc; }"
            , "        double alpha = 1.0, new_max = 0.0;"
            , "        int tries;"
            , "        for (tries = 0; tries <= 22; tries++) {"
            , "            for (j = 0; j < n_act; j++) {"
            , "                zeno_ams_write_f64(sim, ctx->work_active[j], ctx->work_x[j] + alpha * ctx->work_dx[j]);"
            , "            }"
            , "            bool b_tr = false; double ma_tr = 0.0, n2_tr = 0.0;"
            , "            zeno_ams_eval_sys(sim, ctx, hook, h, p1, p2, p3, false, &b_tr, &ma_tr, &n2_tr);"
            , "            if (!b_tr && (n2_tr < normF2 || tries >= 22)) { new_max = ma_tr; break; }"
            , "            alpha *= 0.5;"
            , "        }"
            , "        double mstep = 0.0, mval = 0.0;"
            , "        for (j = 0; j < n_act; j++) {"
            , "            double st = alpha * fabs(ctx->work_dx[j]);"
            , "            double xv = fabs(zeno_ams_read_f64(sim, ctx->work_active[j]));"
            , "            if (st > mstep) mstep = st;"
            , "            if (xv > mval) mval = xv;"
            , "        }"
            , "        double ref = (mval > 1.0) ? mval : 1.0;"
            , "        if (new_max < 1.0e-9 || (mstep < 1.0e-9 * ref + 1.0e-12 && new_max < 1.0e-3) || (mstep < 1.0e-6 * ref && new_max < 1.0e-5)) {"
            , "            return true;"
            , "        }"
            , "    }"
            , "    return false;"
            , "}"
            , ""
            , "static void zeno_ams_notify_regs(ZenoSim *sim, const int32_t *regs, size_t n) {"
            , "    size_t i;"
            , "    for (i = 0; i < n; i++) { if (regs[i] >= 0) zeno_push_event(sim, regs[i]); }"
            , "}"
            , ""
            , "static void zeno_ams_solve_op(ZenoSim *sim) {"
            , "    ZenoAmsCtx *ctx = (ZenoAmsCtx *)sim->ams_ctx;"
            , "    if (!ctx) return;"
            , "    bool is_first = !ctx->initialized;"
            , "    int k;"
            , "    if (is_first) {"
            , "        for (k = 0; k < G_AMS_NUM_SLEWS; k++) {"
            , "            double v0 = zeno_ams_read_f64(sim, g_ams_slew_regs[4 * k + 0]);"
            , "            ctx->slew_state[k] = v0;"
            , "            zeno_ams_write_f64(sim, g_ams_slew_regs[4 * k + 3], v0);"
            , "        }"
            , "        for (k = 0; k < G_AMS_NUM_RAMPS; k++) {"
            , "            double v0 = zeno_ams_read_f64(sim, g_ams_ramp_regs[4 * k + 0]);"
            , "            ctx->ramp_y[k] = v0; ctx->ramp_last[k] = v0; ctx->ramp_slope[k] = 0.0;"
            , "            zeno_ams_write_f64(sim, g_ams_ramp_regs[4 * k + 3], v0);"
            , "        }"
            , "        for (k = 0; k < G_AMS_NUM_INTEGS; k++) {"
            , "            ctx->integ_state[k] = 0.0;"
            , "            zeno_ams_write_f64(sim, g_ams_integ_dst_regs[k], 0.0);"
            , "        }"
            , "        for (k = 0; k < G_AMS_NUM_DELAYS; k++) {"
            , "            double v0 = zeno_ams_read_f64(sim, g_ams_delay_regs[3 * k + 0]);"
            , "            ctx->delay_wpos[k] = 0; ctx->delay_cnt[k] = 1;"
            , "            size_t base = (size_t)k * ZENO_AMS_DELAY_CAP;"
            , "            ctx->delay_times[base] = sim->sim_time; ctx->delay_vals[base] = v0;"
            , "            zeno_ams_write_f64(sim, g_ams_delay_regs[3 * k + 2], v0);"
            , "        }"
            , "    } else {"
            , "        for (k = 0; k < G_AMS_NUM_SLEWS; k++) zeno_ams_write_f64(sim, g_ams_slew_regs[4 * k + 3], ctx->slew_state[k]);"
            , "        for (k = 0; k < G_AMS_NUM_RAMPS; k++) zeno_ams_write_f64(sim, g_ams_ramp_regs[4 * k + 3], ctx->ramp_y[k]);"
            , "        for (k = 0; k < G_AMS_NUM_INTEGS; k++) zeno_ams_write_f64(sim, g_ams_integ_dst_regs[k], ctx->integ_state[k]);"
            , "        zeno_ams_update_delays(sim, ctx, sim->sim_time);"
            , "    }"
            , "    int n_act = G_AMS_NUM_ALG + G_AMS_NUM_DIFF;"
            , "    for (k = 0; k < G_AMS_NUM_ALG; k++) ctx->work_active[k] = g_ams_alg_regs[k];"
            , "    for (k = 0; k < G_AMS_NUM_DIFF; k++) ctx->work_active[G_AMS_NUM_ALG + k] = g_ams_diff_dot_regs[k];"
            , "    (void)zeno_ams_solve_newton(sim, ctx, n_act, zeno_ams_hook_none, 0.0, 0.0, 0.0, 0.0);"
            , "    if (zeno_ams_eval_ztfs(sim, ctx, sim->sim_time)) {"
            , "        (void)zeno_ams_solve_newton(sim, ctx, n_act, zeno_ams_hook_none, 0.0, 0.0, 0.0, 0.0);"
            , "    }"
            , "    for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "        ctx->committed_q[k] = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "        ctx->committed_dot[k] = zeno_ams_read_f64(sim, g_ams_diff_dot_regs[k]);"
            , "    }"
            , "    if (is_first) {"
            , "        for (k = 0; k < G_AMS_NUM_DELAYS; k++) {"
            , "            double v0 = zeno_ams_read_f64(sim, g_ams_delay_regs[3 * k + 0]);"
            , "            ctx->delay_vals[(size_t)k * ZENO_AMS_DELAY_CAP] = v0;"
            , "            zeno_ams_write_f64(sim, g_ams_delay_regs[3 * k + 2], v0);"
            , "        }"
            , "    }"
            , "    if (G_AMS_NUM_ABOVES > 0) {"
            , "        int32_t abv_chg[G_AMS_NUM_ABOVES > 0 ? G_AMS_NUM_ABOVES : 1];"
            , "        size_t n_abv = zeno_ams_update_aboves(sim, ctx, is_first, abv_chg);"
            , "        zeno_ams_notify_regs(sim, abv_chg, n_abv);"
            , "    }"
            , "    if (is_first && G_AMS_DOMAIN_REG >= 0) {"
            , "        ZenoSlot ds = zeno_mk_i64(ZENO_TAG_ENUM, 1);"
            , "        zeno_write_slot(sim, G_AMS_DOMAIN_REG, &ds);"
            , "        zeno_push_event(sim, G_AMS_DOMAIN_REG);"
            , "    }"
            , "    zeno_ams_notify_regs(sim, g_ams_alg_regs, (size_t)G_AMS_NUM_ALG);"
            , "    zeno_ams_notify_regs(sim, g_ams_diff_q_regs, (size_t)G_AMS_NUM_DIFF);"
            , "    if (sim->ev_count > 0) zeno_finish_event_batch(sim, NULL, 0);"
            , "    ctx->initialized = true;"
            , "    ctx->last_time = sim->sim_time;"
            , "}"
            , ""
            , "static void zeno_ams_commit_step(ZenoSim *sim, ZenoAmsCtx *ctx, int64_t t_next, bool with_diff) {"
            , "    int k;"
            , "    if (with_diff) {"
            , "        for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "            ctx->committed_q[k] = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "            ctx->committed_dot[k] = zeno_ams_read_f64(sim, g_ams_diff_dot_regs[k]);"
            , "        }"
            , "    }"
            , "    for (k = 0; k < G_AMS_NUM_INTEGS; k++) ctx->integ_state[k] = zeno_ams_read_f64(sim, g_ams_integ_dst_regs[k]);"
            , "    for (k = 0; k < G_AMS_NUM_SLEWS; k++) ctx->slew_state[k] = zeno_ams_read_f64(sim, g_ams_slew_regs[4 * k + 3]);"
            , "    zeno_ams_record_delays(sim, ctx, t_next);"
            , "    zeno_record_traj(sim, t_next);"
            , "#if G_FST_SIG_COUNT > 0"
            , "    if (sim->fst_ctx) {"
            , "        int64_t svt = sim->sim_time;"
            , "        sim->sim_time = t_next;"
            , "        sim->sim_delta = 0;"
            , "        zeno_fst_dump_ams_regs((ZenoFstCtx *)sim->fst_ctx, sim, t_next, g_ams_alg_regs, (size_t)G_AMS_NUM_ALG,"
            , "                               with_diff ? g_ams_diff_q_regs : NULL, with_diff ? (size_t)G_AMS_NUM_DIFF : 0U);"
            , "        sim->sim_time = svt;"
            , "    }"
            , "#endif"
            , "}"
            , ""
            , "static int64_t zeno_ams_step_transient(ZenoSim *sim, int64_t target_t, bool *out_above_ev) {"
            , "    *out_above_ev = false;"
            , "    ZenoAmsCtx *ctx = (ZenoAmsCtx *)sim->ams_ctx;"
            , "    if (!ctx || target_t <= sim->sim_time) return target_t;"
            , "    int64_t start_t = sim->sim_time;"
            , "    int64_t span = target_t - start_t;"
            , "    int64_t max_step_fs = (span <= 1000) ? (span > 1 ? span : 1) : (span <= 20000000) ? ((span / 200 > 1000) ? (span / 200) : 1000) : 100000;"
            , "    int n_act = G_AMS_NUM_ALG + G_AMS_NUM_DIFF;"
            , "    int k;"
            , "    for (k = 0; k < G_AMS_NUM_ALG; k++) ctx->work_active[k] = g_ams_alg_regs[k];"
            , "    for (k = 0; k < G_AMS_NUM_DIFF; k++) ctx->work_active[G_AMS_NUM_ALG + k] = g_ams_diff_q_regs[k];"
            , "    if (start_t == 0) zeno_record_traj(sim, 0);"
            , "    const double gamma = 2.0 - sqrt(2.0);"
            , "    const double omg = 1.0 - gamma;"
            , "    const double a2c = (2.0 - gamma) / omg;"
            , "    const double cgc = 1.0 / (gamma * omg);"
            , "    const double c0c = omg / gamma;"
            , "    const double ltec = fabs((-3.0 * gamma * gamma + 4.0 * gamma - 2.0) / (12.0 * (2.0 - gamma)));"
            , "    int64_t t_curr = start_t;"
            , "    int retry = 0;"
            , "    while (t_curr < target_t) {"
            , "        int64_t nxt_ztf = target_t;"
            , "        for (k = 0; k < G_AMS_NUM_ZTFS; k++) {"
            , "            if (ctx->ztfs[k].next_sample < nxt_ztf) nxt_ztf = ctx->ztfs[k].next_sample;"
            , "        }"
            , "        int64_t raw_h = (int64_t)llround(ctx->adaptive_h * 1.0e15);"
            , "        if (raw_h < 1000) raw_h = 1000;"
            , "        int64_t h_cur_fs = (G_AMS_NUM_ABOVES > 0 && max_step_fs < raw_h) ? max_step_fs : raw_h;"
            , "        int64_t t_lim = t_curr + h_cur_fs;"
            , "        if (nxt_ztf < t_lim) t_lim = nxt_ztf;"
            , "        if (target_t < t_lim) t_lim = target_t;"
            , "        int64_t t_next = (t_lim <= t_curr) ? ((t_curr + 1 < target_t) ? (t_curr + 1) : target_t) : t_lim;"
            , "        int64_t dt_fs = t_next - t_curr;"
            , "        double h = (double)dt_fs * 1.0e-15;"
            , "        int64_t dt_g_fs = (int64_t)llround((double)dt_fs * gamma);"
            , "        if (dt_g_fs < 1) dt_g_fs = 1;"
            , "        int64_t t_gamma = (t_curr + dt_g_fs < t_next) ? (t_curr + dt_g_fs) : t_next;"
            , "        double hg = (double)dt_g_fs * 1.0e-15;"
            , "        double a1 = (hg > 1.0e-30) ? (2.0 / hg) : 0.0;"
            , "        double a2 = (h > 1.0e-30) ? (a2c / h) : 0.0;"
            , "        double cg = (h > 1.0e-30) ? (cgc / h) : 0.0;"
            , "        double c0 = (h > 1.0e-30) ? (c0c / h) : 0.0;"
            , "        for (k = 0; k < n_act; k++) ctx->saved_active[k] = zeno_ams_read_f64(sim, ctx->work_active[k]);"
            , "        for (k = 0; k < G_AMS_NUM_RAMPS; k++) { ctx->saved_ramp[3 * k] = ctx->ramp_y[k]; ctx->saved_ramp[3 * k + 1] = ctx->ramp_last[k]; ctx->saved_ramp[3 * k + 2] = ctx->ramp_slope[k]; }"
            , "        for (k = 0; k < G_AMS_NUM_INTEGS; k++) ctx->saved_integ[k] = ctx->integ_state[k];"
            , "        for (k = 0; k < G_AMS_NUM_SLEWS; k++) ctx->saved_slew[k] = ctx->slew_state[k];"
            , "        if (G_AMS_NUM_DIFF <= 0) {"
            , "            zeno_ams_step_ramps(sim, ctx, h);"
            , "            zeno_ams_update_delays(sim, ctx, t_next);"
            , "            (void)zeno_ams_eval_ztfs(sim, ctx, t_next);"
            , "            (void)zeno_ams_solve_newton(sim, ctx, n_act, zeno_ams_hook_alg, h, 0.0, 0.0, 0.0);"
            , "            zeno_ams_hook_alg(sim, ctx, h, 0.0, 0.0, 0.0); zeno_ams_eval_daes(sim);"
            , "            zeno_ams_commit_step(sim, ctx, t_next, false);"
            , "            t_curr = t_next; retry = 0;"
            , "        } else {"
            , "            zeno_ams_step_ramps(sim, ctx, hg);"
            , "            zeno_ams_update_delays(sim, ctx, t_gamma);"
            , "            (void)zeno_ams_eval_ztfs(sim, ctx, t_gamma);"
            , "            bool c1 = zeno_ams_solve_newton(sim, ctx, n_act, zeno_ams_hook_stage1, hg, a1, 0.0, 0.0);"
            , "            zeno_ams_hook_stage1(sim, ctx, hg, a1, 0.0, 0.0); zeno_ams_eval_daes(sim);"
            , "            for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "                ctx->stage_q[k] = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "                ctx->stage_dot[k] = zeno_ams_read_f64(sim, g_ams_diff_dot_regs[k]);"
            , "            }"
            , "            zeno_ams_step_ramps(sim, ctx, omg * h);"
            , "            zeno_ams_update_delays(sim, ctx, t_next);"
            , "            (void)zeno_ams_eval_ztfs(sim, ctx, t_next);"
            , "            bool c2 = zeno_ams_solve_newton(sim, ctx, n_act, zeno_ams_hook_stage2, h, a2, cg, c0);"
            , "            zeno_ams_hook_stage2(sim, ctx, h, a2, cg, c0); zeno_ams_eval_daes(sim);"
            , "            double acc = 0.0;"
            , "            for (k = 0; k < G_AMS_NUM_DIFF; k++) {"
            , "                double x1 = zeno_ams_read_f64(sim, g_ams_diff_q_regs[k]);"
            , "                double xg = ctx->stage_q[k], x0 = ctx->committed_q[k];"
            , "                double d2 = (x1 - xg) / omg, d1 = (xg - x0) / gamma;"
            , "                double err = ltec * fabs(d2 - d1);"
            , "                double mabs = fabs(x1) > fabs(x0) ? fabs(x1) : fabs(x0);"
            , "                double sc = 1.0e-3 * mabs + 1.0e-6;"
            , "                double rat = err / sc;"
            , "                acc += rat * rat;"
            , "            }"
            , "            double err_norm = sqrt(acc / (double)G_AMS_NUM_DIFF);"
            , "            if ((c1 && c2 && err_norm <= 1.0) || retry >= 6 || dt_fs <= 1000) {"
            , "                double fac = 0.9 * pow(err_norm + 1.0e-4, -1.0 / 3.0);"
            , "                if (fac > 2.0) fac = 2.0;"
            , "                if (fac < 0.2) fac = 0.2;"
            , "                double hn = h * fac;"
            , "                if (hn > 1.0e-7) hn = 1.0e-7;"
            , "                if (hn < 1.0e-12) hn = 1.0e-12;"
            , "                ctx->adaptive_h = hn;"
            , "                zeno_ams_commit_step(sim, ctx, t_next, true);"
            , "                t_curr = t_next;"
            , "                retry = 0;"
            , "            } else {"
            , "                for (k = 0; k < n_act; k++) zeno_ams_write_f64(sim, ctx->work_active[k], ctx->saved_active[k]);"
            , "                for (k = 0; k < G_AMS_NUM_RAMPS; k++) { ctx->ramp_y[k] = ctx->saved_ramp[3 * k]; ctx->ramp_last[k] = ctx->saved_ramp[3 * k + 1]; ctx->ramp_slope[k] = ctx->saved_ramp[3 * k + 2]; }"
            , "                for (k = 0; k < G_AMS_NUM_INTEGS; k++) ctx->integ_state[k] = ctx->saved_integ[k];"
            , "                for (k = 0; k < G_AMS_NUM_SLEWS; k++) ctx->slew_state[k] = ctx->saved_slew[k];"
            , "                double fac = 0.5 * pow(err_norm + 1.0e-4, -1.0 / 3.0);"
            , "                if (fac < 0.1) fac = 0.1;"
            , "                double hr = h * fac;"
            , "                if (hr < 1.0e-15) hr = 1.0e-15;"
            , "                ctx->adaptive_h = hr;"
            , "                retry++;"
            , "                continue;"
            , "            }"
            , "        }"
            , "        if (G_AMS_NUM_ABOVES > 0) {"
            , "            int32_t abv_chg[G_AMS_NUM_ABOVES > 0 ? G_AMS_NUM_ABOVES : 1];"
            , "            size_t n_abv = zeno_ams_update_aboves(sim, ctx, false, abv_chg);"
            , "            if (n_abv > 0U) {"
            , "                zeno_ams_notify_regs(sim, abv_chg, n_abv);"
            , "                *out_above_ev = true;"
            , "                ctx->last_time = t_curr;"
            , "                return t_curr;"
            , "            }"
            , "        }"
            , "    }"
            , "    ctx->last_time = target_t;"
            , "    zeno_ams_notify_regs(sim, g_ams_alg_regs, (size_t)G_AMS_NUM_ALG);"
            , "    zeno_ams_notify_regs(sim, g_ams_diff_q_regs, (size_t)G_AMS_NUM_DIFF);"
            , "    return target_t;"
            , "}"
            , ""
            , "static bool zeno_ams_has_waiter(const ZenoSim *sim) {"
            , "    uint32_t pi;"
            , "    for (pi = 0U; pi < (uint32_t)G_NUM_PROCS; pi++) {"
            , "        if (g_ams_waiter_cand[pi] && sim->proc_state[pi] == ZENO_PROC_WAIT &&"
            , "            !sim->proc_has_timeout[pi] && sim->proc_wait_counts[pi] > 0U) return true;"
            , "    }"
            , "    return false;"
            , "}"
            , "#endif"
            , ""
            ]
