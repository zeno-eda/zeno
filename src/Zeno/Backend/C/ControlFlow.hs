{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.ControlFlow
-- Description : C99 control-flow, CombDAG, fanout, and static data emission
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Generates static initialization tables, driver lookup tables, signal fanout
-- and @CombDAG@ adjacency tables, combinational node functions, and resumable
-- @BasicBlock@ CFG state machines for 'LoweredDesign'.
module Zeno.Backend.C.ControlFlow
    ( emitDesignTables
    , emitDesignCode
    , emitDesignCodeShards
    , emitLinearBlockFn
    , cScalarConstVal
    , cTagFromId
    )
where

-- Standard Libraries
import Data.Array (assocs, bounds, elems, (!))
import Data.Bits (setBit, shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', nub, sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe, maybeToList)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Data.Word (Word64, Word8)
import Numeric (showHex)

-- Zeno Modules
import Zeno.Backend.C.Expr
    ( CBlobEntry (..)
    , CCompEntry (..)
    , CCompKey (..)
    , CCompSlot (..)
    , CConstPool (..)
    , CEmitMode (..)
    , emitCondMode
    , emitInstr
    , emitLoadConst
    , emitReadSlotMode
    , escapeCLiteral
    , formatCDouble
    , lookupConstComp
    , regLocAt
    )
import Zeno.Backend.C.RegAccess (emitWriteI64, emitWriteSlotMode, stackLocalName)
import Zeno.Backend.C.Types
    ( CRegBank (..)
    , CRegLoc (..)
    , CStoragePlan (..)
    , CSubEntry (..)
    , CSubRegistry (..)
    , cInt64Lit
    , chunkRows
    , foreignParamCType
    , foreignRetCType
    , lookupSubEntry
    , remapPureInstr
    , sanitizeCIdent
    , showT
    )
import Zeno.Elaboration.IR
    ( BBTerminator (..)
    , BasicBlock (..)
    , CallTarget (..)
    , ClockGatingInfo (..)
    , ClockGuard (..)
    , ForeignCallSpec (..)
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ParamInfo (..)
    , ParamMode (..)
    , ProcessID
    , RampDesc (..)
    , SignalFanout (..)
    , SlewDesc (..)
    , StepLimitDesc (..)
    , TraceSignal (tsIndex)
    , TypeTag (..)
    , Value (..)
    , VecRepKind (..)
    , collectInstsRegs
    , getUses
    , logic9ToWord8
    , lowerProcessBlocks
    )
import Zeno.Lowering.Design
    ( LoweredAMS (..)
    , LoweredCombDAG (..)
    , LoweredCombNode (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , LoweredSubprogram (..)
    , LoweredZtf (..)
    , ParamPassKind (..)
    , ParamSlotSpec (..)
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , vecWordCount
    )

-- | Pack all processes in deterministic initialization-first order.
allProcsOrdered :: LoweredDesign -> [LoweredProcess]
allProcsOrdered ld = maybe id (:) (ldInitProcess ld) (ldProcesses ld)

buildPidToPidx :: [LoweredProcess] -> IM.IntMap Int
buildPidToPidx procs = IM.fromList [(lpID p, pidx) | (pidx, p) <- zip [0 ..] procs]

-- | Emit static metadata tables, constant pools, @zeno_init_values@, and
-- function forward declarations for all subprograms, processes, and @CombDAG@ nodes.
emitDesignTables :: CStoragePlan -> CConstPool -> CSubRegistry -> LoweredDesign -> TB.Builder
emitDesignTables plan pool subReg ld =
    emitRegLocTable plan
        <> emitConstBlobs pool
        <> emitConstComps pool
        <> emitFixedBoundsTable pool
        <> emitEnumFmtsTable pool
        <> emitInitTables plan pool (ldInitValues ld)
        <> emitDriversTable ld
        <> emitTrackedSignalsTable ld
        <> emitFanoutTables pidToPidx ld
        <> emitClockGatingTables (length procs) pidToPidx ld
        <> emitCombTables plan ld
        <> emitProcTables procs
        <> emitFileInitsTable ld
        <> emitSubTables subReg
        <> emitForeignDecls subReg ld
    where
        procs = allProcsOrdered ld
        pidToPidx = buildPidToPidx procs

-- | Emit @extern@ C99 forward declarations for all @VHPIDIRECT@ foreign
-- subprograms invoked anywhere in the lowered design.
emitForeignDecls :: CSubRegistry -> LoweredDesign -> TB.Builder
emitForeignDecls subReg ld
    | Map.null specBySym = mempty
    | otherwise =
        TB.fromText
            $ T.unlines
            $ ["/* VHPIDIRECT Foreign Declarations */"]
                ++ mapMaybe renderDecl (Map.elems specBySym)
                ++ [""]
    where
        subInsts = concatMap (elems . lsubInsts . cseSub) (csrPureSubs subReg ++ csrCoroSubs subReg)
        allInsts =
            concatMap (elems . lpInsts) (allProcsOrdered ld)
                ++ subInsts
                ++ concatMap lcnInstrs (elems (lcdNodes (ldCombDAG ld)))
        specBySym =
            Map.fromList
                [ (fcSymbol sp, sp)
                | Call (NativeIntrinsic (IntrinForeign sp)) _ _ <- allInsts
                ]
        cStdlibDeclared =
            [ "srand"
            , "rand"
            , "abs"
            , "labs"
            , "atoi"
            , "atol"
            , "atof"
            , "exit"
            , "abort"
            , "puts"
            , "putchar"
            , "getchar"
            , "sin"
            , "cos"
            , "tan"
            , "asin"
            , "acos"
            , "atan"
            , "atan2"
            , "sinh"
            , "cosh"
            , "tanh"
            , "exp"
            , "log"
            , "log10"
            , "pow"
            , "sqrt"
            , "ceil"
            , "floor"
            , "fabs"
            , "fmod"
            , "time"
            , "sleep"
            ]
        xopenGuard declLine =
            T.intercalate
                "\n"
                [ "#if !defined(_XOPEN_SOURCE) && !defined(_DEFAULT_SOURCE) && !defined(__APPLE__) && !defined(__FreeBSD__)"
                , declLine
                , "#endif"
                ]
        renderDecl sp
            | sym `elem` cStdlibDeclared = Nothing
            | sym == "random" = Just (xopenGuard "extern long random(void);")
            | sym == "srandom" = Just (xopenGuard "extern void srandom(unsigned int);")
            | otherwise = Just ("extern " <> retTy <> " " <> sym <> "(" <> paramsTy <> ");")
            where
                sym = fcSymbol sp
                retTy = maybe "void" foreignRetCType (fcRet sp)
                paramList = map foreignParamCType (fcArgs sp)
                paramsTy = if null paramList then "void" else T.intercalate ", " paramList

-- | Emit C function bodies for startup init, subprograms, @CombDAG@ nodes, and sequential processes.
emitDesignCode :: Int -> CStoragePlan -> CConstPool -> CSubRegistry -> LoweredDesign -> TB.Builder
emitDesignCode optLevel plan pool subReg ld =
    mconcat (map snd (collectDesignFnUnits optLevel plan pool subReg ld))

-- | Partition emitted C function bodies into up to @numShards@ weight-balanced builders.
emitDesignCodeShards
    :: Int -> Int -> CStoragePlan -> CConstPool -> CSubRegistry -> LoweredDesign -> [TB.Builder]
emitDesignCodeShards numShards optLevel plan pool subReg ld =
    [ mconcat chunks
    | chunks <- IM.elems bucketMap
    , not (null chunks)
    ]
    where
        k = max 1 numShards
        units =
            sortBy
                (\(w1, _) (w2, _) -> compare w2 w1)
                (collectDesignFnUnits optLevel plan pool subReg ld)
        initLoads = IM.fromList [(i, 0 :: Int) | i <- [0 .. k - 1]]
        initBuckets = IM.fromList [(i, [] :: [TB.Builder]) | i <- [0 .. k - 1]]
        (_, bucketMap) = foldl' assignUnit (initLoads, initBuckets) units
        assignUnit (!loads, !buckets) (w, body) =
            let bestIdx = fst (foldl' pickMin (0, maxBound) (IM.toList loads))
                pickMin (!bi, !bw) (i, lw) = if lw < bw then (i, lw) else (bi, bw)
             in ( IM.adjust (+ w) bestIdx loads
                , IM.adjust (body :) bestIdx buckets
                )

collectDesignFnUnits
    :: Int -> CStoragePlan -> CConstPool -> CSubRegistry -> LoweredDesign -> [(Int, TB.Builder)]
collectDesignFnUnits optLevel plan pool subReg ld =
    [emitInitValuesFn optLevel plan pool subReg (ldInitValues ld) (ldInitVecValues ld)]
        ++ emitPureSubFunctions optLevel plan pool subReg
        ++ emitCoroSubFunctions optLevel plan pool subReg
        ++ emitCombFunctions
            optLevel
            plan
            pool
            subReg
            nonStackGlobal
            multiDriverSigs
            combNodes
        ++ emitProcFunctions optLevel plan pool subReg nonStackGlobal procs
    where
        procs = allProcsOrdered ld
        combNodes = elems (lcdNodes (ldCombDAG ld))
        multiDriverSigs = IS.fromList (IM.keys (ldDrivers ld))
        nonStackGlobal = collectGlobalNonStackRegs plan subReg procs combNodes ld

wrapOptTier :: Int -> TB.Builder -> (Int, TB.Builder)
wrapOptTier optLevel body =
    (nLines, wrapped)
    where
        nLines = countBuilderLines body
        wrapped
            | optLevel >= 2 && nLines > 800 = wrapPragma "O1" body
            | otherwise = body
        countBuilderLines =
            TL.foldlChunks (\acc chunk -> acc + T.count "\n" chunk) 0 . TB.toLazyText
        wrapPragma lvl b =
            TB.fromText
                ( "#if defined(__GNUC__) && !defined(__clang__)\n"
                    <> "#pragma GCC push_options\n"
                    <> "#pragma GCC optimize(\""
                    <> lvl
                    <> "\")\n"
                    <> "#endif\n"
                )
                <> b
                <> TB.fromText
                    ( "#if defined(__GNUC__) && !defined(__clang__)\n"
                        <> "#pragma GCC pop_options\n"
                        <> "#endif\n\n"
                    )

emitRegLocTable :: CStoragePlan -> TB.Builder
emitRegLocTable plan =
    TB.fromText
        $ T.unlines
        $ [ "#define G_VEC_TOTAL_WORDS " <> showT (vlTotalWords vl)
          , "#define G_VEC_NEXT_WORDS " <> showT (vlNextTotalWords vl)
          , "#define G_VEC_LAST_WORDS " <> showT (vlLastTotalWords vl)
          , "#define G_VEC_COMB_OLD_WORDS " <> showT (vlCombOldTotalWords vl)
          , "#define G_VEC_NEXT_OFF_LEN " <> showT nextLen
          , "#define G_VEC_LAST_OFF_LEN " <> showT lastLen
          , "#define G_VEC_COMB_OLD_OFF_LEN " <> showT combOldLen
          , "#ifndef ZENO_HDR_ONLY"
          , "ZENO_DATA_DEF const ZenoVecArrayMeta g_vec_arrays[" <> showT (max 1 (length vecArrs)) <> "] = {"
          ]
            ++ ( if null vecArrs
                    then ["    {0U, 0U, 0U, 0U, 0U, 0U}"]
                    else zipWith fmtVecArr [0 ..] vecArrs
               )
            ++ ["};"]
            ++ ( if null compactLocs
                    then []
                    else
                        ("ZENO_DATA_DEF const ZenoRegLoc g_reg_loc[" <> showT compactN <> "] = {")
                            : chunkRows 6 (zipWith fmt [0 ..] compactLocs)
                            ++ ["};"]
               )
            ++ emitVecOffDef "g_vec_next_off" nextLen (vlNextOff vl)
            ++ emitVecOffDef "g_vec_last_off" lastLen (vlLastOff vl)
            ++ emitVecOffDef "g_vec_comb_old_off" combOldLen (vlCombOldOff vl)
            ++ [ "#else"
               , "ZENO_DATA_DECL const ZenoVecArrayMeta g_vec_arrays[" <> showT (max 1 (length vecArrs)) <> "];"
               ]
            ++ [ "ZENO_DATA_DECL const ZenoRegLoc g_reg_loc[" <> showT compactN <> "];"
               | not (null compactLocs)
               ]
            ++ emitVecOffDecl "g_vec_next_off" nextLen
            ++ emitVecOffDecl "g_vec_last_off" lastLen
            ++ emitVecOffDecl "g_vec_comb_old_off" combOldLen
            ++ ["#endif", ""]
            ++ emitRegLocLookupFn total runs
            ++ emitVecOffLookupFn "zeno_vec_next_off" "G_VEC_NEXT_OFF_LEN" "g_vec_next_off"
            ++ emitVecOffLookupFn "zeno_vec_last_off" "G_VEC_LAST_OFF_LEN" "g_vec_last_off"
            ++ emitVecOffLookupFn
                "zeno_vec_comb_old_off"
                "G_VEC_COMB_OLD_OFF_LEN"
                "g_vec_comb_old_off"
            ++ [""]
    where
        total = cspTotalMem plan
        vl = cspVecLayout plan
        vecArrs = cspVecArrays plan
        rawLocs = zip [0 ..] (elems (cspLocations plan))
        runs = selectLargeBankSlotRuns 512 8 rawLocs
        compactLocs = dropRegRuns rawLocs runs
        compactN = length compactLocs

        vecOffLen m = case IM.lookupMax m of
            Just (k, _) | k >= 0 -> k + 1
            _ -> 0

        nextLen = vecOffLen (vlNextOff vl)
        lastLen = vecOffLen (vlLastOff vl)
        combOldLen = vecOffLen (vlCombOldOff vl)

        emitVecOffDef _ 0 _ = []
        emitVecOffDef name len m =
            ("ZENO_DATA_DEF const int32_t " <> name <> "[" <> showT len <> "] = {")
                : chunkRows 16 (zipWith (fmtOff len m) [0 ..] [0 .. len - 1])
                ++ ["};"]

        emitVecOffDecl _ 0 = []
        emitVecOffDecl name len =
            ["ZENO_DATA_DECL const int32_t " <> name <> "[" <> showT len <> "];"]

        fmtVecArr i (_, ainfo) =
            let comma = if i + 1 < length vecArrs then "," else ""
                isLog = if vaiKind ainfo == VecLogic then 1 :: Int else 0
             in "    {"
                    <> showT (vaiWordOff ainfo)
                    <> "U, "
                    <> showT (vaiArrayLen ainfo)
                    <> "U, "
                    <> showT (vaiElemWidth ainfo)
                    <> "U, "
                    <> showT (vaiElemWords ainfo)
                    <> "U, "
                    <> showT (vaiTotalWords ainfo)
                    <> "U, "
                    <> showT isLog
                    <> "U}"
                    <> comma
        fmt i loc =
            let comma = if i + 1 < compactN then "," else ""
             in "{"
                    <> showT (bankId (crlBank loc))
                    <> ","
                    <> showT (tagId (crlTypeTag loc))
                    <> ","
                    <> showT (bankWidth (crlBank loc))
                    <> ","
                    <> showT (crlIndex loc)
                    <> "U}"
                    <> comma
        fmtOff len m i r =
            let comma = if i + 1 < len then "," else ""
                v = IM.findWithDefault (-1) r m
             in showT v <> comma

-- | Identify large contiguous monotonic 'BankSlot' runs so @g_reg_loc[]@ does
-- not need to materialize tens/hundreds of thousands of sequential entries.
selectLargeBankSlotRuns :: Int -> Int -> [(Int, CRegLoc)] -> [(Int, Int, Int)]
selectLargeBankSlotRuns minLen maxRuns indexedLocs =
    sortBy (\a b -> compare (fst3 a) (fst3 b))
        . take maxRuns
        . sortBy (\a b -> compare (runLen b) (runLen a))
        . filter (\r -> runLen r >= minLen)
        $ findRuns Nothing indexedLocs
    where
        fst3 (s, _, _) = s
        runLen (s, e, _) = e - s + 1
        findRuns acc [] = maybe [] (: []) acc
        findRuns acc ((r, loc) : rest)
            | crlBank loc == BankSlot = case acc of
                Just (s, e, base)
                    | r == e + 1 && crlIndex loc == base + (r - s) ->
                        findRuns (Just (s, r, base)) rest
                    | otherwise ->
                        (s, e, base) : findRuns (Just (r, r, crlIndex loc)) rest
                Nothing ->
                    findRuns (Just (r, r, crlIndex loc)) rest
            | otherwise = case acc of
                Just cur -> cur : findRuns Nothing rest
                Nothing -> findRuns Nothing rest

-- | Drop entries covered by sorted disjoint runs in linear time.
dropRegRuns :: [(Int, CRegLoc)] -> [(Int, Int, Int)] -> [CRegLoc]
dropRegRuns [] _ = []
dropRegRuns xs [] = map snd xs
dropRegRuns ((r, loc) : xs) runs@((s, e, _) : rs)
    | r < s = loc : dropRegRuns xs runs
    | r <= e = dropRegRuns xs runs
    | otherwise = dropRegRuns ((r, loc) : xs) rs

-- | Emit @zeno_reg_loc(reg)@ reconstructing elided 'BankSlot' ranges inline.
emitRegLocLookupFn :: Int -> [(Int, Int, Int)] -> [T.Text]
emitRegLocLookupFn total runs =
    [ "static inline ZenoRegLoc zeno_reg_loc(int32_t reg) {"
    , "    if (reg < 0 || (uint32_t)reg >= (uint32_t)" <> showT total <> "U) {"
    , "        ZenoRegLoc z = {ZENO_BANK_SLOT, 0, 0U, 0U};"
    , "        return z;"
    , "    }"
    ]
        ++ bodyLines
        ++ ["}"]
    where
        bodyLines = go 0 0 runs
        go prevEnd skipAcc []
            | prevEnd < total =
                let expr =
                        if skipAcc == 0
                            then "g_reg_loc[reg]"
                            else "g_reg_loc[reg - " <> showT skipAcc <> "]"
                 in ["    return " <> expr <> ";"]
            | otherwise =
                ["    { ZenoRegLoc z = {ZENO_BANK_SLOT, 0, 0U, 0U}; return z; }"]
        go prevEnd skipAcc ((s, e, base) : rest) =
            let prefixLines =
                    if s > prevEnd
                        then
                            let expr =
                                    if skipAcc == 0
                                        then "g_reg_loc[reg]"
                                        else "g_reg_loc[reg - " <> showT skipAcc <> "]"
                             in ["    if (reg < " <> showT s <> ") return " <> expr <> ";"]
                        else []
                offExpr =
                    showT base <> "U + (uint32_t)(reg - " <> showT s <> ")"
                runLine =
                    "    if (reg <= "
                        <> showT e
                        <> ") { ZenoRegLoc r = {ZENO_BANK_SLOT, 0, 0U, "
                        <> offExpr
                        <> "}; return r; }"
                skipAcc' = skipAcc + (e - s + 1)
             in prefixLines ++ [runLine] ++ go (e + 1) skipAcc' rest

-- | Emit a bounds-checked inline lookup helper for a sparse @g_vec_*_off[]@ table.
emitVecOffLookupFn :: T.Text -> T.Text -> T.Text -> [T.Text]
emitVecOffLookupFn fnName lenMacro arrName =
    [ "static inline int32_t " <> fnName <> "(int32_t r) {"
    , "#if " <> lenMacro <> " > 0"
    , "    return (r >= 0 && (uint32_t)r < (uint32_t)" <> lenMacro <> ") ? " <> arrName <> "[r] : -1;"
    , "#else"
    , "    (void)r;"
    , "    return -1;"
    , "#endif"
    , "}"
    ]

bankWidth :: CRegBank -> Int
bankWidth = \case
    BankVecBit w -> w
    BankVecLogic w -> w
    BankVecArrayBit _ ew -> ew
    BankVecArrayLogic _ ew -> ew
    _ -> 0

-- | Emit a @ZENO_DATA_DEF@ / @ZENO_DATA_DECL@ pair guarded by @ZENO_HDR_ONLY@.
emitCDataArray :: T.Text -> T.Text -> Int -> [T.Text] -> [T.Text]
emitCDataArray declPrefix arrName len bodyLines =
    [ "#ifndef ZENO_HDR_ONLY"
    , "ZENO_DATA_DEF " <> declPrefix <> " " <> arrName <> "[" <> showT len <> "] = {"
    ]
        ++ bodyLines
        ++ [ "};"
           , "#else"
           , "ZENO_DATA_DECL " <> declPrefix <> " " <> arrName <> "[" <> showT len <> "];"
           , "#endif"
           ]

-- | Emit a @static const@ C array with an explicit length and body lines.
emitCStaticArray :: T.Text -> T.Text -> Int -> [T.Text] -> [T.Text]
emitCStaticArray elemTy arrName len bodyLines =
    ("static const " <> elemTy <> " " <> arrName <> "[" <> showT len <> "] = {")
        : bodyLines
        ++ ["};"]

-- | Flatten contiguous chunks into a flat element list and @(offset, len)@ spans in O(N).
buildSpanChunks :: [[a]] -> ([a], [(Int, Int)])
buildSpanChunks chunks = (concat (reverse revChunks), reverse revSpans)
    where
        (_, revChunks, revSpans) = foldl' step (0, [], []) chunks
        step (!off, !rc, !rs) xs =
            let len = length xs
             in (off + len, xs : rc, (off, len) : rs)

commaIf :: Int -> Int -> T.Text
commaIf i n = if i + 1 < n then "," else ""

bankId :: CRegBank -> Int
bankId = \case
    BankI64 -> 0
    BankF64 -> 1
    BankU8 -> 2
    BankI32 -> 3
    BankSlot -> 4
    BankVecBit _ -> 5
    BankVecLogic _ -> 6
    BankVecArrayBit _ _ -> 7
    BankVecArrayLogic _ _ -> 8

tagId :: TypeTag -> Int
tagId = \case
    TyInt -> 1
    TyBool -> 2
    TyReal -> 3
    TyEnum -> 4
    TyTime -> 5
    TyString -> 6
    TyArray -> 7
    TyRecord -> 8
    TyBit -> 13
    TyLogic -> 14
    TyBitVector -> 15
    TyLogicVector -> 12
    _ -> 0

emitConstBlobs :: CConstPool -> TB.Builder
emitConstBlobs pool
    | null blobs = mempty
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "#define G_NUM_CONST_BLOBS " <> showT count
              , "#ifndef ZENO_HDR_ONLY"
              ]
                ++ concatMap emitBlobData blobs
                ++ ["ZENO_DATA_DEF const ZenoConstBlob g_const_blobs[" <> showT count <> "] = {"]
                ++ zipWith fmtEntry [0 ..] blobs
                ++ [ "};"
                   , "ZENO_DATA_DEF ZenoGCBytes *g_const_blob_objs[" <> showT count <> "];"
                   , "#else"
                   , "ZENO_DATA_DECL const ZenoConstBlob g_const_blobs[" <> showT count <> "];"
                   , "ZENO_DATA_DECL ZenoGCBytes *g_const_blob_objs[" <> showT count <> "];"
                   , "#endif"
                   , ""
                   ]
    where
        blobs = reverse (ccpRev pool)
        count = length blobs

        emitBlobData (CBlobEntry bid _ bs)
            | BS.null bs = []
            | otherwise =
                [ "static const uint8_t g_blob_bytes_"
                    <> showT bid
                    <> "["
                    <> showT (BS.length bs)
                    <> "] = {"
                    <> T.intercalate ", " (map showT (BS.unpack bs))
                    <> "};"
                ]

        fmtEntry i (CBlobEntry bid subTag bs) =
            let comma = if i + 1 < count then "," else ""
                ptrExpr = if BS.null bs then "NULL" else "g_blob_bytes_" <> showT bid
             in "    {"
                    <> showT subTag
                    <> ", "
                    <> showT (BS.length bs)
                    <> "U, "
                    <> ptrExpr
                    <> "}"
                    <> comma

emitConstComps :: CConstPool -> TB.Builder
emitConstComps pool
    | null comps = mempty
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "#define G_NUM_CONST_COMPS " <> showT count
              , "#ifndef ZENO_HDR_ONLY"
              , "ZENO_DATA_DEF const ZenoConstCompItem g_const_comp_items[" <> showT totalItems <> "] = {"
              ]
                ++ zipWith fmtItem [0 ..] emittedItems
                ++ [ "};"
                   , "ZENO_DATA_DEF const ZenoConstComp g_const_comps[" <> showT count <> "] = {"
                   ]
                ++ zipWith fmtComp [0 ..] compMetas
                ++ [ "};"
                   , "ZENO_DATA_DEF ZenoGC *g_const_comp_objs[" <> showT count <> "];"
                   , "#else"
                   , "ZENO_DATA_DECL const ZenoConstCompItem g_const_comp_items[" <> showT totalItems <> "];"
                   , "ZENO_DATA_DECL const ZenoConstComp g_const_comps[" <> showT count <> "];"
                   , "ZENO_DATA_DECL ZenoGC *g_const_comp_objs[" <> showT count <> "];"
                   , "#endif"
                   , ""
                   ]
    where
        comps = reverse (ccpCompRev pool)
        count = length comps

        groupArr [] = []
        groupArr (x : xs) =
            let (same, rest) = span (== x) xs
             in (fromIntegral (1 + length same) :: Int, x) : groupArr rest

        flatten _ [] = ([], [])
        flatten !off (CCompEntry _ key : rest) =
            let (isRec, origLen, entries) = case key of
                    CKArray vs -> (0 :: Int, length vs, groupArr vs)
                    CKRecord fs -> (1 :: Int, length fs, fs)
                nItems = length entries
                meta = (isRec, origLen, off, nItems)
                (moreMetas, moreItems) = flatten (off + nItems) rest
             in (meta : moreMetas, entries ++ moreItems)

        (compMetas, rawItems) = flatten 0 comps
        emittedItems = if null rawItems then [(1, CCSNull)] else rawItems
        totalItems = length emittedItems

        slotFields = \case
            CCSNull -> ("ZENO_TAG_NULL", 0 :: Int, "INT64_C(0)", "0.0", -1)
            CCSInt v -> ("ZENO_TAG_INT", 0, cInt64Lit v, "0.0", -1)
            CCSTime v -> ("ZENO_TAG_TIME", 0, cInt64Lit v, "0.0", -1)
            CCSBool b -> ("ZENO_TAG_BOOL", 0, if b then "INT64_C(1)" else "INT64_C(0)", "0.0", -1)
            CCSBit b -> ("ZENO_TAG_BIT", 0, "INT64_C(" <> showT b <> ")", "0.0", -1)
            CCSLogic w -> ("ZENO_TAG_LOGIC", 0, "INT64_C(" <> showT w <> ")", "0.0", -1)
            CCSEnum n -> ("ZENO_TAG_ENUM", 0, "INT64_C(" <> showT n <> ")", "0.0", -1)
            CCSFile f -> ("ZENO_TAG_FILE", 0, "INT64_C(" <> showT f <> ")", "0.0", -1)
            CCSHeapRef h -> ("ZENO_TAG_HEAP_REF", 0, "INT64_C(" <> showT h <> ")", "0.0", -1)
            CCSProtected -> ("ZENO_TAG_PROTECTED", 0, "INT64_C(0)", "0.0", -1)
            CCSReal d -> ("ZENO_TAG_REAL", 0, "INT64_C(0)", formatCDouble d, -1)
            CCSStringBlob bid -> ("ZENO_TAG_STRING", 1, "INT64_C(0)", "0.0", bid)
            CCSLogicBlob bid -> ("ZENO_TAG_LOGIC_VECTOR", 1, "INT64_C(0)", "0.0", bid)
            CCSBitBlob bid -> ("ZENO_TAG_BIT_VECTOR", 1, "INT64_C(0)", "0.0", bid)
            CCSRecord cid -> ("ZENO_TAG_RECORD", 2, "INT64_C(0)", "0.0", cid)
            CCSArray cid -> ("ZENO_TAG_ARRAY", 2, "INT64_C(0)", "0.0", cid)

        fmtItem i (repOrKey, sl) =
            let (tg, rKind, iLit, dLit, rId) = slotFields sl
                comma = if i + 1 < totalItems then "," else ""
             in "    {"
                    <> tg
                    <> ", "
                    <> showT rKind
                    <> ", "
                    <> showT (max 0 repOrKey)
                    <> "U, "
                    <> iLit
                    <> ", "
                    <> dLit
                    <> ", "
                    <> showT rId
                    <> "}"
                    <> comma

        fmtComp i (isRec, len, off, nIt) =
            let comma = if i + 1 < count then "," else ""
             in "    {"
                    <> showT isRec
                    <> ", "
                    <> showT len
                    <> "U, "
                    <> showT off
                    <> "U, "
                    <> showT nIt
                    <> "U}"
                    <> comma

partitionInitValues
    :: CStoragePlan
    -> CConstPool
    -> [(MemIndex, Value)]
    -> ( [(Int, Integer)]
       , [(Int, Double)]
       , [(Int, Word8)]
       , [(Int, Int)]
       , [(Int, T.Text, Integer, Double, Int, Int)]
       )
partitionInitValues plan pool initVals =
    (reverse revI64, reverse revF64, reverse revU8, reverse revI32, reverse revSlots)
    where
        (revI64, revF64, revU8, revI32, revSlots) = foldl' step ([], [], [], [], []) initVals

        lookupBlob subTag bs = Map.findWithDefault (-1) (subTag, bs) (ccpMap pool)

        step (!aI64, !aF64, !aU8, !aI32, !aSlots) (reg, val) = case regLocAt plan reg of
            Nothing -> (aI64, aF64, aU8, aI32, aSlots)
            Just (CRegLoc bank idx _) -> case (bank, cScalarConstVal val) of
                (BankI64, Right (t, iv, _)) | t /= 3 -> ((idx, iv) : aI64, aF64, aU8, aI32, aSlots)
                (BankF64, Right (_, _, dv)) -> (aI64, (idx, dv) : aF64, aU8, aI32, aSlots)
                (BankU8, Right (_, iv, _)) ->
                    (aI64, aF64, (idx, fromIntegral iv :: Word8) : aU8, aI32, aSlots)
                (BankI32, Right (_, iv, _)) ->
                    (aI64, aF64, aU8, (idx, fromIntegral iv :: Int) : aI32, aSlots)
                (BankSlot, _) -> case val of
                    VString txt ->
                        let bid = lookupBlob 6 (TE.encodeUtf8 txt)
                         in ( aI64
                            , aF64
                            , aU8
                            , aI32
                            , (idx, "ZENO_TAG_STRING", 0, 0.0, bid, -1) : aSlots
                            )
                    VLogicVector bs ->
                        let bid = lookupBlob 12 bs
                         in ( aI64
                            , aF64
                            , aU8
                            , aI32
                            , (idx, "ZENO_TAG_LOGIC_VECTOR", 0, 0.0, bid, -1) : aSlots
                            )
                    VBitVector bs ->
                        let bid = lookupBlob 15 bs
                         in ( aI64
                            , aF64
                            , aU8
                            , aI32
                            , (idx, "ZENO_TAG_BIT_VECTOR", 0, 0.0, bid, -1) : aSlots
                            )
                    VArray _
                        | Just (tg, cid) <- lookupConstComp val pool ->
                            (aI64, aF64, aU8, aI32, (idx, tg, 0, 0.0, -1, cid) : aSlots)
                    VRecordVal _
                        | Just (tg, cid) <- lookupConstComp val pool ->
                            (aI64, aF64, aU8, aI32, (idx, tg, 0, 0.0, -1, cid) : aSlots)
                    _ -> case cScalarConstVal val of
                        Right (tagIdVal, iv, dv) ->
                            ( aI64
                            , aF64
                            , aU8
                            , aI32
                            , (idx, cTagFromId tagIdVal, iv, dv, -1, -1) : aSlots
                            )
                        Left _ -> (aI64, aF64, aU8, aI32, aSlots)
                _ -> (aI64, aF64, aU8, aI32, aSlots)

-- | Convert a statically-known scalar IR 'Value' to @(tagId, intVal, dblVal)@.
cScalarConstVal :: Value -> Either () (Int, Integer, Double)
cScalarConstVal = \case
    VInt v -> Right (1, toInteger v, 0.0)
    VBool b -> Right (2, if b then 1 else 0, 0.0)
    VReal d -> Right (3, 0, d)
    VEnum n -> Right (4, toInteger n, 0.0)
    VTime v -> Right (5, toInteger v, 0.0)
    VFile f -> Right (10, toInteger f, 0.0)
    VBit b -> Right (13, toInteger (fromEnum b), 0.0)
    VLogic l -> Right (14, toInteger (logic9ToWord8 l), 0.0)
    VHeapRef h -> Right (17, toInteger h, 0.0)
    VNull -> Right (0, 0, 0.0)
    _ -> Left ()

-- | Map internal scalar tag ID to C @ZenoTag@ enumerator name.
cTagFromId :: Int -> T.Text
cTagFromId = \case
    1 -> "ZENO_TAG_INT"
    2 -> "ZENO_TAG_BOOL"
    3 -> "ZENO_TAG_REAL"
    4 -> "ZENO_TAG_ENUM"
    5 -> "ZENO_TAG_TIME"
    10 -> "ZENO_TAG_FILE"
    13 -> "ZENO_TAG_BIT"
    14 -> "ZENO_TAG_LOGIC"
    17 -> "ZENO_TAG_HEAP_REF"
    _ -> "ZENO_TAG_NULL"

emitInitTables :: CStoragePlan -> CConstPool -> [(MemIndex, Value)] -> TB.Builder
emitInitTables plan pool initVals =
    TB.fromText
        $ T.unlines
        $ emitBank "G_NUM_INIT_I64" "ZenoInitI64" "g_init_i64" i64s fmtI64
            ++ emitBank "G_NUM_INIT_F64" "ZenoInitF64" "g_init_f64" f64s fmtF64
            ++ emitBank "G_NUM_INIT_U8" "ZenoInitU8" "g_init_u8" u8s fmtU8
            ++ emitBank "G_NUM_INIT_I32" "ZenoInitI32" "g_init_i32" i32s fmtI32
            ++ emitBank "G_NUM_INIT_SLOTS" "ZenoInitSlot" "g_init_slots" slots fmtSlot
            ++ [""]
    where
        (i64s, f64s, u8s, i32s, slots) = partitionInitValues plan pool initVals

        emitBank macro tyName arrName xs fmt
            | null xs = []
            | otherwise =
                ("#define " <> macro <> " " <> showT len)
                    : emitCDataArray ("const " <> tyName) arrName len (zipWith (fmt len) [0 ..] xs)
            where
                len = length xs

        fmtI64 n i (idx, v) =
            "    {" <> showT idx <> "U, " <> cInt64Lit v <> "}" <> commaIf i n
        fmtF64 n i (idx, v) =
            "    {" <> showT idx <> "U, " <> formatCDouble v <> "}" <> commaIf i n
        fmtU8 n i (idx, v) =
            "    {" <> showT idx <> "U, " <> showT v <> "}" <> commaIf i n
        fmtI32 n i (idx, v) =
            "    {" <> showT idx <> "U, " <> showT v <> "}" <> commaIf i n
        fmtSlot n i (idx, tg, iv, dv, bid, cid) =
            "    {"
                <> showT idx
                <> "U, "
                <> tg
                <> ", "
                <> cInt64Lit iv
                <> ", "
                <> formatCDouble dv
                <> ", "
                <> showT bid
                <> ", "
                <> showT cid
                <> "}"
                <> commaIf i n

emitInitValuesFn
    :: Int
    -> CStoragePlan
    -> CConstPool
    -> CSubRegistry
    -> [(MemIndex, Value)]
    -> [(MemIndex, [Word64])]
    -> (Int, TB.Builder)
emitInitValuesFn optLevel plan pool subReg initVals initVecVals =
    wrapOptTier optLevel fnBody
    where
        vl = cspVecLayout plan
        initOffOf reg = case (IM.lookup reg (vlRegs vl), IM.lookup reg (vlVecArrays vl)) of
            (Just info, _) -> Just (vsiWordOff info)
            (_, Just ainfo) -> Just (vaiWordOff ainfo)
            _ -> Nothing
        vecWordInits =
            [ ( off + k
              , IM.findWithDefault (-1) reg (vlLastOff vl)
                    + (if IM.member reg (vlLastOff vl) then k else 0)
              , w
              )
            | (reg, ws) <- IM.toAscList (IM.fromList initVecVals)
            , Just off <- [initOffOf reg]
            , (k, w) <- zip [0 ..] ws
            , w /= 0
            ]
        nVecInits = length vecWordInits
        hasVecInits = not (null vecWordInits)
        vecInitDecls
            | not hasVecInits = []
            | otherwise =
                "typedef struct { uint32_t off; int32_t last_off; uint64_t val; } ZenoInitVecWord;"
                    : emitCStaticArray
                        "ZenoInitVecWord"
                        "g_init_vec_words"
                        nVecInits
                        (zipWith fmtVecInit [0 ..] vecWordInits)
        fmtVecInit idx (off, loff, w) =
            "    {"
                <> showT off
                <> "U, "
                <> showT (if loff >= 0 then loff else -1)
                <> ", UINT64_C("
                <> showT w
                <> ")}"
                <> commaIf idx nVecInits
        fnBody =
            TB.fromText
                ( T.unlines $
                    vecInitDecls
                        ++ [ "ZENO_DESIGN_FN void zeno_init_values(ZenoSim *sim) {"
                           , "    (void)sim;"
                           ]
                        ++ ["    size_t i;" | anyNonEmpty || hasVecInits]
                        ++ concat
                            [ [ "    for (i = 0; i < (size_t)" <> showT nVecInits <> "U; i++) {"
                              , "        sim->g_vec[g_init_vec_words[i].off] = g_init_vec_words[i].val;"
                              , "        if (g_init_vec_words[i].last_off >= 0)"
                                    <> " sim->sig_last_vec[g_init_vec_words[i].last_off] = g_init_vec_words[i].val;"
                              , "    }"
                              ]
                            | hasVecInits
                            ]
                        ++ [ "    (void)sub_pure_" <> showT (cseIndex e) <> ";"
                           | e <- csrPureSubs subReg
                           ]
                        ++ ["    (void)g_sub_metas;" | not (null (csrCoroSubs subReg))]
                        ++ emitConstInitLoops hasBlobs hasComps
                        ++ [ "    for (i = 0; i < (size_t)G_NUM_INIT_I64; i++) sim->g_i64[g_init_i64[i].idx] = g_init_i64[i].val;"
                           | not (null i64s)
                           ]
                        ++ [ "    for (i = 0; i < (size_t)G_NUM_INIT_F64; i++) sim->g_f64[g_init_f64[i].idx] = g_init_f64[i].val;"
                           | not (null f64s)
                           ]
                        ++ [ "    for (i = 0; i < (size_t)G_NUM_INIT_U8; i++) sim->g_u8[g_init_u8[i].idx] = g_init_u8[i].val;"
                           | not (null u8s)
                           ]
                        ++ [ "    for (i = 0; i < (size_t)G_NUM_INIT_I32; i++) sim->g_i32[g_init_i32[i].idx] = g_init_i32[i].val;"
                           | not (null i32s)
                           ]
                        ++ concat
                            [ [ "    for (i = 0; i < (size_t)G_NUM_INIT_SLOTS; i++) {"
                              , "        const ZenoInitSlot *is = &g_init_slots[i];"
                              ]
                                ++ concat
                                    [ [ "        if (is->comp_id >= 0) {"
                                      , "            zeno_slot_set_gc(&sim->g_slots[is->idx], is->tag, g_const_comp_objs[is->comp_id]);"
                                      , "        } else"
                                      ]
                                    | hasComps
                                    ]
                                ++ concat
                                    [ [ "        if (is->blob_id >= 0) {"
                                      , "            zeno_slot_set_gc(&sim->g_slots[is->idx], is->tag, (ZenoGC *)g_const_blob_objs[is->blob_id]);"
                                      , "        } else"
                                      ]
                                    | hasBlobs
                                    ]
                                ++ [ "        if (is->tag == ZENO_TAG_REAL) {"
                                   , "            zeno_slot_set_f64(&sim->g_slots[is->idx], is->d);"
                                   , "        } else if (is->tag == ZENO_TAG_NULL) {"
                                   , "            zeno_slot_clear(&sim->g_slots[is->idx]);"
                                   , "        } else {"
                                   , "            zeno_slot_set_i64(&sim->g_slots[is->idx], is->tag, is->i);"
                                   , "            if (is->tag == ZENO_TAG_HEAP_REF && is->i > 0) zeno_mark_gslot_dirty(sim, is->idx);"
                                   , "        }"
                                   , "    }"
                                   ]
                            | not (null slots)
                            ]
                )
                <> compInitStmts
                <> TB.fromText "}\n\n"
        (i64s, f64s, u8s, i32s, slots) = partitionInitValues plan pool initVals
        hasBlobs = ccpNextId pool > 0
        hasComps = ccpCompNextId pool > 0
        anyNonEmpty =
            hasBlobs
                || hasComps
                || not (null i64s && null f64s && null u8s && null i32s && null slots)
        isUnpackedCompositeInit v = case v of
            VMirrorVal _ -> True
            VArray _ -> lookupConstComp v pool == Nothing
            VRecordVal _ -> lookupConstComp v pool == Nothing
            _ -> False
        compInitStmts =
            mconcat
                [ emitLoadConst plan pool ModePureSub v r
                | (r, v) <- initVals
                , isUnpackedCompositeInit v
                ]

emitDriversTable :: LoweredDesign -> TB.Builder
emitDriversTable ld =
    TB.fromText
        $ T.unlines
        $ [ "#define G_NUM_DRIVERS " <> showT nDrv
          , "#ifndef ZENO_HDR_ONLY"
          , "ZENO_DATA_DEF const ZenoDriverEntry g_drivers[" <> showT (max 1 nDrv) <> "] = {"
          ]
            ++ (if null entries then ["    {0, 0, 0}"] else zipWith fmt [0 ..] entries)
            ++ [ "};"
               , "#else"
               , "ZENO_DATA_DECL const ZenoDriverEntry g_drivers[" <> showT (max 1 nDrv) <> "];"
               , "#endif"
               , ""
               ]
    where
        unsorted =
            [ (sig, pid, drv)
            | (sig, m) <- IM.toList (ldDrivers ld)
            , (pid, drv) <- IM.toList m
            ]
        entries = sortBy (\(s1, p1, _) (s2, p2, _) -> compare (s1, p1) (s2, p2)) unsorted
        nDrv = length entries
        fmt i (s, p, d) =
            "    {"
                <> showT s
                <> ", "
                <> showT p
                <> ", "
                <> showT d
                <> "}"
                <> (if i + 1 < nDrv then "," else "")

emitConstInitLoops :: Bool -> Bool -> [T.Text]
emitConstInitLoops hasBlobs hasComps =
    blobLoop ++ compLoop ++ staticGcReset
    where
        blobLoop
            | not hasBlobs = []
            | otherwise =
                [ "    for (i = 0; i < (size_t)G_NUM_CONST_BLOBS; i++) {"
                , "        ZenoGCBytes *b = zeno_gc_alloc_bytes(sim, g_const_blobs[i].sub_tag,"
                    <> " g_const_blobs[i].len, g_const_blobs[i].data);"
                , "        b->hdr.gc_static = 1;"
                , "        g_const_blob_objs[i] = b;"
                , "    }"
                ]
        mkAssign targetExpr =
            ["                ZenoSlot *dst = " <> targetExpr <> ";"]
                ++ [ "                if (it->ref_kind == 1) zeno_slot_set_gc(dst, it->tag,"
                        <> " (ZenoGC *)g_const_blob_objs[it->ref_id]);"
                   | hasBlobs
                   ]
                ++ [ "                "
                        <> (if hasBlobs then "else " else "")
                        <> "if (it->ref_kind == 2) zeno_slot_set_gc(dst, it->tag,"
                        <> " g_const_comp_objs[it->ref_id]);"
                   , "                else if (it->tag == ZENO_TAG_REAL) zeno_slot_set_f64(dst, it->d);"
                   , "                else if (it->tag != ZENO_TAG_NULL) zeno_slot_set_i64(dst, it->tag, it->i);"
                   ]
        compLoop
            | not hasComps = []
            | otherwise =
                [ "    for (i = 0; i < (size_t)G_NUM_CONST_COMPS; i++) {"
                , "        const ZenoConstComp *cc = &g_const_comps[i];"
                , "        uint32_t j;"
                , "        if (cc->is_record) {"
                , "            ZenoGCRecord *rec = zeno_gc_alloc_record(sim, cc->len);"
                , "            rec->hdr.len = cc->len;"
                , "            rec->hdr.gc_static = 1;"
                , "            for (j = 0; j < cc->items_len; j++) {"
                , "                const ZenoConstCompItem *it = &g_const_comp_items[cc->items_off + j];"
                , "                rec->fields[j].key = (int32_t)it->repeat_or_key;"
                ]
                    ++ mkAssign "&rec->fields[j].val"
                    ++ [ "            }"
                       , "            g_const_comp_objs[i] = &rec->hdr;"
                       , "        } else {"
                       , "            ZenoGCArray *arr = zeno_gc_alloc_array(sim, ZENO_GC_ARRAY, cc->len);"
                       , "            arr->hdr.gc_static = 1;"
                       , "            uint32_t pos = 0;"
                       , "            for (j = 0; j < cc->items_len; j++) {"
                       , "                const ZenoConstCompItem *it = &g_const_comp_items[cc->items_off + j];"
                       , "                uint32_t r;"
                       , "                for (r = 0; r < it->repeat_or_key; r++) {"
                       ]
                    ++ map ("    " <>) (mkAssign "&arr->elems[pos++]")
                    ++ [ "                }"
                       , "            }"
                       , "            g_const_comp_objs[i] = &arr->hdr;"
                       , "        }"
                       , "    }"
                       ]
        staticGcReset
            | not (hasBlobs || hasComps) = []
            | otherwise =
                [ "    sim->gc_static_head = sim->gc_head;"
                , "    sim->gc_head = NULL;"
                , "    sim->gc_count = 0;"
                , "    sim->gc_bytes = 0;"
                ]

emitTrackedSignalsTable :: LoweredDesign -> TB.Builder
emitTrackedSignalsTable ld =
    TB.fromText
        $ T.unlines
        $ ("#define G_MAX_TRACKED_SIG " <> showT maxTracked)
            : emitCDataArray
                "const uint8_t"
                "g_tracked_sigs"
                lenArr
                ( chunkRows
                    32
                    ( zipWith
                        fmt
                        [0 .. lenArr - 1]
                        [if IS.member r tracked then (1 :: Int) else 0 | r <- [0 .. lenArr - 1]]
                    )
                )
            ++ [""]
    where
        tracked = ldTrackedSignals ld
        maxTracked = maybe (-1) fst (IS.maxView tracked)
        lenArr = max 1 (maxTracked + 1)
        fmt i v = showT v <> commaIf i lenArr

emitFanoutTables :: IM.IntMap Int -> LoweredDesign -> TB.Builder
emitFanoutTables pidToPidx ld =
    TB.fromText
        $ T.unlines
        $ [ "#define G_MAX_FANOUT_SIG " <> showT maxSig
          , "#ifndef ZENO_HDR_ONLY"
          , "static const uint32_t g_fanout_static_pids[" <> showT (max 1 (length flatStatic)) <> "] = {"
          ]
            ++ ( if null flatStatic
                    then ["    0U"]
                    else chunkRows 16 (zipWith (fmtU32 (length flatStatic)) [0 ..] flatStatic)
               )
            ++ ["};"]
            ++ [ "static const uint32_t g_fanout_dyn_pids["
                    <> showT (max 1 (length flatDyn))
                    <> "] = {"
               ]
            ++ ( if null flatDyn
                    then ["    0U"]
                    else chunkRows 16 (zipWith (fmtU32 (length flatDyn)) [0 ..] flatDyn)
               )
            ++ ["};"]
            ++ ["static const ZenoFanoutSpan g_fanout_spans[" <> showT arrLen <> "] = {"]
            ++ chunkRows 6 (zipWith fmtSpan [0 ..] spans)
            ++ ["};", "#endif", ""]
    where
        fanArr = ldSignalFanout ld
        (fLo, fHi) = bounds fanArr
        maxSig = max (-1) fHi
        arrLen = max 1 (maxSig + 1)
        toDenseList pids = [pidx | pid <- pids, Just pidx <- [IM.lookup pid pidToPidx]]

        stepBuild (!sOff, !dOff, !revS, !revD, !revSpans) r =
            let sf = if r >= fLo && r <= fHi then fanArr ! r else SignalFanout [] [] False
                sList = toDenseList (sfStatic sf)
                dList = toDenseList (sfDynamic sf)
                sLen = length sList
                dLen = length dList
                sp = (sOff, sLen, dOff, dLen)
             in (sOff + sLen, dOff + dLen, sList : revS, dList : revD, sp : revSpans)

        (_, _, revStaticChunks, revDynChunks, revSpans) =
            foldl' stepBuild (0, 0, [], [], []) [0 .. arrLen - 1]
        flatStatic = concat (reverse revStaticChunks)
        flatDyn = concat (reverse revDynChunks)
        spans = reverse revSpans

        fmtU32 n i v = showT v <> "U" <> (if i + 1 < n then "," else "")
        fmtSpan i (so, sl, dlOff, dl) =
            "{"
                <> showT so
                <> "U,"
                <> showT sl
                <> "U,"
                <> showT dlOff
                <> "U,"
                <> showT dl
                <> "U}"
                <> (if i + 1 < arrLen then "," else "")

-- | Emit flat clock-gating and rising-edge bitmask tables for the runtime.
emitClockGatingTables :: Int -> IM.IntMap Int -> LoweredDesign -> TB.Builder
emitClockGatingTables nProcs pidToPidx ld
    | null clockSigs =
        TB.fromText $
            T.unlines
                [ "#define G_NUM_CLK_DOMAINS 0"
                , "#define G_CLK_WORDS 1"
                , "#define G_NUM_CLK_GUARDS 0"
                , "#define G_MAX_CLK_SIG -1"
                , ""
                ]
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "#define G_NUM_CLK_DOMAINS " <> showT nDomains
              , "#define G_CLK_WORDS " <> showT clkWords
              , "#define G_NUM_CLK_GUARDS " <> showT nGuards
              , "#define G_MAX_CLK_SIG " <> showT maxClkSig
              , "#ifndef ZENO_HDR_ONLY"
              , "static const int32_t g_clock_domain[" <> showT sigArrLen <> "] = {"
              ]
                ++ chunkRows 16 (zipWith fmtI32 [0 ..] domBySig)
                ++ [ "};"
                   , "static const uint64_t g_clock_rising_mask["
                        <> showT (nDomains * clkWords)
                        <> "] = {"
                   ]
                ++ chunkRows 4 (zipWith fmtU64 [0 ..] risingMaskWords)
                ++ ["};"]
                ++ guardDecls
                ++ ["#endif", ""]
    where
        cgi = ldClockGuards ld
        clockSigs = sort (nub (map cgClockSig (cgiGuards cgi) ++ IM.keys (cgiRisingEdge cgi)))
        nDomains = length clockSigs
        clkWords = max 1 ((nProcs + 63) `div` 64)
        sigToDom = IM.fromList (zip clockSigs [0 ..])

        validGuards = mapMaybe encodeGuard (cgiGuards cgi)
        encodeGuard (ClockGuard clk conds pid) = do
            dom <- IM.lookup clk sigToDom
            pidx <- IM.lookup pid pidToPidx
            scConds <-
                traverse
                    ( \(gs, v) ->
                        (\sc -> (gs, sc)) <$> either (const Nothing) Just (cScalarConstVal v)
                    )
                    conds
            if null scConds then Nothing else Just (dom, pidx, scConds)

        nGuards = length validGuards
        allGuardSigs = [gs | (_, _, cs) <- validGuards, (gs, _) <- cs]
        maxClkSig = maximum (0 : clockSigs ++ allGuardSigs)
        sigArrLen = maxClkSig + 1
        domBySig = [IM.findWithDefault (-1) s sigToDom | s <- [0 .. maxClkSig]]

        risingInitMap = IM.fromList [(w, 0 :: Word64) | w <- [0 .. nDomains * clkWords - 1]]
        risingMap =
            foldl'
                ( \acc (clk, pidSet) ->
                    case IM.lookup clk sigToDom of
                        Nothing -> acc
                        Just dom ->
                            foldl'
                                ( \m pid ->
                                    case IM.lookup pid pidToPidx of
                                        Nothing -> m
                                        Just pidx ->
                                            let wIdx = dom * clkWords + (pidx `shiftR` 6)
                                             in IM.adjust (`setBit` (pidx .&. 63)) wIdx m
                                )
                                acc
                                (IS.toList pidSet)
                )
                risingInitMap
                (IM.toList (cgiRisingEdge cgi))
        risingMaskWords = [IM.findWithDefault 0 w risingMap | w <- [0 .. nDomains * clkWords - 1]]

        (guardEntries, flatConds) = buildGuardLists 0 validGuards
        buildGuardLists _ [] = ([], [])
        buildGuardLists off ((dom, pidx, cs) : rest) =
            let len = length cs
                (gs, allC) = buildGuardLists (off + len) rest
             in ((dom, pidx, off, len) : gs, cs ++ allC)

        listenersBySig =
            foldl'
                ( \acc (gi, (_, _, cs)) ->
                    foldl' (\m (gs, _) -> IM.insertWith (++) gs [gi] m) acc (nubOnSig cs)
                )
                IM.empty
                (zip [0 ..] validGuards)
        nubOnSig cs = nub [(gs, ()) | (gs, _) <- cs]

        (flatListenerIdxs, listenerSpans) =
            buildSpanChunks
                [reverse (IM.findWithDefault [] s listenersBySig) | s <- [0 .. maxClkSig]]

        guardDecls
            | nGuards == 0 = []
            | otherwise =
                emitCStaticArray
                    "ZenoClkCond"
                    "g_clk_conds"
                    (length flatConds)
                    (zipWith fmtCond [0 ..] flatConds)
                    ++ emitCStaticArray
                        "ZenoClkGuard"
                        "g_clk_guards"
                        nGuards
                        (zipWith fmtGuard [0 ..] guardEntries)
                    ++ emitCStaticArray
                        "uint32_t"
                        "g_guard_listener_indices"
                        (max 1 (length flatListenerIdxs))
                        ( if null flatListenerIdxs
                            then ["    0U"]
                            else chunkRows 16 (zipWith fmtU32Ln [0 ..] flatListenerIdxs)
                        )
                    ++ emitCStaticArray
                        "ZenoSpan"
                        "g_guard_spans"
                        sigArrLen
                        (chunkRows 8 (zipWith fmtSpan [0 ..] listenerSpans))

        fmtI32 i v = showT v <> commaIf i sigArrLen
        fmtU64 i v =
            "UINT64_C(0x" <> T.pack (showHex v "") <> ")" <> commaIf i (nDomains * clkWords)
        fmtU32Ln i v = showT v <> "U" <> commaIf i (length flatListenerIdxs)
        fmtSpan i (off, len) = "{" <> showT off <> "U," <> showT len <> "U}" <> commaIf i sigArrLen
        fmtGuard i (dom, pidx, off, len) =
            "    {"
                <> showT dom
                <> ", "
                <> showT pidx
                <> "U, "
                <> showT off
                <> "U, "
                <> showT len
                <> "U}"
                <> commaIf i nGuards
        fmtCond i (gs, (tId, iv, dv)) =
            "    {"
                <> showT gs
                <> ", "
                <> cTagFromId tId
                <> ", "
                <> cInt64Lit iv
                <> ", "
                <> formatCDouble dv
                <> "}"
                <> commaIf i (length flatConds)

emitCombTables :: CStoragePlan -> LoweredDesign -> TB.Builder
emitCombTables plan ld =
    TB.fromText
        $ T.unlines
        $ [ "#define G_NUM_COMB_NODES " <> showT numNodes
          , "#define G_COMB_MAX_LEVEL " <> showT maxLvl
          , "#define G_COMB_ORDER_LEN " <> showT (length ordList)
          , "#define G_MAX_COMB_TARGETS " <> showT maxTgts
          , "#define G_MAX_COMB_SIG " <> showT maxDepSig
          , "#ifndef ZENO_HDR_ONLY"
          ]
            ++ map
                (\n -> "ZENO_RT_DECL void comb_fn_" <> showT (lcnID n) <> "(ZenoSim *sim);")
                nodes
            ++ emitCStaticArray
                "ZenoCombTargetMeta"
                "g_comb_targets"
                (max 1 (length flatTargets))
                ( if null flatTargets
                    then ["    {-1, 4U, 0U, 0U, 0U, -1}"]
                    else zipWith (fmtTargetMeta (length flatTargets)) [0 ..] flatTargets
                )
            ++ emitCStaticArray
                "ZenoCombNodeMeta"
                "g_comb_nodes"
                (max 1 numNodes)
                ( if null nodes
                    then ["    {NULL, -1, -1, 0U, 0U, 4U, 0U, 0U, 0U, -1}"]
                    else zipWith fmtNode [0 ..] nodeMeta
                )
            ++ concat
                [ emitCStaticArray
                    "uint32_t"
                    "g_comb_order"
                    (length ordList)
                    (chunkRows 16 (zipWith (fmtU32 (length ordList)) [0 ..] ordList))
                | not (null ordList)
                ]
            ++ emitCStaticArray
                "uint32_t"
                "g_sig_comb_dep_ids"
                (max 1 (length flatDeps))
                ( if null flatDeps
                    then ["    0U"]
                    else chunkRows 16 (zipWith (fmtU32 (length flatDeps)) [0 ..] flatDeps)
                )
            ++ emitCStaticArray
                "ZenoSpan"
                "g_sig_comb_deps"
                depLen
                (chunkRows 8 (zipWith fmtSpan [0 ..] depSpans))
            ++ ["#endif", ""]
    where
        dag = ldCombDAG ld
        vl = cspVecLayout plan
        nodes = elems (lcdNodes dag)
        numNodes = length nodes
        maxLvl = lcdMaxLevel dag
        ordList = lcdOrder dag
        maxTgts = foldl' (\acc n -> max acc (length (lcnTargets n))) 0 nodes

        primaryMeta ptgt
            | ptgt >= 0
            , Just (CRegLoc bank idx ttag) <- regLocAt plan ptgt =
                let coff = IM.findWithDefault (-1) ptgt (vlCombOldOff vl)
                    (pIdx, pNw) = case bank of
                        BankVecBit w -> (idx, vecWordCount VecBit w)
                        BankVecLogic w -> (idx, vecWordCount VecLogic w)
                        BankVecArrayBit _ _ -> case IM.lookup ptgt (vlVecArrays vl) of
                            Just ai -> (vaiWordOff ai, vaiTotalWords ai)
                            Nothing -> (idx, 0)
                        BankVecArrayLogic _ _ -> case IM.lookup ptgt (vlVecArrays vl) of
                            Just ai -> (vaiWordOff ai, vaiTotalWords ai)
                            Nothing -> (idx, 0)
                        _ -> (idx, 0)
                 in (bankId bank, tagId ttag, pIdx, pNw, coff)
            | otherwise = (4, 0, 0, 0, -1)

        (flatTargets, targetSpans) = buildSpanChunks (map lcnTargets nodes)
        nodeMeta =
            [ (lcnID n, lcnLevel n, lcnTarget n, toff, tlen, primaryMeta (lcnTarget n))
            | (n, (toff, tlen)) <- zip nodes targetSpans
            ]

        depArr = lcdSignalDepsArray dag
        (dLo, dHi) = bounds depArr
        maxDepSig = max (-1) (lcdMaxSig dag)
        depLen = max 1 (maxDepSig + 1)
        (flatDeps, depSpans) =
            buildSpanChunks
                [if r >= dLo && r <= dHi then depArr ! r else [] | r <- [0 .. depLen - 1]]

        fmtU32 n i v = showT v <> "U" <> commaIf i n
        fmtTargetMeta n i tgt =
            let (pBank, pTag, pIdx, pNw, pCoff) = primaryMeta tgt
             in "    {"
                    <> showT tgt
                    <> ", "
                    <> showT pBank
                    <> "U, "
                    <> showT pTag
                    <> "U, "
                    <> showT pIdx
                    <> "U, "
                    <> showT pNw
                    <> "U, "
                    <> showT pCoff
                    <> "}"
                    <> commaIf i n
        fmtNode i (nid, lvl, ptgt, toff, tlen, (pBank, pTag, pIdx, pNw, pCoff)) =
            "    {comb_fn_"
                <> showT nid
                <> ", "
                <> showT lvl
                <> ", "
                <> showT ptgt
                <> ", "
                <> showT toff
                <> "U, "
                <> showT tlen
                <> "U, "
                <> showT pBank
                <> "U, "
                <> showT pTag
                <> "U, "
                <> showT pIdx
                <> "U, "
                <> showT pNw
                <> "U, "
                <> showT pCoff
                <> "}"
                <> commaIf i numNodes
        fmtSpan i (off, len) = "{" <> showT off <> "U," <> showT len <> "U}" <> commaIf i depLen

emitProcTables :: [LoweredProcess] -> TB.Builder
emitProcTables procs =
    TB.fromText
        $ T.unlines
        $ [ "#define G_NUM_PROCS " <> showT numProcs
          , "ZENO_RT_DECL void zeno_init_values(ZenoSim *sim);"
          , "#ifndef ZENO_HDR_ONLY"
          ]
            ++ [ "ZENO_RT_DECL void proc_fn_" <> showT pidx <> "(ZenoSim *sim);"
               | pidx <- [0 .. numProcs - 1]
               ]
            ++ ["ZENO_DATA_DEF const int32_t g_proc_pids[" <> showT (max 1 numProcs) <> "] = {"]
            ++ (if null procs then ["    0"] else zipWith fmtPid [0 ..] procs)
            ++ ["};"]
            ++ emitCStaticArray
                "ZenoStepFn"
                "g_proc_fns"
                (max 1 numProcs)
                (if null procs then ["    NULL"] else zipWith fmtFn [0 ..] procs)
            ++ [ "#else"
               , "ZENO_DATA_DECL const int32_t g_proc_pids[" <> showT (max 1 numProcs) <> "];"
               , "#endif"
               , ""
               ]
    where
        numProcs = length procs
        fmtPid i p = "    " <> showT (lpID p) <> commaIf i numProcs
        fmtFn i _ = "    proc_fn_" <> showT i <> commaIf i numProcs

emitFileInitsTable :: LoweredDesign -> TB.Builder
emitFileInitsTable ld
    | null entries = TB.fromText "#define G_NUM_FILE_INITS 0\n\n"
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "#define G_NUM_FILE_INITS " <> showT (length entries)
              , "#ifndef ZENO_HDR_ONLY"
              ]
                ++ emitCStaticArray
                    "ZenoFileInit"
                    "g_file_inits"
                    (length entries)
                    (zipWith fmtEntry [0 ..] entries)
                ++ ["#endif", ""]
    where
        entries = filter ((>= 0) . fst) (IM.toList (ldFileInfos ld))
        modeOf (Just (VEnum m)) = m
        modeOf (Just (VInt m)) = m
        modeOf _ = 0
        pathOf Nothing = "NULL"
        pathOf (Just v) = "\"" <> escapeCLiteral (extractPath v) <> "\""
        extractPath = \case
            VString t -> t
            VLogicVector bs -> T.pack (map (toEnum . fromIntegral) (BS.unpack bs))
            VArray vs -> T.pack (map itemCh vs)
            _ -> ""
        itemCh = \case
            VEnum c -> toEnum c
            VInt c -> toEnum c
            _ -> '?'
        fmtEntry i (regIdx, (mMode, mPath)) =
            "    {"
                <> showT regIdx
                <> ", "
                <> showT (modeOf mMode)
                <> ", "
                <> pathOf mPath
                <> "}"
                <> commaIf i (length entries)

emitSpanPoolTable
    :: T.Text -> T.Text -> T.Text -> T.Text -> [[a]] -> (Int -> Int -> a -> T.Text) -> TB.Builder
emitSpanPoolTable dataTy dataArr emptyLine spanArr chunks fmtItem
    | null chunks = mempty
    | otherwise =
        TB.fromText
            $ T.unlines
            $ emitCDataArray
                ("const " <> dataTy)
                dataArr
                (max 1 nData)
                (if null flatData then [emptyLine] else zipWith (fmtItem nData) [0 ..] flatData)
                ++ emitCDataArray
                    "const ZenoSpan"
                    spanArr
                    nSpans
                    (zipWith fmtSpan [0 ..] spans)
                ++ [""]
    where
        (flatData, spans) = buildSpanChunks chunks
        nData = length flatData
        nSpans = length chunks
        fmtSpan i (off, len) =
            "    {" <> showT off <> "U, " <> showT len <> "U}" <> commaIf i nSpans

emitFixedBoundsTable :: CConstPool -> TB.Builder
emitFixedBoundsTable pool =
    emitSpanPoolTable
        "ZenoFixedBound"
        "g_fixed_bounds_data"
        "    {0, 0, 0, {0,0,0}}"
        "g_fixed_bounds"
        (map fst (reverse (ccpFixedRev pool)))
        fmtData
    where
        fmtData n i (l, r, dw) =
            "    {"
                <> showT l
                <> ", "
                <> showT r
                <> ", "
                <> (if dw then "1" else "0")
                <> ", {0,0,0}}"
                <> commaIf i n

emitEnumFmtsTable :: CConstPool -> TB.Builder
emitEnumFmtsTable pool =
    emitSpanPoolTable
        "char *const"
        "g_enum_fmt_lits"
        "    \"\""
        "g_enum_fmts"
        (map fst (reverse (ccpEnumRev pool)))
        fmtLit
    where
        fmtLit n i txt = "    \"" <> escapeCLiteral txt <> "\"" <> commaIf i n

paramSpecsOf :: LoweredSubprogram -> [ParamSlotSpec]
paramSpecsOf lsub
    | not (null (lsubParamSpecs lsub)) = lsubParamSpecs lsub
    | otherwise =
        [ ParamSlotSpec
            idx
            (piMode info)
            (if piIsSignal info then PassBySignalRef else PassByValue)
            TyGeneric
            Nothing
        | (idx, info) <- zip [0 ..] (lsubParamInfos lsub)
        ]

dynSlotRegExpr :: CEmitMode -> MemIndex -> T.Text
dynSlotRegExpr (ModeCoroSub sigSet) r
    | r < 0 && IS.member off sigSet = "(int32_t)frame->dyn_slots[" <> showT off <> "].v.i"
    where
        off = abs r - 1
dynSlotRegExpr _ r = showT r

emitSubTables :: CSubRegistry -> TB.Builder
emitSubTables subReg =
    pureProtos <> coroTables
    where
        pureSubs = csrPureSubs subReg
        coroSubs = csrCoroSubs subReg
        pureProtos
            | null pureSubs = mempty
            | otherwise =
                TB.fromText
                    $ T.unlines
                    $ [ "ZENO_RT_DECL void sub_pure_" <> showT (cseIndex e) <> "(ZenoSim *sim);"
                      | e <- pureSubs
                      ]
                        ++ [""]

        coroTables
            | null coroSubs = mempty
            | otherwise =
                TB.fromText
                    $ T.unlines
                    $ [ "ZENO_RT_DECL bool sub_coro_"
                            <> showT (cseIndex e)
                            <> "(ZenoSim *sim, uint32_t pidx, ZenoFrame *frame);"
                      | e <- coroSubs
                      ]
                        ++ ["#ifndef ZENO_HDR_ONLY"]
                        ++ concatMap emitParamArray coroSubs
                        ++ [ "ZENO_DATA_DEF const ZenoSubMeta g_sub_metas["
                                <> showT (length coroSubs)
                                <> "] = {"
                           ]
                        ++ zipWith fmtMeta [0 ..] coroSubs
                        ++ [ "};"
                           , "#else"
                           , "ZENO_DATA_DECL const ZenoSubMeta g_sub_metas[" <> showT (length coroSubs) <> "];"
                           , "#endif"
                           , ""
                           ]

        emitParamArray e =
            let specs = paramSpecsOf (cseSub e)
                n = length specs
             in if null specs
                    then []
                    else
                        emitCStaticArray
                            "ZenoSubParamMeta"
                            ("g_sub_params_" <> showT (cseIndex e))
                            n
                            (zipWith (fmtParam n) [0 ..] specs)

        fmtParam n i spec =
            let m = case pssMode spec of
                    ParamIn -> 0 :: Int
                    ParamOut -> 1
                    ParamInOut -> 2
                    ParamBuffer -> 0
                    ParamLinkage -> 0
                pk = case pssPassKind spec of PassByValue -> 0 :: Int; PassBySignalRef -> 1
             in "    {"
                    <> showT m
                    <> ", "
                    <> showT pk
                    <> ", 0, 0, "
                    <> showT (pssLocalOffset spec)
                    <> "U}"
                    <> commaIf i n

        fmtMeta i e =
            let lsub = cseSub e
                specs = paramSpecsOf lsub
                pPtr = if null specs then "NULL" else "g_sub_params_" <> showT (cseIndex e)
             in "    {sub_coro_"
                    <> showT (cseIndex e)
                    <> ", "
                    <> showT (max 1 (lsubLocalCount lsub))
                    <> "U, "
                    <> showT (lsubReturnIdx lsub)
                    <> ", "
                    <> showT (max 1 (lsubReturnCount lsub))
                    <> "U, "
                    <> showT (length specs)
                    <> "U, "
                    <> pPtr
                    <> "}"
                    <> (if i + 1 < length coroSubs then "," else "")

-- | Collect all registers that cannot be promoted to function-local C stack scalars.
collectGlobalNonStackRegs
    :: CStoragePlan
    -> CSubRegistry
    -> [LoweredProcess]
    -> [LoweredCombNode]
    -> LoweredDesign
    -> IS.IntSet
collectGlobalNonStackRegs plan subReg procs combNodes ld =
    IS.unions
        [ cspContigProtected plan
        , cspMultiDriverSigs plan
        , cspTrajRegs plan
        , ldTrackedSignals ld
        , IS.fromList [r | (r, _) <- ldInitValues ld]
        , IS.fromList (map tsIndex (ldTraceMap ld))
        , IS.fromList (IM.keys (ldCombinedFanout ld))
        , IS.fromList (IM.keys (ldFileInfos ld))
        , clkRegs
        , combDagRegs
        , pureSubRegs
        , coroSubRegs
        , amsRegs
        , multiFnRegs
        ]
    where
        cgi = ldClockGuards ld
        clkRegs =
            IS.fromList $
                map cgClockSig (cgiGuards cgi)
                    ++ [gs | ClockGuard _ cs _ <- cgiGuards cgi, (gs, _) <- cs]
                    ++ IM.keys (cgiRisingEdge cgi)
        combDagRegs =
            IS.fromList $
                concatMap lcnTargets combNodes
                    ++ [ r
                       | (r, deps) <- assocs (lcdSignalDepsArray (ldCombDAG ld))
                       , not (null deps)
                       ]
        pureSubRegs =
            IS.unions
                [ let fBase = maybe 0 id (cseStaticBase e)
                   in IS.filter (>= 0) $
                        collectInstsRegs
                            [ remapPureInstr fBase inst
                            | b <- elems (lsubBlocks (cseSub e))
                            , inst <- bbInsts b
                            ]
                | e <- csrPureSubs subReg
                ]
        coroSubRegs =
            IS.unions
                [ IS.filter (>= 0) $
                    collectInstsRegs
                        [inst | b <- elems (lsubBlocks (cseSub e)), inst <- bbInsts b]
                | e <- csrCoroSubs subReg
                ]
        amsRegs = amsNonStackRegs (ldAMS ld)

        unitRegSets =
            [ IS.filter (>= 0) (collectInstsRegs (lcnInstrs node))
            | node <- combNodes
            ]
                ++ [ IS.filter (>= 0) (collectInstsRegs (elems (lpInsts proc)))
                   | proc <- procs
                   ]
        addUnitCounts !counts rSet =
            IS.foldl' (\m r -> IM.insertWith (+) r (1 :: Int) m) counts rSet
        refCounts = foldl' addUnitCounts IM.empty unitRegSets
        multiFnRegs = IM.keysSet (IM.filter (> 1) refCounts)

-- | Collect all registers referenced anywhere by the VHDL-AMS DAE subsystem.
amsNonStackRegs :: LoweredAMS -> IS.IntSet
amsNonStackRegs ams
    | not (lamsActive ams) = IS.empty
    | otherwise =
        IS.unions
            [ IS.filter (>= 0) (collectInstsRegs (elems (lamsFusedInsts ams)))
            , IS.fromList
                $ filter (>= 0)
                $ map fst (lamsStaticConsts ams)
                    ++ lamsUniqueQuants ams
                    ++ IM.keys (lamsDotCanon ams)
                    ++ IM.elems (lamsDotCanon ams)
                    ++ lamsAlgRegs ams
                    ++ concatMap (\(a, b) -> [a, b]) (lamsDiffPairs ams)
                    ++ lamsEquResRegs ams
                    ++ concatMap (\(a, b) -> [a, b]) (lamsIntegPairs ams)
                    ++ concatMap (\(a, b, c) -> [a, b, c]) (lamsDelayTriples ams)
                    ++ concatMap (\s -> [slewSrc s, slewRise s, slewFall s, slewDest s]) (lamsSlewDescs ams)
                    ++ concatMap (\r -> [rampSig r, rampTr r, rampTf r, rampDest r]) (lamsRampDescs ams)
                    ++ concatMap (\z -> [lztfSrcReg z, lztfDestReg z]) (lamsZtfDescs ams)
                    ++ concatMap (\(a, b, c) -> [a, b, c]) (lamsAboveTriples ams)
                    ++ concatMap (\l -> [sldQuantity l, sldLimit l]) (lamsLimitDescs ams)
                    ++ [lamsDomainReg ams, lamsFreqReg ams]
                    ++ Map.elems (lamsNodePotentials ams)
            ]

-- | Compute the subset of registers in @cblks@ safe to promote to C stack locals.
analyzeFnStackLocals
    :: CStoragePlan -> IS.IntSet -> [CBlock] -> IS.IntSet
analyzeFnStackLocals _ _ [] = IS.empty
analyzeFnStackLocals plan globalExcluded cblks
    | IS.null candidates = IS.empty
    | otherwise = IS.difference candidates forbiddenLive
    where
        isPromotableBank r = case regLocAt plan r of
            Just (CRegLoc bank _ _) ->
                bank == BankI64 || bank == BankF64 || bank == BankU8 || bank == BankI32
            Nothing -> False

        allInsts = [inst | CBlock _ insts _ <- cblks, inst <- insts]
        termRegs = concatMap termAllRegs cblks
            where
                termAllRegs (CBlock _ _ term) = case term of
                    CBBCoroCall _ acts rdest _ -> rdest : acts
                    CBBTerm (TermBranch c _ _) -> [c]
                    CBBTerm (TermWait sigs mTo _) -> maybeToList mTo ++ sigs
                    _ -> []

        rawExcludedInst :: Instr -> [MemIndex]
        rawExcludedInst = \case
            ScheduleAssign _ t _ -> [t]
            ScheduleArrayAssign _ _ t _ -> [t]
            ScheduleSliceAssign _ _ _ _ _ _ t _ -> [t]
            ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> [t]
            ScheduleAssignVec _ _ s t _ -> [s, t]
            ScheduleSliceAssignVec _ _ _ s _ t _ -> [s, t]
            ScheduleAssignVecArray _ _ _ s t _ -> [s, t]
            ScheduleVecElem _ _ _ _ t _ -> [t]
            ScheduleVecArrayElem _ _ _ s _ t _ -> [s, t]
            ScheduleVecArraySlice _ _ _ _ s _ _ t _ -> [s, t]
            Resolve _ drvs d -> d : drvs
            ResolveVec _ _ drvs d -> d : drvs
            Wait sigs _ -> sigs
            LoadEvent sig _ -> [sig]
            LoadLastValue sig _ -> [sig]
            LoadLastEvent sig _ -> [sig]
            LoadLastActive sig _ -> [sig]
            LoadActive sig _ -> [sig]
            LoadTransaction sig _ -> [sig]
            LoadQuiet sig _ _ -> [sig]
            LoadStable sig _ _ -> [sig]
            LoadDriving sig _ -> [sig]
            LoadDrivingValue sig _ -> [sig]
            LoadGCField h _ _ -> [h]
            StoreGCField h _ _ -> [h]
            LoadGCElem h _ _ -> [h]
            StoreGCElem h _ _ -> [h]
            FreeGC h -> [h]
            SetGCBounds h l _ -> [h, l]
            CopyMem s d cnt ->
                [s .. s + max 0 (cnt - 1)] ++ [d .. d + max 0 (cnt - 1)]
            AllocGC s cnt _ -> [s .. s + max 0 (cnt - 1)]
            Equ r1 r2 d -> [r1, r2, d]
            Above q t _ -> [q, t]
            Dot q d -> [q, d]
            Integ q d -> [q, d]
            Delayed q t d -> [q, t, d]
            Tolerance q d -> [q, d]
            Slew q m d -> [q, m, d]
            Laplace q p d -> [q, p, d]
            ZTransform q p d -> [q, p, d]
            Break sens elems mCond ->
                sens ++ concatMap (\(q, v) -> [q, v]) elems ++ maybeToList mCond
            Phi d args -> d : map snd args
            Call (NativeIntrinsic (IntrinForeign _)) acts d -> d : acts
            _ -> []

        rawExcludedTerm :: CBlockTerm -> [MemIndex]
        rawExcludedTerm = \case
            CBBCoroCall _ acts rdest _ -> rdest : acts
            CBBTerm (TermWait sigs _ _) -> sigs
            _ -> []

        localRawExcluded =
            IS.fromList $
                concatMap rawExcludedInst allInsts
                    ++ concatMap (\(CBlock _ _ t) -> rawExcludedTerm t) cblks

        allMentioned =
            IS.filter (>= 0) $
                foldl' (flip IS.insert) (collectInstsRegs allInsts) termRegs

        !candidates =
            IS.filter
                ( \r ->
                    isPromotableBank r
                        && IS.notMember r globalExcluded
                        && IS.notMember r localRawExcluded
                )
                allMentioned

        -- Backward liveness across CBlocks restricted to @candidates@.
        scalarKillDef :: Instr -> Maybe MemIndex
        scalarKillDef = \case
            BinOp _ _ _ d -> Just d
            UnOp _ _ d -> Just d
            LoadConst _ d -> Just d
            Move _ d -> Just d
            LoadArray _ _ _ _ d -> Just d
            LoadSlice _ _ _ _ _ _ d -> Just d
            LoadRecordField _ _ d -> Just d
            LoadGCField _ _ d -> Just d
            LoadArrayAttr _ _ _ d -> Just d
            LoadGCElem _ _ d -> Just d
            Image _ _ d -> Just d
            Value _ _ d -> Just d
            LoadEvent _ d -> Just d
            LoadLastValue _ d -> Just d
            LoadLastEvent _ d -> Just d
            LoadLastActive _ d -> Just d
            LoadActive _ d -> Just d
            LoadTransaction _ d -> Just d
            LoadQuiet _ _ d -> Just d
            LoadStable _ _ d -> Just d
            LoadDriving _ d -> Just d
            LoadDrivingValue _ d -> Just d
            EnumToInt _ d -> Just d
            IntToEnum _ d -> Just d
            Cast _ _ d -> Just d
            VecLoadElem _ _ _ _ d -> Just d
            VecReduceSlice _ _ _ _ _ d -> Just d
            LoadVecArrayElem _ _ _ _ _ d -> Just d
            Call (NativeIntrinsic intrin) _ d -> case intrin of
                IntrinNow -> Just d
                IntrinMath1 _ -> Just d
                IntrinMath2 _ -> Just d
                IntrinMinMax _ -> Just d
                IntrinFixedPkg _ -> Just d
                IntrinVectorPkg _ -> Just d
                IntrinReflection _ -> Just d
                _ -> Nothing
            _ -> Nothing

        blockTransfer (CBlock bid insts term) =
            let (succs, termUseList, termKill) = case term of
                    CBBCoroCall _ acts rdest resumeBB -> ([resumeBB], acts, Just rdest)
                    CBBTerm (TermJump tgt) -> ([tgt], [], Nothing)
                    CBBTerm (TermBranch c t f) -> ([t, f], [c], Nothing)
                    CBBTerm (TermWait _ mTo resumeBB) -> ([resumeBB], maybeToList mTo, Nothing)
                    _ -> ([], [], Nothing)
                !gen0 = IS.fromList (filter (`IS.member` candidates) termUseList)
                !kill0 = case termKill of
                    Just d | IS.member d candidates -> IS.singleton d
                    _ -> IS.empty
                stepInst inst (!g, !k) =
                    let (g1, k1) = case scalarKillDef inst of
                            Just d | IS.member d candidates -> (IS.delete d g, IS.insert d k)
                            _ -> (g, k)
                        !g2 =
                            foldl'
                                (\acc u -> if IS.member u candidates then IS.insert u acc else acc)
                                g1
                                (getUses inst)
                     in (g2, k1)
                (!blkGen, !blkKill) = foldr stepInst (gen0, kill0) insts
             in (bid, succs, blkGen, blkKill)

        blockSpecs = reverse (map blockTransfer cblks)
        initLiveMap = IM.fromList [(bid, blkGen) | (bid, _, blkGen, _) <- blockSpecs]

        fixLive !liveMap =
            let step (!changed, !m) (bid, succs, blkGen, blkKill) =
                    let !liveOut =
                            foldl'
                                (\acc s -> IS.union acc (IM.findWithDefault IS.empty s m))
                                IS.empty
                                succs
                        !liveInNew = IS.union blkGen (IS.difference liveOut blkKill)
                        !liveInOld = IM.findWithDefault IS.empty bid m
                     in if liveInNew == liveInOld
                            then (changed, m)
                            else (True, IM.insert bid liveInNew m)
                (!didChange, !nextMap) = foldl' step (False, liveMap) blockSpecs
             in if didChange then fixLive nextMap else nextMap

        finalLiveMap = fixLive initLiveMap
        yieldEntries =
            0
                : [ r
                  | CBlock _ _ t <- cblks
                  , r <- case t of
                        CBBCoroCall _ _ _ resumeBB -> [resumeBB]
                        CBBTerm (TermWait _ _ resumeBB) -> [resumeBB]
                        _ -> []
                  ]
        forbiddenLive =
            foldl'
                (\acc bid -> IS.union acc (IM.findWithDefault IS.empty bid finalLiveMap))
                IS.empty
                yieldEntries

-- | Emit C99 stack variable declarations for promoted scalar temporaries.
emitStackLocalDecls :: CStoragePlan -> IS.IntSet -> TB.Builder
emitStackLocalDecls plan locs
    | IS.null locs = mempty
    | otherwise = foldMap declOne (IS.toAscList locs)
    where
        declOne r = case regLocAt plan r of
            Just (CRegLoc BankI64 _ _) -> decl "int64_t" "0"
            Just (CRegLoc BankF64 _ _) -> decl "double" "0.0"
            Just (CRegLoc BankU8 _ _) -> decl "uint8_t" "0"
            Just (CRegLoc BankI32 _ _) -> decl "int32_t" "0"
            _ -> mempty
            where
                v = stackLocalName r
                decl ty z =
                    TB.fromText
                        ("    " <> ty <> " " <> v <> " = " <> z <> "; (void)" <> v <> ";\n")

emitCombFunctions
    :: Int
    -> CStoragePlan
    -> CConstPool
    -> CSubRegistry
    -> IS.IntSet
    -> IS.IntSet
    -> [LoweredCombNode]
    -> [(Int, TB.Builder)]
emitCombFunctions optLevel plan pool subReg globalExcl multiSigs = map emitOne
    where
        emitOne node =
            let blks = lowerProcessBlocks (lcnInstrs node)
                cblks = map (\b -> CBlock (bbId b) (bbInsts b) (CBBTerm (bbTerm b))) blks
                locs = analyzeFnStackLocals plan globalExcl cblks
                mode = ModeCombNode (lcnProcID node) multiSigs locs
                hdr =
                    TB.fromText
                        ( "ZENO_DESIGN_FN void comb_fn_"
                            <> showT (lcnID node)
                            <> "(ZenoSim *sim) {\n"
                        )
                        <> emitStackLocalDecls plan locs
                fnBody = case blks of
                    [BasicBlock _ bInsts term]
                        | term == TermHalt || term == TermStop || term == TermReturn ->
                            foldMap (emitInstr plan pool subReg mode) bInsts <> "}\n\n"
                    _ -> emitCBlocks plan pool subReg mode (-1) cblks <> "}\n\n"
             in wrapOptTier optLevel (hdr <> fnBody)

-- | Emit a self-contained void function executing an arbitrary linear/branching IR sequence.
emitLinearBlockFn :: CStoragePlan -> CConstPool -> CSubRegistry -> T.Text -> [Instr] -> TB.Builder
emitLinearBlockFn plan pool subReg fnDeclPrefix =
    emitLinearBlockFnWith plan pool subReg (ModeCombNode (-1) IS.empty IS.empty) fnDeclPrefix

emitLinearBlockFnWith
    :: CStoragePlan -> CConstPool -> CSubRegistry -> CEmitMode -> T.Text -> [Instr] -> TB.Builder
emitLinearBlockFnWith plan pool subReg mode fnDeclPrefix instrs =
    TB.fromText (fnDeclPrefix <> "(ZenoSim *sim) {\n") <> body
    where
        blks = lowerProcessBlocks instrs
        body = case blks of
            [BasicBlock _ bInsts term]
                | term == TermHalt || term == TermStop || term == TermReturn ->
                    foldMap (emitInstr plan pool subReg mode) bInsts <> "}\n\n"
            _ ->
                let cblks = map (\b -> CBlock (bbId b) (bbInsts b) (CBBTerm (bbTerm b))) blks
                 in emitCBlocks plan pool subReg mode (-1) cblks <> "}\n\n"

emitPureSubFunctions :: Int -> CStoragePlan -> CConstPool -> CSubRegistry -> [(Int, TB.Builder)]
emitPureSubFunctions optLevel plan pool subReg = map emitOne (csrPureSubs subReg)
    where
        emitOne e =
            let lsub = cseSub e
                fBase = case cseStaticBase e of Just fb -> fb; Nothing -> 0
                hdr =
                    "/* pure sub: "
                        <> T.pack (sanitizeCIdent (lsubRenderedName lsub))
                        <> " */\nZENO_DESIGN_FN void sub_pure_"
                        <> showT (cseIndex e)
                        <> "(ZenoSim *sim) {\n    (void)sim;\n"
                blks =
                    [ CBlock
                        (bbId b)
                        (map (remapPureInstr fBase) (bbInsts b))
                        (CBBTerm (remapTerm (bbTerm b)))
                    | b <- elems (lsubBlocks lsub)
                    ]
                remapReg k = if k < 0 then fBase + abs k - 1 else k
                remapTerm = \case
                    TermBranch c t f -> TermBranch (remapReg c) t f
                    other -> other
             in wrapOptTier
                    optLevel
                    ( TB.fromText hdr
                        <> emitCBlocks plan pool subReg ModePureSub (-1) blks
                        <> "}\n\n"
                    )

emitCoroSubFunctions :: Int -> CStoragePlan -> CConstPool -> CSubRegistry -> [(Int, TB.Builder)]
emitCoroSubFunctions optLevel plan pool subReg = map emitOne (csrCoroSubs subReg)
    where
        emitOne e =
            let lsub = cseSub e
                hdr =
                    "/* coro sub: "
                        <> T.pack (sanitizeCIdent (lsubRenderedName lsub))
                        <> " */\nZENO_DESIGN_FN bool sub_coro_"
                        <> showT (cseIndex e)
                        <> "(ZenoSim *sim, uint32_t pidx, ZenoFrame *frame) {\n    (void)sim; (void)pidx; (void)frame;\n"
                cblks = splitBlocksAtCoroCalls subReg (elems (lsubBlocks lsub))
                mode = ModeCoroSub (cseSigParams e)
             in wrapOptTier
                    optLevel
                    (TB.fromText hdr <> emitCBlocks plan pool subReg mode (-1) cblks <> "}\n\n")

emitProcFunctions
    :: Int
    -> CStoragePlan
    -> CConstPool
    -> CSubRegistry
    -> IS.IntSet
    -> [LoweredProcess]
    -> [(Int, TB.Builder)]
emitProcFunctions optLevel plan pool subReg globalExcl procs = map emitOne (zip [0 ..] procs)
    where
        emitOne (pidx, proc) =
            let pathComment =
                    "/* "
                        <> T.intercalate "." (map (T.pack . sanitizeCIdent) (lpPath proc))
                        <> " (pid="
                        <> showT (lpID proc)
                        <> ") */\n"
                cblks = splitBlocksAtCoroCalls subReg (elems (lpBlocks proc))
                locs = analyzeFnStackLocals plan globalExcl cblks
                hasCoro = any (\case CBlock _ _ CBBCoroCall{} -> True; _ -> False) cblks
                (hoistEv, hoistLv) =
                    if hasCoro
                        then (IS.empty, IS.empty)
                        else collectHoistedSigAttrs cblks
                hoistDecls = emitHoistedSigAttrDecls hoistEv hoistLv
                hdr =
                    pathComment
                        <> "ZENO_DESIGN_FN void proc_fn_"
                        <> showT pidx
                        <> "(ZenoSim *sim) {\n"
                mode = ModeProcess (lpID proc) pidx locs
             in wrapOptTier
                    optLevel
                    ( TB.fromText hdr
                        <> emitStackLocalDecls plan locs
                        <> hoistDecls
                        <> emitCBlocksWith plan pool subReg mode pidx hoistEv hoistLv cblks
                        <> "}\n\n"
                    )

-- | Collect signal indices queried >= 2 times via 'LoadEvent' or 'LoadLastValue'
-- within a single process function so each invariant query is hoisted once on entry.
collectHoistedSigAttrs :: [CBlock] -> (IS.IntSet, IS.IntSet)
collectHoistedSigAttrs cblks = (repeated evCounts, repeated lvCounts)
    where
        (evCounts, lvCounts) = foldl' stepBlk (IM.empty, IM.empty) cblks
        stepBlk acc (CBlock _ insts _) = foldl' stepInst acc insts
        stepInst (!evM, !lvM) = \case
            LoadEvent s _ | s >= 0 -> (IM.insertWith (+) s (1 :: Int) evM, lvM)
            LoadLastValue s _ | s >= 0 -> (evM, IM.insertWith (+) s (1 :: Int) lvM)
            _ -> (evM, lvM)
        repeated m = IM.keysSet (IM.filter (>= 2) m)

emitHoistedSigAttrDecls :: IS.IntSet -> IS.IntSet -> TB.Builder
emitHoistedSigAttrDecls evSet lvSet =
    foldMap declEv (IS.toAscList evSet) <> foldMap declLv (IS.toAscList lvSet)
    where
        declEv s =
            TB.fromText $
                "    const int64_t _zev_"
                    <> showT s
                    <> " = zeno_load_event(sim, "
                    <> showT s
                    <> "); (void)_zev_"
                    <> showT s
                    <> ";\n"
        declLv s =
            TB.fromText $
                "    const ZenoSlot _zlv_"
                    <> showT s
                    <> " = zeno_load_last_value(sim, "
                    <> showT s
                    <> "); (void)_zlv_"
                    <> showT s
                    <> ";\n"

data CBlockTerm
    = CBBTerm !BBTerminator
    | CBBCoroCall !CSubEntry ![MemIndex] !MemIndex !Int

data CBlock = CBlock !Int ![Instr] !CBlockTerm

splitBlocksAtCoroCalls :: CSubRegistry -> [BasicBlock] -> [CBlock]
splitBlocksAtCoroCalls subReg blks = concat (reverse (snd (foldl' step (maxId + 1, []) blks)))
    where
        maxId = foldl' (\m b -> max m (bbId b)) 0 blks
        step (!nid, !revAcc) (BasicBlock bid insts term) =
            let (nid', res) = splitOne nid bid insts term
             in (nid', res : revAcc)

        splitOne !nid bid insts term = case break isCoroCall insts of
            (pre, Call tgt acts rdest : post)
                | Just entry <- lookupSubEntry subReg tgt
                , not (cseIsPure entry) ->
                    let contId = nid
                        (nid', rest) = splitOne (nid + 1) contId post term
                     in (nid', CBlock bid pre (CBBCoroCall entry acts rdest contId) : rest)
            _ -> (nid, [CBlock bid insts (CBBTerm term)])

        isCoroCall = \case
            Call tgt@(UserSubprog{}) _ _
                | Just e <- lookupSubEntry subReg tgt -> not (cseIsPure e)
            _ -> False

emitCBlocks
    :: CStoragePlan -> CConstPool -> CSubRegistry -> CEmitMode -> Int -> [CBlock] -> TB.Builder
emitCBlocks plan pool subReg mode pidx =
    emitCBlocksWith plan pool subReg mode pidx IS.empty IS.empty

emitCBlocksWith
    :: CStoragePlan
    -> CConstPool
    -> CSubRegistry
    -> CEmitMode
    -> Int
    -> IS.IntSet
    -> IS.IntSet
    -> [CBlock]
    -> TB.Builder
emitCBlocksWith plan pool subReg mode pidx hoistEv hoistLv cblks =
    switchDisp <> foldMap emitBlock cblks
    where
        switchDisp =
            TB.fromText $
                T.unlines $
                    case mode of
                        ModeProcess{} ->
                            ["    switch (sim->proc_bb[" <> showT pidx <> "]) {"]
                                ++ [ "        case "
                                        <> showT bid
                                        <> ": goto bb_"
                                        <> showT bid
                                        <> ";"
                                   | CBlock bid _ _ <- cblks
                                   ]
                                ++ ["        default: return;", "    }"]
                        ModeCoroSub{} ->
                            ["    switch (frame->cur_bb) {"]
                                ++ [ "        case "
                                        <> showT bid
                                        <> ": goto bb_"
                                        <> showT bid
                                        <> ";"
                                   | CBlock bid _ _ <- cblks
                                   ]
                                ++ ["        default: return true;", "    }"]
                        ModeCombNode{} ->
                            ["    switch (0) {"]
                                ++ [ "        case "
                                        <> showT bid
                                        <> ": goto bb_"
                                        <> showT bid
                                        <> ";"
                                   | CBlock bid _ _ <- cblks
                                   ]
                                ++ ["        default: return;", "    }"]
                        ModePureSub ->
                            ["    switch (0) {"]
                                ++ [ "        case "
                                        <> showT bid
                                        <> ": goto bb_"
                                        <> showT bid
                                        <> ";"
                                   | CBlock bid _ _ <- cblks
                                   ]
                                ++ ["        default: return;", "    }"]

        emitBlock (CBlock bid insts term) =
            TB.fromText ("bb_" <> showT bid <> ":\n    ;\n")
                <> foldMap emitOneInst insts
                <> emitTerm bid term

        emitOneInst = \case
            LoadEvent sig rd
                | IS.member sig hoistEv ->
                    emitWriteI64 plan mode rd TyBool ("_zev_" <> showT sig)
            LoadLastValue sig rd
                | IS.member sig hoistLv ->
                    emitWriteSlotMode plan mode rd ("_zlv_" <> showT sig)
            inst -> emitInstr plan pool subReg mode inst

        gcSafepointFor :: Int -> [Int] -> T.Text
        gcSafepointFor curBid targets = case mode of
            ModeProcess{} | any (<= curBid) targets -> "    zeno_gc_safepoint(sim);\n"
            ModeCoroSub{} | any (<= curBid) targets -> "    zeno_gc_safepoint(sim);\n"
            _ -> ""

        emitTerm curBid = \case
            CBBCoroCall entry acts rdest resumeBB ->
                emitCoroCall entry acts rdest resumeBB
            CBBTerm t -> case t of
                TermJump tgt ->
                    TB.fromText $
                        gcSafepointFor curBid [tgt] <> "    goto bb_" <> showT tgt <> ";\n"
                TermBranch condReg tBlk fBlk ->
                    TB.fromText $
                        gcSafepointFor curBid [tBlk, fBlk]
                            <> "    if ("
                            <> emitCondMode plan mode condReg
                            <> ") goto bb_"
                            <> showT tBlk
                            <> "; else goto bb_"
                            <> showT fBlk
                            <> ";\n"
                TermWait sigs mTimeout resumeBB -> case mode of
                    ModeCombNode{} -> TB.fromText "    return;\n"
                    ModePureSub -> TB.fromText "    return;\n"
                    ModeProcess{} ->
                        emitWaitStmt (showT pidx <> "U") "return;" sigs mTimeout resumeBB
                    ModeCoroSub{} -> emitWaitStmt "pidx" "return false;" sigs mTimeout resumeBB
                TermHalt -> case mode of
                    ModeProcess{} ->
                        TB.fromText
                            ( "    sim->proc_state["
                                <> showT pidx
                                <> "] = ZENO_PROC_TERMINATED;\n    return;\n"
                            )
                    ModeCoroSub{} ->
                        TB.fromText
                            "    sim->proc_state[pidx] = ZENO_PROC_TERMINATED;\n    return false;\n"
                    _ -> TB.fromText "    return;\n"
                TermStop -> case mode of
                    ModeProcess{} -> TB.fromText "    sim->sim_stop = true;\n    return;\n"
                    ModeCoroSub{} -> TB.fromText "    sim->sim_stop = true;\n    return false;\n"
                    ModeCombNode{} -> TB.fromText "    sim->sim_stop = true;\n    return;\n"
                    _ -> TB.fromText "    return;\n"
                TermReturn -> case mode of
                    ModeCoroSub{} ->
                        TB.fromText "    zeno_pop_coro_frame(sim, pidx, frame);\n    return true;\n"
                    ModeProcess{} ->
                        TB.fromText
                            ( "    sim->proc_state["
                                <> showT pidx
                                <> "] = ZENO_PROC_TERMINATED;\n    return;\n"
                            )
                    _ -> TB.fromText "    return;\n"

        emitWaitStmt pidxExpr retStmt sigs mTimeout resumeBB =
            case (mode, mTimeout, any (< 0) sigs) of
                (ModeProcess{}, Nothing, False) ->
                    TB.fromText $
                        "    {\n"
                            <> sigDecl
                            <> "        zeno_set_wait_static(sim, "
                            <> pidxExpr
                            <> ", "
                            <> sigPtr
                            <> ", "
                            <> showT (length sigs)
                            <> "U, "
                            <> showT resumeBB
                            <> "U);\n        "
                            <> retStmt
                            <> "\n    }\n"
                _ ->
                    TB.fromText $
                        "    {\n"
                            <> sigDecl
                            <> "        zeno_set_wait(sim, "
                            <> pidxExpr
                            <> ", "
                            <> sigPtr
                            <> ", "
                            <> showT (length sigs)
                            <> ", "
                            <> hasTo
                            <> ", "
                            <> delayTxt
                            <> ", "
                            <> showT resumeBB
                            <> "U);\n        "
                            <> retStmt
                            <> "\n    }\n"
            where
                sigDecl
                    | null sigs = ""
                    | any (< 0) sigs =
                        "        int32_t _wsigs[] = {"
                            <> T.intercalate ", " (map (dynSlotRegExpr mode) sigs)
                            <> "};\n"
                    | otherwise =
                        "        static const int32_t _wsigs[] = {"
                            <> T.intercalate ", " (map showT sigs)
                            <> "};\n"
                sigPtr = if null sigs then "NULL" else "_wsigs"
                (hasTo, delayTxt) = case mTimeout of
                    Just d -> ("true", cInt64Lit d)
                    Nothing -> ("false", "0")

        emitCoroCall entry acts rdest resumeBB =
            TB.fromText $
                "    {\n"
                    <> arrDecls
                    <> "        zeno_push_coro_frame(sim, "
                    <> pidxExpr
                    <> ", &g_sub_metas["
                    <> showT (cseIndex entry)
                    <> "], _ails, _aregs, _avals, "
                    <> showT nActs
                    <> "U, "
                    <> retIsLoc
                    <> ", "
                    <> retExpr
                    <> ", "
                    <> showT resumeBB
                    <> "U);\n        "
                    <> retStmt
                    <> "\n    }\n"
            where
                lsub = cseSub entry
                specs = paramSpecsOf lsub
                nActs = length acts
                sigSet = case mode of ModeCoroSub s -> s; _ -> IS.empty
                actSpec i = case drop i specs of
                    (sp : _) -> pssPassKind sp == PassBySignalRef
                    [] -> False
                actInfo (i, a)
                    | actSpec i =
                        let sExpr = dynSlotRegExpr mode a
                         in ("0", sExpr, "zeno_mk_i64(ZENO_TAG_INT, " <> sExpr <> ")")
                    | ModeCoroSub _ <- mode
                    , a < 0 =
                        let off = abs a - 1
                         in if IS.member off sigSet
                                then
                                    let sExpr = dynSlotRegExpr mode a
                                     in ("0", sExpr, "zeno_read_slot(sim, " <> sExpr <> ")")
                                else ("1", showT off, "frame->dyn_slots[" <> showT off <> "]")
                    | otherwise = ("0", showT a, emitReadSlotMode plan mode a)
                actInfos = map actInfo (zip [0 ..] acts)
                (retIsLoc, retExpr)
                    | lsubReturnIdx lsub == 0 = ("false", "-1")
                    | ModeCoroSub _ <- mode
                    , rdest < 0 =
                        let off = abs rdest - 1
                         in if IS.member off sigSet
                                then ("false", dynSlotRegExpr mode rdest)
                                else ("true", showT off)
                    | otherwise = ("false", showT rdest)
                pidxExpr = case mode of ModeCoroSub _ -> "pidx"; _ -> showT pidx <> "U"
                retStmt = case mode of ModeCoroSub _ -> "return false;"; _ -> "return;"
                arrDecls
                    | nActs == 0 =
                        "        const uint8_t *_ails = NULL; const int32_t *_aregs = NULL; const ZenoSlot *_avals = NULL;\n"
                    | otherwise =
                        "        uint8_t _ails["
                            <> showT nActs
                            <> "] = {"
                            <> T.intercalate ", " [il | (il, _, _) <- actInfos]
                            <> "};\n        int32_t _aregs["
                            <> showT nActs
                            <> "] = {"
                            <> T.intercalate ", " [rg | (_, rg, _) <- actInfos]
                            <> "};\n        ZenoSlot _avals["
                            <> showT nActs
                            <> "] = {"
                            <> T.intercalate ", " [vl | (_, _, vl) <- actInfos]
                            <> "};\n"
