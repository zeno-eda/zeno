{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.FST
-- Description : Direct binary FST waveform writer and ASCII wave codegen for C backend
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Pre-serializes the static FST header, geometry, and LZ4-packed hierarchy
-- metadata from 'TraceMap' at C code-generation time, and emits a compact C99
-- runtime VCDATA writer with FastLZ Level 1 compression and optional stdout
-- ASCII waveform formatting.
module Zeno.Backend.C.FST
    ( buildCFstMeta
    , emitCFstTables
    , emitCFstRuntime
    )
where

-- External libraries
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import qualified Data.IntMap.Strict as IM
-- Standard libraries
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Lazy.Builder as TB
import Data.Word (Word64)

-- Zeno modules
import Zeno.Backend.C.Types (chunkRows, showT)
import Zeno.Compat.IO (castDoubleToWord64Compat)
import Zeno.Elaboration.IR
    ( MemIndex
    , TraceEnumLit (..)
    , TraceMap
    , TraceRecordField (..)
    , TraceSignal (..)
    , TraceType (..)
    , isTraceBitLike
    , isTraceBitLiteral
    , traceEnumLitToText
    , traceTypeLen
    )
import Zeno.FST.Geometry (SignalGeometry (..))
import Zeno.FST.Hierarchy
    ( HierarchyToken (..)
    , encodeHierarchyTokens
    , packLZ4Block
    )
import Zeno.FST.Types
    ( EnumHandle
    , ScopeType (..)
    , SupplementalDataType (..)
    , SupplementalVarType (..)
    , VarDir (..)
    , VarHandle
    , VarType (..)
    , blGeom
    , blHdr
    , blHierLz4
    , fileTypeVHDL
    , fstDoubleEndtest
    , fstHeaderDateSize
    , fstHeaderSimVersionSize
    )
import Zeno.FST.Varint (putVarint64)

-- | Runtime encoding category for a single traced scalar or bit-vector leaf.
data CFstSig = CFstSig
    { fssHandle :: !Int
      -- ^ Assigned FST handle ID
    , fssReg :: !MemIndex
      -- ^ Root 'MemoryPool' slot index
    , fssContigReg :: !MemIndex
      -- ^ Contiguous flat fallback register
    , fssEventReg :: !MemIndex
      -- ^ Register index triggering change dumps
    , fssPath :: ![Int]
      -- ^ Composite field/element index path (<= 8)
    , fssBitLen :: !Int
      -- ^ Signal width in bits (or 8 for reals)
    , fssValOff :: !Int
      -- ^ Byte offset in curval snapshot
    , fssKind :: !Int
      -- ^ 0=bit, 1=std_logic, 2=int, 3=real, 4=vec
    , fssName :: !T.Text
      -- ^ Hierarchical display path
    }
    deriving (Show, Eq)

-- | Static FST prologue/epilogue blobs and signal table from 'TraceMap'.
data CFstMeta = CFstMeta
    { cfmHeaderBytes :: !BS.ByteString
      -- ^ 330-byte fixed FST header
    , cfmEpilogueBytes :: !BS.ByteString
      -- ^ Geometry + LZ4 hierarchy blocks
    , cfmInitCurValBytes :: !BS.ByteString
      -- ^ Initial curval bytes
    , cfmMaxHandle :: !Int
      -- ^ Highest allocated handle ID
    , cfmMaxValPos :: !Int
      -- ^ Total byte size of curval buffer
    , cfmSignals :: ![CFstSig]
      -- ^ Ordered leaf trace descriptors
    }
    deriving (Show, Eq)

-- | Hierarchy tree of signals grouped by entity/block scope path.
data HierTree = HierTree
    { htSignals :: ![TraceSignal]
      -- ^ Signals in this scope
    , htChildren :: !(Map.Map T.Text HierTree)
      -- ^ Child sub-scopes by name
    }
    deriving (Show)

-- | Empty hierarchy tree node.
emptyHierTree :: HierTree
emptyHierTree = HierTree [] Map.empty

-- | Insert a 'TraceSignal' into its hierarchical scope path.
insertHierSignal :: HierTree -> TraceSignal -> HierTree
insertHierSignal tree sig = go (tsPath sig) tree
    where
        go [] t = t{htSignals = sig : htSignals t}
        go (p : ps) t =
            let child = Map.findWithDefault emptyHierTree p (htChildren t)
             in t{htChildren = Map.insert p (go ps child) (htChildren t)}

-- | Mutable builder state while walking scopes and flattening trace handles.
data FstBuildState = FstBuildState
    { fbsNextHandle :: !VarHandle
      -- ^ Next FST handle ID
    , fbsNextEnumHandle :: !EnumHandle
      -- ^ Next enum table handle ID
    , fbsEnumTables :: !(Map.Map [TraceEnumLit] EnumHandle)
      -- ^ Deduplicated enum table IDs
    , fbsTokens :: ![HierarchyToken]
      -- ^ Reversed hierarchy tokens
    , fbsGeoms :: ![SignalGeometry]
      -- ^ Reversed signal geometries
    , fbsScopeCount :: !Word64
      -- ^ Emitted scope count
    , fbsVarCount :: !Word64
      -- ^ Emitted variable count
    , fbsInitVals :: !BSB.Builder
      -- ^ Concatenated curval init bytes
    , fbsMaxValPos :: !Int
      -- ^ Running curval byte offset
    , fbsSigsRev :: ![CFstSig]
      -- ^ Reversed 'CFstSig' entries
    }

-- | Initial empty FST builder state.
initFstBuildState :: FstBuildState
initFstBuildState =
    FstBuildState
        { fbsNextHandle = 1
        , fbsNextEnumHandle = 1
        , fbsEnumTables = Map.empty
        , fbsTokens = []
        , fbsGeoms = []
        , fbsScopeCount = 0
        , fbsVarCount = 0
        , fbsInitVals = mempty
        , fbsMaxValPos = 0
        , fbsSigsRev = []
        }

-- | Path context threaded while flattening composite VHDL types into FST leaves.
data FstPathCtx = FstPathCtx
    { fpcDispPath :: !T.Text
      -- ^ Full dotted hierarchical display path
    , fpcName :: !T.Text
      -- ^ Leaf VHDL identifier or index label
    , fpcRootReg :: !MemIndex
      -- ^ Root register of enclosing signal
    , fpcContigReg :: !MemIndex
      -- ^ Flat register if signal is unboxed/flattened
    , fpcInBoxArr :: !Bool
      -- ^ True inside a boxed composite array
    , fpcAccPath :: ![Int]
      -- ^ Composite traversal index path
    }

-- | Register one leaf FST handle and append its descriptor and init bytes.
allocFstLeaf
    :: FstPathCtx
    -> Int
    -> Int
    -> SignalGeometry
    -> [HierarchyToken]
    -> BS.ByteString
    -> FstBuildState
    -> FstBuildState
allocFstLeaf ctx width kind geom toks initBs st =
    st
        { fbsNextHandle = h + 1
        , fbsTokens = toks ++ fbsTokens st
        , fbsGeoms = geom : fbsGeoms st
        , fbsVarCount = fbsVarCount st + 1
        , fbsInitVals = fbsInitVals st <> BSB.byteString initBs
        , fbsMaxValPos = fbsMaxValPos st + width
        , fbsSigsRev = sigSpec : fbsSigsRev st
        }
    where
        !h = fbsNextHandle st
        evReg = if fpcInBoxArr ctx then fpcRootReg ctx else fpcContigReg ctx
        sigSpec =
            CFstSig
                { fssHandle = h
                , fssReg = fpcRootReg ctx
                , fssContigReg = fpcContigReg ctx
                , fssEventReg = evReg
                , fssPath = fpcAccPath ctx
                , fssBitLen = width
                , fssValOff = fbsMaxValPos st
                , fssKind = kind
                , fssName = fpcDispPath ctx
                }

-- | Build static FST header, geometry+hierarchy epilogue, and per-handle metadata.
buildCFstMeta :: TraceMap -> CFstMeta
buildCFstMeta traceMap =
    CFstMeta
        { cfmHeaderBytes = hdrBytes
        , cfmEpilogueBytes = geomBytes <> hierBytes
        , cfmInitCurValBytes = BSL.toStrict (BSB.toLazyByteString (fbsInitVals rootSt))
        , cfmMaxHandle = maxH
        , cfmMaxValPos = fbsMaxValPos rootSt
        , cfmSignals = reverse (fbsSigsRev rootSt)
        }
    where
        tree = foldl' insertHierSignal emptyHierTree traceMap
        rootSt =
            foldl'
                (\st (nm, sub) -> walkScope [nm] st (nm, sub))
                initFstBuildState
                (Map.toList (htChildren tree))

        pushScope st scopeTy sName =
            st
                { fbsTokens = TokScope scopeTy sName "" : fbsTokens st
                , fbsScopeCount = fbsScopeCount st + 1
                }

        popScope st = st{fbsTokens = TokUpscope : fbsTokens st}

        walkScope path st (name, node) =
            let st0 = pushScope st ScopeVhdlArchitecture name
                st1 = foldl' (registerSignal path) st0 (reverse (htSignals node))
                st2 =
                    foldl'
                        (\acc (subNm, subNode) -> walkScope (path ++ [subNm]) acc (subNm, subNode))
                        st1
                        (Map.toList (htChildren node))
             in popScope st2

        registerSignal path st (TraceSignal tsP idx vtype _ len) =
            let leafName = case reverse tsP of
                    (s : _) -> s
                    [] -> "unnamed"
                dispPath = T.intercalate "." path <> if null path then leafName else "." <> leafName
                ctx = FstPathCtx dispPath leafName idx idx False []
             in registerType ctx vtype len st

        registerType ctx vtype len st = case vtype of
            TraceRecord fields ->
                let st0 = pushScope st ScopeVhdlRecord (fpcName ctx)
                    st1 = foldl' (stepRecField ctx) st0 (zip [0 ..] fields)
                 in popScope st1
            TraceEnum literals ->
                let bitLike = all isTraceBitLiteral literals
                    w = if bitLike then 1 else max 1 len
                    kind
                        | literals == stdLogic9Literals = 1
                        | bitLike = 0
                        | otherwise = 2
                    tokVar = TokVar VarVcdInteger VarDirImplicit (fpcName ctx) w 0
                    -- fbsTokens is reversed on emit, so place TokVar first here
                    -- to emit [TokEnumTable?, TokEnumTableRef, TokVar].
                    (toks, st') = case Map.lookup literals (fbsEnumTables st) of
                        Just eH ->
                            ([tokVar, TokEnumTableRef eH], st)
                        Nothing ->
                            let !eH = fbsNextEnumHandle st
                                litNames = map traceEnumLitToText literals
                                litVals = map showT [0 .. length literals - 1]
                                tokETab = TokEnumTable "VHDL_ENUM" litNames litVals eH
                                tokRef = TokEnumTableRef eH
                                stNext =
                                    st
                                        { fbsNextEnumHandle = eH + 1
                                        , fbsEnumTables = Map.insert literals eH (fbsEnumTables st)
                                        }
                             in ([tokVar, tokRef, tokETab], stNext)
                 in allocFstLeaf
                        ctx
                        w
                        kind
                        (GeomBitVector w)
                        toks
                        (BS.replicate w 120)
                        st'
            TraceArray _ elemType _ mSoALen
                | isTraceBitLike elemType ->
                    let w = max 1 len
                        tokVar = TokVar VarVcdReg VarDirImplicit (fpcName ctx) w 0
                     in allocFstLeaf ctx w 4 (GeomBitVector w) [tokVar] (BS.replicate w 120) st
                | Just n <- mSoALen ->
                    let st0 = pushScope st ScopeSvArray (fpcName ctx)
                        stepSoA acc i =
                            let eNm = showT i
                                eCtx =
                                    ctx
                                        { fpcDispPath = fpcDispPath ctx <> "(" <> eNm <> ")"
                                        , fpcName = eNm
                                        }
                             in registerSoAElement eCtx i elemType acc
                     in popScope (foldl' stepSoA st0 [0 .. n - 1])
                | otherwise ->
                    let st0 = pushScope st ScopeSvArray (fpcName ctx)
                        elemLen = traceTypeLen elemType
                        stepArr acc i =
                            let eNm = showT i
                                eCtx =
                                    ctx
                                        { fpcDispPath = fpcDispPath ctx <> "(" <> eNm <> ")"
                                        , fpcName = eNm
                                        , fpcContigReg = fpcContigReg ctx + i
                                        , fpcInBoxArr = True
                                        , fpcAccPath = fpcAccPath ctx ++ [i]
                                        }
                             in registerType eCtx elemType elemLen acc
                     in popScope (foldl' stepArr st0 [0 .. len - 1])
            TraceInteger ->
                let w = max 1 len
                    tokVar = TokVar VarVcdInteger VarDirImplicit (fpcName ctx) w 0
                 in allocFstLeaf ctx w 2 (GeomBitVector w) [tokVar] (BS.replicate w 120) st
            TraceQuantity -> addRealLeaf True ctx st
            TraceSkip -> st
            _ -> addRealLeaf False ctx st

        stepRecField ctx st (fOrd, TraceRecordField fName fOff fType) =
            let fLen = traceTypeLen fType
                fCtx =
                    ctx
                        { fpcDispPath = fpcDispPath ctx <> "." <> fName
                        , fpcName = fName
                        , fpcContigReg = fpcContigReg ctx + fOff
                        , fpcAccPath = fpcAccPath ctx ++ [fOrd]
                        }
             in registerType fCtx fType fLen st

        registerSoAElement ctx elemIdx (TraceRecord fields) st =
            popScope (foldl' stepSoAField (pushScope st ScopeVhdlRecord (fpcName ctx)) fields)
            where
                stepSoAField acc (TraceRecordField fName fOff fType) =
                    let fCtx =
                            ctx
                                { fpcDispPath = fpcDispPath ctx <> "." <> fName
                                , fpcName = fName
                                , fpcContigReg = fpcContigReg ctx + fOff
                                }
                     in registerSoAElement fCtx elemIdx fType acc
        registerSoAElement ctx elemIdx leafType st =
            let leafCtx =
                    ctx
                        { fpcRootReg = fpcContigReg ctx
                        , fpcInBoxArr = True
                        , fpcAccPath = [elemIdx]
                        }
             in registerType leafCtx leafType (traceTypeLen leafType) st

        addRealLeaf isQty ctx = allocFstLeaf ctx 8 3 GeomReal [tok] (BS.replicate 8 0)
            where
                nm = fpcName ctx
                tok
                    | isQty =
                        TokVar2 VarVcdReal VarDirImplicit nm 8 0 "real" SuppVarSignal SuppDataReal
                    | otherwise = TokVar VarVcdReal VarDirImplicit nm 8 0

        maxH = max 0 (fbsNextHandle rootSt - 1)
        geoms = reverse (fbsGeoms rootSt)
        tokens = reverse (fbsTokens rootSt)

        padAscii sz str =
            let bs = BS.take sz (BS.pack (map (fromIntegral . fromEnum) str))
             in bs <> BS.replicate (sz - BS.length bs) 0

        hdrBytes =
            BSL.toStrict
                $ BSB.toLazyByteString
                $ BSB.word8 blHdr
                    <> BSB.word64BE 329
                    <> BSB.word64BE 0
                    <> BSB.word64BE 0
                    <> BSB.word64BE (castDoubleToWord64Compat fstDoubleEndtest)
                    <> BSB.word64BE 4194304
                    <> BSB.word64BE (fbsScopeCount rootSt)
                    <> BSB.word64BE (fbsVarCount rootSt)
                    <> BSB.word64BE (fromIntegral maxH)
                    <> BSB.word64BE 0
                    <> BSB.int8 (-18)
                    <> BSB.byteString (padAscii fstHeaderSimVersionSize "Zeno C99 FST Writer")
                    <> BSB.byteString (padAscii fstHeaderDateSize "Zeno Simulation Trace")
                    <> BSB.word8 fileTypeVHDL
                    <> BSB.word64BE 0

        geomPayload = BSL.toStrict $ BSB.toLazyByteString $ mconcat (map encodeGeom geoms)
        encodeGeom GeomReal = putVarint64 0
        encodeGeom GeomZeroLen = putVarint64 0xFFFFFFFF
        encodeGeom (GeomBitVector l)
            | l <= 0 = putVarint64 0xFFFFFFFF
            | otherwise = putVarint64 (fromIntegral l)

        geomBytes =
            let tlen = fromIntegral (BS.length geomPayload) :: Word64
             in BSL.toStrict
                    $ BSB.toLazyByteString
                    $ BSB.word8 blGeom
                        <> BSB.word64BE (tlen + 24)
                        <> BSB.word64BE tlen
                        <> BSB.word64BE (fromIntegral maxH)
                        <> BSB.byteString geomPayload

        hierUnc = encodeHierarchyTokens tokens
        hierPacked = packLZ4Block hierUnc
        hierBytes =
            let uclen = fromIntegral (BS.length hierUnc) :: Word64
                clen = fromIntegral (BS.length hierPacked) :: Word64
             in BSL.toStrict
                    $ BSB.toLazyByteString
                    $ BSB.word8 blHierLz4
                        <> BSB.word64BE (clen + 16)
                        <> BSB.word64BE uclen
                        <> BSB.byteString hierPacked

        stdLogic9Literals = map TraceEnumChar "UX01ZWLH-"

-- | Emit static FST metadata tables and lookup spans for runtime tracing.
emitCFstTables :: CFstMeta -> TB.Builder
emitCFstTables meta
    | null sigs =
        TB.fromText $
            T.unlines
                [ "#define G_FST_SIG_COUNT 0"
                , "#define G_FST_MAX_HANDLE 0"
                , "#define G_FST_MAX_VALPOS 0"
                , "#define G_FST_MAX_REG -1"
                , ""
                ]
    | otherwise =
        TB.fromText
            $ T.unlines
            $ [ "typedef struct {"
              , "    uint32_t handle;"
              , "    int32_t reg;"
              , "    int32_t contig_reg;"
              , "    uint8_t path_len;"
              , "    int32_t path[8];"
              , "    uint32_t bit_len;"
              , "    uint32_t val_off;"
              , "    uint8_t kind;"
              , "    const char *name;"
              , "} ZenoFstSig;"
              , ""
              , "#define G_FST_SIG_COUNT " <> showT nSigs
              , "#define G_FST_MAX_HANDLE " <> showT (cfmMaxHandle meta)
              , "#define G_FST_MAX_VALPOS " <> showT (cfmMaxValPos meta)
              , "#define G_FST_MAX_REG " <> showT maxReg
              , "#ifndef ZENO_HDR_ONLY"
              , "static const uint8_t ZENO_FST_HEADER[330] = {"
              ]
                ++ emitByteArray (cfmHeaderBytes meta)
                ++ [ "};"
                   , "static const uint8_t ZENO_FST_EPILOGUE[" <> showT (BS.length epBs) <> "] = {"
                   ]
                ++ emitByteArray epBs
                ++ [ "};"
                   , "static const uint8_t ZENO_FST_INIT_CURVAL[" <> showT (max 1 (BS.length initBs)) <> "] = {"
                   ]
                ++ (if BS.null initBs then ["    0"] else emitByteArray initBs)
                ++ [ "};"
                   , "static const ZenoFstSig G_FST_SIGS[" <> showT nSigs <> "] = {"
                   ]
                ++ zipWith fmtSig [0 ..] sigs
                ++ [ "};"
                   , "static const uint32_t G_FST_REG_MAP_IDXS[" <> showT nSigs <> "] = {"
                   ]
                ++ chunkRows 16 (zipWith fmtU32 [0 ..] flatMapIdxs)
                ++ [ "};"
                   , "static const ZenoSpan G_FST_REG_SPANS[" <> showT regArrLen <> "] = {"
                   ]
                ++ chunkRows 8 (zipWith fmtSpan [0 ..] regSpans)
                ++ [ "};"
                   , "#endif"
                   , ""
                   ]
    where
        sigs = cfmSignals meta
        nSigs = length sigs
        epBs = cfmEpilogueBytes meta
        initBs = cfmInitCurValBytes meta
        maxReg = foldl' (\acc s -> max acc (max (fssEventReg s) (fssReg s))) 0 sigs
        regArrLen = maxReg + 1

        sigByReg =
            foldl'
                (\acc (si, s) -> IM.insertWith (++) (fssEventReg s) [si] acc)
                IM.empty
                (zip [0 ..] sigs)

        (revIdxChunks, revRegSpans, _) = foldl' stepRegSpan ([], [], 0) [0 .. maxReg]
        stepRegSpan (!accX, !accS, !off) r =
            let xs = reverse (IM.findWithDefault [] r sigByReg)
                l = length xs
             in (xs : accX, (off, l) : accS, off + l)
        flatMapIdxs = concat (reverse revIdxChunks)
        regSpans = reverse revRegSpans

        emitByteArray bs = chunkRows 16 (zipWith fmtU8 [0 ..] (BS.unpack bs))
            where
                total = BS.length bs
                fmtU8 i w = showT w <> (if i + 1 < total then "," else "")

        fmtU32 i v = showT v <> "U" <> (if i + 1 < nSigs then "," else "")
        fmtSpan i (off, len) =
            "{" <> showT off <> "U," <> showT len <> "U}" <> (if i + 1 <= maxReg then "," else "")

        fmtSig i s =
            let p8 = take 8 (fssPath s ++ repeat 0)
                pLen = min 8 (length (fssPath s))
                pArr = T.intercalate ", " (map showT p8)
             in "    {"
                    <> showT (fssHandle s)
                    <> "U, "
                    <> showT (fssReg s)
                    <> ", "
                    <> showT (fssContigReg s)
                    <> ", "
                    <> showT pLen
                    <> "U, {"
                    <> pArr
                    <> "}, "
                    <> showT (fssBitLen s)
                    <> "U, "
                    <> showT (fssValOff s)
                    <> "U, "
                    <> showT (fssKind s)
                    <> ", \""
                    <> escText (fssName s)
                    <> "\"}"
                    <> (if i + 1 < nSigs then "," else "")

        escText =
            T.concatMap
                ( \c -> case c of
                    '\\' -> "\\\\"
                    '"' -> "\\\""
                    _ -> T.singleton c
                )

-- | Emit pure C99 binary FST VCDATA writer, FastLZ1 compressor, and ASCII waveform printer.
emitCFstRuntime :: TB.Builder
emitCFstRuntime =
    TB.fromText $
        T.unlines
            [ "#if G_FST_SIG_COUNT > 0"
            , "typedef struct {"
            , "    uint8_t *buf;"
            , "    size_t len;"
            , "    size_t cap;"
            , "    uint32_t prev_tidx;"
            , "    bool has_changes;"
            , "} ZenoFstChain;"
            , ""
            , "typedef struct {"
            , "    FILE *fp;"
            , "    uint8_t *curval;"
            , "    uint8_t *next_curval;"
            , "    uint8_t *prev_printed;"
            , "    uint8_t *tmp_bits;"
            , "    size_t tmp_cap;"
            , "    ZenoFstChain *chains;"
            , "    uint8_t *time_buf;"
            , "    size_t time_len;"
            , "    size_t time_cap;"
            , "    uint32_t time_count;"
            , "    uint64_t start_time;"
            , "    uint64_t sec_start_time;"
            , "    uint64_t cur_time;"
            , "    uint64_t last_time;"
            , "    bool has_time;"
            , "    size_t approx_bytes;"
            , "    uint64_t section_count;"
            , "    bool active;"
            , "    bool ascii_header_done;"
            , "    size_t *ascii_widths;"
            , "} ZenoFstCtx;"
            , ""
            , "static const uint8_t zeno_fst_lc[9] = {'U','X','0','1','Z','W','L','H','-'};"
            , ""
            , "static inline uint8_t zeno_fst_logic_ascii(int64_t v) {"
            , "    return (v >= 0 && v <= 8) ? zeno_fst_lc[v] : '-';"
            , "}"
            , ""
            , "static void zeno_fst_write_be64(FILE *fp, uint64_t v) {"
            , "    uint8_t b[8];"
            , "    int i;"
            , "    for (i = 7; i >= 0; i--) { b[i] = (uint8_t)(v & 0xFFU); v >>= 8; }"
            , "    (void)fwrite(b, 1, 8, fp);"
            , "}"
            , ""
            , "static void zeno_fst_put_varint_mem(uint8_t **buf, size_t *len, size_t *cap, uint64_t v) {"
            , "    do {"
            , "        uint8_t byte = (uint8_t)(v & 0x7FU);"
            , "        v >>= 7;"
            , "        if (v) byte |= 0x80U;"
            , "        if (*len >= *cap) {"
            , "            *cap = (*cap > 0) ? (*cap * 2U) : 64U;"
            , "            *buf = (uint8_t *)realloc(*buf, *cap);"
            , "        }"
            , "        (*buf)[(*len)++] = byte;"
            , "    } while (v);"
            , "}"
            , ""
            , "static void zeno_fst_put_bytes_mem(uint8_t **buf, size_t *len, size_t *cap, const uint8_t *src, size_t n) {"
            , "    if (n == 0) return;"
            , "    if (*len + n > *cap) {"
            , "        size_t nc = *cap ? *cap * 2U : 64U;"
            , "        while (nc < *len + n) nc *= 2U;"
            , "        *cap = nc;"
            , "        *buf = (uint8_t *)realloc(*buf, *cap);"
            , "    }"
            , "    memcpy(*buf + *len, src, n);"
            , "    *len += n;"
            , "}"
            , ""
            , "static void zeno_fst_put_varint_file(FILE *fp, uint64_t v) {"
            , "    uint8_t b[12];"
            , "    size_t n = 0;"
            , "    do {"
            , "        uint8_t byte = (uint8_t)(v & 0x7FU);"
            , "        v >>= 7;"
            , "        if (v) byte |= 0x80U;"
            , "        b[n++] = byte;"
            , "    } while (v);"
            , "    (void)fwrite(b, 1, n, fp);"
            , "}"
            , ""
            , "static size_t zeno_fastlz1_compress(const uint8_t *in, size_t in_len, uint8_t *out) {"
            , "    if (in_len == 0) return 0;"
            , "    if (in_len < 4) {"
            , "        out[0] = (uint8_t)(in_len - 1U);"
            , "        memcpy(out + 1, in, in_len);"
            , "        return in_len + 1U;"
            , "    }"
            , "    uint32_t htab[8192];"
            , "    memset(htab, 0, sizeof(htab));"
            , "    size_t ip = 2U, op = 3U, copy = 2U, copy_pos = 0U;"
            , "    out[0] = 31U; out[1] = in[0]; out[2] = in[1];"
            , "    size_t ip_limit = (in_len > 12U) ? (in_len - 12U) : 0U;"
            , "    size_t ip_bound = in_len - 2U;"
            , "    while (ip < ip_limit) {"
            , "        uint32_t u0 = (uint32_t)in[ip] | ((uint32_t)in[ip + 1U] << 8);"
            , "        uint32_t u1 = (uint32_t)in[ip + 1U] | ((uint32_t)in[ip + 2U] << 8);"
            , "        uint32_t hval = (u0 ^ (u1 ^ (u0 >> 3))) & 0x1FFFU;"
            , "        uint32_t ref = htab[hval];"
            , "        htab[hval] = (uint32_t)ip;"
            , "        size_t dist = (ip > (size_t)ref) ? (ip - (size_t)ref) : 0U;"
            , "        if (dist > 0U && dist < 8192U && in[ref] == in[ip] && in[ref + 1U] == in[ip + 1U] && in[ref + 2U] == in[ip + 2U]) {"
            , "            size_t r = (size_t)ref + 3U, m = ip + 3U;"
            , "            while (m < ip_bound && in[r] == in[m]) { r++; m++; }"
            , "            size_t match_len = m - ip;"
            , "            if (copy > 0U) { out[copy_pos] = (uint8_t)(copy - 1U); } else { op = copy_pos; }"
            , "            size_t d = dist - 1U;"
            , "            size_t ml = match_len - 2U;"
            , "            while (ml > 262U) {"
            , "                out[op++] = (uint8_t)((7U << 5) | (d >> 8));"
            , "                out[op++] = 253U;"
            , "                out[op++] = (uint8_t)(d & 0xFFU);"
            , "                ml -= 262U;"
            , "            }"
            , "            if (ml < 7U) {"
            , "                out[op++] = (uint8_t)((ml << 5) | (d >> 8));"
            , "                out[op++] = (uint8_t)(d & 0xFFU);"
            , "            } else {"
            , "                out[op++] = (uint8_t)((7U << 5) | (d >> 8));"
            , "                out[op++] = (uint8_t)(ml - 7U);"
            , "                out[op++] = (uint8_t)(d & 0xFFU);"
            , "            }"
            , "            if (m >= 2U) {"
            , "                uint32_t a0 = (uint32_t)in[m - 2U] | ((uint32_t)in[m - 1U] << 8);"
            , "                uint32_t a1 = (uint32_t)in[m - 1U] | ((uint32_t)in[m] << 8);"
            , "                htab[(a0 ^ (a1 ^ (a0 >> 3))) & 0x1FFFU] = (uint32_t)(m - 2U);"
            , "            }"
            , "            if (m + 1U < in_len) {"
            , "                uint32_t b0 = (uint32_t)in[m - 1U] | ((uint32_t)in[m] << 8);"
            , "                uint32_t b1 = (uint32_t)in[m] | ((uint32_t)in[m + 1U] << 8);"
            , "                htab[(b0 ^ (b1 ^ (b0 >> 3))) & 0x1FFFU] = (uint32_t)(m - 1U);"
            , "            }"
            , "            ip = m; copy_pos = op++; out[copy_pos] = 31U; copy = 0U;"
            , "        } else {"
            , "            out[op++] = in[ip++];"
            , "            if (++copy == 32U) { out[copy_pos] = 31U; copy_pos = op++; out[copy_pos] = 31U; copy = 0U; }"
            , "        }"
            , "    }"
            , "    while (ip < in_len) {"
            , "        out[op++] = in[ip++];"
            , "        if (++copy == 32U) { out[copy_pos] = 31U; copy_pos = op++; out[copy_pos] = 31U; copy = 0U; }"
            , "    }"
            , "    if (copy > 0U) { out[copy_pos] = (uint8_t)(copy - 1U); return op; }"
            , "    return copy_pos;"
            , "}"
            , ""
            , "static uint8_t zeno_fst_bit_char(const ZenoSlot *s, const ZenoFstSig *sig) {"
            , "    if (s->tag == ZENO_TAG_LOGIC || (sig->kind == 1 && s->tag == ZENO_TAG_ENUM)) {"
            , "        return zeno_fst_logic_ascii(s->v.i);"
            , "    }"
            , "    return (s->v.i & 1) ? '1' : '0';"
            , "}"
            , ""
            , "static inline ZenoSlot zeno_fst_read_sig_slot(const ZenoSim *sim, const ZenoFstSig *sig) {"
            , "    ZenoSlot cur = zeno_read_slot(sim, sig->reg);"
            , "    uint8_t d;"
            , "    for (d = 0; d < sig->path_len; d++) {"
            , "        int32_t k = sig->path[d];"
            , "        if (cur.tag == ZENO_TAG_RECORD && cur.v.gc) {"
            , "            cur = zeno_load_rec_field(&cur, k);"
            , "        } else if (cur.tag == ZENO_TAG_ARRAY && cur.v.gc) {"
            , "            const ZenoGCArray *arr = (const ZenoGCArray *)cur.v.gc;"
            , "            cur = (k >= 0 && (uint32_t)k < arr->hdr.len) ? arr->elems[k] : zeno_mk_i64(ZENO_TAG_NULL, 0);"
            , "        } else {"
            , "            return zeno_read_slot(sim, sig->contig_reg);"
            , "        }"
            , "    }"
            , "    return cur;"
            , "}"
            , ""
            , "static inline int32_t zeno_fst_direct_vec_reg(const ZenoSim *sim, const ZenoFstSig *sig) {"
            , "    if (sig->reg < 0) return -1;"
            , "    if (sig->path_len == 0) return sig->reg;"
            , "    ZenoRegLoc rloc = zeno_reg_loc(sig->reg);"
            , "    if (rloc.bank == ZENO_BANK_SLOT) {"
            , "        uint8_t rtag = sim->g_slots[rloc.idx].tag;"
            , "        if (rtag == ZENO_TAG_RECORD || rtag == ZENO_TAG_ARRAY) return -1;"
            , "    }"
            , "    return sig->contig_reg;"
            , "}"
            , ""
            , "static inline void zeno_fst_unpack_vec_bits(uint8_t *dst, uint32_t blen, const uint64_t *vp, uint32_t vw, bool is_logic) {"
            , "    memset(dst, 'x', blen);"
            , "    uint32_t n = vw < blen ? vw : blen;"
            , "    uint32_t k;"
            , "    if (!is_logic) {"
            , "        for (k = 0; k < n; k++) dst[k] = zeno_vec_get_bit(vp, vw, (int64_t)k) ? '1' : '0';"
            , "    } else {"
            , "        for (k = 0; k < n; k++) dst[k] = zeno_fst_logic_ascii((int64_t)zeno_vec_get_logic(vp, vw, (int64_t)k));"
            , "    }"
            , "}"
            , ""
            , "static void zeno_fst_encode_sig_bytes(ZenoFstCtx *ctx, const ZenoSim *sim, const ZenoFstSig *sig, uint8_t **out_ptr, size_t *out_len) {"
            , "    uint32_t blen = sig->bit_len;"
            , "    if (blen > ctx->tmp_cap) { ctx->tmp_cap = blen + 16U; ctx->tmp_bits = (uint8_t *)realloc(ctx->tmp_bits, ctx->tmp_cap); }"
            , "    int32_t dreg = zeno_fst_direct_vec_reg(sim, sig);"
            , "    if (dreg >= 0) {"
            , "        ZenoRegLoc vloc = zeno_reg_loc(dreg);"
            , "        if (vloc.bank == ZENO_BANK_VEC_BIT || vloc.bank == ZENO_BANK_VEC_LOGIC) {"
            , "            zeno_fst_unpack_vec_bits(ctx->tmp_bits, blen, sim->g_vec + vloc.idx, (uint32_t)vloc.width, vloc.bank == ZENO_BANK_VEC_LOGIC);"
            , "            *out_ptr = ctx->tmp_bits; *out_len = blen;"
            , "            return;"
            , "        }"
            , "    }"
            , "    if (sig->reg >= 0 && sig->path_len == 1) {"
            , "        ZenoRegLoc rloc = zeno_reg_loc(sig->reg);"
            , "        if (rloc.bank == ZENO_BANK_VEC_ARRAY_BIT || rloc.bank == ZENO_BANK_VEC_ARRAY_LOGIC) {"
            , "            ZenoVecArrayMeta m = g_vec_arrays[rloc.idx];"
            , "            int32_t ek = sig->path[0];"
            , "            if (ek >= 0 && (uint32_t)ek < m.arr_len) {"
            , "                const uint64_t *ep = sim->g_vec + m.word_off + (uint32_t)ek * (uint32_t)m.elem_nw;"
            , "                zeno_fst_unpack_vec_bits(ctx->tmp_bits, blen, ep, (uint32_t)m.elem_w, rloc.bank == ZENO_BANK_VEC_ARRAY_LOGIC);"
            , "            } else {"
            , "                memset(ctx->tmp_bits, 'x', blen);"
            , "            }"
            , "            *out_ptr = ctx->tmp_bits; *out_len = blen;"
            , "            return;"
            , "        }"
            , "    }"
            , "    ZenoSlot v = zeno_fst_read_sig_slot(sim, sig);"
            , "    if (sig->kind == 3) {"
            , "        double d = (v.tag == ZENO_TAG_REAL) ? v.v.d : (double)v.v.i;"
            , "        uint64_t bits = 0;"
            , "        memcpy(&bits, &d, sizeof(double));"
            , "        int k; for (k = 7; k >= 0; k--) { ctx->tmp_bits[k] = (uint8_t)(bits & 0xFFU); bits >>= 8; }"
            , "        *out_ptr = ctx->tmp_bits; *out_len = 8U;"
            , "        return;"
            , "    }"
            , "    if (blen == 1U && sig->kind != 4) {"
            , "        ctx->tmp_bits[0] = zeno_fst_bit_char(&v, sig);"
            , "        *out_ptr = ctx->tmp_bits; *out_len = 1U;"
            , "        return;"
            , "    }"
            , "    if (sig->kind == 2) {"
            , "        uint64_t uv = (uint64_t)v.v.i;"
            , "        uint32_t k;"
            , "        for (k = 0; k < blen; k++) {"
            , "            uint32_t shift = blen - 1U - k;"
            , "            ctx->tmp_bits[k] = (shift < 64U && ((uv >> shift) & 1ULL)) ? '1' : '0';"
            , "        }"
            , "        *out_ptr = ctx->tmp_bits; *out_len = blen;"
            , "        return;"
            , "    }"
            , "    memset(ctx->tmp_bits, 'x', blen);"
            , "    if (v.tag == ZENO_TAG_BIT_VECTOR && v.v.gc) {"
            , "        const ZenoGCBytes *b = (const ZenoGCBytes *)v.v.gc;"
            , "        uint32_t n = b->hdr.len < blen ? b->hdr.len : blen;"
            , "        uint32_t k; for (k = 0; k < n; k++) ctx->tmp_bits[k] = (b->data[k] & 1U) ? '1' : '0';"
            , "    } else if (v.tag == ZENO_TAG_LOGIC_VECTOR && v.v.gc) {"
            , "        const ZenoGCBytes *b = (const ZenoGCBytes *)v.v.gc;"
            , "        uint32_t n = b->hdr.len < blen ? b->hdr.len : blen;"
            , "        uint32_t k; for (k = 0; k < n; k++) ctx->tmp_bits[k] = zeno_fst_logic_ascii((int64_t)b->data[k]);"
            , "    } else if (v.tag == ZENO_TAG_ARRAY && v.v.gc) {"
            , "        const ZenoGCArray *a = (const ZenoGCArray *)v.v.gc;"
            , "        uint32_t n = a->hdr.len < blen ? a->hdr.len : blen;"
            , "        uint32_t k; for (k = 0; k < n; k++) ctx->tmp_bits[k] = zeno_fst_bit_char(&a->elems[k], sig);"
            , "    } else {"
            , "        ctx->tmp_bits[0] = zeno_fst_bit_char(&v, sig);"
            , "    }"
            , "    *out_ptr = ctx->tmp_bits; *out_len = blen;"
            , "}"
            , ""
            , "static void zeno_fst_flush_chunk(ZenoFstCtx *ctx) {"
            , "    if (!ctx || !ctx->active || !ctx->fp) return;"
            , "    long sec_start = ftell(ctx->fp);"
            , "    if (sec_start < 0) return;"
            , "    (void)fputc(255, ctx->fp);"
            , "    zeno_fst_write_be64(ctx->fp, 0);"
            , "    zeno_fst_write_be64(ctx->fp, ctx->sec_start_time);"
            , "    zeno_fst_write_be64(ctx->fp, ctx->cur_time);"
            , "    zeno_fst_write_be64(ctx->fp, 0);"
            , "    zeno_fst_put_varint_file(ctx->fp, (uint64_t)G_FST_MAX_VALPOS);"
            , "    zeno_fst_put_varint_file(ctx->fp, (uint64_t)G_FST_MAX_VALPOS);"
            , "    zeno_fst_put_varint_file(ctx->fp, (uint64_t)G_FST_MAX_HANDLE);"
            , "    if (G_FST_MAX_VALPOS > 0) (void)fwrite(ctx->curval, 1, (size_t)G_FST_MAX_VALPOS, ctx->fp);"
            , "    zeno_fst_put_varint_file(ctx->fp, (uint64_t)G_FST_MAX_HANDLE);"
            , "    long vc_start = ftell(ctx->fp);"
            , "    (void)fputc('F', ctx->fp);"
            , "    uint64_t *offs = (uint64_t *)calloc((size_t)G_FST_MAX_HANDLE + 1U, sizeof(uint64_t));"
            , "    uint8_t *has_off = (uint8_t *)calloc((size_t)G_FST_MAX_HANDLE + 1U, 1);"
            , "    uint64_t total_unc = 0;"
            , "    uint32_t h;"
            , "    for (h = 1; h <= (uint32_t)G_FST_MAX_HANDLE; h++) {"
            , "        ZenoFstChain *ch = &ctx->chains[h - 1U];"
            , "        if (ch->has_changes && ch->len > 0U) {"
            , "            long cp = ftell(ctx->fp);"
            , "            has_off[h] = 1;"
            , "            offs[h] = (uint64_t)(cp - vc_start);"
            , "            size_t uclen = ch->len;"
            , "            total_unc += (uint64_t)uclen;"
            , "            bool wrote_comp = false;"
            , "            if (uclen > 32U) {"
            , "                uint8_t *comp = (uint8_t *)malloc(uclen + (uclen >> 4) + 68U);"
            , "                size_t clen = zeno_fastlz1_compress(ch->buf, uclen, comp);"
            , "                if (clen < uclen) {"
            , "                    zeno_fst_put_varint_file(ctx->fp, (uint64_t)uclen);"
            , "                    (void)fwrite(comp, 1, clen, ctx->fp);"
            , "                    wrote_comp = true;"
            , "                }"
            , "                free(comp);"
            , "            }"
            , "            if (!wrote_comp) {"
            , "                zeno_fst_put_varint_file(ctx->fp, 0);"
            , "                (void)fwrite(ch->buf, 1, uclen, ctx->fp);"
            , "            }"
            , "        }"
            , "        ch->len = 0; ch->prev_tidx = 0; ch->has_changes = false;"
            , "    }"
            , "    long indx_pos = ftell(ctx->fp);"
            , "    uint64_t prev_pos = 0, zero_cnt = 0;"
            , "    for (h = 1; h <= (uint32_t)G_FST_MAX_HANDLE; h++) {"
            , "        if (has_off[h]) {"
            , "            if (zero_cnt > 0U) zeno_fst_put_varint_file(ctx->fp, zero_cnt << 1);"
            , "            uint64_t delta = offs[h] - prev_pos;"
            , "            zeno_fst_put_varint_file(ctx->fp, (delta << 1) | 1ULL);"
            , "            prev_pos = offs[h]; zero_cnt = 0;"
            , "        } else { zero_cnt++; }"
            , "    }"
            , "    if (zero_cnt > 0U) zeno_fst_put_varint_file(ctx->fp, zero_cnt << 1);"
            , "    long end_indx = ftell(ctx->fp);"
            , "    zeno_fst_write_be64(ctx->fp, (uint64_t)(end_indx - indx_pos));"
            , "    if (ctx->time_len > 0U) (void)fwrite(ctx->time_buf, 1, ctx->time_len, ctx->fp);"
            , "    zeno_fst_write_be64(ctx->fp, (uint64_t)ctx->time_len);"
            , "    zeno_fst_write_be64(ctx->fp, (uint64_t)ctx->time_len);"
            , "    zeno_fst_write_be64(ctx->fp, (uint64_t)ctx->time_count);"
            , "    long end_pos = ftell(ctx->fp);"
            , "    (void)fseek(ctx->fp, sec_start + 1L, SEEK_SET);"
            , "    zeno_fst_write_be64(ctx->fp, (uint64_t)(end_pos - (sec_start + 1L)));"
            , "    zeno_fst_write_be64(ctx->fp, ctx->sec_start_time);"
            , "    zeno_fst_write_be64(ctx->fp, ctx->cur_time);"
            , "    zeno_fst_write_be64(ctx->fp, total_unc);"
            , "    (void)fseek(ctx->fp, sec_start, SEEK_SET);"
            , "    (void)fputc(1, ctx->fp);"
            , "    (void)fseek(ctx->fp, end_pos, SEEK_SET);"
            , "    free(offs); free(has_off);"
            , "    if (G_FST_MAX_VALPOS > 0) memcpy(ctx->curval, ctx->next_curval, (size_t)G_FST_MAX_VALPOS);"
            , "    ctx->sec_start_time = ctx->cur_time;"
            , "    ctx->time_len = 0; ctx->time_count = 0; ctx->approx_bytes = 0;"
            , "    ctx->section_count++;"
            , "}"
            , ""
            , "static void zeno_fst_step_time(ZenoFstCtx *ctx, uint64_t fst_t) {"
            , "    if (!ctx || !ctx->active) return;"
            , "    if (!ctx->has_time || fst_t > ctx->last_time) {"
            , "        uint64_t delta = (!ctx->has_time) ? fst_t : (fst_t - ctx->last_time);"
            , "        ctx->last_time = fst_t; ctx->cur_time = fst_t; ctx->has_time = true;"
            , "        zeno_fst_put_varint_mem(&ctx->time_buf, &ctx->time_len, &ctx->time_cap, delta);"
            , "        ctx->time_count++;"
            , "        if (ctx->approx_bytes >= 4194304U) zeno_fst_flush_chunk(ctx);"
            , "    }"
            , "}"
            , ""
            , "static uint8_t zeno_fst_pack_n_bits(const uint8_t *bits, size_t n, uint8_t *out) {"
            , "    size_t i;"
            , "    for (i = 0; i < n; i++) { if (bits[i] != '0' && bits[i] != '1') return 0U; }"
            , "    size_t bcnt = (n + 7U) >> 3;"
            , "    for (i = 0; i < bcnt; i++) {"
            , "        uint8_t acc = 0; size_t k;"
            , "        for (k = 0; k < 8U; k++) {"
            , "            size_t bp = (i << 3) + k;"
            , "            if (bp < n && bits[bp] == '1') acc |= (uint8_t)(1U << (7U - k));"
            , "        }"
            , "        out[i] = acc;"
            , "    }"
            , "    return 1U;"
            , "}"
            , ""
            , "static void zeno_fst_dump_sig_idx(ZenoFstCtx *ctx, const ZenoSim *sim, size_t sidx, bool force) {"
            , "    const ZenoFstSig *sig = &G_FST_SIGS[sidx];"
            , "    uint8_t *val_b = NULL; size_t val_n = 0;"
            , "    zeno_fst_encode_sig_bytes(ctx, sim, sig, &val_b, &val_n);"
            , "    if (!force && ctx->prev_printed[sidx] && memcmp(ctx->next_curval + sig->val_off, val_b, val_n) == 0) return;"
            , "    ctx->prev_printed[sidx] = 1;"
            , "    memcpy(ctx->next_curval + sig->val_off, val_b, val_n);"
            , "    ZenoFstChain *ch = &ctx->chains[sig->handle - 1U];"
            , "    uint32_t tidx = (ctx->time_count > 0U) ? (ctx->time_count - 1U) : 0U;"
            , "    uint32_t tdelta = (tidx >= ch->prev_tidx) ? (tidx - ch->prev_tidx) : 0U;"
            , "    ch->prev_tidx = tidx; ch->has_changes = true;"
            , "    if (sig->kind == 3) {"
            , "        uint64_t hdr = ((uint64_t)tdelta << 1) | 1ULL;"
            , "        zeno_fst_put_varint_mem(&ch->buf, &ch->len, &ch->cap, hdr);"
            , "        zeno_fst_put_bytes_mem(&ch->buf, &ch->len, &ch->cap, val_b, 8U);"
            , "        ctx->approx_bytes += 12U;"
            , "    } else if (sig->bit_len == 1U) {"
            , "        uint8_t c = val_b[0];"
            , "        uint64_t rcv = (c == '0') ? ((uint64_t)tdelta << 2) : (c == '1') ? (((uint64_t)tdelta << 2) | 2ULL)"
            , "            : (c == 'x' || c == 'X') ? (1ULL | ((uint64_t)tdelta << 4)) : (c == 'z' || c == 'Z') ? (3ULL | ((uint64_t)tdelta << 4))"
            , "            : (c == 'h' || c == 'H') ? (5ULL | ((uint64_t)tdelta << 4)) : (c == 'u' || c == 'U') ? (7ULL | ((uint64_t)tdelta << 4))"
            , "            : (c == 'w' || c == 'W') ? (9ULL | ((uint64_t)tdelta << 4)) : (c == 'l' || c == 'L') ? (11ULL | ((uint64_t)tdelta << 4))"
            , "            : (13ULL | ((uint64_t)tdelta << 4));"
            , "        zeno_fst_put_varint_mem(&ch->buf, &ch->len, &ch->cap, rcv);"
            , "        ctx->approx_bytes += 2U;"
            , "    } else {"
            , "        size_t bcnt = (val_n + 7U) >> 3;"
            , "        uint8_t *packed = (uint8_t *)malloc(bcnt + 1U);"
            , "        if (zeno_fst_pack_n_bits(val_b, val_n, packed)) {"
            , "            zeno_fst_put_varint_mem(&ch->buf, &ch->len, &ch->cap, (uint64_t)tdelta << 1);"
            , "            zeno_fst_put_bytes_mem(&ch->buf, &ch->len, &ch->cap, packed, bcnt);"
            , "        } else {"
            , "            zeno_fst_put_varint_mem(&ch->buf, &ch->len, &ch->cap, ((uint64_t)tdelta << 1) | 1ULL);"
            , "            zeno_fst_put_bytes_mem(&ch->buf, &ch->len, &ch->cap, val_b, val_n);"
            , "        }"
            , "        free(packed);"
            , "        ctx->approx_bytes += val_n + 4U;"
            , "    }"
            , "}"
            , ""
            , "static inline void zeno_fst_dump_reg_span(ZenoFstCtx *ctx, const ZenoSim *sim, int32_t tgt) {"
            , "    if (tgt >= 0 && tgt <= G_FST_MAX_REG) {"
            , "        ZenoSpan sp = G_FST_REG_SPANS[tgt];"
            , "        uint32_t k; for (k = 0; k < sp.len; k++) zeno_fst_dump_sig_idx(ctx, sim, G_FST_REG_MAP_IDXS[sp.off + k], false);"
            , "    }"
            , "}"
            , ""
            , "static void zeno_fst_init(ZenoFstCtx *ctx, const ZenoSim *sim) {"
            , "    memset(ctx, 0, sizeof(*ctx));"
            , "    if (ZENO_TRACE_MODE != 0 && G_FST_MAX_HANDLE > 0) {"
            , "        ctx->fp = fopen(ZENO_WAVE_FILE, \"wb\");"
            , "        if (ctx->fp) {"
            , "            ctx->active = true;"
            , "            (void)fwrite(ZENO_FST_HEADER, 1, 330U, ctx->fp);"
            , "            size_t vz = (size_t)G_FST_MAX_VALPOS + 1U;"
            , "            ctx->curval = (uint8_t *)calloc(vz, 1);"
            , "            ctx->next_curval = (uint8_t *)calloc(vz, 1);"
            , "            if (G_FST_MAX_VALPOS > 0) {"
            , "                memcpy(ctx->curval, ZENO_FST_INIT_CURVAL, (size_t)G_FST_MAX_VALPOS);"
            , "                memcpy(ctx->next_curval, ZENO_FST_INIT_CURVAL, (size_t)G_FST_MAX_VALPOS);"
            , "            }"
            , "            ctx->prev_printed = (uint8_t *)calloc((size_t)G_FST_SIG_COUNT, 1);"
            , "            ctx->chains = (ZenoFstChain *)calloc((size_t)G_FST_MAX_HANDLE, sizeof(ZenoFstChain));"
            , "            zeno_fst_step_time(ctx, 0ULL);"
            , "            size_t si; for (si = 0; si < (size_t)G_FST_SIG_COUNT; si++) zeno_fst_dump_sig_idx(ctx, sim, si, true);"
            , "        }"
            , "    }"
            , "}"
            , ""
            , "static void zeno_fst_dump_changed(ZenoFstCtx *ctx, const ZenoSim *sim) {"
            , "    if (!ctx || !ctx->active) return;"
            , "    uint64_t fst_t = (uint64_t)sim->sim_time * 1000000ULL + (uint64_t)sim->sim_delta;"
            , "    zeno_fst_step_time(ctx, fst_t);"
            , "    size_t i;"
            , "    for (i = 0; i < sim->ev_count; i++) zeno_fst_dump_reg_span(ctx, sim, sim->ev_buf[i]);"
            , "}"
            , ""
            , "#if G_AMS_ACTIVE"
            , "static void zeno_fst_dump_ams_regs(ZenoFstCtx *ctx, const ZenoSim *sim, int64_t t_fs, const int32_t *r1, size_t n1, const int32_t *r2, size_t n2) {"
            , "    if (!ctx || !ctx->active) return;"
            , "    zeno_fst_step_time(ctx, (uint64_t)t_fs * 1000000ULL);"
            , "    size_t i;"
            , "    for (i = 0; i < n1; i++) zeno_fst_dump_reg_span(ctx, sim, r1[i]);"
            , "    for (i = 0; i < n2; i++) zeno_fst_dump_reg_span(ctx, sim, r2[i]);"
            , "}"
            , "#endif"
            , ""
            , "static void zeno_fst_close(ZenoFstCtx *ctx) {"
            , "    if (!ctx) return;"
            , "    if (ctx->active && ctx->fp) {"
            , "        bool pending = (ctx->time_len > 0U || ctx->section_count == 0ULL);"
            , "        if (pending) zeno_fst_flush_chunk(ctx);"
            , "        (void)fwrite(ZENO_FST_EPILOGUE, 1, sizeof(ZENO_FST_EPILOGUE), ctx->fp);"
            , "        (void)fseek(ctx->fp, 9L, SEEK_SET);"
            , "        zeno_fst_write_be64(ctx->fp, ctx->start_time);"
            , "        zeno_fst_write_be64(ctx->fp, ctx->cur_time);"
            , "        (void)fseek(ctx->fp, 65L, SEEK_SET);"
            , "        zeno_fst_write_be64(ctx->fp, ctx->section_count);"
            , "        fclose(ctx->fp);"
            , "        printf(\"Wrote %s\\n\", ZENO_WAVE_FILE);"
            , "    }"
            , "    if (ctx->chains) {"
            , "        uint32_t i; for (i = 0; i < (uint32_t)G_FST_MAX_HANDLE; i++) free(ctx->chains[i].buf);"
            , "        free(ctx->chains);"
            , "    }"
            , "    free(ctx->curval); free(ctx->next_curval); free(ctx->prev_printed);"
            , "    free(ctx->tmp_bits); free(ctx->time_buf); free(ctx->ascii_widths);"
            , "}"
            , ""
            , "static void zeno_ascii_print_header(ZenoFstCtx *ctx) {"
            , "    if (!ZENO_ASCII_WAVE || ctx->ascii_header_done) return;"
            , "    ctx->ascii_header_done = true;"
            , "    ctx->ascii_widths = (size_t *)calloc((size_t)G_FST_SIG_COUNT, sizeof(size_t));"
            , "    printf(\"%-14s\", \"Time (ps)\");"
            , "    size_t i;"
            , "    for (i = 0; i < (size_t)G_FST_SIG_COUNT; i++) {"
            , "        size_t nl = strlen(G_FST_SIGS[i].name);"
            , "        size_t w = nl > 8U ? nl : 8U;"
            , "        ctx->ascii_widths[i] = w;"
            , "        printf(\" | %-*s\", (int)w, G_FST_SIGS[i].name);"
            , "    }"
            , "    printf(\"\\n\");"
            , "}"
            , ""
            , "static void zeno_ascii_print_row(ZenoFstCtx *ctx, const ZenoSim *sim, int64_t t_fs, int32_t delta) {"
            , "    if (!ZENO_ASCII_WAVE) return;"
            , "    if (!ctx->ascii_header_done) zeno_ascii_print_header(ctx);"
            , "    char tbuf[32];"
            , "    snprintf(tbuf, sizeof(tbuf), \"%\" PRId64 \"+%d\", (int64_t)(t_fs / INT64_C(1000)), (int)delta);"
            , "    printf(\"%-14s\", tbuf);"
            , "    size_t i;"
            , "    for (i = 0; i < (size_t)G_FST_SIG_COUNT; i++) {"
            , "        ZenoSlot v = zeno_fst_read_sig_slot(sim, &G_FST_SIGS[i]);"
            , "        char vbuf[64];"
            , "        zeno_slot_format(&v, vbuf, sizeof(vbuf));"
            , "        printf(\" | %-*s\", (int)ctx->ascii_widths[i], vbuf);"
            , "    }"
            , "    printf(\"\\n\");"
            , "}"
            , "#endif"
            , ""
            ]
