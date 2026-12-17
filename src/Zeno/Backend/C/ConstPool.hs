{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.ConstPool
-- Description : Static constant pool interning and C99 literal formatting
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Interns deduplicated immutable byte blobs, composite arrays/records,
-- fixed-point bounds tables, and enum image format tables across a
-- 'LoweredDesign', plus C99 scalar/string literal formatting helpers.
module Zeno.Backend.C.ConstPool
    ( CBlobEntry (..)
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
    , fixedBoundsOf
    , scalarBlobSpec
    , escapeCLiteral
    , formatCDouble
    )
where

-- Standard Library
import Data.Array (elems)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (mapAccumL)
import Data.Word (Word8)
import Numeric (showHex)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( CallTarget (..)
    , FixedOp (..)
    , Instr (..)
    , Intrinsic (..)
    , ScalarFormat (..)
    , Value (..)
    , logic9ToWord8
    )
import Zeno.Lowering.Design
    ( LoweredAMS (..)
    , LoweredCombDAG (..)
    , LoweredCombNode (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , LoweredSubprogram (..)
    )

-- | Deduplicated immutable byte-vector or string literal in the C constant pool.
data CBlobEntry = CBlobEntry
    { cbeId :: !Int
      -- ^ Unique blob identifier (@0 .. N-1@).
    , cbeSubTag :: !Int
      -- ^ Sub-tag distinguishing string (@6@), logic vector (@12@), and bit vector (@15@).
    , cbeBytes :: !BS.ByteString
      -- ^ Raw payload bytes.
    }
    deriving (Show, Eq)

-- | Normalized slot descriptor inside a statically hoisted constant array/record.
data CCompSlot
    = CCSNull
    | CCSInt !Integer
    | CCSTime !Integer
    | CCSBool !Bool
    | CCSBit !Word8
    | CCSLogic !Word8
    | CCSEnum !Int
    | CCSFile !Int
    | CCSHeapRef !Int
    | CCSProtected
    | CCSReal !Double
    | CCSStringBlob !Int
    | CCSLogicBlob !Int
    | CCSBitBlob !Int
    | CCSArray !Int
    | CCSRecord !Int
    deriving (Show, Eq, Ord)

-- | Canonical key for deduplicating constant arrays and records bottom-up.
data CCompKey
    = CKArray ![CCompSlot]
    | CKRecord ![(Int, CCompSlot)]
    deriving (Show, Eq, Ord)

-- | Deduplicated immutable constant array or record allocated once at startup.
data CCompEntry = CCompEntry
    { cceId :: !Int
      -- ^ Unique composite constant identifier (@0 .. M-1@).
    , cceKey :: !CCompKey
      -- ^ Normalized structural key ('CKArray' or 'CKRecord').
    }
    deriving (Show, Eq)

-- | Accumulator of static byte blobs, composite constants, fixed-point bounds
-- spans, and enum format tables.
data CConstPool = CConstPool
    { ccpMap :: !(Map.Map (Int, BS.ByteString) Int)
      -- ^ Deduplication map for constant byte blobs keyed by @(subTag, bytes)@.
    , ccpRev :: ![CBlobEntry]
      -- ^ Reversed list of interned blob entries.
    , ccpNextId :: !Int
      -- ^ Next free blob identifier.
    , ccpCompMap :: !(Map.Map CCompKey Int)
      -- ^ Structural deduplication map for composite constants.
    , ccpValCompMap :: !(Map.Map Value (T.Text, Int))
      -- ^ Value lookup table mapping hoisted arrays/records to @(C tag, compId)@.
    , ccpCompRev :: ![CCompEntry]
      -- ^ Reversed list of interned composite constants.
    , ccpCompNextId :: !Int
      -- ^ Next free composite constant identifier.
    , ccpFixedMap :: !(Map.Map [(Int, Int, Bool)] Int)
      -- ^ Deduplication map for fixed-point bounds descriptors.
    , ccpFixedRev :: ![([(Int, Int, Bool)], Int)]
      -- ^ Reversed list of @(boundsList, fixedId)@ pairs.
    , ccpFixedNextId :: !Int
      -- ^ Next free fixed-point bounds identifier.
    , ccpEnumMap :: !(Map.Map [T.Text] Int)
      -- ^ Deduplication map for @'IMAGE@/@'VALUE@ enumeration literal lists.
    , ccpEnumRev :: ![([T.Text], Int)]
      -- ^ Reversed list of @(literals, enumFmtId)@ pairs.
    , ccpEnumNextId :: !Int
      -- ^ Next free enumeration format identifier.
    }
    deriving (Show, Eq)

-- | Empty constant pool.
emptyConstPool :: CConstPool
emptyConstPool =
    CConstPool
        Map.empty
        []
        0
        Map.empty
        Map.empty
        []
        0
        Map.empty
        []
        0
        Map.empty
        []
        0

-- | Extract @(subTag, rawBytes, cTagName)@ for string or vector IR literals.
scalarBlobSpec :: Value -> Maybe (Int, BS.ByteString, T.Text)
scalarBlobSpec = \case
    VString txt -> Just (6, TE.encodeUtf8 txt, "ZENO_TAG_STRING")
    VLogicVector bs -> Just (12, bs, "ZENO_TAG_LOGIC_VECTOR")
    VBitVector bs -> Just (15, bs, "ZENO_TAG_BIT_VECTOR")
    _ -> Nothing

-- | Intern a constant payload byte array returning its blob ID and updated pool.
internConstBlob :: Int -> BS.ByteString -> CConstPool -> (Int, CConstPool)
internConstBlob !subTag !bs pool = case Map.lookup key (ccpMap pool) of
    Just bid -> (bid, pool)
    Nothing ->
        let bid = ccpNextId pool
            entry = CBlobEntry bid subTag bs
            pool' =
                pool
                    { ccpMap = Map.insert key bid (ccpMap pool)
                    , ccpRev = entry : ccpRev pool
                    , ccpNextId = bid + 1
                    }
         in (bid, pool')
    where
        key = (subTag, bs)

-- | Intern a constant composite ('CKArray' or 'CKRecord') bottom-up.
internConstComp :: CCompKey -> CConstPool -> (Int, CConstPool)
internConstComp key pool = case Map.lookup key (ccpCompMap pool) of
    Just cid -> (cid, pool)
    Nothing ->
        let cid = ccpCompNextId pool
            entry = CCompEntry cid key
            pool' =
                pool
                    { ccpCompMap = Map.insert key cid (ccpCompMap pool)
                    , ccpCompRev = entry : ccpCompRev pool
                    , ccpCompNextId = cid + 1
                    }
         in (cid, pool')

-- | Lookup an already-interned static composite constant ID and C tag name.
lookupConstComp :: Value -> CConstPool -> Maybe (T.Text, Int)
lookupConstComp val pool = Map.lookup val (ccpValCompMap pool)

-- | Intern a 'FixedOp' bounds list returning its span ID and updated pool.
internFixedBounds :: [(Int, Int, Bool)] -> CConstPool -> (Int, CConstPool)
internFixedBounds bs pool = case Map.lookup bs (ccpFixedMap pool) of
    Just fid -> (fid, pool)
    Nothing ->
        let fid = ccpFixedNextId pool
            pool' =
                pool
                    { ccpFixedMap = Map.insert bs fid (ccpFixedMap pool)
                    , ccpFixedRev = (bs, fid) : ccpFixedRev pool
                    , ccpFixedNextId = fid + 1
                    }
         in (fid, pool')

-- | Intern a 'FmtEnum' literal list returning its span ID and updated pool.
internEnumFmt :: [T.Text] -> CConstPool -> (Int, CConstPool)
internEnumFmt lits pool = case Map.lookup lits (ccpEnumMap pool) of
    Just eid -> (eid, pool)
    Nothing ->
        let eid = ccpEnumNextId pool
            pool' =
                pool
                    { ccpEnumMap = Map.insert lits eid (ccpEnumMap pool)
                    , ccpEnumRev = (lits, eid) : ccpEnumRev pool
                    , ccpEnumNextId = eid + 1
                    }
         in (eid, pool')

-- | Pre-collect all constant string/vector blobs, fixed bounds, and enum formats.
collectDesignBlobs :: LoweredDesign -> CConstPool
collectDesignBlobs ld = foldl' scanInst pool0 allInsts
    where
        ams = ldAMS ld
        pool0 =
            foldl'
                (\acc (_, v) -> scanValue acc v)
                emptyConstPool
                (ldInitValues ld ++ lamsStaticConsts ams)
        subInsts = concatMap (elems . lsubInsts) (IM.elems (ldSubprogsById ld))
        allInsts =
            concatMap (elems . lpInsts) (maybe id (:) (ldInitProcess ld) (ldProcesses ld))
                ++ concatMap lcnInstrs (elems (lcdNodes (ldCombDAG ld)))
                ++ subInsts
                ++ elems (lamsFusedInsts ams)

        scanInst p = \case
            LoadConst v _ -> scanValue p v
            InitArray _ _ v -> scanValue p v
            Image (FmtEnum lits) _ _ -> snd (internEnumFmt lits p)
            Value (FmtEnum lits) _ _ -> snd (internEnumFmt lits p)
            Call (NativeIntrinsic (IntrinFixedPkg fop)) _ _ -> case fixedBoundsOf fop of
                Just bs -> snd (internFixedBounds bs p)
                Nothing -> p
            _ -> p

        scanValue p val = snd (internAnyValue p val)

        internAnyValue p = \case
            VNull -> (Just CCSNull, p)
            VInt v -> (Just (CCSInt (toInteger v)), p)
            VTime v -> (Just (CCSTime (toInteger v)), p)
            VBool b -> (Just (CCSBool b), p)
            VBit b -> (Just (CCSBit b), p)
            VLogic l -> (Just (CCSLogic (logic9ToWord8 l)), p)
            VEnum n -> (Just (CCSEnum n), p)
            VFile f -> (Just (CCSFile f), p)
            VHeapRef h -> (Just (CCSHeapRef h), p)
            VProtectedVal _ -> (Just CCSProtected, p)
            VReal d -> (Just (CCSReal d), p)
            val
                | Just (subTag, bs, _) <- scalarBlobSpec val ->
                    let (bid, p') = internConstBlob subTag bs p
                        ctor = case subTag of
                            6 -> CCSStringBlob bid
                            12 -> CCSLogicBlob bid
                            _ -> CCSBitBlob bid
                     in (Just ctor, p')
            val@(VArray vs) ->
                let (p1, mSlots) = mapAccumL stepElem p vs
                 in case sequence mSlots of
                        Nothing -> (Nothing, p1)
                        Just slots ->
                            let (cid, p2) = internConstComp (CKArray slots) p1
                                p3 =
                                    p2
                                        { ccpValCompMap =
                                            Map.insert
                                                val
                                                ("ZENO_TAG_ARRAY", cid)
                                                (ccpValCompMap p2)
                                        }
                             in (Just (CCSArray cid), p3)
            val@(VRecordVal m) ->
                let pairs = sortBy (\(a, _) (b, _) -> compare a b) (IM.toList m)
                    stepField acc (k, v) =
                        let (ms, acc') = internAnyValue acc v
                         in (acc', fmap (\s -> (k, s)) ms)
                    (p1, mFields) = mapAccumL stepField p pairs
                 in case sequence mFields of
                        Nothing -> (Nothing, p1)
                        Just fields ->
                            let (cid, p2) = internConstComp (CKRecord fields) p1
                                p3 =
                                    p2
                                        { ccpValCompMap =
                                            Map.insert
                                                val
                                                ("ZENO_TAG_RECORD", cid)
                                                (ccpValCompMap p2)
                                        }
                             in (Just (CCSRecord cid), p3)
            VMirrorVal m ->
                let p1 = foldl' (\acc v -> snd (internAnyValue acc v)) p (Map.elems m)
                 in (Nothing, p1)

        stepElem acc v =
            let (ms, acc') = internAnyValue acc v
             in (acc', ms)

-- | Extract the static slice/index bounds list carried by a 'FixedOp', if any.
fixedBoundsOf :: FixedOp -> Maybe [(Int, Int, Bool)]
fixedBoundsOf = \case
    FixedAdd bs _ -> Just bs
    FixedSub bs _ -> Just bs
    FixedMul bs _ -> Just bs
    FixedDiv bs _ -> Just bs
    FixedRem bs _ -> Just bs
    FixedMod bs _ -> Just bs
    FixedEq bs _ -> Just bs
    FixedNeq bs _ -> Just bs
    FixedLt bs _ -> Just bs
    FixedLte bs _ -> Just bs
    FixedGt bs _ -> Just bs
    FixedGte bs _ -> Just bs
    FixedAbs bs _ -> Just bs
    FixedResize bs _ -> Just bs
    FixedToReal bs _ -> Just bs
    FixedToInteger bs _ -> Just bs
    FixedToUnsigned bs _ -> Just bs
    FixedToSigned bs _ -> Just bs
    FixedToUFixed bs -> Just bs
    FixedToSFixed bs -> Just bs
    FixedToString bs _ -> Just bs
    FixedToHString bs _ -> Just bs
    FixedToOString bs _ -> Just bs
    FixedAddCarry bs _ -> Just bs
    FixedMac bs _ -> Just bs
    FixedFindLeftmost bs _ -> Just bs
    FixedFindRightmost bs _ -> Just bs
    _ -> Nothing

-- | Escape arbitrary Haskell 'T.Text' as a C99 string literal body (without quotes).
escapeCLiteral :: T.Text -> T.Text
escapeCLiteral = T.concatMap esc
    where
        esc '\\' = "\\\\"
        esc '"' = "\\\""
        esc '\n' = "\\n"
        esc '\r' = "\\r"
        esc '\t' = "\\t"
        esc c
            | c >= ' ' && c <= '~' = T.singleton c
            | otherwise =
                let hex = showHex (fromEnum c) ""
                 in T.pack ("\\x" ++ (if length hex < 2 then "0" else "") ++ hex)

-- | Format a 'Double' as a C99 floating-point expression handling NaN and Inf.
formatCDouble :: Double -> T.Text
formatCDouble d
    | isNaN d = "NAN"
    | isInfinite d = if d > 0 then "INFINITY" else "(-INFINITY)"
    | otherwise = T.pack (show d)
