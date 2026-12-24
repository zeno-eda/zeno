{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.Intrinsics
-- Description : Elaboration-time AST/VType classification and layout helpers
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Holds VHDL frontend AST and semantic 'ST.VType' inspection helpers used
-- during elaboration (intrinsic call classification, storage slot layout,
-- parameter mode translation, scalar formatting, and waveform trace
-- metadata lowering), keeping 'Zeno.Elaboration.IR' completely independent
-- of 'Zeno.Frontend.AST' and 'Zeno.Semantic.Types'.
module Zeno.Elaboration.Intrinsics
    ( -- * Parameter Mode & Expression Helpers
      toParamMode
    , rexprToIntVal
    , extractArrayBoundsFromTypes

      -- * IR Type & Format Lowering
    , vtypeToTypeTag
    , vtypeStaticWidth
    , scalarFormatFromType
    , vtypeToTraceType

      -- * Subprogram & Intrinsic Classification
    , getSpecDesignator
    , specHasFixed
    , specIsSignedFixed
    , specHasVector
    , specIsSignedVector
    , specIsBitVector
    , specIsStdLogicTextio
    , specIsNumericVector
    , specHasMirror
    , specReturnsLine
    , specReturnsReal
    , classifyIntrinsic

      -- * Static Storage & SoA Layout Helpers
    , calcLen
    , maxSoAArrayLen
    , isSoAEligibleLeafType
    , soaRecordArrayInfo
    , typeSlotCount
    , typeSlotTypes
    , recordFieldIndex
    , recordFieldOffset
    )
where

-- Standard Libraries
import Control.Applicative ((<|>))
import Data.List (findIndex)
-- External Libraries
import Data.Text (Text)
import qualified Data.Text as T

-- Zeno Modules
import Zeno.Elaboration.IR.Core
    ( EnvOp (..)
    , FixedOp (..)
    , Intrinsic (..)
    , ParamMode (..)
    , ReflectionOp (..)
    , ScalarFormat (..)
    , TextioOp (..)
    , TraceEnumLit (..)
    , TraceRecordField (..)
    , TraceType (..)
    , TypeTag (..)
    , VectorOp (..)
    , classifyFixedOp
    , classifyVectorOp
    , lookupComplexOverloadableMath1
    , lookupStaticIntrinsic
    , matchReflectionOp
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.Types as ST

-- | Convert a frontend VHDL interface 'AST.Mode' into IR 'ParamMode'.
toParamMode :: AST.Mode -> ParamMode
toParamMode AST.ModeIn = ParamIn
toParamMode AST.ModeOut = ParamOut
toParamMode AST.ModeInOut = ParamInOut
toParamMode AST.ModeBuffer = ParamBuffer
toParamMode AST.ModeLinkage = ParamLinkage

-- | Convert a simple resolved expression into an 'Integer' value if possible.
rexprToIntVal :: ST.RExpr -> Maybe Integer
rexprToIntVal (ST.RExpr _ _ desc) = case desc of
    ST.RQual _ e -> rexprToIntVal e
    ST.RLit (AST.LInt v _) -> Just v
    ST.RUnary AST.UMinus e -> negate <$> rexprToIntVal e
    ST.RUnary AST.UPlus e -> rexprToIntVal e
    ST.RBinary AST.Add l r -> (+) <$> rexprToIntVal l <*> rexprToIntVal r
    ST.RBinary AST.Sub l r -> (-) <$> rexprToIntVal l <*> rexprToIntVal r
    ST.RBinary AST.Mul l r -> (*) <$> rexprToIntVal l <*> rexprToIntVal r
    _ -> Nothing

-- | Extract discrete range bounds from semantic types.
extractArrayBoundsFromTypes :: [ST.VType] -> [(Int, Int, Bool)]
extractArrayBoundsFromTypes = concatMap getBounds
    where
        getBounds (ST.VArray idxs _ _) = concatMap getIdxBounds idxs
        getBounds _ = []
        getIdxBounds (ST.VIndexDiscrete (ST.VRangeDownto el er)) =
            case (rexprToIntVal el, rexprToIntVal er) of
                (Just l, Just r) -> [(fromIntegral l, fromIntegral r, True)]
                _ -> []
        getIdxBounds (ST.VIndexDiscrete (ST.VRangeTo el er)) =
            case (rexprToIntVal el, rexprToIntVal er) of
                (Just l, Just r) -> [(fromIntegral l, fromIntegral r, False)]
                _ -> []
        getIdxBounds _ = []

-- | Convert a semantic 'ST.VType' to its static 'TypeTag' for IR metadata.
vtypeToTypeTag :: ST.VType -> TypeTag
vtypeToTypeTag vt = case vt of
    ST.VInteger{} -> TyInt
    ST.VReal{} -> TyReal
    ST.VQuantity{} -> TyReal
    ST.VPhysical{} -> TyTime
    ST.VString{} -> TyString
    ST.VAccess{} -> TyHeapRef
    ST.VFile{} -> TyFile
    ST.VRecord{} -> TyRecord
    ST.VEnum _ mName -> case fmap T.toLower mName of
        Just "boolean" -> TyBool
        Just "bit" -> TyBit
        Just "std_ulogic" -> TyLogic
        Just "std_logic" -> TyLogic
        _ -> TyEnum
    ST.VArray _ elemT mName ->
        case fmap T.toLower mName of
            Just "bit_vector" -> TyBitVector
            Just "std_logic_vector" -> TyLogicVector
            Just "std_ulogic_vector" -> TyLogicVector
            Just "unsigned" -> TyLogicVector
            Just "signed" -> TyLogicVector
            _ -> case elemT of
                ST.VEnum _ (Just en)
                    | T.toLower en == "bit" -> TyBitVector
                    | T.toLower en `elem` ["std_ulogic", "std_logic"] -> TyLogicVector
                _ -> TyArray
    _ -> TyGeneric

-- | Compute static scalar\/vector bit width from a 'ST.VType' when statically constant.
vtypeStaticWidth :: ST.VType -> Maybe Int
vtypeStaticWidth vt = case vt of
    ST.VInteger{} -> Just 64
    ST.VReal{} -> Just 64
    ST.VPhysical{} -> Just 64
    ST.VQuantity{} -> Just 64
    ST.VEnum _ mName -> case fmap T.toLower mName of
        Just "boolean" -> Just 1
        Just "bit" -> Just 1
        Just "std_ulogic" -> Just 1
        Just "std_logic" -> Just 1
        _ -> Just 32
    ST.VArray [ST.VIndexDiscrete r] _ _ -> staticRangeLen r
    ST.VString (Just r) _ -> fmap (* 8) (staticRangeLen r)
    _ -> Nothing
    where
        staticRangeLen (ST.VRangeTo l r) = do
            li <- fromInteger <$> rexprToIntVal l
            ri <- fromInteger <$> rexprToIntVal r
            Just $ if ri >= li then ri - li + 1 else 0
        staticRangeLen (ST.VRangeDownto l r) = do
            li <- fromInteger <$> rexprToIntVal l
            ri <- fromInteger <$> rexprToIntVal r
            Just $ if li >= ri then li - ri + 1 else 0

-- | Lower a semantic 'ST.VType' into a compact 'ScalarFormat' descriptor.
scalarFormatFromType :: ST.VType -> ScalarFormat
scalarFormatFromType vtype = case vtype of
    ST.VInteger _ _ -> FmtInt
    ST.VReal _ _ -> FmtReal
    ST.VPhysical _ _ _ _ -> FmtTime
    ST.VEnum lits _ -> FmtEnum (map renderLit lits)
    _ -> FmtGeneric
    where
        renderLit (AST.ELId ident) = T.toUpper ident
        renderLit (AST.ELChar c) = T.singleton c

-- | Lower a semantic 'ST.VType' into an AST-free 'TraceType' for waveform tracing.
vtypeToTraceType :: ST.VType -> TraceType
vtypeToTraceType vt = case vt of
    ST.VInteger _ _ -> TraceInteger
    ST.VReal _ _ -> TraceReal
    ST.VPhysical{} -> TracePhysical
    ST.VQuantity{} -> TraceQuantity
    ST.VEnum literals _ -> TraceEnum (map toEnumLit literals)
    ST.VRecord fields _ ->
        TraceRecord
            [ TraceRecordField fname foff (vtypeToTraceType ftype)
            | (fname, ftype) <- fields
            , Just (foff, _) <- [recordFieldOffset fields fname]
            ]
    ST.VArray dims elemType _
        | Just (_rng, n, elemRecType) <- soaRecordArrayInfo vt ->
            TraceArray (length dims == 1) (vtypeToTraceType elemRecType) (calcLen vt) (Just n)
        | otherwise ->
            TraceArray (length dims == 1) (vtypeToTraceType elemType) (calcLen vt) Nothing
    ST.VAccess{} -> TraceSkip
    ST.VFile{} -> TraceSkip
    ST.VProtected{} -> TraceSkip
    _ -> TraceUnknown
    where
        toEnumLit (AST.ELChar c) = TraceEnumChar c
        toEnumLit (AST.ELId ident) = TraceEnumId ident

-- | Extract subprogram designator name as lowercase text.
getSpecDesignator :: AST.SubprogSpec -> Text
getSpecDesignator (AST.ProcSpec desig _ _) = getDesigText desig
getSpecDesignator (AST.FuncSpec _ desig _ _ _ _) = getDesigText desig

getDesigText :: AST.Designator -> Text
getDesigText (AST.DId i) = T.toLower i
getDesigText (AST.DString s) = T.toLower s

specSubtypes :: AST.SubprogSpec -> [AST.SubtypeInd]
specSubtypes (AST.ProcSpec _ _ ps) = [st | AST.L _ (AST.IObjDecl _ _ (AST.IntfMode _ st) _) <- ps]
specSubtypes (AST.FuncSpec _ _ _ ps _ retSt) =
    retSt : [st | AST.L _ (AST.IObjDecl _ _ (AST.IntfMode _ st) _) <- ps]

subtypeMatches :: (Text -> Bool) -> AST.SubtypeInd -> Bool
subtypeMatches p (AST.SubtypeInd _ name _) = nameMatches p name

nameMatches :: (Text -> Bool) -> AST.Name -> Bool
nameMatches p (AST.NSimple i) = p i
nameMatches p (AST.NSelected _ i) = p i
nameMatches p (AST.NAnnotated _ n) = nameMatches p n
nameMatches _ _ = False

specHasTypeName :: (Text -> Bool) -> AST.SubprogSpec -> Bool
specHasTypeName p spec = any (subtypeMatches p) (specSubtypes spec)

-- | Check if a subprogram specification mentions fixed-point types.
specHasFixed :: AST.SubprogSpec -> Bool
specHasFixed = specHasTypeName isFixedIdent
    where
        isFixedIdent i =
            let l = T.toLower i
             in l == "ufixed" || l == "sfixed" || "fixed" `T.isInfixOf` l

-- | Check if a subprogram specification has @sfixed@ types.
specIsSignedFixed :: AST.SubprogSpec -> Bool
specIsSignedFixed = specHasTypeName isSFixedIdent
    where
        isSFixedIdent i =
            let l = T.toLower i
             in l == "sfixed" || "sfixed" `T.isInfixOf` l

-- | Check if a subprogram specification has vector types.
specHasVector :: AST.SubprogSpec -> Bool
specHasVector = specHasTypeName isVectorIdent
    where
        isVectorIdent i =
            let l = T.toLower i
             in l
                    `elem` [ "unsigned"
                           , "signed"
                           , "std_logic_vector"
                           , "std_ulogic_vector"
                           , "bit_vector"
                           ]

-- | Check if a subprogram specification has signed vector types.
specIsSignedVector :: AST.SubprogSpec -> Bool
specIsSignedVector = specHasTypeName (\i -> T.toLower i == "signed")

-- | Check if a subprogram specification has bit vector types.
specIsBitVector :: AST.SubprogSpec -> Bool
specIsBitVector = specHasTypeName isBitIdent
    where
        isBitIdent i =
            let l = T.toLower i
             in l == "bit" || l == "bit_vector"

-- | Check if a subprogram specification has @std_logic@/@std_ulogic@ parameters.
specIsStdLogicTextio :: AST.SubprogSpec -> Bool
specIsStdLogicTextio = specHasTypeName isLogicIdent
    where
        isLogicIdent i =
            let l = T.toLower i
             in any (`T.isInfixOf` l) ["std_logic", "std_ulogic", "unsigned", "signed"]

-- | Check if a semantic type is fixed-point.
isFixedVType :: ST.VType -> Bool
isFixedVType (ST.VArray _ _ (Just name)) =
    let n = T.toLower name
     in n == "ufixed" || n == "sfixed" || "fixed" `T.isInfixOf` n
isFixedVType _ = False

-- | Check if a semantic type is signed fixed-point.
isSignedFixedVType :: ST.VType -> Bool
isSignedFixedVType (ST.VArray _ _ (Just name)) =
    let n = T.toLower name
     in n == "sfixed" || "sfixed" `T.isInfixOf` n
isSignedFixedVType _ = False

-- | Check if a semantic type is a standard vector type.
isVectorVType :: ST.VType -> Bool
isVectorVType (ST.VArray _ elemType mName) =
    case mName of
        Just name ->
            let n = T.toLower name
             in any
                    (`T.isInfixOf` n)
                    ["unsigned", "signed", "std_logic_vector", "std_ulogic_vector", "bit_vector"]
        Nothing -> isBitTextioVType elemType || isStdLogicVType elemType
isVectorVType _ = False

-- | Check if a semantic type is a signed vector type.
isSignedVectorVType :: ST.VType -> Bool
isSignedVectorVType (ST.VArray _ _ (Just name)) =
    let n = T.toLower name
     in "signed" `T.isInfixOf` n && not ("unsigned" `T.isInfixOf` n)
isSignedVectorVType _ = False

-- | Check if a semantic type is a bit or bit_vector type.
isBitVectorVType :: ST.VType -> Bool
isBitVectorVType (ST.VArray _ elemType mName) =
    case mName of
        Just name -> "bit_vector" `T.isInfixOf` T.toLower name || isBitTextioVType elemType
        Nothing -> isBitTextioVType elemType
isBitVectorVType (ST.VEnum lits mName) =
    lits == [AST.ELChar '0', AST.ELChar '1']
        || maybe False (\n -> "bit" `T.isInfixOf` T.toLower n) mName
isBitVectorVType _ = False

-- | Check if a semantic type is @unsigned@ or @signed@ from @numeric_std@/@numeric_bit@.
isNumericVecVType :: ST.VType -> Bool
isNumericVecVType (ST.VArray _ _ (Just name)) =
    let n = T.toLower name
     in n == "unsigned" || n == "signed"
isNumericVecVType _ = False

-- | Check if a subprogram specification references @unsigned@ or @signed@.
specIsNumericVector :: AST.SubprogSpec -> Bool
specIsNumericVector =
    specHasTypeName (\i -> let l = T.toLower i in l == "unsigned" || l == "signed")

-- | Check if a semantic type is @std_logic@ / @std_logic_vector@.
isStdLogicVType :: ST.VType -> Bool
isStdLogicVType (ST.VEnum lits mName) =
    length lits == 9
        || maybe
            False
            ( \n ->
                let l = T.toLower n
                 in any (`T.isInfixOf` l) ["std_logic", "std_ulogic", "ux01", "x01"]
            )
            mName
isStdLogicVType (ST.VArray _ elemType mName) =
    case mName of
        Just name ->
            let n = T.toLower name
             in any
                    (`T.isInfixOf` n)
                    ["std_logic_vector", "std_ulogic_vector", "unsigned", "signed"]
        Nothing -> isStdLogicVType elemType
isStdLogicVType _ = False

-- | Check if a semantic type is bit for TextIO.
isBitTextioVType :: ST.VType -> Bool
isBitTextioVType (ST.VEnum lits mName) =
    lits == [AST.ELChar '0', AST.ELChar '1']
        || maybe False (\n -> "bit" `T.isInfixOf` T.toLower n) mName
isBitTextioVType (ST.VArray _ elemType mName) =
    case mName of
        Just name -> "bit" `T.isInfixOf` T.toLower name
        Nothing -> isBitTextioVType elemType
isBitTextioVType _ = False

-- | Check if a semantic type is complex.
isComplexVType :: ST.VType -> Bool
isComplexVType (ST.VRecord _ (Just name)) =
    let n = T.toLower name
     in n == "complex" || n == "complex_polar"
isComplexVType _ = False

-- | Check if a subprogram specification mentions mirror\/reflection types.
specHasMirror :: AST.SubprogSpec -> Bool
specHasMirror = specHasTypeName isMirrorIdent
    where
        isMirrorIdent i =
            let l = T.toLower i
             in "mirror" `T.isInfixOf` l || "reflection" `T.isInfixOf` l

-- | Check if a semantic type is a reflection mirror type.
isMirrorVType :: ST.VType -> Bool
isMirrorVType (ST.VProtected name _) =
    let l = T.toLower name
     in "mirror" `T.isInfixOf` l || "reflection" `T.isInfixOf` l
isMirrorVType (ST.VAccess target mName) =
    maybe
        False
        (\n -> let l = T.toLower n in "mirror" `T.isInfixOf` l || "reflection" `T.isInfixOf` l)
        mName
        || isMirrorVType target
isMirrorVType (ST.VRecord _ (Just name)) =
    let l = T.toLower name
     in "mirror" `T.isInfixOf` l || "reflection" `T.isInfixOf` l
isMirrorVType (ST.VArray _ elemType mName) =
    maybe
        False
        (\n -> let l = T.toLower n in "mirror" `T.isInfixOf` l || "reflection" `T.isInfixOf` l)
        mName
        || isMirrorVType elemType
isMirrorVType _ = False

-- | Check if a subprogram specification returns line.
specReturnsLine :: AST.SubprogSpec -> Bool
specReturnsLine (AST.FuncSpec _ _ _ _ _ retSt) = subtypeMatches (\i -> T.toLower i == "line") retSt
specReturnsLine _ = False

-- | Check if a subprogram specification returns 'real' (e.g. @ieee.math_real@).
specReturnsReal :: AST.SubprogSpec -> Bool
specReturnsReal (AST.FuncSpec _ _ _ _ _ retSt) = subtypeMatches (\i -> T.toLower i == "real") retSt
specReturnsReal _ = False

-- | Check if expected return type is line (access string\/character array).
isLineVType :: Maybe ST.VType -> Bool
isLineVType (Just (ST.VAccess _ (Just name))) = T.toLower name == "line"
isLineVType (Just (ST.VAccess (ST.VString _ _) _)) = True
isLineVType (Just (ST.VAccess (ST.VArray _ (ST.VEnum _ (Just "character")) _) _)) = True
isLineVType (Just (ST.VAccess _ _)) = True
isLineVType _ = False

-- | Classify a subprogram call directly from its defining package, AST specification,
-- and argument\/return types, avoiding string munging and heuristics.
classifyIntrinsic
    :: Maybe AST.Ident -> AST.SubprogSpec -> [ST.VType] -> Maybe ST.VType -> Maybe Intrinsic
classifyIntrinsic mPkgName spec actualTypes mExpectedRet =
    let desig = getSpecDesignator spec
        isSynopsysPkg =
            maybe
                False
                (`elem` ["std_logic_arith", "std_logic_unsigned", "std_logic_signed"])
                mPkgName
        hasFixedArg =
            specHasFixed spec
                || any isFixedVType actualTypes
                || maybe False isFixedVType mExpectedRet
        hasVectorArg =
            specHasVector spec
                || any isVectorVType actualTypes
                || maybe False isVectorVType mExpectedRet
        hasComplexArg = any isComplexVType actualTypes || maybe False isComplexVType mExpectedRet
        hasMirrorArg =
            specHasMirror spec
                || any isMirrorVType actualTypes
                || maybe False isMirrorVType mExpectedRet
        isRealMath = specReturnsReal spec
        validStatic (IntrinMath1 _) = isRealMath
        validStatic (IntrinMath2 _) = isRealMath
        validStatic IntrinUniform = isMathRealUniformSpec spec
        validStatic (IntrinTextio TioWriteLine) = isFileFirstParam spec actualTypes
        validStatic (IntrinTextio TioReadLine) = isFileFirstParam spec actualTypes
        validStatic _ = True
     in case lookupStaticIntrinsic desig of
            Just intrin | validStatic intrin -> Just intrin
            _
                | not hasComplexArg
                , isRealMath
                , Just mop <- lookupComplexOverloadableMath1 desig ->
                    Just (IntrinMath1 mop)
                | otherwise -> case desig of
                    -- TextIO:
                    "read" ->
                        let isStdLogic =
                                specIsStdLogicTextio spec
                                    || any isStdLogicVType (drop 1 actualTypes)
                            isBit =
                                specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                         in Just (IntrinTextio (TioRead isStdLogic isBit))
                    "write"
                        | not (isFileFirstParam spec actualTypes) ->
                            let isStdLogic =
                                    specIsStdLogicTextio spec
                                        || any isStdLogicVType (drop 1 actualTypes)
                                isBit =
                                    specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                             in Just (IntrinTextio (TioWrite isStdLogic isBit))
                        | otherwise -> Nothing
                    "swrite" ->
                        Just (IntrinTextio (TioWrite False False))
                    "hread" ->
                        let isBit =
                                specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                         in Just (IntrinTextio (TioHRead isBit))
                    "hwrite" ->
                        let isBit =
                                specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                         in Just (IntrinTextio (TioHWrite isBit))
                    "oread" ->
                        let isBit =
                                specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                         in Just (IntrinTextio (TioORead isBit))
                    "owrite" ->
                        let isBit =
                                specIsBitVector spec || any isBitTextioVType (drop 1 actualTypes)
                         in Just (IntrinTextio (TioOWrite isBit))
                    -- Env:
                    "get_env" ->
                        Just
                            ( IntrinEnv
                                (EnvGetEnv (specReturnsLine spec || isLineVType mExpectedRet))
                            )
                    "getenv" ->
                        Just
                            ( IntrinEnv
                                (EnvGetEnv (specReturnsLine spec || isLineVType mExpectedRet))
                            )

                    -- Conversions:
                    "to_integer"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToInteger bounds isSigned))
                        | hasMirrorArg -> Just (IntrinReflection ReflToInteger)
                        | otherwise ->
                            let isSigned =
                                    specIsSignedVector spec || any isSignedVectorVType actualTypes
                             in Just (IntrinVectorPkg (VecToInteger isSigned))
                    "to_unsigned"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToUnsigned bounds isSigned))
                        | otherwise ->
                            let isBit = specIsBitVector spec || any isBitVectorVType actualTypes
                             in Just (IntrinVectorPkg (VecToUnsigned isBit))
                    "to_signed"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToSigned bounds isSigned))
                        | otherwise ->
                            let isBit = specIsBitVector spec || any isBitVectorVType actualTypes
                             in Just (IntrinVectorPkg (VecToSigned isBit))
                    "resize"
                        | not hasFixedArg
                            && not hasMirrorArg
                            && length actualTypes == 2
                            && (specIsNumericVector spec || any isNumericVecVType actualTypes) ->
                            let isSigned =
                                    specIsSignedVector spec || any isSignedVectorVType actualTypes
                                isBit = specIsBitVector spec || any isBitVectorVType actualTypes
                             in Just (IntrinVectorPkg (VecResize isSigned isBit))
                    "to_string"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToString bounds isSigned))
                        | hasMirrorArg || length actualTypes > 2 -> Nothing
                        | otherwise -> Just (IntrinEnv EnvToString)
                    "to_hstring"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToHString bounds isSigned))
                        | not hasMirrorArg && hasVectorArg && length actualTypes == 1 ->
                            Just (IntrinVectorPkg VecToHString)
                    "is_x"
                        | not hasFixedArg
                            && not hasMirrorArg
                            && length actualTypes == 1
                            && (hasVectorArg || any isStdLogicVType actualTypes) ->
                            Just (IntrinVectorPkg VecIsX)
                    "to_ostring"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in Just (IntrinFixedPkg (FixedToOString bounds isSigned))
                    "to_ufixed"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                             in Just (IntrinFixedPkg (FixedToUFixed bounds))
                    "to_sfixed"
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                             in Just (IntrinFixedPkg (FixedToSFixed bounds))
                    "ufixed_high" -> Just (IntrinFixedPkg FixedUFixedHigh)
                    "ufixed_low" -> Just (IntrinFixedPkg FixedUFixedLow)
                    "sfixed_high" -> Just (IntrinFixedPkg FixedSFixedHigh)
                    "sfixed_low" -> Just (IntrinFixedPkg FixedSFixedLow)

                    -- Reflection (unqualified or mirror argument):
                    _
                        | hasMirrorArg || desig == "value_mirror"
                        , Just rop <- matchReflectionOp desig ->
                            Just (IntrinReflection rop)

                    -- Fixed / Vector Operators:
                    _
                        | hasFixedArg ->
                            let bounds =
                                    extractArrayBoundsFromTypes
                                        (actualTypes ++ maybe [] (: []) mExpectedRet)
                                isSigned =
                                    specIsSignedFixed spec || any isSignedFixedVType actualTypes
                             in classifyFixedOp desig bounds isSigned
                        | hasVectorArg ->
                            let isShiftDesig =
                                    desig
                                        `elem` [ "shift_left"
                                               , "shift_right"
                                               , "rotate_left"
                                               , "rotate_right"
                                               ]
                                isNumericShift =
                                    (specIsNumericVector spec || any isNumericVecVType actualTypes)
                                        && (null actualTypes || length actualTypes == 2)
                                isSigned =
                                    specIsSignedVector spec || any isSignedVectorVType actualTypes
                                isBit = specIsBitVector spec || any isBitVectorVType actualTypes
                                hasScalarLogicArg = any isScalarLogicVType actualTypes
                                isScalarLogicVType (ST.VEnum _ (Just n)) =
                                    let ln = T.toLower n in ln == "std_ulogic" || ln == "std_logic"
                                isScalarLogicVType _ = False
                             in if (isShiftDesig && not isNumericShift)
                                    || (desig `elem` ["+", "-"] && hasScalarLogicArg)
                                    then Nothing
                                    else case desig of
                                        "*" ->
                                            Just
                                                ( IntrinVectorPkg
                                                    (VecMul isSigned isBit (not isSynopsysPkg))
                                                )
                                        _ -> classifyVectorOp desig isSigned isBit
                        | otherwise -> Nothing

-- | Check if a subprogram spec matches @ieee.math_real.uniform@.
isMathRealUniformSpec :: AST.SubprogSpec -> Bool
isMathRealUniformSpec (AST.ProcSpec _ _ params) = case expanded of
    [s1, s2, s3] ->
        isIntSubtype s1 && isIntSubtype s2 && isRealSubtype s3
    _ -> False
  where
    expandParam (AST.L _ (AST.IObjDecl _ idents (AST.IntfMode _ st) _)) =
        replicate (length idents) st
    expandParam _ = []
    expanded = concatMap expandParam params
    isIntSubtype = subtypeMatches (\i -> T.toLower i `elem` ["positive", "integer"])
    isRealSubtype = subtypeMatches (\i -> T.toLower i == "real")
isMathRealUniformSpec _ = False

-- | Check whether a subprogram's first parameter is a file object.
isFileFirstParam :: AST.SubprogSpec -> [ST.VType] -> Bool
isFileFirstParam (AST.ProcSpec _ _ (AST.L _ (AST.IObjDecl mCls _ _ _) : _)) _
    | mCls == Just AST.ObjFile = True
isFileFirstParam _ (ST.VFile{} : _) = True
isFileFirstParam _ _ = False

-- | Compute the total static element count of a multi-dimensional constrained array.
calcLen :: ST.VType -> Int
calcLen (ST.VArray (ST.VIndexDiscrete rng : rest) elemType name) =
    let len = case ST.extractRangeBounds rng of
            Just (lo, hi) -> abs (hi - lo) + 1
            Nothing -> 1
        subType = if null rest then elemType else ST.VArray rest elemType name
     in fromIntegral len * calcLen subType
calcLen _ = 1

-- | Maximum static outer length for Struct-of-Arrays (SoA) record-array decomposition.
maxSoAArrayLen :: Int
maxSoAArrayLen = 4096

-- | Check whether a leaf or record field type is eligible for SoA flattening.
isSoAEligibleLeafType :: ST.VType -> Bool
isSoAEligibleLeafType = \case
    ST.VRecord fs _ -> not (null fs) && all (isSoAEligibleLeafType . snd) fs
    ST.VAccess{} -> False
    ST.VFile{} -> False
    ST.VProtected{} -> False
    ST.VTerminal{} -> False
    ST.VQuantity{} -> False
    ST.VInterface{} -> False
    ST.VNature{} -> False
    vt -> maybe True (const False) (soaRecordArrayInfo vt)

-- | Check whether a 'ST.VType' is a fixed 1D discrete array of non-empty records
-- eligible for Struct-of-Arrays (SoA) decomposition, returning
-- @(outerRange, outerLen, elemRecordType)@.
soaRecordArrayInfo :: ST.VType -> Maybe (ST.VRange, Int, ST.VType)
soaRecordArrayInfo (ST.VArray [ST.VIndexDiscrete rng] elemType@(ST.VRecord fields _) _)
    | not (null fields)
    , all (isSoAEligibleLeafType . snd) fields =
        checkBounds rng
    where
        checkBounds r = case ST.extractRangeBounds r of
            Just (lo, hi)
                | lo <= hi ->
                    let len = fromIntegral (hi - lo + 1)
                     in if len >= 1 && len <= maxSoAArrayLen
                            then Just (rng, len, elemType)
                            else Nothing
            _ -> Nothing
soaRecordArrayInfo _ = Nothing

-- | Compute the total number of flat MemoryPool slots occupied by a 'ST.VType'.
-- Records and eligible fixed 1D record arrays expand into contiguous slots.
typeSlotCount :: ST.VType -> Int
typeSlotCount (ST.VRecord fields _) = sum [typeSlotCount t | (_, t) <- fields]
typeSlotCount t
    | Just (_, _, elemType) <- soaRecordArrayInfo t = typeSlotCount elemType
    | otherwise = 1

-- | Compute the list of flat slot types for each slot of a type.
typeSlotTypes :: ST.VType -> [ST.VType]
typeSlotTypes (ST.VRecord fields _) = concatMap (\(_, t) -> typeSlotTypes t) fields
typeSlotTypes t
    | Just (rng, _, elemType) <- soaRecordArrayInfo t =
        [ST.VArray [ST.VIndexDiscrete rng] leafType Nothing | leafType <- typeSlotTypes elemType]
    | otherwise = [t]

-- | Find the static slot offset and subtype of a named field within record fields.
recordFieldOffset :: [(Text, ST.VType)] -> Text -> Maybe (Int, ST.VType)
recordFieldOffset fields targetField = go 0 fields
    where
        targetLower = T.toLower targetField
        go _ [] = Nothing
        go acc ((fname, ftype) : rest)
            | T.toLower fname == targetLower = Just (acc, ftype)
            | otherwise = let nextAcc = acc + typeSlotCount ftype in nextAcc `seq` go nextAcc rest

-- | Find the zero-based field index of a named field within record fields.
recordFieldIndex :: [(Text, ST.VType)] -> Text -> Maybe Int
recordFieldIndex fields fName =
    findIndex ((== T.toLower fName) . T.toLower . fst) fields
