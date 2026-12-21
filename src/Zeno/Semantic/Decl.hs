{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Decl
-- Description : Declaration and type definition analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements semantic analysis and validation of declarative items:
-- signals, variables, constants, types, subtypes, subprograms, components,
-- interfaces, packages, and VHDL-AMS quantities and terminals.
module Zeno.Semantic.Decl
    ( -- * Type & Subtype Resolution
      resolveRange
    , resolveSubtype
    , applyConstraint
    , resolveTypeDef
    , resolveIndexConstraint
    , resolveRecordElement

      -- * Subprogram & Interface Resolution
    , resolveParamType
    , resolvePortType
    , resolveSubprogSpec
    , extractProtectedSubprogs
    , findFormalIdx

      -- * Declaration Semantic Walkers
    , walkDecl
    , walkInterfaceDecl
    , popScopeChecked
    , checkPackageBodyCompliance
    , checkGenericMap
    , validateEntityAspectBinding
    )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM, unless, void, when, zipWithM_)
import Control.Monad.Except (catchError)
import Control.Monad.Reader (asks)
import Control.Monad.State (get, gets, modify')
import Data.Foldable (forM_, traverse_)
import Data.List (find, findIndex, foldl', nub, (\\))
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
import Prelude hiding (mapM)

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BranchList (..)
    , CaseAlternative (..)
    , Constraint (..)
    , Decl (..)
    , Designator (..)
    , DiscreteRange (..)
    , EntityClass (..)
    , EntityNameList (..)
    , EnumLiteral (..)
    , Expr (..)
    , ExternalClass (..)
    , Ident
    , IndexConstraint (..)
    , InstList (..)
    , InstUnit (..)
    , InterfaceDecl (..)
    , InterfaceMode (..)
    , Literal (..)
    , Located (..)
    , Mode (..)
    , Name (..)
    , NatureDef (..)
    , ObjectClass (..)
    , Range (..)
    , RecordElement (..)
    , ResolutionIndication (..)
    , SeqStmt (..)
    , SignalList (..)
    , Signature (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , TypeDef (..)
    , TypeMark (..)
    , stripExprAnnot
    )
import Zeno.Semantic.Env
    ( Analyzer
    , ContextKind (..)
    , SubprogKind (..)
    , concatMapM
    , envContext
    , inContext
    , inSubprogram
    , throwError
    )
import Zeno.Semantic.NameResolve
    ( baseTypeName
    , designatorToIdent
    , nameToHeadIdent
    , nameToIdent
    , resolveName
    , stripNameAnnot
    , walkUseClause
    )
import Zeno.Semantic.RAST (RExpr (..), RExprDesc (..))
import Zeno.Semantic.SymbolTable
    ( SymbolTable (..)
    , checkIncompleteTypes
    , currentScope
    , emptySymbolTable
    , insertSymbol
    , lookupSymbol
    , popScope
    , pushCondAnalyzeScope
    , pushScope
    , rootScope
    )
import Zeno.Semantic.TypeCompatibility (isCompatible)
import Zeno.Semantic.Types
    ( FormalSpec
    , RAssocElem (..)
    , RExpr (..)
    , RExprDesc (..)
    , ResolvedBinding (BindNone)
    , ResolvedSubprogSpec
    , Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VRange (..)
    , VType (..)
    , astRangeToVRangeWith
    , extractRLitFloat
    , extractRLitInt
    , extractRangeBounds
    , isDiscreteType
    , isSubprogSymbol
    , setTypeId
    )

-- | Find the index of a formal parameter matching a formal association name.
findFormalIdx :: Name -> [FormalSpec] -> Maybe Int
findFormalIdx formal fmls =
    findIndex (\(i, _, _) -> T.toLower i == T.toLower headId) fmls
        <|> indexedFallback
    where
        headId = nameToHeadIdent (stripNameAnnot formal)
        indexedFallback = case stripNameAnnot formal of
            NIndexed _ [arg]
                | EName inner <- stripExprAnnot arg -> findFormalIdx inner fmls
            _ -> Nothing

-- | Pop the current scope while ensuring incomplete types and forward subprograms were completed.
popScopeChecked :: Analyzer ()
popScopeChecked = do
    st <- get
    let depth = length (stStack st)
    case stStack st of
        (top : _) -> either throwError pure (checkIncompleteTypes top)
        [] -> pure ()
    case [name | (name, _, _, d) <- stPendingSubprogs st, d == depth] of
        (name : _) ->
            throwError $
                "Missing subprogram body for declared subprogram \"" ++ T.unpack name ++ "\""
        [] -> pure ()
    modify' $ \s ->
        s
            { stPendingSubprogs = filter (\(_, _, _, d) -> d /= depth) (stPendingSubprogs s)
            , stStack = drop 1 (stStack s)
            }

-- | Look up a type in standard fallback packages (ieee.std_logic_1164, ieee.numeric_std, std.textio, and base types)
lookupFallbackType :: Ident -> SymbolTable -> Maybe VType
lookupFallbackType ident st =
    lookupInPkg "ieee" "std_logic_1164"
        <|> lookupInPkg "ieee" "numeric_std"
        <|> lookupInPkg "std" "textio"
        <|> lookupInBase
    where
        lowerId = T.toLower ident
        lookupInPkg lib pkg = do
            Scope pkgs _ <- Map.lookup lib (stLibraries st)
            SymbolInfo _ _ (SKPackage _) (Just (Scope pkgSyms _)) _ : _ <- Map.lookup pkg pkgs
            s : _ <- Map.lookup lowerId pkgSyms
            Just (symType s)
        lookupInBase = do
            let Scope baseSyms _ = currentScope emptySymbolTable
            s : _ <- Map.lookup lowerId baseSyms
            Just (symType s)

-- | Insert a symbol into the current scope, checking for duplicate declarations
-- in the same declarative region according to IEEE 1076 Section 12.3.
insertDeclSymbol :: SymbolInfo -> Analyzer ()
insertDeclSymbol info = do
    st <- get
    let lowerName = T.toLower (symIdent info)
        curr = currentScope st
        existing = Map.findWithDefault [] lowerName (scSymbols curr)
    case existing of
        [] -> modify' (insertSymbol info)
        (s : _) -> case (symKind info, symKind s, symType s) of
            -- Full type definition completes an incomplete type
            (SKType, SKType, VIncomplete _) ->
                let replaceSym sym
                        | symIdent sym == symIdent info = info
                        | otherwise = sym
                    curr' =
                        curr
                            { scSymbols =
                                Map.insert lowerName (map replaceSym existing) (scSymbols curr)
                            }
                 in modify' $ \st' -> case stStack st' of
                        (_ : rest) -> st'{stStack = curr' : rest}
                        [] -> st'
            _ ->
                throwError $
                    "Duplicate declaration of identifier '"
                        ++ T.unpack (symIdent info)
                        ++ "' in the same declarative region"

-- | Validate package generic map.
checkGenericMap :: (VType -> Expr -> Analyzer VType) -> [FormalSpec] -> [AssocElem] -> Analyzer ()
checkGenericMap _ _ [AssocElem Nothing e]
    | stripExprAnnot e == EBox = pure ()
checkGenericMap checkTypeFn formals actuals = do
    when (length positional > length formals)
        $ throwError
        $ "Too many positional generic arguments: expected "
            ++ show (length formals)
            ++ ", got "
            ++ show (length positional)
    unless (null actuals || any isBox actuals) $ do
        namedIdxs <- processNamed [] named
        let covered = [0 .. length positional - 1] ++ namedIdxs
        forM_ (zip [0 ..] formals) $ \(idx, (fName, _, hasDef)) ->
            when (not hasDef && idx `notElem` covered)
                $ throwError
                $ "Mandatory generic '" ++ T.unpack fName ++ "' not associated in generic map"
    where
        isBox (AssocElem _ a) = stripExprAnnot a == EBox
        (positional, named) = span (\(AssocElem f _) -> isNothing f) actuals
        processNamed acc [] = pure acc
        processNamed acc (AssocElem mFormal e : rest) = case fmap stripExprAnnot mFormal of
            Just (EName formal)
                | Just idx <- findFormalIdx formal formals
                , Just (fName, fTy, _) <- listToMaybe (drop idx formals) -> do
                    when (idx < length positional || idx `elem` acc)
                        $ throwError
                        $ "Formal parameter '"
                            ++ T.unpack fName
                            ++ "' already associated in generic map"
                    _ <- checkTypeFn fTy e
                    processNamed (idx : acc) rest
                | otherwise ->
                    throwError $
                        "Invalid named association or formal generic not found: " ++ show formal
            _ -> throwError "Invalid named association formal part"

-- | Check if a resolved expression is a non-numeric string or character literal.
isNonNumericLit :: RExpr -> Bool
isNonNumericLit (RExpr _ _ (RLit (LString _))) = True
isNonNumericLit (RExpr _ _ (RLit (LChar _))) = True
isNonNumericLit _ = False

-- | Validate an entity aspect binding (shared by 'ConfigurationSpec' and 'CompConfig').
validateEntityAspectBinding
    :: (VType -> Expr -> Analyzer VType)
    -> Maybe ([FormalSpec], [FormalSpec])
    -> InstUnit
    -> [AssocElem]
    -> [AssocElem]
    -> Analyzer ()
validateEntityAspectBinding checkTypeFn mCompInfo unit gMap pMap = case unit of
    InstEntity eName _ -> do
        st <- get
        let cleanEnt = stripNameAnnot eName
            rootSyms =
                Map.findWithDefault [] (T.toLower (nameToIdent cleanEnt)) (scSymbols (rootScope st))
        syms <- resolveName resolveSubtype cleanEnt
        let candidates = rootSyms ++ syms
            isEnt s = case symKind s of
                SKEntity{} -> True
                _ -> False
        case find isEnt candidates of
            Nothing ->
                throwError $ "Undeclared entity in configuration binding: " ++ show eName
            Just entSym | SKEntity entGens entPorts <- symKind entSym ->
                withCompFormals mCompInfo $ do
                    unless (null gMap) $
                        checkGenericMap checkTypeFn entGens gMap
                    if null pMap
                        then case mCompInfo of
                            Just (_, compPorts)
                                | length compPorts /= length entPorts ->
                                    throwError $
                                        "Component port count ("
                                            ++ show (length compPorts)
                                            ++ ") does not match entity port count ("
                                            ++ show (length entPorts)
                                            ++ ")"
                            _ -> pure ()
                        else checkPortMapAspect entPorts pMap
            _ -> pure ()
    InstConfiguration _ -> pure ()
    _ -> pure ()
    where
        withCompFormals Nothing action = action
        withCompFormals (Just (cGens, cPorts)) action = do
            modify' pushScope
            forM_ cGens $ \(gNm, gTy, _) ->
                modify' (insertSymbol (SymbolInfo gNm gTy (SKObject ObjConstant) Nothing Nothing))
            forM_ cPorts $ \(pNm, pTy, _) ->
                modify' (insertSymbol (SymbolInfo pNm pTy (SKObject ObjSignal) Nothing Nothing))
            res <- action
            modify' popScope
            pure res
        checkPortMapAspect formals actuals = do
            when (length positional > length formals)
                $ throwError
                $ "Too many positional port arguments: expected "
                    ++ show (length formals)
                    ++ ", got "
                    ++ show (length positional)
            unless (null actuals || any isBox actuals) $ do
                namedIdxs <- processNamed [] [] named
                let covered = [0 .. length positional - 1] ++ namedIdxs
                forM_ (zip [0 ..] formals) $ \(idx, (fName, _, hasDef)) ->
                    when (not hasDef && idx `notElem` covered)
                        $ throwError
                        $ "Mandatory port '" ++ T.unpack fName ++ "' not associated in port map"
            where
                isBox (AssocElem _ a) = stripExprAnnot a == EBox
                (positional, named) = span (\(AssocElem f _) -> isNothing f) actuals
                processNamed _ cov [] = pure cov
                processNamed acc cov (AssocElem mFormal actual : rest) = case fmap
                    stripExprAnnot
                    mFormal of
                    Just (EName formal)
                        | Just idx <- findFormalIdx formal formals
                        , Just (fName, fTy, _) <- listToMaybe (drop idx formals) ->
                            case stripNameAnnot formal of
                                NSimple _ -> do
                                    when (idx < length positional || idx `elem` acc)
                                        $ throwError
                                        $ "Formal port '"
                                            ++ T.unpack fName
                                            ++ "' already associated in port map"
                                    unless (stripExprAnnot actual `elem` [EOpen, EBox]) $
                                        void (checkTypeFn fTy actual)
                                    processNamed (idx : acc) (idx : cov) rest
                                _ -> processNamed acc (idx : cov) rest
                        | otherwise ->
                            throwError $
                                "Invalid named association or formal port not found: "
                                    ++ show formal
                    _ -> throwError "Invalid named association formal part"

-- | Check expressions inside a resolved range bound for unknown identifiers and staticness.
checkRangeExpr :: Bool -> RExpr -> Analyzer ()
checkRangeExpr isTypeDef (RExpr _ _ desc) = case desc of
    RName name -> case stripNameAnnot name of
        NAttr prefix _ _ -> checkRangeExpr isTypeDef (RExpr VUndefined BindNone (RName prefix))
        stripped -> do
            syms <- resolveName resolveSubtype stripped
            case syms of
                [] -> throwError $ "Unknown identifier: " ++ T.unpack (nameToIdent stripped)
                (s : _)
                    | isTypeDef
                    , symKind s `elem` [SKObject ObjSignal, SKObject ObjVariable] ->
                        throwError $
                            "Non-static expression in type definition: "
                                ++ T.unpack (nameToIdent stripped)
                    | otherwise -> pure ()
    RUnary _ inner -> checkRangeExpr isTypeDef inner
    RBinary _ a b -> checkRangeExpr isTypeDef a >> checkRangeExpr isTypeDef b
    RFuncCall name _ args -> do
        let stripped = stripNameAnnot name
        syms <- resolveName resolveSubtype stripped
        case syms of
            [] -> throwError $ "Unknown function: " ++ T.unpack (nameToIdent stripped)
            _ -> forM_ args $ \(RAssocElem _ a) -> checkRangeExpr isTypeDef a
    _ -> pure ()

-- | Extract the two endpoint expressions from a 'VRange'.
rangeExprs :: VRange -> (RExpr, RExpr)
rangeExprs (VRangeTo a b) = (a, b)
rangeExprs (VRangeDownto a b) = (a, b)

-- | Validate that a new index range is within the bounds of a base range.
checkIndexConstraintBounds :: VRange -> VRange -> Analyzer ()
checkIndexConstraintBounds bRange nRange
    | Just (bLow, bHigh) <- extractRangeBounds bRange
    , Just (nLow, nHigh) <- extractRangeBounds nRange
    , nLow < bLow || nHigh > bHigh =
        throwError $
            "Index constraint "
                ++ show nLow
                ++ " to "
                ++ show nHigh
                ++ " is outside base range "
                ++ show bLow
                ++ " to "
                ++ show bHigh
    | otherwise = pure ()

-- | Resolve a VHDL range into a VRange.
resolveRange :: Range -> Analyzer VRange
resolveRange r = do
    resMap <- gets stResolutions
    let vr = astRangeToVRangeWith resMap r
        (e1, e2) = rangeExprs vr
    checkRangeExpr False e1
    checkRangeExpr False e2
    pure vr

-- | Resolve a subtype indication to its VType.
resolveSubtype :: SubtypeInd -> Analyzer VType
resolveSubtype (SubtypeInd mres name mconstraint) = do
    baseType <- goType name
    traverse_ (checkRes baseType) mres
    maybe (pure baseType) (applyConstraint baseType) mconstraint
    where
        checkRes targetTy (ResFunc resName) = do
            syms <- resolveName resolveSubtype resName
            when (null syms)
                $ throwError
                $ "Resolution function not found: " ++ show resName
            subs <- gets stSubtypes
            let isValidResSym s = case symKind s of
                    SKSubprogram _ [(_, paramTy, _)] (Just retTy) ->
                        (targetTy == VUndefined || isCompatible subs targetTy retTy)
                            && isValidResParam subs targetTy paramTy
                    _ -> False
            unless (any isValidResSym syms)
                $ throwError
                $ "Invalid resolution function signature: " ++ show resName
        checkRes targetTy (ResRecord elems) = case targetTy of
            VRecord fields _ ->
                forM_ elems $ \(fIdent, fRes) ->
                    case find (\(n, _) -> T.toLower n == T.toLower fIdent) fields of
                        Just (_, fTy) -> checkRes fTy fRes
                        Nothing ->
                            throwError $
                                "Field '" ++ T.unpack fIdent ++ "' does not exist in record"
            VUndefined -> pure ()
            _ -> throwError "Record resolution indication cannot be applied to non-record type"
        checkRes targetTy (ResArray r) = case targetTy of
            VArray _ elemTy _ -> checkRes elemTy r
            VUndefined -> pure ()
            _ | ResFunc _ <- r -> checkRes targetTy r
            _ ->
                throwError "Array element resolution indication cannot be applied to non-array type"

        isValidResParam subs targetTy (VArray [_] pElem _) =
            targetTy == VUndefined
                || isCompatible subs targetTy pElem
                || isCompatible subs pElem targetTy
        isValidResParam subs targetTy (VString{}) =
            targetTy == VUndefined
                || isCompatible subs targetTy (VEnum [] (Just "character"))
        isValidResParam _ _ _ = False

        goType = resolveTypeFromStripped . stripNameAnnot

        resolveTypeFromStripped (NSlice prefix rng) = do
            baseType <- goType prefix
            applySlice prefix rng baseType
        resolveTypeFromStripped (NIndexed prefix exprs) = do
            baseType <- goType prefix
            case baseType of
                VRecord fields _ -> do
                    forM_ exprs $ \e -> case stripExprAnnot e of
                        EOpen -> pure ()
                        se -> case extractRecField se of
                            Just f
                                | any (\(fn, _) -> T.toLower fn == T.toLower f) fields -> pure ()
                                | otherwise ->
                                    throwError $
                                        "Unknown record field '"
                                            ++ T.unpack f
                                            ++ "' in record constraint"
                            Nothing ->
                                throwError "Invalid constraint or resolution syntax on record type"
                    pure baseType
                VArray indices elemTy nmOpt -> do
                    unless (isOpen exprs || length exprs == length indices)
                        $ throwError
                        $ "Dimension mismatch: array has "
                            ++ show (length indices)
                            ++ " dimension(s), but constraint supplies "
                            ++ show (length exprs)
                    if isOpen exprs
                        then pure baseType
                        else
                            let dummyRange =
                                    VRangeTo
                                        (RExpr VUndefined BindNone ROpen)
                                        (RExpr VUndefined BindNone ROpen)
                                constrained =
                                    map
                                        ( \ic -> case ic of
                                            VIndexUnconstrained -> VIndexDiscrete dummyRange
                                            VIndexUnconstrainedSubtype _ ->
                                                VIndexDiscrete dummyRange
                                            other -> other
                                        )
                                        indices
                             in pure (VArray constrained elemTy nmOpt)
                _ -> pure baseType
            where
                isOpen [e] = stripExprAnnot e == EOpen
                isOpen _ = False
                extractRecField (EName n) = case stripNameAnnot n of
                    NIndexed p _ -> goRecName (stripNameAnnot p)
                    NSlice p _ -> goRecName (stripNameAnnot p)
                    _ -> Nothing
                    where
                        goRecName (NSimple f) = Just f
                        goRecName (NIndexed p _) = goRecName (stripNameAnnot p)
                        goRecName (NSlice p _) = goRecName (stripNameAnnot p)
                        goRecName (NSelected p _) = goRecName (stripNameAnnot p)
                        goRecName _ = Nothing
                extractRecField _ = Nothing
        resolveTypeFromStripped (NAttr prefix attr _)
            | T.toLower attr == "subtype" = do
                syms <- resolveName resolveSubtype prefix
                case syms of
                    (s : _) -> pure (symType s)
                    [] ->
                        throwError $
                            "Unknown type for prefix of 'subtype: " ++ T.unpack (nameToIdent prefix)
            | T.toLower attr `elem` ["across", "through"] =
                pure (VReal Nothing (Just "real"))
            | T.toLower attr `elem` ["base", "element", "designated_subtype", "record", "index"] =
                pure VUndefined
            | otherwise =
                throwError $ "Invalid attribute '" ++ T.unpack attr ++ "' in subtype indication"
        resolveTypeFromStripped n
            | "type is " `T.isPrefixOf` nameToIdent n = pure VUndefined
            | otherwise = do
                syms <- resolveName resolveSubtype n
                let typeSyms = [s | s <- syms, symKind s `elem` [SKType, SKNature]]
                case typeSyms of
                    (s : rest) -> do
                        let distinct =
                                any
                                    ( \o ->
                                        symType s /= VUndefined
                                            && symType o /= VUndefined
                                            && symType s /= symType o
                                    )
                                    rest
                        when (distinct && not (null rest))
                            $ throwError
                            $ "Ambiguous type name: " ++ T.unpack (nameToIdent n)
                        pure (symType s)
                    []
                        | not (null syms) ->
                            throwError $
                                "Identifier '"
                                    ++ T.unpack (nameToIdent n)
                                    ++ "' does not denote a type"
                        | otherwise -> do
                            st <- get
                            maybe
                                (throwError $ "Unknown type: " ++ T.unpack (nameToIdent n))
                                pure
                                (lookupFallbackType (nameToIdent n) st)

        applySlice prefix rng = \case
            VArray [c@(VIndexDiscrete _)] elemTy nameOpt
                | VArray{} <- elemTy -> do
                    elemTy' <- applySlice prefix rng elemTy
                    pure (VArray [c] elemTy' nameOpt)
            VArray (c : constrs) elemTy nameOpt -> do
                unless (null constrs)
                    $ throwError
                    $ "Cannot slice multi-dimensional array '"
                        ++ T.unpack (nameToIdent (stripNameAnnot prefix))
                        ++ "'"
                vr <- resolveRange rng
                let (e1, e2) = rangeExprs vr
                when (isJust (extractRLitFloat e1) || isJust (extractRLitFloat e2)) $
                    throwError "Floating-point literal cannot be used in discrete index constraint"
                let checkBounds bRange checkDir = do
                        when (checkDir && dirMismatch bRange vr) $
                            throwError
                                "Direction of slice range does not match array index range direction"
                        checkIndexConstraintBounds bRange vr
                case c of
                    VIndexDiscrete _ ->
                        throwError
                            "Cannot apply index constraint to already-constrained array subtype"
                    VIndexUnconstrainedSubtype bRange -> checkBounds bRange False
                    _ -> pure ()
                pure (VArray (VIndexDiscrete vr : constrs) elemTy nameOpt)
            bt@(VRecord fields _)
                | RangeAttr nm <- rng
                , Just (_, VArray _ _ _) <-
                    find
                        ( \(fn, _) ->
                            T.toLower fn == T.toLower (nameToHeadIdent (stripNameAnnot nm))
                        )
                        fields ->
                    pure bt
                | otherwise -> throwError "Invalid constraint or resolution syntax on record type"
            bt -> pure bt

        dirMismatch (VRangeTo{}) (VRangeDownto{}) = True
        dirMismatch (VRangeDownto{}) (VRangeTo{}) = True
        dirMismatch _ _ = False

-- | Apply a constraint to a VType.
applyConstraint :: VType -> Constraint -> Analyzer VType
applyConstraint (VInteger mBaseRange nameOpt) (CRange r) = do
    vr <- resolveRange r
    let (e1, e2) = rangeExprs vr
    when (isJust (extractRLitFloat e1) || isJust (extractRLitFloat e2)) $
        throwError "Floating-point literal cannot be used in integer range constraint"
    case (mBaseRange >>= extractRangeBounds, extractRangeBounds vr) of
        (Just (bLow, bHigh), Just (nLow, nHigh))
            | nLow < bLow || nHigh > bHigh ->
                throwError $
                    "Subtype range is outside base range " ++ show bLow ++ " to " ++ show bHigh
        _ -> pure ()
    pure (VInteger (Just vr) nameOpt)
applyConstraint (VReal _ nameOpt) (CRange r) = do
    vr <- resolveRange r
    let (e1, e2) = rangeExprs vr
    when (isJust (extractRLitInt e1) || isJust (extractRLitInt e2)) $
        throwError "Integer literal cannot be used in floating-point range constraint"
    pure (VReal (Just vr) nameOpt)
applyConstraint (VEnum lits nameOpt) (CRange r) = do
    vr <- resolveRange r
    let (e1, e2) = rangeExprs vr
        isNumericBound e = isJust (extractRLitInt e) || isJust (extractRLitFloat e)
    when (isNumericBound e1 || isNumericBound e2) $
        throwError "Numeric literal cannot be used in enumeration range constraint"
    pure (VEnum lits nameOpt)
applyConstraint (VArray indices elemTy nameOpt) (CIndex ranges mElemConst) = do
    when (length ranges /= length indices)
        $ throwError
        $ "Dimension mismatch: array has "
            ++ show (length indices)
            ++ " dimension(s), but constraint supplies "
            ++ show (length ranges)
    newIndices <- mapM resolveOneConstraint ranges
    zipWithM_ checkOneDim indices newIndices
    elemTy' <- maybe (pure elemTy) (applyConstraint elemTy) mElemConst
    pure (VArray newIndices elemTy' nameOpt)
    where
        resolveOneConstraint (DiscreteRange r) = do
            vr <- resolveRange r
            let (e1, e2) = rangeExprs vr
            when (isJust (extractRLitFloat e1) || isJust (extractRLitFloat e2)) $
                throwError "Floating-point literal cannot be used in discrete index constraint"
            pure (VIndexDiscrete vr)
        resolveOneConstraint (DiscreteSubtype s) = do
            ty <- resolveSubtype s
            pure $ case ty of
                VInteger (Just vr) _ -> VIndexDiscrete vr
                _ -> VIndexUnconstrained
        checkOneDim (VIndexDiscrete bRange) (VIndexDiscrete nRange) =
            checkIndexConstraintBounds bRange nRange
        checkOneDim (VIndexUnconstrainedSubtype bRange) (VIndexDiscrete nRange) =
            checkIndexConstraintBounds bRange nRange
        checkOneDim _ _ = pure ()
applyConstraint (VArray indices elemTy nameOpt) (CElement c) = do
    constrainedElem <- applyConstraint elemTy c
    pure (VArray indices constrainedElem nameOpt)
applyConstraint (VRecord fields nameOpt) (CRecord fieldConstraints) = do
    forM_ fieldConstraints $ \(fIdent, _) ->
        unless (any (\(n, _) -> T.toLower n == T.toLower fIdent) fields)
            $ throwError
            $ "Field '" <> T.unpack fIdent <> "' does not exist in record"
    newFields <- mapM updateField fields
    pure (VRecord newFields nameOpt)
    where
        updateField (ident, ty) =
            case snd <$> find (\(n, _) -> T.toLower n == T.toLower ident) fieldConstraints of
                Just c -> (\t -> (ident, t)) <$> applyConstraint ty c
                Nothing -> pure (ident, ty)
applyConstraint t (CIndex{})
    | not (isArrayType t) = throwError "Index constraint cannot be applied to non-array type"
applyConstraint t (CElement{})
    | not (isArrayType t) = throwError "Element constraint cannot be applied to non-array type"
applyConstraint t (CRecord{})
    | not (isRecordType t) = throwError "Record constraint cannot be applied to non-record type"
applyConstraint t _ = pure t

isArrayType :: VType -> Bool
isArrayType (VArray{}) = True
isArrayType (VString{}) = True
isArrayType VUndefined = True
isArrayType _ = False

isRecordType :: VType -> Bool
isRecordType (VRecord{}) = True
isRecordType VUndefined = True
isRecordType _ = False

isFileOrAccessType :: VType -> Bool
isFileOrAccessType (VFile{}) = True
isFileOrAccessType (VAccess{}) = True
isFileOrAccessType (VArray _ elemTy _) = isFileOrAccessType elemTy
isFileOrAccessType (VRecord fields _) = any (isFileOrAccessType . snd) fields
isFileOrAccessType _ = False

-- | Check if two expressions mix integer and floating-point literals.
hasIntAndFloat :: RExpr -> RExpr -> Bool
hasIntAndFloat a b =
    (isJust (extractRLitInt a) && isJust (extractRLitFloat b))
        || (isJust (extractRLitFloat a) && isJust (extractRLitInt b))

-- | Resolve a type definition to its VType.
resolveTypeDef :: TypeDef -> Analyzer VType
resolveTypeDef (TInteger r) = do
    vr <- resolveRange r
    let (e1, e2) = rangeExprs vr
    checkRangeExpr True e1
    checkRangeExpr True e2
    case vr of
        VRangeTo a b
            | Just l <- extractRLitInt a
            , Just r' <- extractRLitInt b
            , l > r' ->
                throwError "Integer type definition range must not be null"
        VRangeDownto a b
            | Just l <- extractRLitInt a
            , Just r' <- extractRLitInt b
            , l < r' ->
                throwError "Integer type definition range must not be null"
        _ -> pure ()
    when (hasIntAndFloat e1 e2 || isNonNumericLit e1 || isNonNumericLit e2) $
        throwError "Integer type range bounds must have compatible integer types"
    pure (VInteger (Just vr) Nothing)
resolveTypeDef (TFloat r) = do
    vr <- resolveRange r
    let (e1, e2) = rangeExprs vr
    checkRangeExpr True e1
    checkRangeExpr True e2
    when (hasIntAndFloat e1 e2 || isNonNumericLit e1 || isNonNumericLit e2) $
        throwError "Floating type range bounds must have compatible numeric types"
    pure (VReal (Just vr) Nothing)
resolveTypeDef (TEnum literals) = do
    let litNames = map (\case ELId l -> T.toLower l; ELChar c -> T.pack ['\'', c, '\'']) literals
    case litNames \\ nub litNames of
        (d : _) -> throwError $ "Duplicate enumeration literal in type definition: " <> T.unpack d
        [] -> pure (VEnum literals Nothing)
resolveTypeDef (TArray indices elemSubtype) = do
    let hasUnbounded = any (\case IndexUnconstrained _ -> True; _ -> False) indices
        hasConstrained = any (\case IndexDiscrete _ -> True; _ -> False) indices
    when (hasUnbounded && hasConstrained) $
        throwError
            "Cannot mix unconstrained ('range <>') and constrained index definitions in array type"
    elemTy <- resolveSubtype elemSubtype
    vIndices <- mapM resolveIndexConstraint indices
    pure (VArray vIndices elemTy Nothing)
resolveTypeDef (TRecord elements) = do
    fields <- concatMapM resolveRecordElement elements
    let fNames = map (T.toLower . fst) fields
    case fNames \\ nub fNames of
        (d : _) -> throwError $ "Duplicate record element name: " <> T.unpack d
        [] -> pure (VRecord fields Nothing)
resolveTypeDef (TAccess subtype) =
    (`VAccess` Nothing) <$> resolveSubtype subtype
resolveTypeDef (TFile (TypeMark name)) = do
    syms <- resolveName resolveSubtype name
    case syms of
        (s : _)
            | VFile{} <- symType s ->
                throwError "File type element cannot itself be a file type"
            | otherwise -> pure (VFile (symType s) Nothing)
        [] -> pure (VFile VUndefined Nothing)
resolveTypeDef (TPhysical r primary units) = do
    vr <- resolveRange r
    let initialMap = Map.singleton (T.toLower primary) 1.0
    (_, resolvedUnits) <- foldM checkUnit (initialMap, []) units
    pure (VPhysical (Just vr) primary (reverse resolvedUnits) Nothing)
    where
        checkUnit (definedMap, acc) (uIdent, lit) = do
            when (T.toLower uIdent `Map.member` definedMap)
                $ throwError
                $ "Duplicate unit identifier: " ++ T.unpack uIdent
            mult <- case lit of
                LInt v _ -> pure (fromIntegral v)
                LPhysical v refUnitName -> do
                    let refIdent = nameToIdent refUnitName
                    case Map.lookup (T.toLower refIdent) definedMap of
                        Just refMult -> do
                            unless (v == fromInteger (round v))
                                $ throwError
                                $ "Secondary unit '"
                                    ++ T.unpack uIdent
                                    ++ "' must be defined with an integer multiplier"
                            pure (v * refMult)
                        Nothing ->
                            throwError $
                                "Unknown unit identifier in secondary unit declaration: "
                                    ++ T.unpack refIdent
                _ ->
                    throwError $
                        "Secondary unit '"
                            ++ T.unpack uIdent
                            ++ "' must be defined with an integer multiplier"
            let newMap = Map.insert (T.toLower uIdent) mult definedMap
            pure (newMap, (uIdent, mult) : acc)
resolveTypeDef (TProtected _ _) = pure (VProtected "" Nothing)
resolveTypeDef (TProtectedBody _) = pure (VProtected "" Nothing)
resolveTypeDef (TInstantiated _ _) = pure (VProtected "" Nothing)
resolveTypeDef (TInterface _ _) = pure (VInterface Nothing)
resolveTypeDef (TView _ _) = pure (VInterface Nothing)

-- | Resolve an index constraint.
resolveIndexConstraint :: IndexConstraint -> Analyzer VIndexConstraint
resolveIndexConstraint (IndexDiscrete (DiscreteRange r)) =
    VIndexDiscrete <$> resolveRange r
resolveIndexConstraint (IndexDiscrete (DiscreteSubtype s)) = do
    ty <- resolveSubtype s
    unless (isDiscreteType ty) $
        throwError "Index subtype definition must denote a discrete subtype"
    pure $ case ty of
        VInteger (Just r) _ -> VIndexDiscrete r
        VEnum{} ->
            VIndexDiscrete
                (VRangeTo (RExpr VUndefined BindNone ROpen) (RExpr VUndefined BindNone ROpen))
        _ -> VIndexUnconstrained
resolveIndexConstraint (IndexUnconstrained name) = do
    syms <- resolveName resolveSubtype name
    ty <- case syms of
        (s : _) -> pure (symType s)
        [] -> do
            st <- get
            maybe
                (throwError $ "Unknown type: " ++ T.unpack (nameToIdent name))
                pure
                (lookupFallbackType (nameToIdent name) st)
    unless (isDiscreteType ty) $
        throwError "Index subtype definition must denote a discrete subtype"
    pure $ case ty of
        VInteger (Just vr) _ -> VIndexUnconstrainedSubtype vr
        _ -> VIndexUnconstrained

-- | Resolve a record element to a list of fields and their VTypes.
resolveRecordElement :: RecordElement -> Analyzer [(Ident, VType)]
resolveRecordElement (RElem idents subtype _) = do
    ty <- resolveSubtype subtype
    pure [(i, ty) | i <- idents]
resolveRecordElement _ = pure []

-- | Resolve a parameter type declaration.
resolveParamType :: Located InterfaceDecl -> Analyzer [FormalSpec]
resolveParamType (L _ (IObjDecl _ idents mode mDef)) = do
    ty <- case mode of
        IntfMode _ sub -> resolveSubtype sub
        _ -> pure VUndefined
    pure [(ident, ty, isJust mDef) | ident <- idents]
resolveParamType (L _ (ITypeDecl ident _)) =
    pure [(ident, VUndefined, False)]
resolveParamType (L _ (ISubprogDecl spec _)) =
    pure [(specIdent spec, VUndefined, False)]
    where
        specIdent (ProcSpec n _ _) = designatorToIdent n
        specIdent (FuncSpec _ n _ _ _ _) = designatorToIdent n
resolveParamType (L _ (IPkgDecl ident _ _)) =
    pure [(ident, VUndefined, False)]

-- | Resolve a port type declaration (ports with mode out, inout, buffer, linkage are optional).
resolvePortType :: Located InterfaceDecl -> Analyzer [FormalSpec]
resolvePortType (L _ (IObjDecl _ idents mode mDef)) = do
    ty <- case mode of
        IntfMode _ sub -> resolveSubtype sub
        _ -> pure VUndefined
    pure [(ident, ty, isOptional) | ident <- idents]
    where
        isOptional =
            isJust mDef || case mode of
                IntfMode (Just m) _ -> m `elem` [ModeOut, ModeInOut, ModeBuffer, ModeLinkage]
                _ -> False
resolvePortType other = resolveParamType other

-- | Resolve a subprogram specification.
resolveSubprogSpec :: SubprogSpec -> Analyzer ResolvedSubprogSpec
resolveSubprogSpec spec = do
    modify' pushScope
    traverse_ (mapM_ (\(L _ intf) -> walkInterfaceDecl (\_ _ -> pure VUndefined) intf)) mGenerics
    paramInfos <- concatMapM resolveAndWalkParam ps
    mRetTy <- mapM resolveSubtype mRetSub
    modify' popScope
    pure (designatorToIdent d, paramInfos, mRetTy, d)
    where
        (d, mGenerics, ps, mRetSub) = case spec of
            ProcSpec desig g params -> (desig, g, params, Nothing)
            FuncSpec _ desig g params _ retSub -> (desig, g, params, Just retSub)
        resolveAndWalkParam p@(L _ intf) = do
            infos <- resolveParamType p
            walkInterfaceDecl (\_ _ -> pure VUndefined) intf
            pure infos

-- | Extract subprogram signatures from protected type declarations.
extractProtectedSubprogs :: [Located Decl] -> Analyzer Scope
extractProtectedSubprogs decls = do
    syms <- mapM toSym [spec | L _ (SubprogDecl spec) <- decls]
    pure (Scope (Map.fromListWith (++) syms) [])
    where
        toSym spec = do
            (name, paramInfos, retTy, d) <- resolveSubprogSpec spec
            let params = [t | (_, t, _) <- paramInfos]
                sig = VSubprogram params retTy Nothing
                kind = SKSubprogram d paramInfos retTy
                symInfo = SymbolInfo name sig kind Nothing Nothing
            pure (T.toLower name, [symInfo])

-- | Walk an interface declaration.
walkInterfaceDecl :: (VType -> Expr -> Analyzer VType) -> InterfaceDecl -> Analyzer ()
walkInterfaceDecl checkTypeFn (IObjDecl objClass idents mode mexpr) = do
    (vtype, smode) <- case mode of
        IntfMode m sub -> (\ty -> (ty, m)) <$> resolveSubtype sub
        _ -> pure (VUndefined, Nothing)
    when (objClass == Just ObjConstant) $ case smode of
        Just m
            | m /= ModeIn ->
                throwError "Interface constant declaration can only have mode IN"
        _ -> pure ()
    when (objClass == Just ObjFile) $ case vtype of
        VFile _ _ -> pure ()
        VUndefined -> pure ()
        _ -> throwError "Interface file declaration subtype indication must denote a file type"
    traverse_ (checkTypeFn vtype) mexpr
    ctx <- asks envContext
    let defaultClass = case (ctx, smode) of
            (CtxProcedure, Just ModeIn) -> ObjConstant
            (CtxProcedure, Just _) -> ObjVariable
            (CtxProcedure, Nothing) -> ObjConstant
            (CtxFunction, _) -> ObjConstant
            (_, Just _) -> ObjSignal
            (_, Nothing) -> ObjConstant
        kind = SKObject (fromMaybe defaultClass objClass)
    mapM_ (\ident -> insertDeclSymbol (SymbolInfo ident vtype kind Nothing smode)) idents
walkInterfaceDecl _ (ITypeDecl ident mDef) = do
    ty <- case mDef of
        Just (TArray idxs elemSub) -> do
            elemTy <- resolveSubtype elemSub
            pure (VArray (map (const VIndexUnconstrained) idxs) elemTy (Just ident))
        Just (TAccess targetSub) -> do
            targetTy <- resolveSubtype targetSub
            pure (VAccess targetTy (Just ident))
        _ -> pure VUndefined
    insertDeclSymbol (SymbolInfo ident ty SKType Nothing Nothing)
walkInterfaceDecl _ (ISubprogDecl spec _) = do
    (name, paramInfos, retTy, d) <- resolveSubprogSpec spec
    let params = [t | (_, t, _) <- paramInfos]
        sig = VSubprogram params retTy Nothing
        kind = SKSubprogram d paramInfos retTy
    insertDeclSymbol (SymbolInfo name sig kind Nothing (Just ModeIn))
walkInterfaceDecl checkTypeFn (IPkgDecl ident pkgName genericMap) = do
    syms <- resolveName resolveSubtype (stripNameAnnot pkgName)
    let (mScope, gInfos) = case syms of
            (s : _) | SKPackage gList <- symKind s -> (symScope s, gList)
            _ -> (Nothing, [])
    unless (null gInfos) $
        checkGenericMap checkTypeFn gInfos genericMap
    when (null gInfos && not (null genericMap))
        $ throwError
        $ "Cannot instantiate non-generic package " ++ show pkgName ++ " with generic map"
    insertDeclSymbol (SymbolInfo ident (VInterface Nothing) (SKPackage []) mScope Nothing)

-- | Check for duplicate subprogram declarations or non-subprogram conflicts in the current scope,
-- and insert the subprogram symbol unless it already matched a forward declaration.
checkSubprogDuplicationAndInsert
    :: Bool
    -> Ident
    -> [VType]
    -> Maybe VType
    -> SymbolInfo
    -> Analyzer ()
checkSubprogDuplicationAndInsert matchedPending name params retTy symInfo = do
    curr <- currentScope <$> get
    subs <- gets stSubtypes
    let lowerName = T.toLower name
        existing = Map.findWithDefault [] lowerName (scSymbols curr)
        matchingSubprog s = case symKind s of
            SKSubprogram _ pInfos rTy ->
                let sParams = [t | (_, t, _) <- pInfos]
                 in retTypesConformWith subs rTy retTy
                        && length sParams == length params
                        && and (zipWith (typesConformWith subs) sParams params)
            _ -> False
        hasNonSubprog = any (\s -> case symKind s of SKSubprogram{} -> False; _ -> True) existing
    when hasNonSubprog
        $ throwError
        $ "Duplicate declaration of identifier '"
            ++ T.unpack name
            ++ "' in the same declarative region"
    when (not matchedPending && any matchingSubprog existing)
        $ throwError
        $ "Duplicate subprogram declaration with identical profile: " ++ T.unpack name
    unless matchedPending $
        modify' (insertSymbol symInfo)

-- | Run an action inside an optional parent scope and a fresh checked scope.
withOptionalParentScope :: Maybe Scope -> Analyzer () -> Analyzer ()
withOptionalParentScope mScope action = do
    forM_ mScope $ \sc -> modify' (\s -> s{stStack = sc : stStack s})
    modify' pushScope
    action
    popScopeChecked
    when (isJust mScope) $
        modify' popScope

-- | Walk a declaration.
walkDecl
    :: (VType -> Expr -> Analyzer VType)
    -> (Expr -> Analyzer RExpr)
    -> (Located Decl -> Analyzer ())
    -> (Located SeqStmt -> Analyzer ())
    -> Decl
    -> Analyzer ()
walkDecl checkTypeFn inferExprFn walkDeclL walkSeqStmtL decl = case decl of
    SigDecl idents subtype mKind mexpr -> do
        ctx <- asks envContext
        when (ctx `elem` [CtxProcess, CtxProcedure, CtxFunction, CtxPackageBody]) $
            throwError "Signal declaration not allowed in process, subprogram, or package body"
        vtype <- resolveSubtype subtype
        when (isFileOrAccessType vtype) $
            throwError "Signal declaration cannot have file or access type"
        when (isNothing mexpr && hasUnconstrainedArrayDim vtype) $
            throwError
                "Signal declaration of unconstrained array type requires an index constraint or initializer"
        traverse_ (checkTypeFn vtype) mexpr
        let updateGuarded =
                if isJust mKind
                    then flip (Set.insert . T.toLower)
                    else flip (Set.delete . T.toLower)
        modify' $ \s -> s{stGuardedSignals = foldl' updateGuarded (stGuardedSignals s) idents}
        mapM_
            ( \ident ->
                insertDeclSymbol (SymbolInfo ident vtype (SKObject ObjSignal) Nothing Nothing)
            )
            idents
    VarDecl idents subtype mexpr -> do
        ctx <- asks envContext
        when (ctx `elem` [CtxArchitecture, CtxEntity, CtxPackage]) $
            throwError
                "Variable declaration not allowed in architecture, entity, or package declaration (must be within a process, subprogram, or package body)"
        vtype <- resolveSubtype subtype
        when (isNothing mexpr && hasUnconstrainedArrayDim vtype && not (isStringVType vtype)) $
            throwError
                "Variable declaration of unconstrained array type requires an index constraint or initializer"
        traverse_ (checkTypeFn vtype) mexpr
        mapM_
            ( \ident ->
                insertDeclSymbol (SymbolInfo ident vtype (SKObject ObjVariable) Nothing Nothing)
            )
            idents
    SharedVarDecl idents subtype mexpr -> do
        ctx <- asks envContext
        when (ctx `elem` [CtxProcess, CtxProcedure, CtxFunction]) $
            throwError "Shared variable declaration not allowed in process or subprogram"
        vtype <- resolveSubtype subtype
        traverse_ (checkTypeFn vtype) mexpr
        mapM_
            ( \ident ->
                insertDeclSymbol (SymbolInfo ident vtype (SKObject ObjVariable) Nothing Nothing)
            )
            idents
    ConstDecl idents subtype mexpr -> do
        ctx <- asks envContext
        when (isNothing mexpr && ctx /= CtxPackage) $
            throwError "Deferred constants are only allowed in package declarations"
        vtype <- resolveSubtype subtype
        traverse_ (checkTypeFn vtype) mexpr
        let kind
                | isNothing mexpr && ctx == CtxPackage = SKDeferredConstant
                | otherwise = SKObject ObjConstant
        mapM_ (\ident -> insertDeclSymbol (SymbolInfo ident vtype kind Nothing Nothing)) idents
    FileDecl idents subtype mOpen mLogical -> do
        vtype <- resolveSubtype subtype
        let fileTy = case vtype of
                VFile _ _ -> vtype
                VUndefined -> VFile vtype Nothing
                _ -> VUndefined
        when (fileTy == VUndefined) $
            throwError "Subtype indication in file declaration must denote a file type"
        forM_ mOpen $ \openExpr -> do
            st <- get
            case lookupSymbol "file_open_kind" st of
                (s : _) -> void (checkTypeFn (symType s) openExpr)
                [] -> pure ()
        forM_ mLogical $ \logExpr ->
            void (checkTypeFn (VString Nothing (Just "string")) logExpr)
        mapM_
            ( \ident ->
                insertDeclSymbol (SymbolInfo ident fileTy (SKObject ObjFile) Nothing Nothing)
            )
            idents
    TypeDecl ident def -> analyzeType def
        where
            analyzeType (TProtectedBody decls) = do
                st <- get
                let protKey = T.toLower ident
                when (Set.member protKey (stProtectedBodies st))
                    $ throwError
                    $ "Duplicate protected type body for '" ++ T.unpack ident ++ "'"
                forM_ decls $ \(L _ d) -> case d of
                    SharedVarDecl{} ->
                        throwError
                            "Shared variable declaration is not allowed in protected type body"
                    SigDecl{} ->
                        throwError "Signal declaration is not allowed in protected type body"
                    _ -> pure ()
                let isProt s = symKind s == SKType && isJust (symScope s)
                case find isProt (lookupSymbol ident st) of
                    Nothing ->
                        throwError $
                            "Protected type body \""
                                ++ T.unpack ident
                                ++ "\" without corresponding protected type declaration"
                    Just protSym -> do
                        modify' $ \s ->
                            s{stProtectedBodies = Set.insert protKey (stProtectedBodies s)}
                        let mScope = symScope protSym
                        withOptionalParentScope mScope $ do
                            inContext CtxPackageBody $ mapM_ walkDeclL decls
                            forM_ mScope $ \sc -> checkProtectedBodyCompliance ident sc decls
            analyzeType (TProtected _ decls) = do
                let vtype = VProtected ident (Just ident)
                    isAllowedProtDecl (SubprogDecl{}) = True
                    isAllowedProtDecl (SubprogInst{}) = True
                    isAllowedProtDecl (VarDecl{}) = True
                    isAllowedProtDecl (AliasDecl{}) = True
                    isAllowedProtDecl (AttributeDecl{}) = True
                    isAllowedProtDecl (AttributeSpec{}) = True
                    isAllowedProtDecl (GroupTemplateDecl{}) = True
                    isAllowedProtDecl (GroupDecl{}) = True
                    isAllowedProtDecl (UseDecl{}) = True
                    isAllowedProtDecl _ = False
                forM_ decls $ \(L _ d) ->
                    unless (isAllowedProtDecl d) $
                        throwError
                            "Illegal declaration inside protected type declaration (only subprogram declarations, subprogram instantiations, attribute specifications, and use clauses allowed)"
                -- Register the protected type name before inspecting its methods so
                -- methods may reference the enclosing protected type (e.g. SortListPType).
                insertDeclSymbol (SymbolInfo ident vtype SKType Nothing Nothing)
                sc <- extractProtectedSubprogs decls
                let mList =
                        [ (T.toLower (designatorToIdent d), subprogParamModes sp)
                        | L _ (SubprogDecl sp) <- decls
                        , let d = case sp of ProcSpec dg _ _ -> dg; FuncSpec _ dg _ _ _ _ -> dg
                        ]
                modify' $ \s ->
                    s{stProtMethodModes = Map.insert (T.toLower ident) mList (stProtMethodModes s)}
                withOptionalParentScope (Just sc) $
                    forM_ decls $ \dl@(L _ d) -> case d of
                        UseDecl{} -> walkDeclL dl
                        AttributeDecl{} -> walkDeclL dl
                        AttributeSpec{} -> walkDeclL dl
                        GroupTemplateDecl{} -> walkDeclL dl
                        GroupDecl{} -> walkDeclL dl
                        _ -> pure ()
                modify' $ \st ->
                    case stStack st of
                        (curr : rest) ->
                            let lowerName = T.toLower ident
                                updateSym s
                                    | T.toLower (symIdent s) == lowerName && symKind s == SKType =
                                        SymbolInfo ident vtype SKType (Just sc) Nothing
                                    | otherwise = s
                                syms' = Map.adjust (map updateSym) lowerName (scSymbols curr)
                             in st{stStack = curr{scSymbols = syms'} : rest}
                        [] -> st
            analyzeType _ = do
                vtype <- setTypeId (Just ident) <$> resolveTypeDef def
                insertDeclSymbol (SymbolInfo ident vtype SKType Nothing Nothing)
                addEnumLiterals vtype
                addPhysicalUnits vtype
            addEnumLiterals vt@(VEnum lits _) = mapM_ (addLit vt) lits
            addEnumLiterals _ = pure ()
            addLit vt lit =
                modify' (insertSymbol (SymbolInfo litIdent vt SKEnumLiteral Nothing Nothing))
                where
                    litIdent = case lit of
                        ELId l -> l
                        ELChar c -> T.pack ['\'', c, '\'']
            addPhysicalUnits vt@(VPhysical _ primary units _) = do
                let addUnit u =
                        modify'
                            (insertSymbol (SymbolInfo u vt (SKObject ObjConstant) Nothing Nothing))
                addUnit primary
                mapM_ (addUnit . fst) units
            addPhysicalUnits _ = pure ()
    IncompleteTypeDecl ident ->
        insertDeclSymbol (SymbolInfo ident (VIncomplete ident) SKType Nothing Nothing)
    SubtypeDecl ident subtype@(SubtypeInd _ parentName _) -> do
        parentTy <- resolveSubtype subtype
        let vtype = case parentTy of
                VUndefined -> setTypeId (Just ident) parentTy
                _ -> parentTy
            parentIdent = T.toLower (baseTypeName parentName)
        insertDeclSymbol (SymbolInfo ident vtype SKType Nothing Nothing)
        when (T.toLower ident /= parentIdent) $
            modify' $ \st ->
                st{stSubtypes = Map.insert (T.toLower ident) parentIdent (stSubtypes st)}
    SubprogDecl spec -> do
        ctx <- asks envContext
        (name, paramInfos, retTy, d) <- resolveSubprogSpec spec
        checkOperatorDesignator d (length paramInfos)
        let mGens = case spec of
                ProcSpec _ g _ -> g
                FuncSpec _ _ g _ _ _ -> g
        forM_ mGens (\gs -> mGenericsResolve gs name)
        let params = [t | (_, t, _) <- paramInfos]
            sig = VSubprogram params retTy Nothing
            kind = SKSubprogram d paramInfos retTy
            symInfo = SymbolInfo name sig kind Nothing Nothing
        checkSubprogDuplicationAndInsert False name params retTy symInfo
        case spec of
            ProcSpec _ _ ps ->
                modify' $ \s ->
                    s
                        { stSubprogSignalParams =
                            Map.insertWith
                                (++)
                                (T.toLower name)
                                [signalParamIndices ps]
                                (stSubprogSignalParams s)
                        }
            _ -> pure ()
        when (ctx `notElem` [CtxPackage, CtxEntity]) $ do
            depth <- gets (length . stStack)
            modify' $ \s ->
                s{stPendingSubprogs = (T.toLower name, params, retTy, depth) : stPendingSubprogs s}
        where
            mGenericsResolve gs nm = do
                gInfos <- concatMapM resolveParamType gs
                modify' $ \s ->
                    s{stSubprogGenerics = Map.insert (T.toLower nm) gInfos (stSubprogGenerics s)}
    SubprogInst ident targetName genericMap -> do
        syms <- resolveName resolveSubtype (stripNameAnnot targetName)
        unless (any isSubprogSymbol syms)
            $ throwError
            $ "Undeclared subprogram in subprogram instantiation: " ++ show targetName
        st <- get
        forM_ (Map.lookup (T.toLower (nameToIdent (stripNameAnnot targetName))) (stSubprogGenerics st)) $ \gInfos ->
            unless (null gInfos) $
                checkGenericMap checkTypeFn gInfos genericMap
        let (formals, mRet) = case [(ps, r) | s <- syms, SKSubprogram _ ps r <- [symKind s]] of
                ((ps, r) : _) ->
                    ( [(nm, VUndefined, hasDef) | (nm, _, hasDef) <- ps]
                    , fmap (const VUndefined) r
                    )
                [] -> ([], Just VUndefined)
            sig = VSubprogram [t | (_, t, _) <- formals] mRet Nothing
            kind = SKSubprogram (DId ident) formals mRet
        insertDeclSymbol (SymbolInfo ident sig kind Nothing Nothing)
    PkgDecl ident generics decls -> do
        modify' pushScope
        modify'
            (insertSymbol (SymbolInfo ident (VInterface Nothing) (SKPackage []) Nothing Nothing))
        gInfos <- maybe (pure []) (concatMapM collectGenerics) generics
        inContext CtxPackage $ mapM_ walkDeclL decls
        pkgScope <- currentScope <$> get
        popScopeChecked
        insertDeclSymbol
            (SymbolInfo ident (VInterface Nothing) (SKPackage gInfos) (Just pkgScope) Nothing)
        where
            collectGenerics declL@(L _ intf) = do
                infos <- resolveParamType declL
                walkInterfaceDecl checkTypeFn intf
                pure infos
    PkgBody name decls -> do
        st <- get
        let isPkg s = case symKind s of
                SKPackage{} -> True
                _ -> False
            mScope = find isPkg (lookupSymbol name st) >>= symScope
        when (isNothing mScope)
            $ throwError
            $ "Package body \"" ++ T.unpack name ++ "\" without corresponding package declaration"
        withOptionalParentScope mScope $ do
            inContext CtxPackageBody $ mapM_ walkDeclL decls
            forM_ mScope $ \sc -> checkPackageBodyCompliance name sc decls
    PkgInst ident pkgName genericMap -> do
        syms <- resolveName resolveSubtype (stripNameAnnot pkgName)
        let isPkg s = case symKind s of
                SKPackage{} -> True
                _ -> False
        pkgSym <- case find isPkg syms of
            Just s -> pure s
            Nothing -> throwError $ "Undeclared package in package instantiation: " ++ show pkgName
        let (mScope, gInfos) = case symKind pkgSym of
                SKPackage gList -> (symScope pkgSym, gList)
                _ -> (Nothing, [])
        unless (null gInfos) $
            checkGenericMap checkTypeFn gInfos genericMap
        when (null gInfos && not (null genericMap))
            $ throwError
            $ "Cannot instantiate non-generic package " ++ show pkgName ++ " with generic map"
        insertDeclSymbol (SymbolInfo ident (VInterface Nothing) (SKPackage []) mScope Nothing)
    CompDecl ident generics ports -> do
        ctx <- asks envContext
        when (ctx `elem` [CtxProcess, CtxProcedure, CtxFunction, CtxPackageBody]) $
            throwError "Component declaration not allowed in process, subprogram, or package body"
        modify' pushScope
        gInfos <- concatMapM (analyzeAndCollectIntf False) generics
        pInfos <- concatMapM (analyzeAndCollectIntf True) ports
        modify' popScope
        insertDeclSymbol
            (SymbolInfo ident (VInterface Nothing) (SKComponent gInfos pInfos) Nothing Nothing)
        where
            isProtected (VProtected{}) = True
            isProtected _ = False
            analyzeAndCollectIntf isPort declL@(L _ intf) = do
                infos <- if isPort then resolvePortType declL else resolveParamType declL
                when isPort $ case intf of
                    IObjDecl (Just c) _ _ _
                        | c == ObjConstant ->
                            throwError "Port interface objects must have signal object class"
                        | c == ObjVariable && not (all (\(_, t, _) -> isProtected t) infos) ->
                            throwError
                                "Port interface objects of class variable must have a protected type"
                    _ -> pure ()
                unless isPort $ case intf of
                    IObjDecl (Just c) _ _ _
                        | c `elem` [ObjSignal, ObjVariable] ->
                            throwError "Generic interface objects must have constant object class"
                    _ -> pure ()
                walkInterfaceDecl checkTypeFn intf
                pure infos
    NatureDecl ident nDef -> do
        modify' (insertSymbol (SymbolInfo ident (VNature Nothing) SKNature Nothing Nothing))
        case nDef of
            NBase _ _ (Just refIdent) ->
                modify'
                    ( insertSymbol
                        (SymbolInfo refIdent (VTerminal Nothing) SKTerminal Nothing Nothing)
                    )
            _ -> pure ()
    SubnatureDecl ident _ ->
        modify' (insertSymbol (SymbolInfo ident (VNature Nothing) SKNature Nothing Nothing))
    TerminalDecl idents _ ->
        mapM_
            ( \ident ->
                modify'
                    (insertSymbol (SymbolInfo ident (VTerminal Nothing) SKTerminal Nothing Nothing))
            )
            idents
    FreeQuantityDecl idents subtype _ _ _ -> do
        vtype <- resolveSubtype subtype
        mapM_
            ( \ident ->
                modify'
                    ( insertSymbol
                        (SymbolInfo ident (VQuantity vtype Nothing) SKQuantity Nothing Nothing)
                    )
            )
            idents
    SourceQuantityDecl idents subtype _ -> do
        vtype <- resolveSubtype subtype
        mapM_
            ( \ident ->
                modify'
                    ( insertSymbol
                        (SymbolInfo ident (VQuantity vtype Nothing) SKQuantity Nothing Nothing)
                    )
            )
            idents
    BranchQuantityDecl ac th _ _ -> do
        traverse_ addBranchQty ac
        traverse_ addBranchQty th
        where
            addBranchQty (BranchList idents _ _) =
                mapM_
                    ( \ident ->
                        modify'
                            ( insertSymbol
                                ( SymbolInfo
                                    ident
                                    (VQuantity (VReal Nothing Nothing) Nothing)
                                    SKQuantity
                                    Nothing
                                    Nothing
                                )
                            )
                    )
                    idents
    StepLimitDecl name expr -> do
        _ <- resolveName resolveSubtype name
        _ <- inferExprFn expr
        pure ()
    ToleranceGroupDecl ident _ ->
        modify' (insertSymbol (SymbolInfo ident VUndefined SKType Nothing Nothing))
    ConfigurationSpec instList compName unit gMap pMap -> do
        compSyms <- resolveName resolveSubtype (stripNameAnnot compName)
        (compGens, compPorts) <- case find
            (\s -> case symKind s of SKComponent{} -> True; _ -> False)
            compSyms of
            Just s | SKComponent cg cp <- symKind s -> pure (cg, cp)
            _ ->
                throwError $
                    "Undeclared component in configuration specification: " ++ show compName
        case instList of
            InstList names -> do
                let lowerNames = map T.toLower names
                when (length (nub lowerNames) /= length lowerNames) $
                    throwError "Duplicate instantiation label in configuration specification"
            _ -> pure ()
        validateEntityAspectBinding checkTypeFn (Just (compGens, compPorts)) unit gMap pMap
    UseDecl names -> mapM_ (walkUseClause resolveSubtype) names
    SubprogBody spec decls stmts -> do
        enclosingCtx <- asks envContext
        when (enclosingCtx == CtxPackage) $
            throwError "Subprogram body is not allowed in a package declaration"
        (name, paramInfos, retTy, d) <- resolveSubprogSpec spec
        checkOperatorDesignator d (length paramInfos)
        let (params, mGenerics, mRv, subCtx, spKind) = case spec of
                ProcSpec _ g ps ->
                    (ps, g, Nothing, CtxProcedure, SubprogProcedure)
                FuncSpec _ _ g ps rv _ ->
                    (ps, g, rv, CtxFunction, SubprogFunction (fromMaybe VUndefined retTy))
            pTypes = [t | (_, t, _) <- paramInfos]
            sig = VSubprogram pTypes retTy Nothing
            kind = SKSubprogram d paramInfos retTy
            symInfo = SymbolInfo name sig kind Nothing Nothing
        forM_ mGenerics $ \gs -> do
            gInfos <- concatMapM resolveParamType gs
            modify' $ \s ->
                s{stSubprogGenerics = Map.insert (T.toLower name) gInfos (stSubprogGenerics s)}
        modify' pushScope
        modify' (insertSymbol symInfo)
        inContext subCtx $ inSubprogram spKind $ do
            traverse_ (mapM_ (walkInterfaceDecl checkTypeFn . unLoc)) mGenerics
            mapM_ (walkInterfaceDecl checkTypeFn . unLoc) params
            modify' pushScope
            case (mRv, retTy) of
                (Just rvName, Just rt) ->
                    modify' (insertSymbol (SymbolInfo rvName rt SKType Nothing Nothing))
                _ -> pure ()
            mapM_ walkDeclL decls
            mapM_ walkSeqStmtL stmts
            popScopeChecked
        popScopeChecked
        depth <- gets (length . stStack)
        subs <- gets stSubtypes
        let removeMatch [] = (False, [])
            removeMatch (p@(pName, pParams, pRet, pDepth) : rest)
                | pName == T.toLower name
                , pDepth == depth
                , retTypesConformWith subs pRet retTy
                , length pParams == length pTypes
                , and (zipWith (typesConformWith subs) pParams pTypes) =
                    (True, rest)
                | otherwise =
                    let (m, r) = removeMatch rest in (m, p : r)
        (matchedPending, remainingPending) <- gets (removeMatch . stPendingSubprogs)
        modify' $ \st -> st{stPendingSubprogs = remainingPending}
        checkSubprogDuplicationAndInsert matchedPending name pTypes retTy symInfo
        case spec of
            ProcSpec _ _ ps -> do
                assignProcs <- gets stSignalAssignProcs
                let sigIdxs = signalParamIndices ps
                    hasSigAssign = stmtsContainSigAssign assignProcs stmts
                modify' $ \s ->
                    s
                        { stSubprogSignalParams =
                            Map.insertWith (++) (T.toLower name) [sigIdxs] (stSubprogSignalParams s)
                        , stSignalAssignProcs =
                            if hasSigAssign
                                then Set.insert (T.toLower name) (stSignalAssignProcs s)
                                else stSignalAssignProcs s
                        }
            _ -> pure ()
    AliasDecl name mtype target -> do
        let ident = nameToIdent name
            targetIdent = nameToHeadIdent target
            cleanTarget = stripNameAnnot target
        mExt <- case cleanTarget of
            NExternal extCls _ extSub -> do
                extTy <- resolveSubtype extSub
                let extKind = case extCls of
                        ExtSignal -> SKObject ObjSignal
                        ExtVariable -> SKObject ObjVariable
                        ExtConstant -> SKObject ObjConstant
                pure (Just (extKind, extTy))
            NSimple tid
                | not (isCharTok tid) && not (isOpTok tid) -> do
                    st <- get
                    when (null (lookupSymbol tid st))
                        $ throwError
                        $ "Undeclared alias target: " ++ T.unpack tid
                    pure Nothing
            _ -> pure Nothing
        mSigSym <- case cleanTarget of
            NSignature baseName (Signature paramTMs mRetTM) -> do
                paramTys <-
                    mapM
                        (\(TypeMark tm) -> resolveSubtype (SubtypeInd Nothing tm Nothing))
                        paramTMs
                mRetTy <-
                    traverse
                        (\(TypeMark tm) -> resolveSubtype (SubtypeInd Nothing tm Nothing))
                        mRetTM
                baseSyms <- resolveName resolveSubtype baseName
                subs <- gets stSubtypes
                let paramMatches pt sigPt = pt == VUndefined || typesConformWith subs pt sigPt
                    matchesSig s = case symKind s of
                        SKSubprogram _ pInfos rTy ->
                            let sParams = [t | (_, t, _) <- pInfos]
                             in length sParams == length paramTys
                                    && and (zipWith paramMatches sParams paramTys)
                                    && retTypesConformWith subs rTy mRetTy
                        _ -> False
                    specializeWildcards s = case symKind s of
                        SKSubprogram pur pInfos rTy ->
                            let pInfos' =
                                    [ (pn, if pt == VUndefined then sigPt else pt, pm)
                                    | ((pn, pt, pm), sigPt) <- zip pInfos paramTys
                                    ]
                                rTy' = case (rTy, mRetTy) of
                                    (Just VUndefined, Just sigR) -> Just sigR
                                    _ -> rTy
                                symTy' =
                                    VSubprogram
                                        [t | (_, t, _) <- pInfos']
                                        rTy'
                                        Nothing
                             in s{symType = symTy', symKind = SKSubprogram pur pInfos' rTy'}
                        _ -> s
                pure (fmap specializeWildcards (find matchesSig baseSyms))
            _ -> pure Nothing
        inferredTy <-
            catchError (Just . rExprType <$> inferExprFn (EName target)) (\_ -> pure Nothing)
        syms <- lookupSymbol targetIdent <$> get
        let (targetKind, fallbackTy) = case mExt of
                Just extInfo -> extInfo
                Nothing -> case mSigSym of
                    Just sigSym -> (symKind sigSym, symType sigSym)
                    Nothing -> case syms of
                        (s : _) -> (symKind s, symType s)
                        [] -> (SKObject ObjConstant, VUndefined)
        ty <- maybe (pure (fromMaybe fallbackTy inferredTy)) resolveSubtype mtype
        let symInfo = SymbolInfo ident ty targetKind Nothing Nothing
        case targetKind of
            SKSubprogram _ pInfos rTy ->
                checkSubprogDuplicationAndInsert False ident [t | (_, t, _) <- pInfos] rTy symInfo
            SKEnumLiteral ->
                modify' (insertSymbol symInfo)
            _ ->
                insertDeclSymbol symInfo
        where
            isCharTok t = T.length t >= 2 && T.isPrefixOf "'" t && T.isSuffixOf "'" t
            isOpTok t = T.length t >= 2 && T.isPrefixOf "\"" t && T.isSuffixOf "\"" t
    AttributeDecl ident (TypeMark tmName) -> do
        attrTy <- resolveSubtype (SubtypeInd Nothing tmName Nothing)
        insertDeclSymbol (SymbolInfo ident attrTy SKType Nothing Nothing)
    AttributeSpec attrIdent entList entClass expr -> do
        st <- get
        let attrSyms = lookupSymbol attrIdent st
        when (null attrSyms)
            $ throwError
            $ "Undeclared attribute: " ++ T.unpack attrIdent
        case entList of
            EntityNameList names
                | entClass /= ECLabel -> forM_ names $ \name -> case stripNameAnnot name of
                    NSignature baseName (Signature paramTMs mRetTM) -> do
                        mapM_
                            ( \(TypeMark tm) ->
                                void (resolveSubtype (SubtypeInd Nothing tm Nothing))
                            )
                            paramTMs
                        mRetTy <-
                            traverse
                                (\(TypeMark tm) -> resolveSubtype (SubtypeInd Nothing tm Nothing))
                                mRetTM
                        when (entClass == ECFunction && isNothing mRetTM) $
                            throwError
                                "Function signature in attribute specification requires a return type"
                        when (entClass == ECProcedure && isJust mRetTM) $
                            throwError
                                "Procedure signature in attribute specification cannot have a return type"
                        syms <- resolveName resolveSubtype baseName
                        when (null syms)
                            $ throwError
                            $ "Undeclared entity tag in attribute specification: " ++ show baseName
                        case mRetTy of
                            Just retTy
                                | entClass `elem` [ECFunction, ECProcedure] && retTy /= VUndefined -> do
                                    subs <- gets stSubtypes
                                    let hasMatchingRet s = case symKind s of
                                            SKSubprogram _ _ (Just rTy) ->
                                                rTy == VUndefined
                                                    || isCompatible subs rTy retTy
                                                    || isCompatible subs retTy rTy
                                            _ -> False
                                    unless (any hasMatchingRet syms)
                                        $ throwError
                                        $ "Signature return type does not match declaration of '"
                                            ++ show baseName
                                            ++ "'"
                            _ -> pure ()
                    _ -> do
                        syms <- resolveName resolveSubtype name
                        when (null syms)
                            $ throwError
                            $ "Undeclared entity tag in attribute specification: " ++ show name
            _ -> pure ()
        case attrSyms of
            (s : _) | symType s /= VUndefined -> void (checkTypeFn (symType s) expr)
            _ -> void (inferExprFn expr)
        when (T.toLower attrIdent == "foreign" && entClass `elem` [ECFunction, ECProcedure]) $ do
            let depth = length (stStack st)
                matchesClass mRet =
                    (entClass == ECFunction && isJust mRet)
                        || (entClass == ECProcedure && isNothing mRet)
                keepPending (nm, _, mRet, d)
                    | d /= depth || not (matchesClass mRet) = True
                    | otherwise = case entList of
                        EntityNameList names ->
                            nm `notElem` map (T.toLower . nameToIdent) names
                        _ -> False
            modify' $ \s -> s{stPendingSubprogs = filter keepPending (stPendingSubprogs s)}
        pure ()
    ModeViewDecl ident _ _ ->
        insertDeclSymbol (SymbolInfo ident (VInterface Nothing) (SKPackage []) Nothing Nothing)
    GroupTemplateDecl ident classes hasBox ->
        insertDeclSymbol
            (SymbolInfo ident VUndefined (SKGroupTemplate classes hasBox) Nothing Nothing)
    GroupDecl ident tmplName constituents -> do
        syms <- resolveName resolveSubtype tmplName
        (classes, hasBox) <- case syms of
            (s : _) | SKGroupTemplate cls boxed <- symKind s -> pure (cls, boxed)
            _ -> throwError $ "Unknown group template: " ++ show tmplName
        pairs <- buildGroupPairs hasBox classes constituents
        forM_ pairs $ \(cName, expClass) -> do
            cSyms <- resolveName resolveSubtype cName
            case expClass of
                ECLabel -> pure ()
                ECLiteral ->
                    unless
                        ( isCharLitName (stripNameAnnot cName)
                            || any ((== SKEnumLiteral) . symKind) cSyms
                        )
                        $ throwError
                        $ "Group constituent "
                            ++ show cName
                            ++ " does not match expected entity class "
                            ++ show expClass
                _ -> case cSyms of
                    [] -> throwError $ "Undeclared group constituent: " ++ show cName
                    _ ->
                        unless (any (matchesEntityClass expClass . symKind) cSyms)
                            $ throwError
                            $ "Group constituent "
                                ++ show cName
                                ++ " does not match expected entity class "
                                ++ show expClass
        insertDeclSymbol (SymbolInfo ident VUndefined SKGroup Nothing Nothing)
        where
            isCharLitName (NSimple t) =
                T.length t >= 2 && T.isPrefixOf "'" t && T.isSuffixOf "'" t
            isCharLitName _ = False

            buildGroupPairs True cls cs = case reverse cls of
                [] ->
                    throwError "Empty group template cannot have unbounded box"
                (lastCls : revInit) -> do
                    let initCls = reverse revInit
                        nInit = length initCls
                    when (length cs < nInit)
                        $ throwError
                        $ "Constituent count mismatch in group declaration: expected at least "
                            ++ show nInit
                            ++ ", got "
                            ++ show (length cs)
                    pure $ zip (take nInit cs) initCls ++ [(c, lastCls) | c <- drop nInit cs]
            buildGroupPairs False cls cs = do
                when (length cs /= length cls)
                    $ throwError
                    $ "Constituent count mismatch in group declaration: expected "
                        ++ show (length cls)
                        ++ ", got "
                        ++ show (length cs)
                pure $ zip cs cls

            matchesEntityClass ECSignal (SKObject ObjSignal) = True
            matchesEntityClass ECConstant (SKObject ObjConstant) = True
            matchesEntityClass ECConstant SKDeferredConstant = True
            matchesEntityClass ECVariable (SKObject ObjVariable) = True
            matchesEntityClass ECFile (SKObject ObjFile) = True
            matchesEntityClass ECFunction (SKSubprogram _ _ (Just _)) = True
            matchesEntityClass ECProcedure (SKSubprogram _ _ Nothing) = True
            matchesEntityClass ECComponent (SKComponent{}) = True
            matchesEntityClass ECType SKType = True
            matchesEntityClass ECSubtype SKType = True
            matchesEntityClass ECEntity (SKEntity{}) = True
            matchesEntityClass ECArchitecture SKArchitecture = True
            matchesEntityClass ECPackage (SKPackage{}) = True
            matchesEntityClass ECConfiguration SKConfiguration = True
            matchesEntityClass ECGroup SKGroup = True
            matchesEntityClass ECUnits (SKObject ObjConstant) = True
            matchesEntityClass ECUnits SKType = True
            matchesEntityClass ECProperty _ = True
            matchesEntityClass ECSequence _ = True
            matchesEntityClass _ _ = False
    DisconnectSpec sigList (TypeMark tmName) afterExpr -> do
        ctx <- asks envContext
        when (ctx `elem` [CtxProcess, CtxProcedure, CtxFunction, CtxPackageBody]) $
            throwError
                "Disconnect specification not allowed in process, subprogram, or package body"
        sigTy <- resolveSubtype (SubtypeInd Nothing tmName Nothing)
        RExpr afterTy _ _ <- inferExprFn afterExpr
        case afterTy of
            VPhysical{} -> pure ()
            VUndefined -> pure ()
            _ ->
                throwError "Disconnect specification delay expression must be of physical type TIME"
        case sigList of
            SigList names -> do
                st <- get
                let subs = stSubtypes st
                forM_ names $ \n -> do
                    syms <- resolveName resolveSubtype (stripNameAnnot n)
                    case syms of
                        [] ->
                            throwError $ "Undeclared signal in disconnect specification: " ++ show n
                        (s : _)
                            | symKind s /= SKObject ObjSignal ->
                                throwError $
                                    "Object in disconnect specification must be a signal: "
                                        ++ show n
                            | not (Set.member (T.toLower (symIdent s)) (stGuardedSignals st)) ->
                                throwError $
                                    "Signal in disconnect specification must be a guarded signal (register or bus): "
                                        ++ show n
                            | sigTy /= VUndefined
                            , symType s /= VUndefined
                            , not
                                ( isCompatible subs sigTy (symType s)
                                    || isCompatible subs (symType s) sigTy
                                ) ->
                                throwError $
                                    "Signal type mismatch in disconnect specification: " ++ show n
                            | otherwise -> pure ()
            _ -> pure ()
    CondAnalyzeDecl cond _ _ _ -> do
        modify' pushCondAnalyzeScope
        _ <- inferExprFn cond
        modify' popScope
    ToolDirectiveDecl _ _ -> pure ()
    _ -> pure ()
    where
        unLoc (L _ a) = a
        checkOperatorDesignator (DId _) _ = pure ()
        checkOperatorDesignator (DString rawOp) arity
            | op `elem` ["not", "abs", "??"] =
                unless (arity == 1)
                    $ throwError
                    $ "Unary operator '" ++ T.unpack rawOp ++ "' must have 1 parameter"
            | op `elem` ["+", "-", "and", "or", "nand", "nor", "xor", "xnor"] =
                unless (arity == 1 || arity == 2)
                    $ throwError
                    $ "Operator '" ++ T.unpack rawOp ++ "' must have 1 or 2 parameters"
            | op `elem` binOnlyOps =
                unless (arity == 2)
                    $ throwError
                    $ "Binary operator '" ++ T.unpack rawOp ++ "' must have 2 parameters"
            | otherwise =
                throwError $ "Invalid VHDL operator symbol: " ++ T.unpack rawOp
            where
                op = T.dropAround (== '"') (T.toLower rawOp)
                binOnlyOps =
                    [ "="
                    , "/="
                    , "<"
                    , "<="
                    , ">"
                    , ">="
                    , "?="
                    , "?/="
                    , "?<"
                    , "?<="
                    , "?>"
                    , "?>="
                    , "sll"
                    , "srl"
                    , "sla"
                    , "sra"
                    , "rol"
                    , "ror"
                    , "*"
                    , "/"
                    , "mod"
                    , "rem"
                    , "**"
                    , "&"
                    ]

-- | Resolve a type name through the subtype map to its root base type name.
resolveBaseTypeName :: Map.Map Ident Ident -> Maybe Ident -> Maybe Ident
resolveBaseTypeName _ Nothing = Nothing
resolveBaseTypeName subs (Just n) = Just (go (16 :: Int) (T.toLower n))
    where
        go 0 curr = curr
        go k curr = case Map.lookup curr subs of
            Just parent | T.toLower parent /= curr -> go (k - 1) (T.toLower parent)
            _ -> curr

-- | Check type conformance for subprogram profiles and full constants,
-- preserving distinctions between independent numeric type definitions.
typesConformWith :: Map.Map Ident Ident -> VType -> VType -> Bool
typesConformWith subs (VInteger _ m1) (VInteger _ m2) =
    matchNames (resolveBaseTypeName subs m1) (resolveBaseTypeName subs m2)
typesConformWith subs (VReal _ m1) (VReal _ m2) =
    matchNames (resolveBaseTypeName subs m1) (resolveBaseTypeName subs m2)
typesConformWith _ (VPhysical _ u1 _ _) (VPhysical _ u2 _ _) =
    T.toLower u1 == T.toLower u2
typesConformWith _ (VEnum l1 m1) (VEnum l2 m2) =
    l1 == l2 && matchNames m1 m2
typesConformWith subs (VArray _ e1 m1) (VArray _ e2 m2) =
    typesConformWith subs e1 e2 && matchNames m1 m2
typesConformWith subs (VRecord f1 m1) (VRecord f2 m2) =
    matchNames m1 m2
        && length f1 == length f2
        && and
            ( zipWith
                (\(n1, t1) (n2, t2) -> T.toLower n1 == T.toLower n2 && typesConformWith subs t1 t2)
                f1
                f2
            )
typesConformWith _ (VString _ _) (VString _ _) = True
typesConformWith _ (VString _ _) (VArray [_] (VEnum _ (Just c)) _)
    | T.toLower c == "character" = True
typesConformWith _ (VArray [_] (VEnum _ (Just c)) _) (VString _ _)
    | T.toLower c == "character" = True
typesConformWith subs (VFile t1 m1) (VFile t2 m2) =
    matchNames m1 m2 && typesConformWith subs t1 t2
typesConformWith subs (VAccess t1 m1) (VAccess t2 m2) =
    matchNames m1 m2 && typesConformWith subs t1 t2
typesConformWith _ t1 t2 = t1 == t2

-- | Check type conformance without subtype parent lookup.
typesConform :: VType -> VType -> Bool
typesConform = typesConformWith Map.empty

matchNames :: Maybe Ident -> Maybe Ident -> Bool
matchNames (Just n1) (Just n2) = T.toLower n1 == T.toLower n2
matchNames _ _ = True

retTypesConformWith :: Map.Map Ident Ident -> Maybe VType -> Maybe VType -> Bool
retTypesConformWith _ Nothing Nothing = True
retTypesConformWith subs (Just t1) (Just t2) = typesConformWith subs t1 t2
retTypesConformWith _ _ _ = False

-- | Shared helper to check that all declared subprograms in a package or protected type
-- have matching bodies in the body declaration list.
checkSubprogBodiesImplemented
    :: (Ident -> String)
    -> [SymbolInfo]
    -> [Located Decl]
    -> Analyzer ()
checkSubprogBodiesImplemented mkErr declaredSubprogs decls = do
    subs <- gets stSubtypes
    bodySpecs <- forM [spec | L _ (SubprogBody spec _ _) <- decls] $ \spec -> do
        (bName, bParamInfos, bRetTy, _) <- resolveSubprogSpec spec
        pure (T.toLower bName, [t | (_, t, _) <- bParamInfos], bRetTy)
    forM_ declaredSubprogs $ \s -> case symKind s of
        SKSubprogram _ paramInfos retTy -> do
            let sName = T.toLower (symIdent s)
                sParams = [t | (_, t, _) <- paramInfos]
                matches (bName, bParams, bRet) =
                    bName == sName
                        && retTypesConformWith subs bRet retTy
                        && length bParams == length sParams
                        && and (zipWith (typesConformWith subs) bParams sParams)
            unless (any matches bodySpecs) $
                throwError (mkErr (symIdent s))
        _ -> pure ()

-- | Verify package body compliance with its corresponding package declaration.
checkPackageBodyCompliance :: Ident -> Scope -> [Located Decl] -> Analyzer ()
checkPackageBodyCompliance name pkgScope decls = do
    subs <- gets stSubtypes
    -- 1. Check for missing subprogram bodies
    checkSubprogBodiesImplemented
        ( \subName ->
            "Missing subprogram body for declared subprogram \""
                ++ T.unpack subName
                ++ "\" in package \""
                ++ T.unpack name
                ++ "\""
        )
        declaredSubprogs
        decls

    -- 2. Check deferred constants
    forM_ deferredConsts $ \defSym -> do
        let dName = T.toLower (symIdent defSym)
        case find (\(i, _, hasInit) -> T.toLower i == dName && hasInit) fullConstDecls of
            Nothing ->
                throwError $
                    "Missing full constant declaration for deferred constant \""
                        ++ T.unpack (symIdent defSym)
                        ++ "\" in package \""
                        ++ T.unpack name
                        ++ "\""
            Just (_, fullSub, _) -> do
                fullTy <- resolveSubtype fullSub
                unless (typesConformWith subs fullTy (symType defSym))
                    $ throwError
                    $ "Subtype indication of full constant declaration does not conform with deferred constant declaration for '"
                        ++ T.unpack (symIdent defSym)
                        ++ "'"

    -- 3. Check that full constants in package body don't duplicate non-deferred constants from package declaration
    forM_ [ident | L _ (ConstDecl idents _ (Just _)) <- decls, ident <- idents] $ \ident -> do
        let dName = T.toLower ident
            mRegularConst =
                find
                    (\s -> T.toLower (symIdent s) == dName && symKind s == SKObject ObjConstant)
                    allScopeSyms
        when (isJust mRegularConst)
            $ throwError
            $ "Constant '" ++ T.unpack ident ++ "' was already defined in package declaration"
    where
        allScopeSyms = concat (Map.elems (scSymbols pkgScope))
        isDeclaredSubprog s = case (symKind s, symType s, symMode s) of
            (SKSubprogram{}, VSubprogram{}, Nothing) -> True
            _ -> False
        declaredSubprogs = filter isDeclaredSubprog allScopeSyms
        deferredConsts = [s | s <- allScopeSyms, symKind s == SKDeferredConstant]
        fullConstDecls =
            [ (ident, sub, isJust mInit)
            | L _ (ConstDecl idents sub mInit) <- decls
            , ident <- idents
            ]

-- | Verify protected type body compliance with its corresponding declaration.
checkProtectedBodyCompliance :: Ident -> Scope -> [Located Decl] -> Analyzer ()
checkProtectedBodyCompliance protName protScope decls = do
    checkSubprogBodiesImplemented
        ( \subName ->
            "Missing method body for subprogram \""
                ++ T.unpack subName
                ++ "\" in protected type \""
                ++ T.unpack protName
                ++ "\""
        )
        (concat (Map.elems (scSymbols protScope)))
        decls
    modeMap <- gets (Map.findWithDefault [] (T.toLower protName) . stProtMethodModes)
    let bodyModes =
            [ (T.toLower (designatorToIdent d), subprogParamModes sp)
            | L _ (SubprogBody sp _ _) <- decls
            , let d = case sp of
                    ProcSpec dg _ _ -> dg
                    FuncSpec _ dg _ _ _ _ -> dg
            ]
        modesMatch ms1 ms2 =
            length ms1 == length ms2
                && and (zipWith (\a b -> fromMaybe ModeIn a == fromMaybe ModeIn b) ms1 ms2)
    forM_ modeMap $ \(mName, declModes) -> do
        let candidates =
                [ bModes
                | (bName, bModes) <- bodyModes
                , bName == mName
                , length bModes == length declModes
                ]
        when (not (null candidates) && not (any (modesMatch declModes) candidates))
            $ throwError
            $ "Parameter mode mismatch for method '"
                ++ T.unpack mName
                ++ "' in protected type '"
                ++ T.unpack protName
                ++ "'"

-- | Check whether a type is an array with at least one unconstrained dimension.
hasUnconstrainedArrayDim :: VType -> Bool
hasUnconstrainedArrayDim (VArray indices _ _) =
    any
        (\case VIndexUnconstrained -> True; VIndexUnconstrainedSubtype _ -> True; _ -> False)
        indices
hasUnconstrainedArrayDim _ = False

-- | Check whether a type represents VHDL's standard @string@ type.
isStringVType :: VType -> Bool
isStringVType (VString{}) = True
isStringVType (VArray _ _ (Just nm)) = T.toLower nm == "string"
isStringVType _ = False

-- | Extract 0-based parameter indices whose interface declarations specify signal class.
signalParamIndices :: [Located InterfaceDecl] -> [Int]
signalParamIndices params =
    [idx | (idx, isSig) <- zip [0 ..] (concatMap expandIntf params), isSig]
    where
        expandIntf (L _ (IObjDecl cls ids _ _)) = replicate (length ids) (cls == Just ObjSignal)
        expandIntf _ = [False]

-- | Recursively check whether statements contain a signal assignment or call a signal-assigning procedure.
stmtsContainSigAssign :: Set.Set Ident -> [Located SeqStmt] -> Bool
stmtsContainSigAssign assignProcs = any (goStmt . unLoc)
    where
        unLoc (L _ s) = s
        goStmt (SigAssign{}) = True
        goStmt (SeqCondAssign{}) = True
        goStmt (SeqSelectAssign{}) = True
        goStmt (IfStmt _ _ _ t els me) =
            any (goStmt . unLoc) t
                || any (any (goStmt . unLoc) . snd) els
                || maybe False (any (goStmt . unLoc)) me
        goStmt (CaseStmt _ _ _ alts) =
            any (\(CaseAlternative _ ss) -> any (goStmt . unLoc) ss) alts
        goStmt (LoopStmt _ _ ss) = any (goStmt . unLoc) ss
        goStmt (CallStmt _ nm _ _) =
            Set.member (T.toLower (nameToIdent (stripNameAnnot nm))) assignProcs
        goStmt _ = False

-- | Extract parameter modes per formal parameter from a subprogram specification.
subprogParamModes :: SubprogSpec -> [Maybe Mode]
subprogParamModes spec =
    let ps = case spec of
            ProcSpec _ _ params -> params
            FuncSpec _ _ _ params _ _ -> params
     in concatMap
            ( \(L _ intf) -> case intf of
                IObjDecl _ ids (IntfMode m _) _ -> replicate (length ids) m
                _ -> []
            )
            ps
