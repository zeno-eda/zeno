{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.Overload
-- Description : Subprogram overload resolution and signature matching
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements subprogram overload resolution, candidate viability checking,
-- ranking via parameter conversion costs, implicit subprogram synthesis, and subprogram
-- definition extraction during elaboration.
module Zeno.Elaboration.Overload
    ( -- * Main Resolution Entry Points
      resolveSubprogImpl
    , resolveSubprogWithIdImpl
    , resolveSubprogWithBindingImpl
    , resolveSubprogFromSymbolImpl
    , resolveSubprogDef
    , resolveRSubprogDef
    , extractSubprogDefsM

      -- * Overload Resolution Types & Helpers
    , ViabilityResult (..)
    , SubprogNameInfo (..)
    , classifySubprogName
    , checkOneCandidate
    , checkAllCandidates
    , scoreAndSelectBest
    , tryImplicitSubprogram
    , isContextDependentExpr
    , resolveActualType
    , renderOverloadError
    , getTypeName
    )
where

import Control.Monad (foldM, unless, when, zipWithM)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask)
import Control.Monad.State.Strict (get, gets, modify')
import Data.List (find, intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.Types
import Zeno.Elaboration.Utils
    ( bindActualsR
    , derefTypeM
    , designatorToIdent
    , ensurePackageElaborated
    , getProtectedTypeName
    , nameToIdent
    , speculate
    , stripLibraryPrefix
    , stripNameAnnot
    , stripNameAnnotRec
    )
import Zeno.Frontend.AST
    ( AssocElem (..)
    , Decl
    , Designator (..)
    , Expr (..)
    , Ident
    , InterfaceDecl (..)
    , InterfaceMode (..)
    , Located (..)
    , Name (..)
    , SeqStmt
    , Signature (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    )
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Pretty (prettyStr)
import qualified Zeno.Semantic.OverloadResolver as OR
import qualified Zeno.Semantic.RAST as RAST
import Zeno.Semantic.TypeCompatibility
    ( Subtypes
    , isCompatible
    , typeConversionCost
    )
import qualified Zeno.Semantic.Types as ST

-- | Result of checking a candidate subprogram definition for viability.
-- Carries diagnostic information to avoid recomputation in error paths.
data ViabilityResult
    = -- | The candidate is viable; carries resolved actual types for ranking.
      Viable
        { viableActualTypes :: ![ST.VType]
          -- ^ resolved type of each actual parameter
        , viableRetType :: !(Maybe ST.VType)
          -- ^ return type (Nothing for procedures)
        }
    | -- | The candidate is not viable; carries a reason for diagnostics.
      NotViable
        { notViableReason :: !String
        }

-- | Parsed subprogram name information extracted from a composite name.
data SubprogNameInfo = SubprogNameInfo
    { snPkgPrefix :: !(Maybe Ident)
      -- ^ package prefix if selected from a package
    , snBaseName :: !Ident
      -- ^ base name (after resolution through esSubprogEnv)
    , snSignature :: !(Maybe Signature)
      -- ^ explicit signature if present
    , snProtectedType :: !(Maybe Ident)
      -- ^ protected type name if accessed via field
    }

-- | Extract the type name from a 'ST.VType' for implicit subprogram generation.
-- Falls back to default names ('integer', 'real', 'string') when the name is absent.
getTypeName :: ST.VType -> Maybe Ident
getTypeName (ST.VInteger _ m) = Just (fromMaybe "integer" m)
getTypeName (ST.VReal _ m) = Just (fromMaybe "real" m)
getTypeName (ST.VPhysical _ name _ m) = Just (fromMaybe name m)
getTypeName (ST.VEnum _ m) = m
getTypeName (ST.VArray _ _ m) = m
getTypeName (ST.VRecord _ m) = m
getTypeName (ST.VAccess _ m) = m
getTypeName (ST.VFile _ m) = m
getTypeName (ST.VString _ m) = Just (fromMaybe "string" m)
getTypeName (ST.VInterface m) = m
getTypeName (ST.VSubprogram _ _ m) = m
getTypeName (ST.VNature m) = m
getTypeName (ST.VTerminal m) = m
getTypeName (ST.VQuantity _ m) = m
getTypeName (ST.VProtected typeName _) = Just typeName
getTypeName _ = Nothing

-- | Parse a subprogram name into its components: optional package prefix,
-- base name, optional explicit signature, and optional protected type context.
-- Handles simple names, selected names (package.item or protected.item),
-- and explicit signatures (name'return_type).
classifySubprogName :: MonadElaborate m => AST.Name -> m SubprogNameInfo
classifySubprogName name_raw = do
    let name = stripLibraryPrefix name_raw
    s <- get
    case stripNameAnnotRec name of
        NIndexed inner _ -> classifySubprogName inner
        NSignature bn sig -> return $ SubprogNameInfo Nothing (nameToIdent bn) (Just sig) Nothing
        NSelected prefix selector -> do
            let pkgName = T.toLower (nameToIdent prefix)
            if Map.member pkgName (esPackages s) || Map.member pkgName (esPkgInsts s)
                then return $ SubprogNameInfo (Just pkgName) selector Nothing Nothing
                else do
                    res_pt <- speculate (resolveExprType (RAST.untypedRExpr (RAST.RName prefix)))
                    case res_pt of
                        Right vt -> do
                            actualType <- derefTypeM vt
                            case getProtectedTypeName s actualType of
                                Just ptName ->
                                    return $ SubprogNameInfo Nothing selector Nothing (Just ptName)
                                Nothing -> return $ SubprogNameInfo Nothing selector Nothing Nothing
                        _ -> return $ SubprogNameInfo Nothing selector Nothing Nothing
        _ -> return $ SubprogNameInfo Nothing (nameToIdent name) Nothing Nothing

-- | Attempt to synthesize an implicit subprogram definition for well-known
-- built-in names ('to_string', 'minimum', 'maximum', 'now') when no explicit
-- definition exists or none is viable. Returns 'Nothing' if the name doesn't
-- match any known implicit subprogram.
tryImplicitSubprogram
    :: MonadElaborate m => Ident -> [RAST.RAssocElem] -> m (Maybe ResolvedSubprogDef)
tryImplicitSubprogram actualName actuals = do
    mString <- tryToString
    case mString of
        Just res -> return (Just res)
        Nothing -> do
            mMinMax <- tryMinMax
            case mMinMax of
                Just res -> return (Just res)
                Nothing -> do
                    mNow <- tryNow
                    case mNow of
                        Just res -> return (Just res)
                        Nothing -> do
                            mResLim <- tryResolutionLimit
                            maybe tryEnvStopFinish (return . Just) mResLim
    where
        lowerName = T.toLower actualName
        toDef spec = resolveRSubprogDef spec [] []
        dummySpan = AST.SrcSpan (AST.SrcLoc 0 0) (AST.SrcLoc 0 0)
        dummyL = AST.L dummySpan
        mkInParam paramName typeName =
            dummyL $
                AST.IObjDecl
                    Nothing
                    [paramName]
                    ( AST.IntfMode
                        (Just AST.ModeIn)
                        (AST.SubtypeInd Nothing (AST.NSimple typeName) Nothing)
                    )
                    Nothing

        -- Synthesize a 'to_string' function for single-argument types,
        -- or the VHDL-2008 'to_string(real, natural)' overload.
        tryToString
            | lowerName == "to_string"
            , [RAST.RAssocElem _ actExpr] <- actuals = do
                res_at <- speculate $ withExpectedType Nothing (resolveExprType actExpr)
                case res_at of
                    Right at -> do
                        let tName = fromMaybe "integer" (getTypeName at)
                            spec =
                                AST.FuncSpec
                                    AST.Pure
                                    (AST.DId "to_string")
                                    Nothing
                                    [mkInParam "value" tName]
                                    Nothing
                                    (AST.SubtypeInd Nothing (AST.NSimple "string") Nothing)
                        Just <$> toDef spec
                    _ -> return Nothing
            | lowerName == "to_string"
            , [RAST.RAssocElem _ actExpr, RAST.RAssocElem _ fmtExpr] <- actuals = do
                res_at <- speculate $ withExpectedType Nothing (resolveExprType actExpr)
                res_ft <- speculate $ withExpectedType Nothing (resolveExprType fmtExpr)
                case (res_at, res_ft) of
                    (Right (ST.VReal _ _), Right (ST.VInteger _ _)) -> do
                        let spec =
                                AST.FuncSpec
                                    AST.Pure
                                    (AST.DId "to_string")
                                    Nothing
                                    [mkInParam "value" "real", mkInParam "digits" "natural"]
                                    Nothing
                                    (AST.SubtypeInd Nothing (AST.NSimple "string") Nothing)
                        Just <$> toDef spec
                    _ -> return Nothing
            | otherwise = return Nothing

        -- Synthesize 'minimum' or 'maximum' functions for homogeneous pair of same type.
        tryMinMax
            | lowerName `elem` ["minimum", "maximum"]
            , [RAST.RAssocElem _ actExpr, _] <- actuals = do
                res_at <- speculate $ withExpectedType Nothing (resolveExprType actExpr)
                case res_at of
                    Right at -> do
                        let tName = fromMaybe "integer" (getTypeName at)
                            spec =
                                AST.FuncSpec
                                    AST.Pure
                                    (AST.DId lowerName)
                                    Nothing
                                    [mkInParam "l" tName, mkInParam "r" tName]
                                    Nothing
                                    (AST.SubtypeInd Nothing (AST.NSimple tName) Nothing)
                        Just <$> toDef spec
                    _ -> return Nothing
            | otherwise = return Nothing

        -- Synthesize an implicit 'now' function (returns delay_length, no parameters).
        tryNow
            | lowerName == "now" && null actuals = do
                let spec =
                        AST.FuncSpec
                            AST.Impure
                            (AST.DId "now")
                            Nothing
                            []
                            Nothing
                            (AST.SubtypeInd Nothing (AST.NSimple "delay_length") Nothing)
                Just <$> toDef spec
            | otherwise = return Nothing

        -- Synthesize an implicit 'std.env.resolution_limit' function (returns delay_length).
        tryResolutionLimit
            | lowerName == "resolution_limit" && null actuals = do
                let spec =
                        AST.FuncSpec
                            AST.Pure
                            (AST.DId "resolution_limit")
                            Nothing
                            []
                            Nothing
                            (AST.SubtypeInd Nothing (AST.NSimple "delay_length") Nothing)
                Just <$> toDef spec
            | otherwise = return Nothing

        -- Synthesize implicit 'std.env.stop' / 'std.env.finish' procedures.
        tryEnvStopFinish
            | lowerName `elem` ["stop", "finish"] && length actuals <= 1 = do
                let params = [mkInParam "status" "integer" | not (null actuals)]
                    spec = AST.ProcSpec (AST.DId lowerName) Nothing params
                Just <$> toDef spec
            | otherwise = return Nothing

-- | Check if a resolved expression is context-dependent (its type can vary with expected type context).
isContextDependentExpr :: ElabState -> RAST.RExpr -> Bool
isContextDependentExpr s (RAST.RExpr _ _ desc) = case desc of
    RAST.RLit (AST.LChar _) -> True
    RAST.RLit (AST.LString _) -> True
    RAST.RLit (AST.LBitString _ _ _) -> True
    RAST.RLit AST.LNull -> True
    RAST.RAggregate _ -> True
    RAST.RAlloc _ -> True
    RAST.RSubtypeAlloc _ -> True
    RAST.RCond parts -> any (\(RAST.RCondExprPart val _) -> isContextDependentExpr s val) parts
    RAST.RName n -> case stripNameAnnot n of
        AST.NSimple name ->
            let lower = T.toLower name
                isLocalObj = Map.member lower (esEnv s)
             in not isLocalObj
        AST.NIndexed base _ ->
            let baseIdent = T.toLower (nameToIdent (stripNameAnnotRec base))
                actualName = Map.findWithDefault baseIdent baseIdent (esSubprogEnv s)
                defs = Map.findWithDefault [] actualName (esSubprogDefs s)
                retTypes = [rt | def' <- defs, Just rt <- [rsdRetType def']]
             in length (Set.toList (Set.fromList retTypes)) > 1
        _ -> False
    RAST.RFuncCall fn _ _ ->
        let baseIdent = T.toLower (nameToIdent (stripNameAnnotRec fn))
            actualName = Map.findWithDefault baseIdent baseIdent (esSubprogEnv s)
            defs = Map.findWithDefault [] actualName (esSubprogDefs s)
            retTypes = [rt | def' <- defs, Just rt <- [rsdRetType def']]
         in length (Set.toList (Set.fromList retTypes)) > 1
    RAST.RQual _ _ -> False
    _ -> False

-- | Resolve the actual type from inferred types, trying each inferred type
-- for compatibility with the formal type. If no compatible type is found,
-- fall back to speculating with the formal type as the expected type.
resolveActualType
    :: MonadElaborate m
    => Subtypes
    -> RAST.RExpr -- the actual resolved expression
    -> ST.VType -- the formal type
    -> [ST.VType] -- inferred types (from inferExprType)
    -> m (Either String ST.VType)
resolveActualType subtypes act formalType inferredTypes = do
    s <- get
    formalActual <- derefTypeM formalType
    let isEnumLitMatch = case (formalActual, RAST.rExprDesc act) of
            (ST.VEnum lits _, RAST.RName n)
                | AST.NSimple nm <- stripNameAnnotRec n
                , not (Map.member (T.toLower nm) (esEnv s)) ->
                    any (\case AST.ELId li -> T.toLower li == T.toLower nm; _ -> False) lits
            _ -> False
    case [t | t <- inferredTypes, isCompatible subtypes formalType t] of
        (t : _) -> return (Right t) -- First compatible inferred type
        []
            | isEnumLitMatch -> return (Right formalType)
            | not (null inferredTypes) && not (isContextDependentExpr s act) ->
                return (Left "Type mismatch: actual type is incompatible with formal parameter")
            | otherwise -> speculate $ do
                modify' $ \s' -> (setEsExpectedType (Just formalType) s')
                resolveExprType act

-- | Check a single candidate subprogram definition for viability.
-- Returns the candidate paired with a 'ViabilityResult' carrying either
-- the resolved actual types (if viable) or a diagnostic reason (if not).
checkOneCandidate
    :: MonadElaborate m
    => Subtypes
    -> Maybe Signature
    -> Maybe (Maybe ST.VType)
    -> [RAST.RAssocElem]
    -> ResolvedSubprogDef
    -> m (ResolvedSubprogDef, ViabilityResult)
checkOneCandidate subtypes mSig mExpectedRet actuals def = do
    let spec = rsdSpec def
        formals = rsdFormals def
        mRetType = rsdRetType def
    mBound <- bindActualsR False formals actuals
    case mBound of
        Nothing ->
            return
                ( def
                , NotViable "Formal binding failed (arity mismatch or unknown named association)"
                )
        Just boundExprs -> do
            actualTypesResult <-
                zipWithM
                    ( \act (_, formalType, _) -> do
                        inferredTypes <- inferExprType act
                        res <-
                            if null inferredTypes
                                then speculate $ do
                                    modify' $ \s' -> (setEsExpectedType (Just formalType) s')
                                    resolveExprType act
                                else resolveActualType subtypes act formalType inferredTypes
                        case res of
                            Left err ->
                                return
                                    ( Left
                                        ( "arg ("
                                            ++ show (RAST.rExprDesc act)
                                            ++ "): formal="
                                            ++ prettyStr formalType
                                            ++ ", inferred="
                                            ++ show (map prettyStr inferredTypes)
                                            ++ " => "
                                            ++ err
                                        )
                                    )
                            Right t -> return (Right t)
                    )
                    boundExprs
                    formals
            let parsedTypes = [t | Right t <- actualTypesResult]
            let errs = [err | Left err <- actualTypesResult]
            if length parsedTypes /= length boundExprs
                then
                    return
                        ( def
                        , NotViable
                            ("Type resolution failed for actuals: " ++ intercalate "; " errs)
                        )
                else do
                    let actualTypes = parsedTypes
                    typeMatches <-
                        and
                            <$> zipWithM
                                ( \act formalType ->
                                    return $ isCompatible subtypes formalType act
                                )
                                actualTypes
                                (map (\(_, t, _) -> t) formals)
                    let mismatches =
                            [ prettyStr act ++ " vs " ++ prettyStr ft
                            | (act, (_, ft, _)) <- zip actualTypes formals
                            , not (isCompatible subtypes ft act)
                            ]
                    if not typeMatches
                        then
                            return
                                ( def
                                , NotViable $
                                    "One or more actual types are not compatible with corresponding formal types ("
                                        ++ intercalate ", " mismatches
                                        ++ ")"
                                )
                        else do
                            let retMatches =
                                    case (mExpectedRet, mRetType) of
                                        (Just (Just expected), Just actual) ->
                                            isCompatible subtypes expected actual
                                        (Just Nothing, Just _) -> True
                                        (Nothing, Nothing) -> True
                                        _ -> False
                            if not retMatches
                                then
                                    let detail = case (mExpectedRet, mRetType) of
                                            (Just (Just expected), Just actual)
                                                | prettyStr expected == prettyStr actual ->
                                                    " ["
                                                        ++ show expected
                                                        ++ " vs "
                                                        ++ show actual
                                                        ++ "]"
                                            _ -> ""
                                     in return
                                            ( def
                                            , NotViable $
                                                "Return type mismatch: expected "
                                                    ++ showRetType mExpectedRet
                                                    ++ " but candidate returns "
                                                    ++ maybe "procedure" prettyStr mRetType
                                                    ++ detail
                                            )
                                else do
                                    sigMatches <-
                                        case mSig of
                                            Nothing -> return True
                                            Just (AST.Signature ps rs) -> do
                                                if length ps /= length formals
                                                    then return False
                                                    else do
                                                        ps_matches <-
                                                            and
                                                                <$> zipWithM
                                                                    ( \(AST.TypeMark p) (_, ft, _) -> do
                                                                        res_p <-
                                                                            speculate
                                                                                ( elabSubtypeInd
                                                                                    ( AST.SubtypeInd
                                                                                        Nothing
                                                                                        p
                                                                                        Nothing
                                                                                    )
                                                                                )
                                                                        case res_p of
                                                                            Right pt ->
                                                                                return $
                                                                                    isCompatible
                                                                                        subtypes
                                                                                        pt
                                                                                        ft
                                                                            _ -> return False
                                                                    )
                                                                    ps
                                                                    formals
                                                        rs_match <- case (rs, mRetType) of
                                                            (Just (AST.TypeMark r), Just rt_actual) -> do
                                                                res_r <-
                                                                    speculate
                                                                        ( elabSubtypeInd
                                                                            ( AST.SubtypeInd
                                                                                Nothing
                                                                                r
                                                                                Nothing
                                                                            )
                                                                        )
                                                                case res_r of
                                                                    Right rt_req ->
                                                                        return $
                                                                            isCompatible
                                                                                subtypes
                                                                                rt_req
                                                                                rt_actual
                                                                    _ -> return False
                                                            (Nothing, Nothing) -> return True
                                                            _ -> return False
                                                        return (ps_matches && rs_match)
                                    if not sigMatches
                                        then
                                            return
                                                ( def
                                                , NotViable
                                                    "Explicit signature does not match candidate"
                                                )
                                        else return (def, Viable actualTypes mRetType)
    where
        showRetType :: Maybe (Maybe ST.VType) -> String
        showRetType Nothing = "don't-care"
        showRetType (Just Nothing) = "procedure"
        showRetType (Just (Just t)) = prettyStr t

-- | Check all candidate definitions for viability, returning each candidate
-- paired with its 'ViabilityResult'. This eliminates the need to recompute
-- binding and type-checking when rendering error diagnostics.
checkAllCandidates
    :: MonadElaborate m
    => Subtypes
    -> Maybe Signature
    -> Maybe (Maybe ST.VType)
    -> [RAST.RAssocElem]
    -> [ResolvedSubprogDef]
    -> m [(ResolvedSubprogDef, ViabilityResult)]
checkAllCandidates subtypes mSig mExpectedRet actuals defs =
    mapM (checkOneCandidate subtypes mSig mExpectedRet actuals) defs

-- | Render a human-readable error message listing all candidate subprograms
-- and why each was rejected, using the diagnostic info captured during
-- viability checking (no recomputation needed).
renderOverloadError
    :: Ident -> [RAST.RAssocElem] -> [(ResolvedSubprogDef, ViabilityResult)] -> String
renderOverloadError name actuals results =
    "No matching overload for subprogram '"
        ++ T.unpack name
        ++ "' ("
        ++ show (length actuals)
        ++ " actuals):\n"
        ++ unlines
            [ "  Candidate: " ++ prettyStr (rsdSpec def) ++ " -- " ++ reason
            | (def, NotViable{notViableReason = reason}) <- results
            ]

-- | Select the best-matching viable candidate using parameter conversion costs.
-- Uses 'OR.selectBestByCosts' from the OverloadResolver module, which ranks
-- candidates by their worst parameter conversion cost (lower is better).
-- Returns 'Left' with an error if no viable candidate is found.
scoreAndSelectBest
    :: Subtypes -> [(ResolvedSubprogDef, ViabilityResult)] -> Either String ResolvedSubprogDef
scoreAndSelectBest subtypes results =
    case OR.selectBestByCosts viableInputs of
        OR.OverloadUnique score -> lookupAt (OR.scoreIndex score)
        OR.OverloadAmbiguous (c : _) -> lookupAt (OR.scoreIndex c)
        OR.OverloadAmbiguous [] -> Left "Ambiguous overload (no candidates)"
        OR.OverloadNone -> Left "No viable candidates found for best-match selection"
    where
        viableInputs =
            [ ( sig
              , zipWith (typeConversionCost subtypes) (map snd3 formals) actualTypes
              , idx
              )
            | (idx, (def, Viable actualTypes mRet)) <- zip [0 ..] results
            , let formals = rsdFormals def
                  sig =
                    OR.Signature
                        { OR.sigFormals = map snd3 formals
                        , OR.sigDefaults = map (isJust . thd3) formals
                        , OR.sigReturn = mRet
                        }
            ]
        lookupAt i = case drop i results of
            ((def, _) : _) | i >= 0 -> Right def
            _ -> Left "Internal error: overload index out of bounds"
        snd3 (_, t, _) = t
        thd3 (_, _, d) = d

-- | Look up the subprogram definition map matching the classified name.
resolveDefsMap :: SubprogNameInfo -> ElabState -> Map.Map AST.Ident [ResolvedSubprogDef]
resolveDefsMap nameInfo s
    | Just pt <- snProtectedType nameInfo =
        Map.findWithDefault Map.empty (T.toLower pt) (esProtectedSubprogs s)
    | Just pkg <- snPkgPrefix nameInfo =
        maybe Map.empty piSubprogDefs (Map.lookup pkg (esPkgInsts s))
    | otherwise = esSubprogDefs s

-- | Resolve a subprogram call to a specific definition by name and actuals.
-- Orchestrates name classification, package elaboration, viability checking,
-- implicit subprogram synthesis, best-match selection, and error reporting.
resolveSubprogImpl
    :: MonadElaborate m
    => Name -> [RAST.RAssocElem] -> Maybe (Maybe ST.VType) -> m ResolvedSubprogDef
resolveSubprogImpl name_raw actuals mExpectedRet = do
    nameInfo <- classifySubprogName name_raw
    s <- get -- capture state before package elaboration (esSubtypes, esSubprogEnv stable here)
    let actualName =
            Map.findWithDefault (snBaseName nameInfo) (snBaseName nameInfo) (esSubprogEnv s)
    maybe (return ()) (ensurePackageElaborated . AST.NSimple) (snPkgPrefix nameInfo)
    s_after_pkg <- get
    let defsMap = resolveDefsMap nameInfo s_after_pkg
        subtypes = esSubtypes s -- captured before package elaboration per design
        cacheKey =
            SubprogResolveKey
                { srkPkgPrefix = snPkgPrefix nameInfo
                , srkProtectedType = snProtectedType nameInfo
                , srkActualName = T.toLower actualName
                , srkSignature = snSignature nameInfo
                , srkActuals = actuals
                , srkExpectedRet = mExpectedRet
                }
    s_cache <- get
    case Map.lookup cacheKey (esSubprogResolveCache s_cache) of
        Just result -> return result
        Nothing -> do
            result <-
                resolveSubprogImplUncached nameInfo actualName defsMap subtypes mExpectedRet actuals
            modify' $ \s' ->
                setEsSubprogResolveCache (Map.insert cacheKey result (esSubprogResolveCache s')) s'
            return result

-- | Internal: perform the actual overload resolution without caching.
-- Called only on cache misses from 'resolveSubprogImpl'.
resolveSubprogImplUncached
    :: MonadElaborate m
    => SubprogNameInfo
    -> AST.Ident
    -> Map.Map AST.Ident [ResolvedSubprogDef]
    -> Subtypes
    -> Maybe (Maybe ST.VType)
    -> [RAST.RAssocElem]
    -> m ResolvedSubprogDef
resolveSubprogImplUncached nameInfo actualName defsMap subtypes mExpectedRet actuals =
    case Map.lookup (T.toLower actualName) defsMap of
        Just defs -> do
            results <- checkAllCandidates subtypes (snSignature nameInfo) mExpectedRet actuals defs
            case scoreAndSelectBest subtypes results of
                Right best -> return best
                Left _ -> do
                    mImplicit <- tryImplicitSubprogram actualName actuals
                    maybe
                        (throwError $ renderOverloadError actualName actuals results)
                        return
                        mImplicit
        Nothing -> do
            mImplicit <- tryImplicitSubprogram actualName actuals
            maybe
                (throwError $ "Subprogram definition not found: " ++ T.unpack actualName)
                return
                mImplicit

-- | Fast-path resolution from a resolved subprogram symbol.
resolveSubprogFromSymbolImpl
    :: MonadElaborate m
    => Name
    -> ST.SymbolInfo
    -> Maybe (Maybe ST.VType)
    -> m (Maybe ResolvedSubprogDef)
resolveSubprogFromSymbolImpl nameRaw symInfo mExpectedRet = case ST.symKind symInfo of
    ST.SKSubprogram _designator formals mRetType -> do
        nameInfo <- classifySubprogName nameRaw
        s0 <- get
        let isCompat = case (mExpectedRet, mRetType) of
                (Just (Just expected), Just ret) -> isCompatible (esSubtypes s0) expected ret
                (Just Nothing, Just _) -> True
                (Nothing, Nothing) -> True
                _ -> False
        if isCompat
            then do
                maybe (return ()) (ensurePackageElaborated . AST.NSimple) (snPkgPrefix nameInfo)
                s <- get
                let baseName = T.toLower (ST.symIdent symInfo)
                    actualName = Map.findWithDefault baseName baseName (esSubprogEnv s)
                    defsMap = resolveDefsMap nameInfo s
                    symFormals = map (\(_, t, _) -> t) formals
                    exactMatch d =
                        let defFormals = map (\(_, t, _) -> t) (rsdFormals d)
                         in defFormals == symFormals && rsdRetType d == mRetType
                    compatMatch d =
                        let defFormals = map (\(_, t, _) -> t) (rsdFormals d)
                         in length defFormals == length symFormals
                                && and (zipWith (isCompatible (esSubtypes s)) defFormals symFormals)
                                && ( case (rsdRetType d, mRetType) of
                                        (Just r1, Just r2) -> isCompatible (esSubtypes s) r1 r2
                                        (Nothing, Nothing) -> True
                                        _ -> False
                                   )
                case Map.lookup (T.toLower actualName) defsMap of
                    Just defs -> case filter exactMatch defs of
                        [single] -> return (Just single)
                        _ -> case filter compatMatch defs of
                            [single] -> return (Just single)
                            _ -> return Nothing
                    Nothing -> return Nothing
            else return Nothing
    _ -> return Nothing

-- | Resolve a subprogram call using semantic 'ResolvedBinding' when available.
resolveSubprogWithBindingImpl
    :: MonadElaborate m
    => ST.ResolvedBinding
    -> Name
    -> [RAST.RAssocElem]
    -> Maybe (Maybe ST.VType)
    -> m ResolvedSubprogDef
resolveSubprogWithBindingImpl binding name actuals mExpectedRet = case binding of
    ST.BindSymbol symInfo -> do
        mRes <- resolveSubprogFromSymbolImpl name symInfo mExpectedRet
        maybe (resolveSubprogImpl name actuals mExpectedRet) return mRes
    ST.BindOverload astId ->
        resolveSubprogWithIdImpl astId name actuals mExpectedRet
    ST.BindNone ->
        resolveSubprogImpl name actuals mExpectedRet

-- | Resolve a subprogram call using the ResolutionMap (Pass 2 fast-path).
resolveSubprogWithIdImpl
    :: MonadElaborate m
    => Int -> Name -> [RAST.RAssocElem] -> Maybe (Maybe ST.VType) -> m ResolvedSubprogDef
resolveSubprogWithIdImpl astId name actuals mExpectedRet = do
    s <- get
    case Map.lookup astId (esResolutionsMap s) of
        Just (ty, ST.BindSymbol symInfo) | ty /= ST.VUndefined -> do
            mRes <- resolveSubprogFromSymbolImpl name symInfo mExpectedRet
            maybe (resolveSubprogImpl name actuals mExpectedRet) return mRes
        _ -> resolveSubprogImpl name actuals mExpectedRet

-- | Extract ResolvedSubprogDef from AST SubprogSpec, declarations, and statements.
resolveSubprogDef
    :: MonadElaborate m
    => SubprogSpec -> [Located Decl] -> [Located SeqStmt] -> m ResolvedSubprogDef
resolveSubprogDef spec decls stmts = do
    resMap <- gets esResolutionsMap
    let rdecls = map (fmap (RAST.declToRDecl resMap)) decls
        rstmts = map (fmap (RAST.seqStmtToRSeqStmt resMap)) stmts
    resolveRSubprogDef spec rdecls rstmts

-- | Extract ResolvedSubprogDef from RAST SubprogSpec, declarations, and statements.
resolveRSubprogDef
    :: MonadElaborate m
    => SubprogSpec -> [Located RAST.RDecl] -> [Located RAST.RSeqStmt] -> m ResolvedSubprogDef
resolveRSubprogDef spec decls stmts =
    withScopedNameEnv
        ( \ne ->
            ne
                { neTypeEnv =
                    foldr
                        (\tg env -> Map.insert (T.toLower tg) ST.VUndefined env)
                        (neTypeEnv ne)
                        typeGenerics
                }
        )
        $ do
            formals <- go pFormals
            mRetType <- traverse elabSubtypeInd retType
            return (ResolvedSubprogDef spec formals mRetType decls stmts Nothing Nothing)
    where
        gFormals = case spec of
            AST.ProcSpec _ (Just gs) _ -> gs
            AST.FuncSpec _ _ (Just gs) _ _ _ -> gs
            _ -> []
        typeGenerics = [ident | L _ (AST.ITypeDecl ident _) <- gFormals]
        pFormals = case spec of
            AST.ProcSpec _ _ ps -> ps
            AST.FuncSpec _ _ _ ps _ _ -> ps
        retType = case spec of
            AST.FuncSpec _ _ _ _ _ rt -> Just rt
            _ -> Nothing

        go [] = return []
        go (L _ (AST.IObjDecl _ ids (AST.IntfMode _ st) mDef) : rest) = do
            vt <- elabSubtypeInd st
            modify' $
                overNameEnv
                    ( \ne ->
                        ne
                            { neEnv =
                                foldr
                                    (\ident env -> Map.insert (T.toLower ident) (-1) env)
                                    (neEnv ne)
                                    ids
                            , neObjTypes =
                                foldr
                                    (\ident env -> Map.insert (T.toLower ident) vt env)
                                    (neObjTypes ne)
                                    ids
                            }
                    )
            resids <- go rest
            return (map (\ident -> (T.toLower ident, vt, mDef)) ids ++ resids)
        go (L _ _ : rest) = go rest

-- | Extract map of subprogram definitions from a list of declarations.
extractSubprogDefsM :: MonadElaborate m => [Located Decl] -> m (Map.Map Ident [ResolvedSubprogDef])
extractSubprogDefsM = foldM addDef Map.empty
    where
        addDef acc (L _ (AST.SubprogBody spec ds ss)) =
            (\resolved -> Map.insertWith (++) (T.toLower (subprogName spec)) [resolved] acc)
                <$> resolveSubprogDef spec ds ss
        addDef acc _ = return acc

        subprogName (ProcSpec n _ _) = designatorToIdent n
        subprogName (FuncSpec _ n _ _ _ _) = designatorToIdent n
