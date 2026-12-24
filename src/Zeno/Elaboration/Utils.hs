{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.Utils
-- Description : Utility functions for elaboration
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides helper functions used across the elaboration phases.
--
-- Note: Type compatibility checking has been unified under
-- "Zeno.Semantic.TypeCompatibility". The standalone "isCompatible", "eqName",
-- "resolveBase", and "isCharType" functions that previously lived here have
-- been removed. All callers should import "Zeno.Semantic.TypeCompatibility"
-- instead.
module Zeno.Elaboration.Utils
    ( -- * Association and Parameter Binding
      mkRExpr
    , mkRAssoc
    , bindActuals
    , bindActualsR
    , applyGenericMap
    , applyGenericMapR
    , applyGenericMapWithEnv
    , applyGenericMapWithEnvR
    , elabParam
    , elabParamWithEnv
    , extractFormalInfo

      -- * Name and Alias Handling
    , emitWithAccessDirection
    , nameToIdent
    , normalizeAccessIndex
    , specName
    , designatorToIdent
    , stripNameAnnot
    , stripNameAnnotRec
    , stripExprAnnot
    , stripExprAnnotRec
    , stripLibraryPrefix
    , isComplexName
    , resolveAliasTarget
    , noAliasesDeclared
    , expandNameAliases
    , expandNameAliasesGo
    , expandDiscreteRangeAliases
    , expandRangeAliases
    , expandExprAliases
    , expandExprAliasesGo
    , expandRExprAliases
    , expandRExprAliasesGo
    , expandRAssocAliases
    , expandElementAssociation
    , expandWaveformElement
    , expandSeqStmtAliases
    , expandSeqStmtAliasesGo
    , expandConcurrentStmtAliases
    , expandConcurrentStmtAliasesGo

      -- * Protected Types & Instances
    , getProtectedTypeName
    , protectedMethodCtx
    , elabProtectedTypeCall
    , resolveInstanceKey

      -- * Package Context & Symbol Lookups
    , ensurePackageElaborated
    , lookupPkgFilePath
    , withPackageContext
    , lookupIdent
    , getRootSignal
    , resolveElabType
    , resolveExprValueType

      -- * Type Inspection and Classification
    , calcLen
    , maxSoAArrayLen
    , soaRecordArrayInfo
    , typeSlotCount
    , typeSlotTypes
    , recordFieldIndex
    , recordFieldOffset
    , resolveRecordFieldPath
    , splitFieldChain
    , isFlatRecordTarget
    , packRecordIfFlat
    , unpackRecordIfFlat
    , packSoAIfArray
    , unpackSoAIfArray
    , extractRecordLeafValues
    , packLeafArrayVal
    , derefTypeM
    , isBitType
    , is1DVectorType
    , is1DBitVectorType
    , is1DLogicVectorType
    , isStringElemType
    , isStaticIndex
    , isStaticExpr
    , isStaticRExpr
    , isRangeRecordType
    , constrainType
    , getResolution
    , getResolutionM

      -- * Range and Offset Elaboration
    , elabRange
    , simplifyRange
    , simplifyIntRange
    , elabIndexOffset
    , elabRangeRecordAsRange

      -- * Value Extraction and Static Evaluation
    , speculate
    , tryEvalStatic
    , extractString
    , extractSeverity
    , extractRSeverity
    , extractTime
    , extractTimeR
    , extractTimeMR
    , matchChoice
    , processToolDirective

      -- * Foreign Call Support
    , buildForeignCallSpec
    , prepareForeignCall
    )
where

import Control.Monad (unless, when, zipWithM, (>=>))
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (get, gets, modify', put)
import qualified Data.ByteString as BS
import Data.Foldable (forM_, mapM_)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', transpose)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( ArrayAttrKind (..)
    , BinOpKind (..)
    , CallTarget (..)
    , ForeignAbi (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , ForeignTarget (..)
    , ForeignTypeDesc (..)
    , HierarchicalName
    , Instr (..)
    , MemIndex
    , ParamMode (..)
    , Time
    , Value (..)
    , VecRepKind (..)
    , toBitVector
    , toLogicVector
    )
import Zeno.Elaboration.Intrinsics
    ( calcLen
    , isSoAEligibleLeafType
    , maxSoAArrayLen
    , recordFieldIndex
    , recordFieldOffset
    , soaRecordArrayInfo
    , toParamMode
    , typeSlotCount
    , typeSlotTypes
    )
import Zeno.Elaboration.Types
    ( CacheState (..)
    , ElabEnv (..)
    , ElabState (..)
    , FormalKind (..)
    , InstanceKey (..)
    , MonadElaborate (..)
    , NameEnvState (..)
    , NatureDescriptor (..)
    , PkgInstance (..)
    , ResolvedSubprogDef (..)
    , SubprogCacheKey (..)
    , allocMem
    , allocMemN
    , emit
    , emitConst
    , esAliases
    , esEnv
    , esExpectedType
    , esExprTypeCache
    , esGlobalEnv
    , esInferTypeCache
    , esNatures
    , esObjTypes
    , esPackages
    , esPkgInsts
    , ProtectedLocalEnv (..)
    , esProtectedBodies
    , esProtectedEnvs
    , esProtectedInstances
    , esProtectedSubprogs
    , esResolutionsMap
    , esReturnIdx
    , esReturnType
    , esStaticEnv
    , esSubprogDefs
    , esSubprogEnv
    , esNextSubprogId
    , esSubprogIR
    , esSubprogResolveCache
    , esSubtypes
    , esTypeEnv
    , esUnitFilePaths
    , esPkgFilePaths
    , gatherInstrs
    , overCacheState
    , overNameEnv
    , setEsEnv
    , setEsExpectedType
    , setEsPkgInsts
    , setEsProtectedBodies
    , setEsProtectedSubprogs
    , setEsReturnIdx
    , setEsReturnType
    , setEsStaticEnv
    , setEsSubprogDefs
    , setEsSubprogEnv
    , setEsTypeEnv
    , slotOffset
    , withExpectedType
    )
import Zeno.Frontend.AST
    ( AssocElem (..)
    , Choice (..)
    , Designator (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , EnumLiteral (..)
    , Expr (..)
    , Ident
    , InterfaceDecl (..)
    , Literal (..)
    , Located (..)
    , Mode (..)
    , Name (..)
    , Range (..)
    , SeqStmt (..)
    , SubprogSpec (..)
    , TypeDef (..)
    , WaveformElement (..)
    , designatorToIdent
    , nameToIdent
    , stripExprAnnot
    , stripExprAnnotRec
    , stripNameAnnot
    , stripNameAnnotRec
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.StdLib.Sources as StdLib
import Zeno.Semantic.TypeCompatibility (bindActualsPure, bindActualsPureR)
import qualified Zeno.Semantic.Types as ST

-- | Convert a raw AST expression using the active 'esResolutionsMap'.
-- Only used at boundaries where residual AST containers ('Name', 'Range',
-- 'AssocElem') still embed raw 'Expr'.
mkRExpr :: MonadElaborate m => Expr -> m RAST.RExpr
mkRExpr e = do
    resMap <- gets esResolutionsMap
    return (ST.exprToRExpr resMap e)

-- | Convert a raw AST association element using the active 'esResolutionsMap'.
mkRAssoc :: MonadElaborate m => AssocElem -> m RAST.RAssocElem
mkRAssoc a = do
    resMap <- gets esResolutionsMap
    return (RAST.assocElemToRAssocElem resMap a)

-- | Bind resolved actual association elements to formal parameters, handling
-- named association and defaults.
bindActualsR
    :: MonadElaborate m
    => Bool
    -> [(Ident, ST.VType, Maybe Expr)]
    -> [RAST.RAssocElem]
    -> m (Maybe [RAST.RExpr])
bindActualsR allowOpen formals actuals = do
    let boolFormals = map (\(i, t, d) -> (i, t, isJust d)) formals
        mBound = bindActualsPureR boolFormals actuals
    resMap <- gets esResolutionsMap
    case mBound of
        Nothing -> return Nothing
        Just bound -> do
            let check ((_, _, mDef), (_, _, mActual)) = case mActual of
                    Just e -> Just e
                    Nothing -> case mDef of
                        Just d -> Just (ST.exprToRExpr resMap d)
                        Nothing ->
                            if allowOpen then Just (RAST.untypedRExpr RAST.ROpen) else Nothing
            return $ mapM check (zip formals bound)

-- | Bind actual association elements to formal parameters, handling named
-- association and defaults.  Thin monadic wrapper around the pure
-- 'bindActualsPure'.
bindActuals
    :: MonadElaborate m
    => Bool -> [(Ident, ST.VType, Maybe Expr)] -> [AssocElem] -> m (Maybe [Expr])
bindActuals allowOpen formals actuals = do
    -- Convert Maybe-Expr defaults to Bool (hasDefault) for the pure core
    let boolFormals = map (\(i, t, d) -> (i, t, isJust d)) formals
        mBound = bindActualsPure boolFormals actuals
    case mBound of
        Nothing -> return Nothing
        Just bound -> do
            -- Fill in defaults / Open for any formal not supplied by the caller
            let check ((_, _, mDef), (_, _, mActual)) = case mActual of
                    Just e -> Just e
                    Nothing -> case mDef of
                        Just d -> Just d
                        Nothing -> if allowOpen then Just EOpen else Nothing
            return $ mapM check (zip formals bound)

getProtectedTypeName :: ElabState -> ST.VType -> Maybe Ident
getProtectedTypeName s (ST.VAccess t _) = getProtectedTypeName s t
getProtectedTypeName _ (ST.VProtected typeName mName) =
    Just (if T.null typeName then fromMaybe "" mName else typeName)
getProtectedTypeName s (ST.VIncomplete typeName) =
    if Map.member (T.toLower typeName) (esProtectedSubprogs s)
        then Just typeName
        else case Map.lookup (T.toLower typeName) (esTypeEnv s) of
            Just t -> getProtectedTypeName s t
            Nothing -> Nothing
getProtectedTypeName _ _ = Nothing

-- | If @spec@ is a method of the active protected-type context in @env@,
-- return @(lowerTypeName, varSlotIndices)@ to isolate compiled sibling
-- subprograms per protected-type instance.
protectedMethodCtx
    :: ElabEnv
    -> ElabState
    -> AST.SubprogSpec
    -> Maybe (AST.Ident, [MemIndex])
protectedMethodCtx env s spec = do
    (activePt, activeVarInfo, _) <- eeProtectedCtx env
    let lowerPt = T.toLower activePt
        ptMap = Map.findWithDefault Map.empty lowerPt (esProtectedSubprogs s)
        defs = Map.findWithDefault [] (T.toLower (specName spec)) ptMap
    if any ((== spec) . rsdSpec) defs
        then Just (lowerPt, map fst (Map.elems activeVarInfo))
        else Nothing

-- | Shared protected-type method-call logic for both 'Expr.hs' and 'Stmt.hs'.
-- Checks whether the subprogram name resolves to a protected type method
-- (excluding \"mirror\" types, which are handled as reflection calls).
-- If it is a protected method, sets up a temporary environment with the
-- protected type's variables, executes the body, and restores the original
-- state.
--
-- Returns 'Nothing' when the call is not a protected method (the caller
-- should then try reflection or the normal non-protected path).
-- 'Just Nothing' means a protected /procedure/ call (no return value).
-- 'Just (Just idx)' means a protected /function/ call (return value at idx).
elabProtectedTypeCall
    :: MonadElaborate m
    => ElabState
    -> AST.Name
    -> SubprogSpec
    -> [RAST.RAssocElem]
    -> [RAST.RAssocElem]
    -> [AST.Located RAST.RDecl]
    -> [AST.Located RAST.RSeqStmt]
    -> m (Maybe (Maybe MemIndex))
elabProtectedTypeCall s subprogName spec gActuals pActuals rdecls rstmts = do
    let unwrapCall (AST.NIndexed inner _) = unwrapCall (stripNameAnnotRec inner)
        unwrapCall other = other
        cleanSubprogName = unwrapCall (stripNameAnnotRec subprogName)
    curEnv <- ask
    -- Check if the call targets a protected type method (qualified obj.method
    -- or an unqualified sibling call inside an active protected method body).
    mPtCtx <- case cleanSubprogName of
        AST.NSelected prefix _ -> do
            resPt <- speculate (resolveExprType (RAST.untypedRExpr (RAST.RName prefix)))
            case resPt of
                Right vt -> do
                    actualType <- derefTypeM vt
                    case getProtectedTypeName s actualType of
                        Just tn | not ("mirror" `T.isInfixOf` T.toLower tn) -> do
                            mKey <- resolveInstanceKey prefix
                            s' <- get
                            let vInfo =
                                    maybe
                                        Map.empty
                                        ( \key ->
                                            Map.findWithDefault
                                                Map.empty
                                                key
                                                (esProtectedInstances s')
                                        )
                                        mKey
                            pPath <- resolveHierarchicalName prefix
                            pInstPath <- resolveHierarchicalInstanceName prefix
                            return (Just (tn, vInfo, pPath, pInstPath, [spec]))
                        _ -> return Nothing
                _ -> return Nothing
        AST.NSimple fn
            | Just (activePt, activeVarInfo, activeSpecs) <- eeProtectedCtx curEnv
            , -- Only inline unqualified sibling calls when the instance holds
              -- stack-local (negative) slots; compiling them as separate
              -- subprograms resets esNextLocalMem to -1 and collides with them.
              any ((< 0) . fst) (Map.elems activeVarInfo)
            , not (spec `elem` activeSpecs)
            , let ptMap =
                    Map.findWithDefault Map.empty (T.toLower activePt) (esProtectedSubprogs s)
            , Map.member (T.toLower fn) ptMap ->
                return
                    ( Just
                        ( activePt
                        , activeVarInfo
                        , eePath curEnv
                        , eeInstPath curEnv
                        , spec : activeSpecs
                        )
                    )
        _ -> return Nothing

    case mPtCtx of
        Nothing -> return Nothing
        Just (ptName, varInfo, prefixPath, prefixInstPath, activeSpecs) -> do
            let ptSubprogs =
                    Map.findWithDefault Map.empty (T.toLower ptName) (esProtectedSubprogs s)
                mPtLocalEnv = Map.lookup (T.toLower ptName) (esProtectedEnvs s)
                mMethodPkg =
                    listToMaybe
                        [ pkg
                        | defs <- Map.elems ptSubprogs
                        , d <- defs
                        , rsdSpec d == spec
                        , Just pkg <- [rsdPackage d]
                        ]
                mMethodFile = lookupPkgFilePath s mMethodPkg
                mMethodLoc = case (rdecls, rstmts) of
                    (AST.L l _ : _, _) -> Just l
                    (_, AST.L l _ : _) -> Just l
                    _ -> Nothing

            -- Extract formals and return-value name from the spec.
            let isFunc = case spec of
                    AST.FuncSpec{} -> True
                    _ -> False
                varMap = Map.map fst varInfo
                varTypeMap = Map.map snd varInfo
                oldEnv = esEnv s
                oldStatic = esStaticEnv s
                oldType = esTypeEnv s
                oldSubEnv = esSubprogEnv s
                oldSubDefs = esSubprogDefs s
                oldReturn = esReturnIdx s
                oldReturnType = esReturnType s
                oldObjTypes = esObjTypes s
                oldSubtypes = esSubtypes s
                oldAliases = esAliases s
                gFormals = case spec of
                    AST.ProcSpec _ (Just gs) _ -> gs
                    AST.FuncSpec _ _ (Just gs) _ _ _ -> gs
                    _ -> []
                pFormals = case spec of
                    AST.ProcSpec _ _ ps -> ps
                    AST.FuncSpec _ _ _ ps _ _ -> ps

            -- For functions, allocate a return-value slot.
            mRetIdx <- if isFunc then Just <$> allocMem else return Nothing

            local
                ( \e ->
                    e
                        { eePath = prefixPath
                        , eeInstPath = prefixInstPath
                        , eeInlining = True
                        , eeProtectedCtx = Just (ptName, varInfo, activeSpecs)
                        , eeFilePath = fromMaybe (eeFilePath e) mMethodFile
                        , eeLoc = fromMaybe (eeLoc e) mMethodLoc
                        }
                )
                $ do
                -- Merge the protected type's variables, local declarations, and sibling methods.
                modify' $ \s' ->
                    let mergeLocal ne = case mPtLocalEnv of
                            Nothing -> ne
                            Just ple ->
                                ne
                                    { neTypeEnv = Map.union (pleTypeEnv ple) (neTypeEnv ne)
                                    , neStaticEnv = Map.union (pleStaticEnv ple) (neStaticEnv ne)
                                    , neObjTypes = Map.union (pleObjTypes ple) (neObjTypes ne)
                                    , neSubtypes = Map.union (pleSubtypes ple) (neSubtypes ne)
                                    , neSubprogEnv =
                                        Map.union (pleSubprogEnv ple) (neSubprogEnv ne)
                                    , neAliases = Map.union (pleAliases ple) (neAliases ne)
                                    }
                     in overNameEnv
                            ( \ne ->
                                mergeLocal $
                                    ne
                                        { neEnv = Map.union varMap (esEnv s')
                                        , neObjTypes = Map.union varTypeMap (esObjTypes s')
                                        , neSubprogDefs =
                                            Map.unionWith (++) ptSubprogs (esSubprogDefs s')
                                        }
                            )
                            (setEsReturnIdx (maybe (esReturnIdx s') Just mRetIdx) s')
                applyGenericMapR gFormals gActuals
                -- Evaluate explicit parameter actuals in the caller's subprogram
                -- and protected-type scope so calls like
                -- @CoverageStore.WriteCovYaml(FileName, GetCov, OpenKind)@ do not
                -- bind @GetCov@ against the callee protected type's sibling methods.
                ptSubDefs <- gets esSubprogDefs
                ptSubEnv <- gets esSubprogEnv
                modify' $ \s' ->
                    overNameEnv
                        (\ne -> ne{neSubprogDefs = oldSubDefs, neSubprogEnv = oldSubEnv})
                        s'
                local
                    ( \e ->
                        e
                            { eeProtectedCtx = eeProtectedCtx curEnv
                            , eeInlining = eeInlining curEnv
                            }
                    )
                    $ applyGenericMapWithEnvR oldEnv pFormals pActuals
                modify' $ \s' ->
                    overNameEnv
                        (\ne -> ne{neSubprogDefs = ptSubDefs, neSubprogEnv = ptSubEnv})
                        s'
                -- For functions, register the return-value name and return type.
                case spec of
                    AST.FuncSpec _ _ _ _ mRvName retTypeInd -> do
                        fallbackType <- elabSubtypeInd retTypeInd
                        let resolvedRvType = fromMaybe fallbackType (esExpectedType s)
                        modify' $ \s' ->
                            setEsReturnType (Just fallbackType) $
                                case mRvName of
                                    Just rvName ->
                                        setEsTypeEnv
                                            (Map.insert (T.toLower rvName) resolvedRvType (esTypeEnv s'))
                                            s'
                                    Nothing -> s'
                    _ -> modify' (setEsReturnType Nothing)
                ((), bodyInsts) <- gatherInstrs $ withExpectedType Nothing $ do
                    mapM_ elabRDecl rdecls
                    mapM_ elabRSeqStmt rstmts
                let bodyLen = length bodyInsts
                    rewriteRet (i, Return) = Jump (bodyLen - i)
                    rewriteRet (_, instr) = instr
                mapM_ (emit . rewriteRet) (zip [0 ..] bodyInsts)
                -- Write back out/inout variable formals to simple caller variables.
                methodEnv <- gets esEnv
                methodObjTypes <- gets esObjTypes
                formalInfos <- concat <$> mapM extractFormalInfo pFormals
                let formalTriples =
                        [ case f of
                            FormalObj n _ _ mD -> (n, ST.VUndefined, mD)
                            FormalType n -> (n, ST.VUndefined, Nothing)
                            FormalSubprog n _ -> (n, ST.VUndefined, Nothing)
                            FormalPkg n _ _ -> (n, ST.VUndefined, Nothing)
                        | f <- formalInfos
                        ]
                mBoundOut <- bindActualsR True formalTriples pActuals
                forM_ (maybe [] (zip formalInfos) mBoundOut) $ \case
                    (FormalObj fName _ (Just mode) _, actExpr)
                        | mode == AST.ModeOut || mode == AST.ModeInOut
                        , RAST.RName actName <- RAST.rExprDesc actExpr
                        , AST.NSimple actIdent <- stripNameAnnotRec actName
                        , Just srcIdx <- Map.lookup (T.toLower fName) methodEnv
                        , Just dstIdx <- Map.lookup (T.toLower actIdent) oldEnv
                        , srcIdx /= dstIdx -> do
                            slots <- case Map.lookup (T.toLower fName) methodObjTypes of
                                Just vt -> typeSlotCount <$> derefTypeM vt
                                Nothing -> pure 1
                            if slots == 1
                                then emit (Zeno.Elaboration.IR.Move srcIdx dstIdx)
                                else emit (Zeno.Elaboration.IR.CopyMem srcIdx dstIdx slots)
                    _ -> pure ()

            -- Restore the original elaboration state.
            modify' $ \s' ->
                setEsReturnType oldReturnType $
                    setEsReturnIdx
                        oldReturn
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neStaticEnv = oldStatic
                                    , neTypeEnv = oldType
                                    , neSubprogEnv = oldSubEnv
                                    , neSubprogDefs = oldSubDefs
                                    , neEnv = oldEnv
                                    , neObjTypes = oldObjTypes
                                    , neSubtypes = oldSubtypes
                                    , neAliases = oldAliases
                                    }
                            )
                            s'
                        )

            return (Just mRetIdx)

-- | Speculatively execute an elaboration action, rolling back state changes on failure
-- while preserving compilation and type caches.
speculate :: MonadElaborate m => m a -> m (Either String a)
speculate action = do
    s <- get
    res <- (Right <$> action) `catchError` (return . Left)
    s' <- get
    put
        ( overCacheState
            ( \cs ->
                cs
                    { csSubprogIR = esSubprogIR s'
                    , csNextSubprogId = esNextSubprogId s'
                    , csExprTypeCache = esExprTypeCache s'
                    , csSubprogResolveCache = esSubprogResolveCache s'
                    , csInferTypeCache = esInferTypeCache s'
                    }
            )
            s
        )
    return res

-- | Look up the memory index of an identifier.
lookupIdent :: MonadElaborate m => AST.Ident -> m MemIndex
lookupIdent name = do
    s <- get
    case Map.lookup (T.toLower name) (esEnv s) of
        Just idx -> return idx
        Nothing -> case Map.lookup (T.toLower name) (esStaticEnv s) of
            Just val -> emitConst val
            Nothing -> throwError $ "Identifier not found during elaboration: " ++ T.unpack name

-- | Look up the source file path for a package name in 'ElabState'.
lookupPkgFilePath :: ElabState -> Maybe AST.Ident -> Maybe FilePath
lookupPkgFilePath s mPkg = do
    pkg <- mPkg
    let lowerPkg = T.toLower pkg
    case Map.lookup lowerPkg (esPkgFilePaths s) of
        Just f -> Just f
        Nothing -> do
            AST.L unitLoc _ <- Map.lookup lowerPkg (esPackages s)
            Map.lookup unitLoc (esUnitFilePaths s)

-- | Ensure that a package is elaborated and instantiated before use.
ensurePackageElaborated :: MonadElaborate m => AST.Name -> m ()
ensurePackageElaborated name = do
    let pkgName = T.toLower (nameToIdent name)
        instantiateIfUnparameterized (AST.L _ (RAST.RPackageDecl _ mGenerics _))
            | maybe True null mGenerics = do
                inst <- elabPkgInstance pkgName []
                modify' $ \s' -> setEsPkgInsts (Map.insert pkgName inst (esPkgInsts s')) s'
        instantiateIfUnparameterized _ = return ()
    s <- get
    unless (Map.member pkgName (esPkgInsts s)) $ do
        case Map.lookup pkgName (esPackages s) of
            Just pkgUnit -> instantiateIfUnparameterized pkgUnit
            Nothing -> do
                let units = StdLib.getBuiltinDesignFile pkgName
                unless (null units) $ do
                    resMap <- gets esResolutionsMap
                    mapM_
                        (\(L l u) -> elabRUnit (L l (RAST.designUnitToRDesignUnit resMap u)))
                        units
                    s_post <- get
                    mapM_ instantiateIfUnparameterized (Map.lookup pkgName (esPackages s_post))

-- | Execute an action within the context of a specific package instance.
withPackageContext :: MonadElaborate m => AST.Name -> m a -> m a
withPackageContext name action = do
    let unwrapCall (AST.NIndexed inner _) = unwrapCall (stripNameAnnotRec inner)
        unwrapCall other = other
        pkgPrefix = case unwrapCall (stripNameAnnotRec (stripLibraryPrefix name)) of
            AST.NSelected prefix _ -> Just (T.toLower (nameToIdent prefix))
            _ -> Nothing
    case pkgPrefix of
        Just pkg -> do
            s <- get
            case Map.lookup pkg (esPkgInsts s) of
                Just inst -> do
                    let oldEnv = esEnv s
                        oldType = esTypeEnv s
                        oldStatic = esStaticEnv s
                        oldSubprog = esSubprogDefs s
                        oldObjTypes = esObjTypes s
                    modify' $ \s' ->
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = Map.union (piEnv inst) (esEnv s')
                                    , neTypeEnv = Map.union (piTypeEnv inst) (esTypeEnv s')
                                    , neStaticEnv = Map.union (piStaticEnv inst) (esStaticEnv s')
                                    , neSubprogDefs =
                                        Map.union (piSubprogDefs inst) (esSubprogDefs s')
                                    , neObjTypes = Map.union (piObjTypes inst) (esObjTypes s')
                                    }
                            )
                            s'
                        )
                    res <-
                        local (\e -> e{eePkgCtx = Just pkg}) action
                            `catchError` ( \err -> do
                                            modify' $ \s' ->
                                                ( overNameEnv
                                                    ( \ne ->
                                                        ne
                                                            { neEnv = oldEnv
                                                            , neTypeEnv = oldType
                                                            , neStaticEnv = oldStatic
                                                            , neSubprogDefs = oldSubprog
                                                            , neObjTypes = oldObjTypes
                                                            }
                                                    )
                                                    s'
                                                )
                                            throwError err
                                         )
                    modify' $ \s' ->
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = oldEnv
                                    , neTypeEnv = oldType
                                    , neStaticEnv = oldStatic
                                    , neSubprogDefs = oldSubprog
                                    , neObjTypes = oldObjTypes
                                    }
                            )
                            s'
                        )
                    return res
                Nothing -> action
        Nothing -> action

-- | Unwrap a chain of record field selections into the root name and
-- ordered field path: @a.b.c@ becomes @(a, ["b", "c"])@.
splitFieldChain :: AST.Name -> (AST.Name, [Ident])
splitFieldChain = go []
    where
        go acc n = case stripNameAnnot n of
            AST.NSelected p f -> go (f : acc) p
            other -> (other, acc)

-- | Resolve a sequence of nested record field names starting from @vtype@
-- to the cumulative flat slot offset and target field type.
resolveRecordFieldPath :: ST.VType -> [Ident] -> Maybe (Int, ST.VType)
resolveRecordFieldPath vt [] = Just (0, vt)
resolveRecordFieldPath (ST.VRecord fields _) (f : fs) = do
    (off, ft) <- recordFieldOffset fields f
    (restOff, leafT) <- resolveRecordFieldPath ft fs
    Just (off + restOff, leafT)
resolveRecordFieldPath _ _ = Nothing

-- | Check whether an assignment, read, or signal target refers to a flat
-- record in contiguous memory slots.
isFlatRecordTarget :: AST.Name -> Bool
isFlatRecordTarget (AST.NSimple _) = True
isFlatRecordTarget (AST.NSelected p _) = isFlatRecordTarget p
isFlatRecordTarget (AST.NAnnotated _ inner) = isFlatRecordTarget inner
isFlatRecordTarget (AST.NSignature inner _) = isFlatRecordTarget inner
isFlatRecordTarget _ = False

-- | Find the 0-based ordinal index of a record field (case-insensitive).
-- | Find the field index for a record field name (case-insensitive) was moved to 'Zeno.Elaboration.IR'.
-- | Flatten a static composite 'Value' matching 'typeSlotTypes' order for a record.
extractRecordLeafValues :: ST.VType -> Value -> [Value]
extractRecordLeafValues (ST.VRecord fields _) (VRecordVal m) =
    concat
        [ extractRecordLeafValues fType (IM.findWithDefault VNull fOrd m)
        | (fOrd, (_, fType)) <- zip [0 ..] fields
        ]
extractRecordLeafValues (ST.VRecord fields _) (VMirrorVal m) =
    concat
        [ extractRecordLeafValues fType (Map.findWithDefault VNull (T.toLower fName) m)
        | (fName, fType) <- fields
        ]
extractRecordLeafValues (ST.VRecord fields _) (VArray xs) =
    concat
        [ extractRecordLeafValues fType v
        | ((_, fType), v) <- zip fields (xs ++ repeat VNull)
        ]
extractRecordLeafValues vt@(ST.VRecord _ _) _ =
    replicate (typeSlotCount vt) VNull
extractRecordLeafValues vt val
    | Just (_, n, elemType) <- soaRecordArrayInfo vt =
        let elems = case val of
                VArray xs -> xs
                _ -> []
            padded = take n (elems ++ repeat VNull)
            cols = transpose (map (extractRecordLeafValues elemType) padded)
         in zipWith packLeafArrayVal (typeSlotTypes vt) cols
    | otherwise = [val]

-- | Pack a column of leaf values into the canonical 'Value' representation
-- expected for the given 1D leaf array type.
packLeafArrayVal :: ST.VType -> [Value] -> Value
packLeafArrayVal arrType vals
    | is1DBitVectorType arrType = toBitVector vals
    | is1DLogicVectorType arrType = toLogicVector vals
    | otherwise = VArray vals

-- | Pack flat contiguous memory slots into a dynamic VRecordVal.
packRecordIfFlat :: MonadElaborate m => ST.VType -> MemIndex -> m MemIndex
packRecordIfFlat vtype flatBase = do
    actualType <- derefTypeM vtype
    case actualType of
        ST.VRecord fields _ -> do
            recIdx <- allocMem
            emit (LoadConst (VRecordVal IM.empty) recIdx)
            forM_ (zip [0 ..] fields) $ \(fOrd, (fName, fType)) -> do
                case recordFieldOffset fields fName of
                    Just (fOff, _) -> do
                        actualFType <- derefTypeM fType
                        let fieldBase = slotOffset flatBase fOff
                        case actualFType of
                            ST.VRecord _ _ -> do
                                subRecIdx <- packRecordIfFlat fType fieldBase
                                emit (StoreRecordField recIdx fOrd subRecIdx)
                            _
                                | isJust (soaRecordArrayInfo actualFType) -> do
                                    subArrIdx <- packSoAIfArray actualFType fieldBase
                                    emit (StoreRecordField recIdx fOrd subArrIdx)
                                | otherwise -> emit (StoreRecordField recIdx fOrd fieldBase)
                    Nothing -> return ()
            return recIdx
        _ -> return flatBase

-- | Pack an SoA record array @[base .. base + M - 1]@ into a single boxed @VArray [VRecordVal ...]@.
packSoAIfArray :: MonadElaborate m => ST.VType -> MemIndex -> m MemIndex
packSoAIfArray vtype flatBase = do
    actualType <- derefTypeM vtype
    case soaRecordArrayInfo actualType of
        Nothing -> return flatBase
        Just (_, n, elemType) -> do
            let mSlots = typeSlotCount elemType
            zeroIdx <- emitConst (VInt 0)
            elemRecs <- forM [0 .. n - 1] $ \i -> do
                iIdx <- emitConst (VInt (fromIntegral i))
                elemFlat <- allocMemN mSlots
                forM_ [0 .. mSlots - 1] $ \k ->
                    emit
                        ( LoadArray
                            (slotOffset flatBase k)
                            iIdx
                            zeroIdx
                            False
                            (slotOffset elemFlat k)
                        )
                packRecordIfFlat elemType elemFlat
            arrIdx <- allocMem
            emit (ConstructArray elemRecs arrIdx)
            return arrIdx

-- | Unpack a dynamic record value into flat contiguous memory slots.
unpackRecordIfFlat :: MonadElaborate m => ST.VType -> MemIndex -> m MemIndex
unpackRecordIfFlat vtype recIdx = do
    actualType <- derefTypeM vtype
    case actualType of
        ST.VRecord fields _ -> do
            let slots = typeSlotCount actualType
            flatBase <- allocMemN slots
            forM_ (zip [0 ..] fields) $ \(fOrd, (fName, fType)) ->
                case recordFieldOffset fields fName of
                    Just (fOff, _) -> do
                        actualFType <- derefTypeM fType
                        case actualFType of
                            ST.VRecord _ _ ->
                                moveUnpacked
                                    flatBase
                                    recIdx
                                    fOrd
                                    fOff
                                    fType
                                    actualFType
                                    unpackRecordIfFlat
                            _
                                | isJust (soaRecordArrayInfo actualFType) ->
                                    moveUnpacked
                                        flatBase
                                        recIdx
                                        fOrd
                                        fOff
                                        fType
                                        actualFType
                                        (const $ unpackSoAIfArray actualFType)
                                | otherwise ->
                                    emit (LoadRecordField recIdx fOrd (slotOffset flatBase fOff))
                    Nothing -> return ()
            return flatBase
        _ -> return recIdx
    where
        moveUnpacked flatBase recIdx fOrd fOff fType actualFType unpackFn = do
            subIdx <- allocMem
            emit (LoadRecordField recIdx fOrd subIdx)
            subFlat <- unpackFn fType subIdx
            let subSlots = typeSlotCount actualFType
            forM_ [0 .. subSlots - 1] $ \i ->
                emit (Move (slotOffset subFlat i) (slotOffset flatBase (fOff + i)))

-- | Unpack a boxed @VArray [VRecordVal ...]@ into SoA leaf array slots @[base .. base + M - 1]@.
unpackSoAIfArray :: MonadElaborate m => ST.VType -> MemIndex -> m MemIndex
unpackSoAIfArray vtype arrIdx = do
    actualType <- derefTypeM vtype
    case soaRecordArrayInfo actualType of
        Nothing -> return arrIdx
        Just (_, n, elemType) -> do
            let mSlots = typeSlotCount elemType
            zeroIdx <- emitConst (VInt 0)
            elemFlats <- forM [0 .. n - 1] $ \i -> do
                iIdx <- emitConst (VInt (fromIntegral i))
                recIdx <- allocMem
                emit (LoadArray arrIdx iIdx zeroIdx False recIdx)
                unpackRecordIfFlat elemType recIdx
            destBase <- allocMemN mSlots
            forM_ [0 .. mSlots - 1] $ \k ->
                emit (ConstructArray [slotOffset ef k | ef <- elemFlats] (slotOffset destBase k))
            return destBase

getRootSignal :: MonadElaborate m => AST.Name -> m (Maybe MemIndex)
getRootSignal (AST.NAnnotated _ inner) = getRootSignal inner
getRootSignal (AST.NSimple name) = do
    s <- get
    case Map.lookup (T.toLower name) (esEnv s) of
        Just idx -> return (Just idx)
        Nothing -> return Nothing
getRootSignal (AST.NIndexed prefix _) = getRootSignal prefix
getRootSignal (AST.NSlice prefix _) = getRootSignal prefix
getRootSignal (AST.NSelected prefix _) = getRootSignal prefix
getRootSignal _ = return Nothing

elabIndexOffset :: MonadElaborate m => ST.VType -> MemIndex -> m MemIndex
elabIndexOffset (ST.VArray (ST.VIndexDiscrete rng : _) _ _) valIdx = do
    case rng of
        ST.VRangeTo eL _ -> do
            lIdx <- elabRExpr eL
            resIdx <- allocMem
            emit (BinOp OpSubInt valIdx lIdx resIdx)
            return resIdx
        ST.VRangeDownto eL _ -> do
            lIdx <- elabRExpr eL
            resIdx <- allocMem
            emit (BinOp OpSubInt lIdx valIdx resIdx)
            return resIdx
elabIndexOffset _ valIdx = return valIdx

-- Note: Type compatibility checking is now handled by Zeno.Semantic.TypeCompatibility.
-- The old Utils-local implementations of isCompatible, eqName, resolveBase, and
-- isCharType have been removed in favor of the unified versions in TypeCompatibility.hs.
-- Decl.hs and Analyzer.hs already import isCompatible from TypeCompatibility.

resolveExprValueType :: MonadElaborate m => Value -> m ST.VType
resolveExprValueType (VInt _) = return $ ST.VInteger Nothing Nothing
resolveExprValueType (VReal _) = return $ ST.VReal Nothing Nothing
resolveExprValueType (VBool _) = return $ ST.VEnum [ELId "false", ELId "true"] Nothing
resolveExprValueType (VEnum _) = return $ ST.VEnum [] Nothing
resolveExprValueType (VTime _) = return $ ST.VPhysical Nothing "" [] Nothing
resolveExprValueType (VLogicVector bs) = do
    let len = BS.length bs
    let rng =
            ST.VRangeDownto
                (RAST.untypedRExpr (RAST.RLit (LInt (fromIntegral len - 1) Nothing)))
                (RAST.untypedRExpr (RAST.RLit (LInt 0 Nothing)))
    return $
        ST.VArray
            [ST.VIndexDiscrete rng]
            (ST.VEnum [] (Just "std_ulogic"))
            (Just "std_ulogic_vector")
resolveExprValueType (VString s) = do
    let len = T.length s
    let rng =
            ST.VRangeTo
                (RAST.untypedRExpr (RAST.RLit (LInt 1 Nothing)))
                (RAST.untypedRExpr (RAST.RLit (LInt (fromIntegral len) Nothing)))
    return $ ST.VString (Just rng) Nothing
resolveExprValueType (VMirrorVal m) = do
    fields <-
        mapM
            ( \(k, v) -> do
                vt <- resolveExprValueType v
                return (k, vt)
            )
            (Map.toList m)
    return $ ST.VRecord fields Nothing
resolveExprValueType (VRecordVal m) = do
    fields <-
        mapM
            ( \(k, v) -> do
                vt <- resolveExprValueType v
                return (T.pack ("field_" ++ show k), vt)
            )
            (IM.toAscList m)
    return $ ST.VRecord fields Nothing
resolveExprValueType (VArray vals) = do
    let len = length vals
    res_v <- case vals of
        (v : _) -> speculate (resolveExprValueType v)
        [] -> return (Right (ST.VEnum [] (Just "character")))
    let vt = case res_v of
            Right t -> t
            Left _ -> ST.VInteger Nothing Nothing
    let rng =
            ST.VRangeTo
                (RAST.untypedRExpr (RAST.RLit (LInt 0 Nothing)))
                (RAST.untypedRExpr (RAST.RLit (LInt (fromIntegral len - 1) Nothing)))
    return $ ST.VArray [ST.VIndexDiscrete rng] vt Nothing
resolveExprValueType _ = return $ ST.VInteger Nothing Nothing

elabRange :: MonadElaborate m => Range -> m ST.VRange
elabRange (RangeTo e1 e2) = ST.VRangeTo <$> mkRExpr e1 <*> mkRExpr e2
elabRange (RangeDownto e1 e2) = ST.VRangeDownto <$> mkRExpr e1 <*> mkRExpr e2
elabRange (RangeAttr name) = case stripNameAnnot name of
    NAttr prefix attr mExpr -> do
        vtype' <- resolvePrefixType prefix
        vtypeDeref <- derefTypeM vtype'
        let derefAccess (ST.VAccess designated _) = derefTypeM designated >>= derefAccess
            derefAccess t = return t
        vtype <- derefAccess vtypeDeref
        let getArrayRange v mIdx = do
                n <- case mIdx of
                    Nothing -> return 0
                    Just e -> mkRExpr e >>= evalStaticRInt
                let mkBoundRng ctor =
                        ctor
                            (RAST.untypedRExpr (RAST.RName (NAttr prefix "left" mIdx)))
                            (RAST.untypedRExpr (RAST.RName (NAttr prefix "right" mIdx)))
                case v of
                    ST.VArray ranges _ _
                        | n >= 0
                        , Just r <- listToMaybe (drop (fromIntegral n) ranges) ->
                            case r of
                                ST.VIndexDiscrete rng -> return rng
                                ST.VIndexUnconstrained
                                    | is1DVectorType v -> return (mkBoundRng ST.VRangeDownto)
                                    | otherwise -> return (mkBoundRng ST.VRangeTo)
                                ST.VIndexUnconstrainedSubtype _
                                    | is1DVectorType v -> return (mkBoundRng ST.VRangeDownto)
                                    | otherwise -> return (mkBoundRng ST.VRangeTo)
                    ST.VString (Just rng) _ | n == 0 -> return rng
                    ST.VString Nothing _ | n == 0 -> do
                        mVal <- speculate (evalStaticRExpr (RAST.untypedRExpr (RAST.RName prefix)))
                        case mVal of
                            Right (VString text) ->
                                return $
                                    ST.VRangeTo
                                        (RAST.untypedRExpr (RAST.RLit (LInt 1 Nothing)))
                                        ( RAST.untypedRExpr
                                            ( RAST.RLit
                                                (LInt (fromIntegral (T.length text)) Nothing)
                                            )
                                        )
                            Right (VArray items) ->
                                return $
                                    ST.VRangeTo
                                        (RAST.untypedRExpr (RAST.RLit (LInt 1 Nothing)))
                                        ( RAST.untypedRExpr
                                            (RAST.RLit (LInt (fromIntegral (length items)) Nothing))
                                        )
                            _ -> return (mkBoundRng ST.VRangeTo)
                    _ -> throwError "Attribute 'range applied to non-array type or invalid index"
        case T.toLower attr of
            "range" -> getArrayRange vtype mExpr
            "reverse_range" -> do
                rng <- getArrayRange vtype mExpr
                case rng of
                    ST.VRangeTo a b -> return $ ST.VRangeDownto b a
                    ST.VRangeDownto a b -> return $ ST.VRangeTo b a
            _ -> throwError $ "Unsupported range attribute: " ++ T.unpack attr
    _ -> throwError "Unsupported range kind"

tryEvalStatic :: MonadElaborate m => RAST.RExpr -> ElabState -> m (Maybe Value, ElabState)
tryEvalStatic expr _ = do
    -- Use speculate to avoid state pollution
    res <- speculate (evalStaticRExpr expr)
    s <- get
    return (either (const Nothing) Just res, s)

resolveElabType :: MonadElaborate m => AST.Name -> m ST.VType
resolveElabType name =
    case stripNameAnnot (stripLibraryPrefix name) of
        AST.NSimple i | "type is" `T.isPrefixOf` i -> return ST.VUndefined
        AST.NAttr prefix attr Nothing
            | T.toLower attr == "subtype" ->
                lookupParentOrResolve (T.toLower (nameToIdent prefix)) prefix
        AST.NAttr prefix attr Nothing
            | T.toLower attr == "base" ->
                resolveElabType prefix >>= derefTypeM
        AST.NAttr prefix attr Nothing
            | T.toLower attr == "element" -> do
                pt <- resolveElabType prefix >>= derefTypeM
                case pt of
                    ST.VArray _ elTy _ -> derefTypeM elTy
                    ST.VString _ _ -> do
                        s <- get
                        return $
                            fromMaybe
                                (ST.VEnum [] (Just "character"))
                                (Map.lookup "character" (esTypeEnv s))
                    _ -> return ST.VUndefined
        AST.NAttr prefix attr Nothing
            | T.toLower attr == "designated_subtype" -> do
                pt <- resolveElabType prefix >>= derefTypeM
                case pt of
                    ST.VAccess targetTy _ -> derefTypeM targetTy
                    _ -> return ST.VUndefined
        AST.NAttr prefix attr Nothing
            | T.toLower attr == "index" -> do
                pt <- resolveElabType prefix >>= derefTypeM
                case pt of
                    ST.VArray _ _ _ -> return (ST.VInteger Nothing (Just "integer"))
                    _ -> return ST.VUndefined
        AST.NAttr prefix attr Nothing
            | T.toLower attr `elem` ["across", "through"] -> do
                s <- get
                let natKey = T.toLower (nameToIdent prefix)
                case Map.lookup natKey (esNatures s) of
                    Just natDesc -> do
                        let tyIdent =
                                if T.toLower attr == "across"
                                    then ndAcrossType natDesc
                                    else ndThroughType natDesc
                        resolveElabType (AST.NSimple tyIdent)
                    Nothing -> return (ST.VReal Nothing (Just "real"))
        AST.NSimple i ->
            lookupParentOrResolve (T.toLower i) name
        _ -> (\(_, vt, _) -> vt) <$> resolveNameInfo name
    where
        dropLast xs = reverse (drop 1 (reverse xs))
        lookupParentOrResolve lowerKey fallbackName = do
            env <- ask
            s <- get
            let parentFullName = dropLast (eePath env) ++ [lowerKey]
            case Map.lookup parentFullName (esGlobalEnv s) of
                Just (_, vt, _) -> return vt
                Nothing -> (\(_, vt, _) -> vt) <$> resolveNameInfo fallbackName

-- | Peel off standard library prefixes (work, std, ieee) from names to enable flat name lookup.
stripLibraryPrefix :: AST.Name -> AST.Name
stripLibraryPrefix (AST.NAnnotated ann n) = AST.NAnnotated ann (stripLibraryPrefix n)
stripLibraryPrefix (AST.NSelected prefix field) =
    case stripNameAnnotRec prefix of
        AST.NSimple i | T.toLower i `elem` ["work", "std", "ieee"] -> AST.NSimple field
        _ -> AST.NSelected (stripLibraryPrefix prefix) field
stripLibraryPrefix (AST.NIndexed n exprs) = AST.NIndexed (stripLibraryPrefix n) exprs
stripLibraryPrefix (AST.NSlice n rng) = AST.NSlice (stripLibraryPrefix n) rng
stripLibraryPrefix (AST.NAttr n attr expr) = AST.NAttr (stripLibraryPrefix n) attr expr
stripLibraryPrefix (AST.NSignature n sig) = AST.NSignature (stripLibraryPrefix n) sig
stripLibraryPrefix n = n

processToolDirective :: MonadElaborate m => AST.Ident -> Maybe T.Text -> m ()
processToolDirective dir mText = do
    let msg = maybe "" T.unpack mText
    case T.toLower dir of
        "note" -> emit (Zeno.Elaboration.IR.Report (Left (T.pack msg)) 0)
        "warning" -> emit (Zeno.Elaboration.IR.Report (Left (T.pack msg)) 1)
        "error" -> throwError $ "Tool directive error: " ++ msg
        _ -> return ()

extractString :: MonadElaborate m => Expr -> m String
extractString e = do
    res <- speculate (mkRExpr e >>= evalStaticRExpr)
    case res of
        Right (VString val) -> return (T.unpack val)
        Right (VArray items) -> do
            let chars =
                    map
                        ( \item -> case item of
                            VEnum c -> toEnum c
                            _ -> '?'
                        )
                        items
            return chars
        _ -> return ""

extractSeverity :: Expr -> Int
extractSeverity (EAnnotated _ e) = extractSeverity e
extractSeverity (EName name) = case T.toLower (nameToIdent name) of
    "note" -> 0
    "warning" -> 1
    "error" -> 2
    "failure" -> 3
    _ -> 0
extractSeverity _ = 0

extractRSeverity :: RAST.RExpr -> Int
extractRSeverity (RAST.RExpr _ _ (RAST.RLit (AST.LInt n _))) = fromIntegral n
extractRSeverity (RAST.RExpr _ _ (RAST.RName name)) = case T.toLower (nameToIdent name) of
    "note" -> 0
    "warning" -> 1
    "error" -> 2
    "failure" -> 3
    _ -> 0
extractRSeverity _ = 0

-- | Apply generic\/parameter associations over resolved expressions using an explicit outer environment.
applyGenericMapWithEnvR
    :: MonadElaborate m
    => Map.Map Ident MemIndex -> [Located InterfaceDecl] -> [RAST.RAssocElem] -> m ()
applyGenericMapWithEnvR outerEnv formals actuals = do
    formalList <- concat <$> mapM extractFormalInfo formals
    let formalTriples =
            map
                ( \f -> case f of
                    FormalObj n _ _ mD -> (n, ST.VUndefined, mD)
                    FormalType n -> (n, ST.VUndefined, Nothing)
                    FormalSubprog n _ -> (n, ST.VUndefined, Nothing)
                    FormalPkg n _ _ -> (n, ST.VUndefined, Nothing)
                )
                formalList

    mBound <- bindActualsR True formalTriples actuals
    case mBound of
        Nothing -> throwError "Internal Error: Could not bind generic actuals"
        Just boundExprs -> do
            mapM_
                ( \(info, re) -> case info of
                    FormalObj n et _ _ -> do
                        t <- case et of
                            Right vt -> return vt
                            Left subtype -> elabSubtypeInd subtype
                        elabParamWithEnv outerEnv n t re
                    FormalType n -> case RAST.rExprDesc re of
                        RAST.RName name -> do
                            vt <- resolveElabType name
                            modify' $ \s ->
                                setEsTypeEnv (Map.insert (T.toLower n) vt (esTypeEnv s)) s
                        _ -> throwError "Generic type actual must be a name"
                    FormalSubprog n fSpec -> case RAST.rExprDesc re of
                        RAST.RName name -> bindFormalSubprog n fSpec name
                        RAST.RLit (AST.LString op) ->
                            bindFormalSubprog n fSpec (AST.NSimple op)
                        _ -> throwError "Generic subprogram actual must be a name"
                      where
                        bindFormalSubprog formalName formalSpec actualSubName = do
                            let actualName = T.toLower $ nameToIdent actualSubName
                            let mPkg = case stripNameAnnotRec actualSubName of
                                    AST.NSelected prefix _ -> Just (T.toLower (nameToIdent prefix))
                                    _ -> Nothing
                            case mPkg of
                                Just pkg -> ensurePackageElaborated (AST.NSimple pkg)
                                Nothing -> return ()
                            s <- get
                            let defsMap = case mPkg of
                                    Just pkg -> case Map.lookup pkg (esPkgInsts s) of
                                        Just inst -> piSubprogDefs inst
                                        Nothing -> esSubprogDefs s
                                    Nothing -> esSubprogDefs s
                                baseDefs = Map.findWithDefault [] actualName defsMap
                            mSynth <- synthesizeBuiltinBinOpDef formalSpec actualName baseDefs
                            let finalDefs = baseDefs ++ maybe [] (: []) mSynth
                            unless (null finalDefs) $
                                modify' $ \s' ->
                                    setEsSubprogDefs
                                        (Map.insert (T.toLower formalName) finalDefs (esSubprogDefs s'))
                                        s'
                            unless (isJust mSynth) $
                                modify' $ \s' ->
                                    setEsSubprogEnv
                                        (Map.insert (T.toLower formalName) actualName (esSubprogEnv s'))
                                        s'
                        synthesizeBuiltinBinOpDef formalSpec opName existingDefs =
                            case (formalSpec, stringToBuiltinBinOp opName) of
                                (AST.FuncSpec _ _ _ pFormals _ retTypeInd, Just binOp) -> do
                                    let flattenFormals (AST.L _ (AST.IObjDecl _ ids (AST.IntfMode _ sub) mDef)) =
                                            return [(nm, sub, mDef) | nm <- ids]
                                        flattenFormals _ = return []
                                    params <- concat <$> mapM flattenFormals pFormals
                                    case params of
                                        [(n1, sub1, d1), (n2, sub2, d2)] -> do
                                            t1 <- elabSubtypeInd sub1
                                            t2 <- elabSubtypeInd sub2
                                            tRet <- elabSubtypeInd retTypeInd
                                            let hasMatch d =
                                                    [ft | (_, ft, _) <- rsdFormals d] == [t1, t2]
                                            if any hasMatch existingDefs
                                                then return Nothing
                                                else do
                                                    let sp = AST.SrcSpan (AST.SrcLoc 0 0) (AST.SrcLoc 0 0)
                                                        body =
                                                            [ AST.L
                                                                sp
                                                                ( RAST.RSeqStmt
                                                                    ( RAST.RReturnStmt
                                                                        Nothing
                                                                        ( Just
                                                                            ( RAST.untypedRExpr
                                                                                ( RAST.RBinary
                                                                                    binOp
                                                                                    (RAST.untypedRExpr (RAST.RName (AST.NSimple n1)))
                                                                                    (RAST.untypedRExpr (RAST.RName (AST.NSimple n2)))
                                                                                )
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            ]
                                                    return $
                                                        Just
                                                            ResolvedSubprogDef
                                                                { rsdSpec = formalSpec
                                                                , rsdFormals = [(n1, t1, d1), (n2, t2, d2)]
                                                                , rsdRetType = Just tRet
                                                                , rsdRDecls = []
                                                                , rsdRStmts = body
                                                                , rsdForeign = Nothing
                                                                , rsdPackage = Nothing
                                                                }
                                        _ -> return Nothing
                                _ -> return Nothing
                        stringToBuiltinBinOp op = case op of
                            "=" -> Just AST.EqOp
                            "/=" -> Just AST.Neq
                            "<" -> Just AST.Lt
                            "<=" -> Just AST.Le
                            ">" -> Just AST.Gt
                            ">=" -> Just AST.Ge
                            "?=" -> Just AST.MatchEq
                            "?/=" -> Just AST.MatchNeq
                            "?<" -> Just AST.MatchLt
                            "?<=" -> Just AST.MatchLe
                            "?>" -> Just AST.MatchGt
                            "?>=" -> Just AST.MatchGe
                            "+" -> Just AST.Add
                            "-" -> Just AST.Sub
                            "*" -> Just AST.Mul
                            "/" -> Just AST.Div
                            "mod" -> Just AST.Mod
                            "rem" -> Just AST.Rem
                            "**" -> Just AST.Pow
                            "&" -> Just AST.Concat
                            "and" -> Just AST.And
                            "or" -> Just AST.Or
                            "nand" -> Just AST.Nand
                            "nor" -> Just AST.Nor
                            "xor" -> Just AST.Xor
                            "xnor" -> Just AST.Xnor
                            _ -> Nothing
                    FormalPkg n pkgName _ -> case RAST.rExprDesc re of
                        RAST.RName name -> do
                            s <- get
                            case Map.lookup (T.toLower $ nameToIdent name) (esPkgInsts s) of
                                Just inst -> modify' $ \s' ->
                                    ( setEsPkgInsts
                                        (Map.insert (T.toLower n) inst (esPkgInsts s'))
                                        s'
                                    )
                                Nothing ->
                                    throwError $
                                        "Package instance not found for formal mapping: "
                                            ++ T.unpack (nameToIdent name)
                        RAST.RBox -> return ()
                        _ -> do
                            inst <- elabPkgInstance (nameToIdent pkgName) [] -- Simplified default inst
                            modify' $ \s ->
                                setEsPkgInsts (Map.insert (T.toLower n) inst (esPkgInsts s)) s
                )
                (zip formalList boundExprs)

applyGenericMapWithEnv
    :: MonadElaborate m => Map.Map Ident MemIndex -> [Located InterfaceDecl] -> [AssocElem] -> m ()
applyGenericMapWithEnv outerEnv formals actuals =
    mapM mkRAssoc actuals >>= applyGenericMapWithEnvR outerEnv formals

-- | Apply generic\/parameter associations over resolved expressions.
applyGenericMapR :: MonadElaborate m => [Located InterfaceDecl] -> [RAST.RAssocElem] -> m ()
applyGenericMapR formals actuals = do
    s <- get
    applyGenericMapWithEnvR (esEnv s) formals actuals

applyGenericMap :: MonadElaborate m => [Located InterfaceDecl] -> [AssocElem] -> m ()
applyGenericMap formals actuals = do
    s <- get
    applyGenericMapWithEnv (esEnv s) formals actuals

-- | Whether an array element type is VHDL 'character', i.e. whether the array
-- is a (unconstrained) string type. Used by 'constrainType' to distinguish a
-- genuine string formal from other array types such as std_ulogic_vector so
-- that a string-literal actual cannot coerce a non-string array formal into a
-- string.
isStringElemType :: ST.VType -> Bool
isStringElemType (ST.VEnum _ mName) = case mName of
    Just n -> T.toLower n == "character"
    Nothing -> False
isStringElemType _ = False

isStaticIndex :: ST.VIndexConstraint -> Bool
isStaticIndex (ST.VIndexDiscrete (ST.VRangeTo e1 e2)) = isStaticRExpr e1 && isStaticRExpr e2
isStaticIndex (ST.VIndexDiscrete (ST.VRangeDownto e1 e2)) = isStaticRExpr e1 && isStaticRExpr e2
isStaticIndex _ = False

isStaticExpr :: Expr -> Bool
isStaticExpr (ELit _) = True
isStaticExpr (EBinary _ a b) = isStaticExpr a && isStaticExpr b
isStaticExpr (EUnary _ a) = isStaticExpr a
isStaticExpr (EAnnotated _ e) = isStaticExpr e
isStaticExpr _ = False

-- | Check whether a resolved expression is composed purely of literals and unary\/binary ops.
isStaticRExpr :: RAST.RExpr -> Bool
isStaticRExpr (RAST.RExpr _ _ desc) = case desc of
    RAST.RLit _ -> True
    RAST.RBinary _ a b -> isStaticRExpr a && isStaticRExpr b
    RAST.RUnary _ a -> isStaticRExpr a
    _ -> False

-- | Constrains VHDL-AMS value types.
constrainType :: ST.VType -> ST.VType -> ST.VType
constrainType (ST.VArray declConstrs et name) (ST.VArray actConstrs _ _) =
    let isUnconstrained ST.VIndexUnconstrained = True
        isUnconstrained (ST.VIndexUnconstrainedSubtype _) = True
        isUnconstrained _ = False
     in if any isUnconstrained declConstrs && all isStaticIndex actConstrs
            then ST.VArray actConstrs et name
            else ST.VArray declConstrs et name
constrainType (ST.VArray _ et name) (ST.VString (Just rng) _)
    | isStringElemType et = ST.VString (Just rng) name
constrainType (ST.VArray _ et name) (ST.VString Nothing _)
    | isStringElemType et = ST.VString Nothing name
constrainType (ST.VString _ name) (ST.VString rng _) =
    ST.VString rng name
constrainType declaredType _ = declaredType

simplifyRange :: MonadElaborate m => ST.VRange -> m ST.VRange
simplifyRange rng = case rng of
    ST.VRangeTo e1 e2 -> do
        m1 <- speculate (evalStaticRInt e1)
        m2 <- speculate (evalStaticRInt e2)
        let e1' = case m1 of
                Right i -> RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral i) Nothing))
                Left _ -> e1
            e2' = case m2 of
                Right i -> RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral i) Nothing))
                Left _ -> e2
        return (ST.VRangeTo e1' e2')
    ST.VRangeDownto e1 e2 -> do
        m1 <- speculate (evalStaticRInt e1)
        m2 <- speculate (evalStaticRInt e2)
        let e1' = case m1 of
                Right i -> RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral i) Nothing))
                Left _ -> e1
            e2' = case m2 of
                Right i -> RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral i) Nothing))
                Left _ -> e2
        return (ST.VRangeDownto e1' e2')

-- | Evaluate static integer expressions in a range to integer literals while
-- preserving non-integer (e.g. enumeration) bounds untouched.
simplifyIntRange :: MonadElaborate m => ST.VRange -> m ST.VRange
simplifyIntRange rng = case rng of
    ST.VRangeTo e1 e2 ->
        ST.VRangeTo <$> simplifyIntExpr e1 <*> simplifyIntExpr e2
    ST.VRangeDownto e1 e2 ->
        ST.VRangeDownto <$> simplifyIntExpr e1 <*> simplifyIntExpr e2
    where
        simplifyIntExpr e = do
            res <- speculate (evalStaticRExpr' Nothing e)
            return $ case res of
                Right (VInt i) -> RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral i) Nothing))
                _ -> e

elabParamWithEnv
    :: MonadElaborate m => Map.Map Ident MemIndex -> Ident -> ST.VType -> RAST.RExpr -> m ()
elabParamWithEnv outerEnv fName fType act = do
    s <- get

    -- Resolve the actual type of the expression
    res_actType <- withExpectedType (Just fType) (speculate (resolveExprType act))
    let effectiveType = either (const fType) (constrainType fType) res_actType

    -- 1. Try evaluating as static first (mandatory for generics)
    (val, s') <- tryEvalStatic act s
    case val of
        Just v ->
            let lowerName = T.toLower fName
             in put
                    ( overNameEnv
                        ( \ne ->
                            ne
                                { neEnv = Map.delete lowerName (esEnv s')
                                , neStaticEnv = Map.insert lowerName v (esStaticEnv s')
                                , neObjTypes =
                                    Map.insert lowerName effectiveType (esObjTypes s')
                                }
                        )
                        s'
                    )
        Nothing -> case RAST.rExprDesc act of
            RAST.RName (NSimple n)
                | Just srcIdx <- Map.lookup (T.toLower n) outerEnv -> do
                    destIdx <- declareSignal fName effectiveType AST.ObjVariable
                    emitParamCopy effectiveType srcIdx destIdx
            _ -> do
                let oldEnv = esEnv s
                    oldExp = esExpectedType s
                modify' $ \s'' -> setEsExpectedType (Just fType) (setEsEnv outerEnv s'')
                srcIdx <- elabRExpr act
                modify' $ \s'' -> setEsExpectedType oldExp (setEsEnv oldEnv s'')
                destIdx <- declareSignal fName effectiveType AST.ObjVariable
                emitParamCopy effectiveType srcIdx destIdx
  where
    emitParamCopy vt srcIdx destIdx = do
        slots <- typeSlotCount <$> derefTypeM vt
        if slots == 1
            then emit (Zeno.Elaboration.IR.Move srcIdx destIdx)
            else emit (Zeno.Elaboration.IR.CopyMem srcIdx destIdx slots)

-- | Helper to safely attempt static evaluation without crashing the main elaboration loop
elabParam :: MonadElaborate m => Ident -> ST.VType -> RAST.RExpr -> m ()
elabParam fName fType act = do
    s <- get
    elabParamWithEnv (esEnv s) fName fType act

extractFormalInfo :: MonadElaborate m => Located InterfaceDecl -> m [FormalKind]
extractFormalInfo (L _ (IObjDecl _ idents mode mExpr)) = case mode of
    AST.IntfMode m subtype ->
        return $ map (\i -> FormalObj i (Left subtype) m mExpr) idents
    AST.IntfNature (AST.SubnatureInd subnatureName _) ->
        return $
            map
                ( \i ->
                    FormalObj
                        i
                        (Right (ST.VTerminal (Just (nameToIdent subnatureName))))
                        Nothing
                        mExpr
                )
                idents
    AST.IntfView viewName ->
        return $
            map
                ( \i ->
                    FormalObj i (Right (ST.VInterface (Just (nameToIdent viewName)))) Nothing mExpr
                )
                idents
extractFormalInfo (L _ (ITypeDecl ident _)) = return [FormalType ident]
extractFormalInfo (L _ (ISubprogDecl spec _)) = return [FormalSubprog (specName spec) spec]
extractFormalInfo (L _ (IPkgDecl ident pkgName actuals)) = return [FormalPkg ident pkgName actuals]

specName :: SubprogSpec -> Ident
specName (AST.ProcSpec n _ _) = designatorToIdent n
specName (AST.FuncSpec _ n _ _ _ _) = designatorToIdent n

extractTime :: Expr -> Time
extractTime (EAnnotated _ e) = extractTime e
extractTime (ELit (LPhysical v name)) = round (v * physUnitScale name)
extractTime _ = 0

-- | Extract a physical time literal directly from a resolved 'RAST.RExpr'.
extractTimeR :: RAST.RExpr -> Time
extractTimeR (RAST.RExpr _ _ (RAST.RLit (LPhysical v name))) = round (v * physUnitScale name)
extractTimeR _ = 0

physUnitScale :: Name -> Double
physUnitScale name = case T.toLower (nameToIdent name) of
    "fs" -> 1.0
    "ps" -> 1000.0
    "ns" -> 1000000.0
    "us" -> 1000000000.0
    "ms" -> 1000000000000.0
    "sec" -> 1000000000000000.0
    "min" -> 60000000000000000.0
    "hr" -> 3600000000000000000.0
    _ -> 1.0

extractTimeMR :: MonadElaborate m => RAST.RExpr -> m Time
extractTimeMR e = toTime <$> speculate (evalStaticRExpr e)
    where
        toTime = \case
            Right (VTime t) -> t
            Right (VInt i) -> fromIntegral i
            Right (VReal r) -> round r
            _ -> extractTimeR e

matchChoice :: MonadElaborate m => Value -> Choice -> m Bool
matchChoice _ ChoiceOthers = return True
matchChoice val (ChoiceExpr expr) = do
    mExp <- gets esExpectedType
    re <- mkRExpr expr
    (val ==) <$> evalStaticRExpr' mExp re
matchChoice val (ChoiceDiscrete (DiscreteRange (RangeTo e1 e2))) =
    checkRange <$> (mkRExpr e1 >>= evalStaticRInt) <*> (mkRExpr e2 >>= evalStaticRInt)
    where
        checkRange v1 v2 = case val of
            VInt i -> fromIntegral i >= v1 && fromIntegral i <= v2
            _ -> False
matchChoice val (ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2))) =
    checkRange <$> (mkRExpr e1 >>= evalStaticRInt) <*> (mkRExpr e2 >>= evalStaticRInt)
    where
        checkRange v1 v2 = case val of
            VInt i -> fromIntegral i <= v1 && fromIntegral i >= v2
            _ -> False
matchChoice _ _ = return False

isBitType :: ST.VType -> Bool
isBitType (ST.VEnum [AST.ELChar '0', AST.ELChar '1'] _) = True
isBitType (ST.VArray _ elemType _) = isBitType elemType
isBitType _ = False

is1DVectorType :: ST.VType -> Bool
is1DVectorType t = is1DBitVectorType t || is1DLogicVectorType t

is1DBitVectorType :: ST.VType -> Bool
is1DBitVectorType (ST.VArray [_] (ST.VEnum literals mRes) _) = nameOk || litsOk
    where
        nameOk = maybe False (\n -> T.toLower (snd (T.breakOnEnd "." n)) == "bit") mRes
        litsOk = literals == [AST.ELChar '0', AST.ELChar '1']
is1DBitVectorType _ = False

is1DLogicVectorType :: ST.VType -> Bool
is1DLogicVectorType (ST.VArray [_] (ST.VEnum literals mRes) _) = nameOk || litsOk
    where
        nameOk =
            maybe
                False
                ( \n ->
                    T.toLower (snd (T.breakOnEnd "." n))
                        `elem` ["std_logic", "std_ulogic", "resolved"]
                )
                mRes
        litsOk = case literals of
            [AST.ELChar 'U', AST.ELChar 'X', AST.ELChar '0', AST.ELChar '1', AST.ELChar 'Z', AST.ELChar 'W', AST.ELChar 'L', AST.ELChar 'H', AST.ELChar '-'] ->
                True
            [AST.ELChar 'u', AST.ELChar 'x', AST.ELChar '0', AST.ELChar '1', AST.ELChar 'z', AST.ELChar 'w', AST.ELChar 'l', AST.ELChar 'h', AST.ELChar '-'] ->
                True
            _ -> False
is1DLogicVectorType _ = False

getResolution :: ElabState -> ST.VType -> Maybe Ident
getResolution s t =
    let getRes r =
            let lr = T.toLower r
             in if lr `elem` ["resolved", "resolved_bit"]
                    then Just r
                    else
                        if lr == "std_logic" || lr == "std_logic_vector"
                            then Just "resolved"
                            else
                                if Map.member lr (esSubprogDefs s)
                                    && not (Map.member lr (esTypeEnv s))
                                    then Just r
                                    else Nothing
     in case t of
            ST.VEnum _ (Just r) -> getRes r
            ST.VArray _ _ (Just r) -> getRes r
            ST.VInteger _ (Just r) -> getRes r
            ST.VReal _ (Just r) -> getRes r
            ST.VPhysical _ _ _ (Just r) -> getRes r
            ST.VRecord _ (Just r) -> getRes r
            ST.VString _ (Just r) -> getRes r
            _ -> Nothing

getResolutionM :: MonadElaborate m => ST.VType -> m (Maybe Ident)
getResolutionM t = do
    s <- get
    return (getResolution s t)

derefTypeM :: MonadElaborate m => ST.VType -> m ST.VType
derefTypeM (ST.VIncomplete name) = do
    s <- get
    case Map.lookup (T.toLower name) (esTypeEnv s) of
        Just t -> derefTypeM t
        Nothing -> return (ST.VIncomplete name)
derefTypeM (ST.VAccess (ST.VIncomplete name) r) = do
    s <- get
    case Map.lookup (T.toLower name) (esTypeEnv s) of
        Just t -> return (ST.VAccess t r)
        Nothing -> return (ST.VAccess (ST.VIncomplete name) r)
derefTypeM (ST.VAccess t r) = return (ST.VAccess t r)
derefTypeM t = return t

resolveInstanceKey :: MonadElaborate m => AST.Name -> m (Maybe InstanceKey)
resolveInstanceKey name = go (stripNameAnnot name)
    where
        go (AST.NSimple i) = do
            s <- get
            case Map.lookup (T.toLower i) (esEnv s) of
                Just idx -> return $ Just (InstIdx idx)
                Nothing -> return Nothing
        go (AST.NSelected prefix field) = do
            mKey <- go prefix
            return $ fmap (\k -> InstField k (T.toLower field)) mKey
        go (AST.NIndexed prefix exprs) = do
            mKey <- go prefix
            case mKey of
                Nothing -> return Nothing
                Just k -> do
                    res <- speculate (mapM (mkRExpr >=> evalStaticRInt) exprs)
                    case res of
                        Right idxs ->
                            return $
                                Just (foldl' (\acc idx -> InstIndex acc (fromIntegral idx)) k idxs)
                        Left _ -> return Nothing
        go (AST.NAnnotated _ inner) = go inner
        go _ = return Nothing

isRangeRecordType :: [(T.Text, ST.VType)] -> Bool
isRangeRecordType fields =
    let fieldNames = map (T.toLower . fst) fields
     in "direction" `elem` fieldNames && "left" `elem` fieldNames && "right" `elem` fieldNames

elabRangeRecordAsRange :: MonadElaborate m => AST.Name -> m ST.VRange
elabRangeRecordAsRange name = do
    dirVal <- evalStaticRExpr (RAST.untypedRExpr (RAST.RName (AST.NSelected name "direction")))
    dir <- case dirVal of
        VEnum d -> return d
        VInt d -> return d
        _ -> throwError $ "Invalid direction value for range record: " ++ show dirVal
    let leftExpr = RAST.untypedRExpr (RAST.RName (AST.NSelected name "left"))
        rightExpr = RAST.untypedRExpr (RAST.RName (AST.NSelected name "right"))
    if dir == 0
        then return $ ST.VRangeTo leftExpr rightExpr
        else return $ ST.VRangeDownto leftExpr rightExpr

resolveAliasTarget :: MonadElaborate m => AST.Name -> m AST.Name
resolveAliasTarget (AST.NSimple ident) = do
    s <- get
    case Map.lookup (T.toLower ident) (esAliases s) of
        Just target -> resolveAliasTarget target
        Nothing -> return (AST.NSimple ident)
resolveAliasTarget (AST.NAnnotated val inner) = do
    expandedInner <- resolveAliasTarget inner
    return (AST.NAnnotated val expandedInner)
resolveAliasTarget n = return n

-- | When indexing an access type whose designated array has an unconstrained
-- range, normalize @idxIdx@ to a 0-based ascending offset using the runtime
-- bounds attached to @ptrIdx@ via 'SetGCBounds'. Returns
-- @(effIdx, effBase, effIsDownto)@ for 'LoadArray' / 'StoreArray'.
normalizeAccessIndex
    :: MonadElaborate m
    => ST.VType
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> m (MemIndex, MemIndex, Bool)
normalizeAccessIndex (ST.VAccess inner _) ptrIdx idxIdx baseValIdx isDownto = do
    actualInner <- derefTypeM inner
    case actualInner of
        ST.VArray (ST.VIndexDiscrete _ : _) _ _ ->
            pure (idxIdx, baseValIdx, isDownto)
        ST.VArray _ _ _ -> do
            lowIdx <- allocMem
            isAscIdx <- allocMem
            effIdx <- allocMem
            zeroIdx <- allocMem
            emit (LoadArrayAttr ptrIdx AttrLow isDownto lowIdx)
            emit (BinOp OpEq baseValIdx lowIdx isAscIdx)
            emit (JumpIf isAscIdx 3)
            emit (BinOp OpSub baseValIdx idxIdx effIdx)
            emit (Jump 2)
            emit (BinOp OpSub idxIdx baseValIdx effIdx)
            emit (LoadConst (VInt 0) zeroIdx)
            pure (effIdx, zeroIdx, False)
        _ -> pure (idxIdx, baseValIdx, isDownto)
normalizeAccessIndex _ _ idxIdx baseValIdx isDownto =
    pure (idxIdx, baseValIdx, isDownto)

-- | Emit a slice operation against an array whose runtime direction is only
-- known from GC heap bounds metadata when @baseType@ is an unconstrained
-- 'ST.VAccess'. Falls back to a single direct emit for statically known
-- bounds/directions.
emitWithAccessDirection
    :: MonadElaborate m
    => ST.VType
    -> MemIndex
    -> MemIndex
    -> Bool
    -> (Bool -> m ())
    -> m ()
emitWithAccessDirection (ST.VAccess inner _) ptrIdx baseValIdx defaultDownto emitSlice = do
    actualInner <- derefTypeM inner
    case actualInner of
        ST.VArray (ST.VIndexDiscrete _ : _) _ _ -> emitSlice defaultDownto
        ST.VArray _ _ _ -> do
            lowIdx <- allocMem
            isAscIdx <- allocMem
            emit (LoadArrayAttr ptrIdx AttrLow defaultDownto lowIdx)
            emit (BinOp OpEq baseValIdx lowIdx isAscIdx)
            (_, descInsts) <- gatherInstrs (emitSlice True)
            (_, ascInsts) <- gatherInstrs (emitSlice False)
            emit (JumpIf isAscIdx (length descInsts + 2))
            mapM_ emit descInsts
            emit (Jump (length ascInsts + 1))
            mapM_ emit ascInsts
        _ -> emitSlice defaultDownto
emitWithAccessDirection _ _ _ defaultDownto emitSlice =
    emitSlice defaultDownto

isComplexName :: AST.Name -> Bool
isComplexName (AST.NSlice _ _) = True
isComplexName (AST.NIndexed _ _) = True
isComplexName (AST.NSelected _ _) = True
isComplexName (AST.NAnnotated _ inner) = isComplexName inner
isComplexName _ = False

-- | Whether no alias declarations have been elaborated into 'esAliases'.
-- Alias expansion ('expandNameAliases', 'expandExprAliases', ...) only ever
-- substitutes names found in 'esAliases' (see 'resolveAliasTarget'), so when
-- that map is empty the expansion is the identity function. The expanders are
-- invoked on every expression/statement during elaboration, and rebuilding the
-- full AST on each call is the dominant source of allocation on large,
-- alias-free designs (e.g. NeoRV32); short-circuiting them is a major win.
noAliasesDeclared :: MonadElaborate m => m Bool
noAliasesDeclared = gets (Map.null . esAliases)

expandNameAliases :: MonadElaborate m => AST.Name -> m AST.Name
expandNameAliases name = do
    noAliases <- noAliasesDeclared
    if noAliases then return name else expandNameAliasesGo name

expandNameAliasesGo :: MonadElaborate m => AST.Name -> m AST.Name
expandNameAliasesGo (AST.NSimple ident) = do
    target <- resolveAliasTarget (AST.NSimple ident)
    if isComplexName target
        then expandNameAliasesGo target
        else return (AST.NSimple ident)
expandNameAliasesGo (AST.NIndexed prefix exprs) =
    AST.NIndexed <$> expandNameAliasesGo prefix <*> mapM expandExprAliases exprs
expandNameAliasesGo (AST.NSlice prefix rng) =
    AST.NSlice <$> expandNameAliasesGo prefix <*> expandRangeAliases rng
expandNameAliasesGo (AST.NSelected prefix field) =
    (`AST.NSelected` field) <$> expandNameAliasesGo prefix
expandNameAliasesGo (AST.NAttr prefix attr mExpr) =
    AST.NAttr <$> expandNameAliasesGo prefix <*> pure attr <*> mapM expandExprAliases mExpr
expandNameAliasesGo (AST.NAnnotated val inner) =
    AST.NAnnotated val <$> expandNameAliasesGo inner
expandNameAliasesGo n = return n

expandDiscreteRangeAliases :: MonadElaborate m => AST.DiscreteRange -> m AST.DiscreteRange
expandDiscreteRangeAliases (AST.DiscreteRange rng) = AST.DiscreteRange <$> expandRangeAliases rng
expandDiscreteRangeAliases (AST.DiscreteSubtype subtype) = return (AST.DiscreteSubtype subtype)

expandRangeAliases :: MonadElaborate m => AST.Range -> m AST.Range
expandRangeAliases (AST.RangeTo left right) =
    AST.RangeTo <$> expandExprAliases left <*> expandExprAliases right
expandRangeAliases (AST.RangeDownto left right) =
    AST.RangeDownto <$> expandExprAliases left <*> expandExprAliases right
expandRangeAliases (AST.RangeAttr attr) = AST.RangeAttr <$> expandNameAliases attr

expandExprAliases :: MonadElaborate m => AST.Expr -> m AST.Expr
expandExprAliases expr = do
    noAliases <- noAliasesDeclared
    if noAliases then return expr else expandExprAliasesGo expr

-- | Expand alias names across a resolved 'RAST.RExpr', short-circuiting when
-- no alias declarations are in scope.
expandRExprAliases :: MonadElaborate m => RAST.RExpr -> m RAST.RExpr
expandRExprAliases expr = do
    noAliases <- noAliasesDeclared
    if noAliases then return expr else expandRExprAliasesGo expr

-- | Recursive worker for 'expandRExprAliases'.
expandRExprAliasesGo :: MonadElaborate m => RAST.RExpr -> m RAST.RExpr
expandRExprAliasesGo (RAST.RExpr ty bind desc) =
    RAST.RExpr ty bind <$> case desc of
        RAST.RName name -> RAST.RName <$> expandNameAliases name
        RAST.RFuncCall name gs ps ->
            RAST.RFuncCall
                <$> expandNameAliases name
                <*> mapM expandRAssocAliases gs
                <*> mapM expandRAssocAliases ps
        RAST.RBinary op left right ->
            RAST.RBinary op <$> expandRExprAliasesGo left <*> expandRExprAliasesGo right
        RAST.RUnary op inner -> RAST.RUnary op <$> expandRExprAliasesGo inner
        RAST.RCond parts ->
            RAST.RCond
                <$> mapM
                    ( \(RAST.RCondExprPart v mc) ->
                        RAST.RCondExprPart
                            <$> expandRExprAliasesGo v
                            <*> mapM expandRExprAliasesGo mc
                    )
                    parts
        RAST.RQual name expr -> RAST.RQual name <$> expandRExprAliasesGo expr
        RAST.RAggregate elems ->
            RAST.RAggregate
                <$> mapM
                    ( \(RAST.RElemAssoc mcs e) ->
                        RAST.RElemAssoc
                            <$> mapM (mapM expandChoiceAliases) mcs
                            <*> expandRExprAliasesGo e
                    )
                    elems
        RAST.RAlloc expr -> RAST.RAlloc <$> expandRExprAliasesGo expr
        other -> return other
    where
        expandChoiceAliases (AST.ChoiceExpr e) = AST.ChoiceExpr <$> expandExprAliases e
        expandChoiceAliases (AST.ChoiceDiscrete rng) =
            AST.ChoiceDiscrete <$> expandDiscreteRangeAliases rng
        expandChoiceAliases c = return c

-- | Expand alias names across a resolved 'RAST.RAssocElem'.
expandRAssocAliases :: MonadElaborate m => RAST.RAssocElem -> m RAST.RAssocElem
expandRAssocAliases (RAST.RAssocElem mFormal expr) =
    RAST.RAssocElem mFormal <$> expandRExprAliasesGo expr

expandExprAliasesGo :: MonadElaborate m => AST.Expr -> m AST.Expr
expandExprAliasesGo (AST.EName name) = AST.EName <$> expandNameAliases name
expandExprAliasesGo (AST.EAnnotated id' inner) = AST.EAnnotated id' <$> expandExprAliasesGo inner
expandExprAliasesGo (AST.EFuncCall name gs ps) =
    AST.EFuncCall
        <$> expandNameAliases name
        <*> mapM expandAssoc gs
        <*> mapM expandAssoc ps
    where
        expandAssoc (AST.AssocElem mFormal expr) =
            AST.AssocElem mFormal <$> expandExprAliasesGo expr
expandExprAliasesGo (AST.EBinary op left right) =
    AST.EBinary op <$> expandExprAliasesGo left <*> expandExprAliasesGo right
expandExprAliasesGo (AST.EUnary op inner) = AST.EUnary op <$> expandExprAliasesGo inner
expandExprAliasesGo (AST.ECond parts) = AST.ECond <$> mapM expandCondPart parts
    where
        expandCondPart (AST.CondExprPart expr cond) =
            AST.CondExprPart <$> expandExprAliasesGo expr <*> mapM expandExprAliasesGo cond
expandExprAliasesGo (AST.EQual name expr) = AST.EQual name <$> expandExprAliasesGo expr
expandExprAliasesGo (AST.EAggregate elems) = AST.EAggregate <$> mapM expandElementAssociation elems
expandExprAliasesGo (AST.EAlloc expr) = AST.EAlloc <$> expandExprAliasesGo expr
expandExprAliasesGo e = return e

expandElementAssociation :: MonadElaborate m => AST.ElementAssociation -> m AST.ElementAssociation
expandElementAssociation (AST.ElemAssoc mChoices expr) =
    AST.ElemAssoc <$> mapM (mapM expandChoice) mChoices <*> expandExprAliases expr
    where
        expandChoice (AST.ChoiceExpr e) = AST.ChoiceExpr <$> expandExprAliases e
        expandChoice (AST.ChoiceDiscrete rng) =
            AST.ChoiceDiscrete <$> expandDiscreteRangeAliases rng
        expandChoice c = return c

expandWaveformElement :: MonadElaborate m => AST.WaveformElement -> m AST.WaveformElement
expandWaveformElement (AST.WFElem valExpr mTime) =
    AST.WFElem <$> expandExprAliases valExpr <*> mapM expandExprAliases mTime
expandWaveformElement AST.WFElemUnaffected = return AST.WFElemUnaffected

expandSeqStmtAliases :: MonadElaborate m => AST.SeqStmt -> m AST.SeqStmt
expandSeqStmtAliases stmt = do
    noAliases <- noAliasesDeclared
    if noAliases then return stmt else expandSeqStmtAliasesGo stmt

expandSeqStmtAliasesGo :: MonadElaborate m => AST.SeqStmt -> m AST.SeqStmt
expandSeqStmtAliasesGo (AST.VarAssign lbl target valExpr) =
    AST.VarAssign lbl <$> expandExprAliases target <*> expandExprAliases valExpr
expandSeqStmtAliasesGo (AST.SigAssign lbl target mDelay waveforms) =
    AST.SigAssign lbl
        <$> expandExprAliases target
        <*> pure mDelay
        <*> mapM expandWaveformElement waveforms
expandSeqStmtAliasesGo (AST.IfStmt lbl matching cond thenBranch elseIfs mElse) =
    AST.IfStmt lbl matching
        <$> expandExprAliases cond
        <*> mapM elabLocSeqStmt thenBranch
        <*> mapM expandElseIf elseIfs
        <*> mapM (mapM elabLocSeqStmt) mElse
    where
        expandElseIf (c, branch) = (,) <$> expandExprAliases c <*> mapM elabLocSeqStmt branch
        elabLocSeqStmt (L loc s) = L loc <$> expandSeqStmtAliasesGo s
expandSeqStmtAliasesGo (AST.CaseStmt lbl matching expr alternatives) =
    AST.CaseStmt lbl matching
        <$> expandExprAliases expr
        <*> mapM expandAlt alternatives
    where
        expandAlt (AST.CaseAlternative choices branch) =
            AST.CaseAlternative <$> mapM expandChoice choices <*> mapM elabLocSeqStmt branch
        expandChoice (AST.ChoiceExpr expr) = AST.ChoiceExpr <$> expandExprAliases expr
        expandChoice (AST.ChoiceDiscrete rng) =
            AST.ChoiceDiscrete <$> expandDiscreteRangeAliases rng
        expandChoice c = return c
        elabLocSeqStmt (L loc s) = L loc <$> expandSeqStmtAliasesGo s
expandSeqStmtAliasesGo (AST.LoopStmt lbl mScheme seqStmts) =
    AST.LoopStmt lbl
        <$> mapM expandIterationScheme mScheme
        <*> mapM elabLocSeqStmt seqStmts
    where
        expandIterationScheme (AST.ForLoop loopVar rng) =
            AST.ForLoop loopVar <$> expandDiscreteRangeAliases rng
        expandIterationScheme (AST.WhileLoop cond) = AST.WhileLoop <$> expandExprAliases cond
        elabLocSeqStmt (L loc s) = L loc <$> expandSeqStmtAliasesGo s
expandSeqStmtAliasesGo (AST.ReturnStmt lbl mExpr) =
    AST.ReturnStmt lbl <$> mapM expandExprAliases mExpr
expandSeqStmtAliasesGo (AST.AssertStmt lbl cond mReport mSeverity) =
    AST.AssertStmt lbl
        <$> expandExprAliases cond
        <*> mapM expandExprAliases mReport
        <*> mapM expandExprAliases mSeverity
expandSeqStmtAliasesGo (AST.CallStmt lbl name generics params) =
    AST.CallStmt lbl
        <$> expandNameAliases name
        <*> mapM expandAssoc generics
        <*> mapM expandAssoc params
    where
        expandAssoc (AST.AssocElem mFormal expr) = AST.AssocElem mFormal <$> expandExprAliases expr
expandSeqStmtAliasesGo s = return s

expandConcurrentStmtAliases :: MonadElaborate m => AST.ConcurrentStmt -> m AST.ConcurrentStmt
expandConcurrentStmtAliases stmt = do
    noAliases <- noAliasesDeclared
    if noAliases then return stmt else expandConcurrentStmtAliasesGo stmt

expandConcurrentStmtAliasesGo :: MonadElaborate m => AST.ConcurrentStmt -> m AST.ConcurrentStmt
expandConcurrentStmtAliasesGo (AST.BlockStmt lbl mGuard header decls stmts) =
    AST.BlockStmt lbl
        <$> mapM expandExprAliases mGuard
        <*> pure header
        <*> pure decls
        <*> mapM elabLocConcStmt stmts
    where
        elabLocConcStmt (L loc s) = L loc <$> expandConcurrentStmtAliasesGo s
expandConcurrentStmtAliasesGo (AST.ProcessStmt postponed lbl sensitivity decls stmts) =
    AST.ProcessStmt postponed lbl sensitivity decls <$> mapM elabLocSeqStmt stmts
    where
        elabLocSeqStmt (L loc s) = L loc <$> expandSeqStmtAliasesGo s
expandConcurrentStmtAliasesGo (AST.InstStmt lbl unitName gMap pMap) =
    AST.InstStmt lbl unitName
        <$> mapM expandAssoc gMap
        <*> mapM expandAssoc pMap
    where
        expandAssoc (AST.AssocElem mFormal expr) = AST.AssocElem mFormal <$> expandExprAliases expr
expandConcurrentStmtAliasesGo (AST.ConcSigAssign postponed lbl target mDelay waveforms) =
    AST.ConcSigAssign postponed lbl
        <$> expandExprAliases target
        <*> pure mDelay
        <*> mapM expandWaveformElement waveforms
expandConcurrentStmtAliasesGo (AST.CondSigAssign postponed lbl target mDelay condWaveforms) =
    AST.CondSigAssign postponed lbl
        <$> expandExprAliases target
        <*> pure mDelay
        <*> mapM expandCondWaveform condWaveforms
    where
        expandCondWaveform (AST.CondWaveform waveforms mCond) =
            AST.CondWaveform
                <$> mapM expandWaveformElement waveforms
                <*> mapM expandExprAliases mCond
expandConcurrentStmtAliasesGo
    (AST.SelectSigAssign postponed matching lbl sel target mDelay selWaveforms) =
        AST.SelectSigAssign postponed matching lbl
            <$> expandExprAliases sel
            <*> expandExprAliases target
            <*> pure mDelay
            <*> mapM expandSelectWaveform selWaveforms
        where
            expandSelectWaveform (AST.SelectWaveform waveforms choices) =
                AST.SelectWaveform
                    <$> mapM expandWaveformElement waveforms
                    <*> mapM expandChoice choices
            expandChoice (AST.ChoiceExpr expr) = AST.ChoiceExpr <$> expandExprAliases expr
            expandChoice (AST.ChoiceDiscrete rng) =
                AST.ChoiceDiscrete <$> expandDiscreteRangeAliases rng
            expandChoice c = return c
expandConcurrentStmtAliasesGo s = return s

-- | Classifies a 1-D vector element type into 2-state bit or 9-state logic.
classifyVecElemKind :: ST.VType -> VecRepKind
classifyVecElemKind ty@(ST.VEnum _ (Just n)) | T.toLower n == "bit" = VecBit
classifyVecElemKind ty
    | isBitType ty = VecBit
    | otherwise = VecLogic

-- | Determine whether an element type is VHDL @character@ (for constrained strings).
isCharElemType :: ST.VType -> Bool
isCharElemType ty@(ST.VEnum lits _) = isStringElemType ty || length lits >= 96
isCharElemType _ = False

-- | Maps a resolved semantic VHDL type to a backend-neutral foreign ABI descriptor.
vtypeToForeignDesc :: MonadElaborate m => ST.VType -> m ForeignTypeDesc
vtypeToForeignDesc vt = do
    dt <- derefTypeM vt
    case dt of
        ST.VInteger _ _ -> return FtInt
        ST.VReal _ _ -> return FtReal
        ST.VPhysical{} -> return FtInt
        ST.VEnum lits _ -> return (FtScalarEnum (length lits))
        ST.VString _ _ -> return FtString
        ST.VArray _ _ (Just n) | T.toLower n == "string" -> return FtString
        ST.VArray constrs elemTy _ -> do
            elemDt <- derefTypeM elemTy
            if isCharElemType elemDt
                then return FtString
                else return $ case constrs of
                    [ST.VIndexDiscrete _] -> FtVec (classifyVecElemKind elemDt) (calcLen dt)
                    _ -> FtOpenVec (classifyVecElemKind elemDt)
        other ->
            throwError $ "Unsupported VHPIDIRECT parameter/return type: " ++ show other

-- | Builds a backend-neutral 'ForeignCallSpec' from a resolved 'ForeignTarget',
-- formal parameter modes paired with constrained actual types, and optional return type.
buildForeignCallSpec
    :: MonadElaborate m
    => ForeignTarget
    -> [(ParamMode, ST.VType)]
    -> Maybe ST.VType
    -> m ForeignCallSpec
buildForeignCallSpec target formalsWithTypes mRetType = do
    args <-
        mapM
            ( \(mode, effTy) -> do
                desc <- vtypeToForeignDesc effTy
                return ForeignArgSpec{faMode = mode, faType = desc}
            )
            formalsWithTypes
    mRetDesc <- mapM vtypeToForeignDesc mRetType
    return
        ForeignCallSpec
            { fcAbi = ftAbi target
            , fcLibrary = ftLibrary target
            , fcSymbol = ftSymbol target
            , fcArgs = args
            , fcRet = mRetDesc
            }

-- | Derive constrained formal types, modes, and a 'ForeignCallSpec' for a foreign call.
prepareForeignCall
    :: MonadElaborate m
    => ForeignTarget
    -> [Located AST.InterfaceDecl]
    -> [(Ident, ST.VType, a)]
    -> [ST.VType]
    -> Maybe ST.VType
    -> m (ForeignCallSpec, [(ParamMode, ST.VType)])
prepareForeignCall fTarget pFormals formals actualTypes mRetType = do
    let formalModes =
            [ toParamMode (fromMaybe AST.ModeIn mMode)
            | L _ (AST.IObjDecl _ ids (AST.IntfMode mMode _) _) <- pFormals
            , _ <- ids
            ]
    effFormalTypes <-
        zipWithM
            (\(_, vt, _) actTy -> derefTypeM (constrainType vt actTy))
            formals
            actualTypes
    let modesAndTypes = zip formalModes effFormalTypes
    fSpec <- buildForeignCallSpec fTarget modesAndTypes mRetType
    return (fSpec, modesAndTypes)
