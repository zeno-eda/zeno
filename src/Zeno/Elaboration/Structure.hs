{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.Structure
-- Description : Structural and hierarchical instantiation elaboration
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements structural elaboration of VHDL-AMS hierarchies:
-- entities, architectures, configurations, formal/actual port and generic mapping,
-- connection proxies, and hierarchy path navigation.
module Zeno.Elaboration.Structure
    ( -- * Structural Elaboration Entry Points
      elabEntityImpl
    , elabConfigImpl
    , coalesceAssignmentsImpl
    , createProxyRImpl

      -- * Port and Connection Mapping Helpers
    , applyPortMapR
    , mapPort
    , mapPortR
    , resolveFormals
    , processConfigItem
    , replaceBaseName
    , isSimpleName
    )
where

import Control.Monad ((>=>))
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (get, gets, modify', put)
import Data.Foldable (forM_, mapM_)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.Decl
    ( applyCtxItems
    , elabInterfaceDecl
    , importAllPkgInsts
    , unionTerminals
    )
import Zeno.Elaboration.IR (Instr (..), Value (VBool))
import Zeno.Elaboration.Types
import Zeno.Elaboration.Utils
    ( applyGenericMapWithEnvR
    , mkRAssoc
    , mkRExpr
    , nameToIdent
    , specName
    , stripExprAnnotRec
    , stripNameAnnotRec
    )
import Zeno.Frontend.AST
    ( Expr (..)
    , Ident
    , InterfaceDecl (..)
    , Located (..)
    , Mode (..)
    , Name (..)
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Elaborate an entity instantiation with optional architecture, generic and port maps.
elabEntityImpl
    :: MonadElaborate m
    => Ident -> Maybe Ident -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> Maybe Ident -> m ()
elabEntityImpl name mLabel gMap pMap mArch = do
    s <- get
    env <- ask
    let lowerName = T.toLower name
        pathName = maybe lowerName T.toLower mLabel
    case Map.lookup lowerName (esEntities s) of
        Just (L loc (RAST.REntityDecl _ generics ports decls entityStmts)) -> do
            let mArchName = case Map.lookup lowerName (esArchs s) of
                    Just archList -> case mArch of
                        Just archName ->
                            let lowerArch = T.toLower archName
                             in fmap (\(L _ (RAST.RArchBody an _ _ _)) -> an) $
                                    find
                                        ( \(L _ u) -> case u of
                                            RAST.RArchBody an _ _ _ -> T.toLower an == lowerArch
                                            _ -> False
                                        )
                                        archList
                        Nothing ->
                            fmap (\(L _ (RAST.RArchBody an _ _ _)) -> an) $ listToMaybe archList
                    Nothing -> Nothing
            let file = Map.findWithDefault "" loc (esUnitFilePaths s)
            -- Push scope
            let oldStatic = esStaticEnv s
                oldEnv = esEnv s
                oldPath = eePath env
                oldInstPath = eeInstPath env
                oldSubEnv = esSubprogEnv s
                oldSubDefs = esSubprogDefs s
                oldType = esTypeEnv s
                oldObjTypes = esObjTypes s
                oldCompConfigs = esCompConfigs s
                instPathSegment = case mArchName of
                    Just archName ->
                        if null oldPath
                            then lowerName <> "(" <> T.toLower archName <> ")"
                            else pathName <> "@" <> lowerName <> "(" <> T.toLower archName <> ")"
                    Nothing -> pathName

            -- Set new path (for hierarchy) and file path/location context
            local (\e -> e{eePath = oldPath ++ [pathName], eeInstPath = oldInstPath ++ [instPathSegment], eeLoc = loc, eeFilePath = file}) $ do
                -- Reset local environment for entity
                modify' $ \s' ->
                    ( setEsInferTypeCache
                        Map.empty
                        ( setEsExprTypeCache
                            Map.empty
                            ( setEsSubprogResolveCache
                                Map.empty
                                ( overNameEnv
                                    ( \ne ->
                                        ne
                                            { neEnv = Map.empty
                                            , neStaticEnv = oldStatic
                                            , neObjTypes = Map.empty
                                            }
                                    )
                                    s'
                                )
                            )
                        )
                    )
                importAllPkgInsts
                entCtx <- gets (Map.findWithDefault [] lowerName . esEntityCtxItems)
                applyCtxItems entCtx

                -- Apply generic map overrides and defaults
                applyGenericMapWithEnvR oldEnv generics gMap

                -- Resolve all formal ports in the child's context, in order:
                resolvedFormals <- resolveFormals ports

                -- Push scope and reset local environment
                s_child <- get
                let childEnv = esEnv s_child
                    childObjTypes = esObjTypes s_child

                -- Temporarily switch to PARENT context to resolve actuals and elaborate connections
                put (overNameEnv (\ne -> ne{neEnv = oldEnv, neObjTypes = oldObjTypes}) s_child)
                (portAliases, connStmts) <- applyPortMapR mLabel resolvedFormals pMap
                mapM_ elabRConcurrentStmt connStmts

                -- Now return to CHILD context and inject aliased ports
                s_after_conn <- get
                put
                    ( overNameEnv
                        ( \ne ->
                            ne
                                { neEnv = Map.union (Map.map fst portAliases) childEnv
                                , neObjTypes = Map.union (Map.map snd portAliases) childObjTypes
                                }
                        )
                        s_after_conn
                    )

                -- Elaborate ports (allocate memory indices for unmapped ports)
                mapM_ elabInterfaceDecl ports

                -- Elaborate entity declarations
                mapM_ elabRDecl decls

                -- Elaborate entity statements
                mapM_ elabRConcurrentStmt entityStmts

                -- Now find the architecture.
                s_arch <- get
                case Map.lookup lowerName (esArchs s_arch) of
                    Just archList -> do
                        let targetArch = case mArch of
                                Just archName ->
                                    let lowerArch = T.toLower archName
                                        found =
                                            find
                                                ( \(L _ u) -> case u of
                                                    RAST.RArchBody an _ _ _ ->
                                                        T.toLower an == lowerArch
                                                    _ -> False
                                                )
                                                archList
                                     in found
                                Nothing -> listToMaybe archList
                        case targetArch of
                            Just (L archLoc (RAST.RArchBody archName _ archDecls archStmts)) -> do
                                let archFile =
                                        Map.findWithDefault "" archLoc (esUnitFilePaths s_arch)
                                local (\env' -> env'{eeLoc = archLoc, eeFilePath = archFile}) $ do
                                    archCtx <-
                                        gets
                                            ( Map.findWithDefault [] (lowerName, T.toLower archName)
                                                . esArchCtxItems
                                            )
                                    applyCtxItems archCtx
                                    mapM_ elabRDecl archDecls
                                    mapM_ elabRConcurrentStmt archStmts
                            Nothing -> case mArch of
                                Just archName ->
                                    throwError $
                                        "Architecture "
                                            ++ T.unpack archName
                                            ++ " not found for entity "
                                            ++ T.unpack name
                                Nothing -> return () -- No architectures found, which is valid for some entities
                    Nothing -> return ()

                -- Pop scope
                modify' $ \s' ->
                    ( setEsInferTypeCache
                        Map.empty
                        ( setEsExprTypeCache
                            Map.empty
                            ( setEsSubprogResolveCache
                                Map.empty
                                ( setEsCompConfigs
                                    oldCompConfigs
                                    ( overNameEnv
                                        ( \ne ->
                                            ne
                                                { neEnv = oldEnv
                                                , neStaticEnv = oldStatic
                                                , neSubprogEnv = oldSubEnv
                                                , neSubprogDefs = oldSubDefs
                                                , neTypeEnv = oldType
                                                , neObjTypes = oldObjTypes
                                                }
                                        )
                                        s'
                                    )
                                )
                            )
                        )
                    )
        Nothing -> return () -- Unbound component or entity not found

-- | Elaborate a configuration declaration and its nested component configurations.
elabConfigImpl
    :: MonadElaborate m => Ident -> Maybe Ident -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
elabConfigImpl cfgName mLabel gMap pMap = do
    s <- get
    let lowerName = T.toLower cfgName
    case Map.lookup lowerName (esConfigs s) of
        Just (L loc (RAST.RConfigurationDecl _ entName decls items)) -> do
            let file = Map.findWithDefault "" loc (esUnitFilePaths s)
            local (\e -> e{eeLoc = loc, eeFilePath = file}) $ do
                let oldCompConfigs = esCompConfigs s
                mapM_ elabRDecl decls
                case items of
                    (L _ (AST.BlockConfig bname _ nestedItems) : _) -> do
                        mapM_ processConfigItem nestedItems
                        elabEntity (nameToIdent entName) mLabel gMap pMap (Just (nameToIdent bname))
                    _ -> elabEntity (nameToIdent entName) mLabel gMap pMap Nothing
                modify' $ \s' -> (setEsCompConfigs oldCompConfigs s')
        Nothing -> throwError $ "Configuration not found: " ++ T.unpack cfgName

-- | Coalesce driver projected values across concurrent statements.
coalesceAssignmentsImpl :: MonadElaborate m => m ()
coalesceAssignmentsImpl = do
    s <- get
    let proj = esProjectedValues s
    forM_ (Map.toList proj) $ \(_destIdx, psi) -> do
        emit (JumpIfNot (psiWrittenFlag psi) 3)
        emit (ScheduleAssign (psiHolder psi) (psiTarget psi) (psiDelay psi))
        emit (LoadConst (VBool False) (psiWrittenFlag psi))
    modify' $ \s' -> setEsProjectedElements Map.empty (setEsProjectedValues Map.empty s')

-- | Replace base identifier of a name.
replaceBaseName :: Name -> Ident -> Name
replaceBaseName (NSimple _) newBase = NSimple newBase
replaceBaseName (NSelected prefix sel) newBase = NSelected (replaceBaseName prefix newBase) sel
replaceBaseName (NIndexed prefix exprs) newBase = NIndexed (replaceBaseName prefix newBase) exprs
replaceBaseName (NSlice prefix rng) newBase = NSlice (replaceBaseName prefix newBase) rng
replaceBaseName (NAnnotated id' inner) newBase = NAnnotated id' (replaceBaseName inner newBase)
replaceBaseName other _ = other

-- | Check if a resolved formal designator expression is a simple name.
isSimpleName :: Maybe RAST.RExpr -> Bool
isSimpleName Nothing = True
isSimpleName (Just (RAST.RExpr _ _ (RAST.RName n))) = case stripNameAnnotRec n of
    NSimple _ -> True
    _ -> False
isSimpleName (Just _) = False

-- | Resolve interface declarations into FormalKind structures for association.
resolveFormals :: MonadElaborate m => [Located InterfaceDecl] -> m [FormalKind]
resolveFormals decls = concat <$> mapM elabFormal decls
    where
        elabFormal (L _ (IObjDecl _ idents mode mExpr)) = case mode of
            AST.IntfMode m subtype -> do
                t <- elabSubtypeInd subtype
                forM_ idents $ \i -> do
                    let lowerName = T.toLower i
                    modify' $ \s ->
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = Map.insert lowerName (-1) (esEnv s)
                                    , neObjTypes = Map.insert lowerName t (esObjTypes s)
                                    }
                            )
                            s
                        )
                return $ map (\i -> FormalObj i (Right t) m mExpr) idents
            AST.IntfNature (AST.SubnatureInd subnatureName _) -> do
                let t = ST.VTerminal (Just (nameToIdent subnatureName))
                forM_ idents $ \i -> do
                    let lowerName = T.toLower i
                    modify' $ \s ->
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = Map.insert lowerName (-1) (esEnv s)
                                    , neObjTypes = Map.insert lowerName t (esObjTypes s)
                                    }
                            )
                            s
                        )
                return $ map (\i -> FormalObj i (Right t) Nothing mExpr) idents
            AST.IntfView viewName -> do
                let t = ST.VInterface (Just (nameToIdent viewName))
                forM_ idents $ \i -> do
                    let lowerName = T.toLower i
                    modify' $ \s ->
                        ( overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = Map.insert lowerName (-1) (esEnv s)
                                    , neObjTypes = Map.insert lowerName t (esObjTypes s)
                                    }
                            )
                            s
                        )
                return $ map (\i -> FormalObj i (Right t) Nothing mExpr) idents
        elabFormal (L _ (ITypeDecl ident _)) = do
            let t = ST.VUndefined
            modify' $ \s ->
                (setEsTypeEnv (Map.insert (T.toLower ident) t (esTypeEnv s)) s)
            return [FormalType ident]
        elabFormal (L _ (ISubprogDecl spec _)) = return [FormalSubprog (specName spec) spec]
        elabFormal (L _ (IPkgDecl ident pkgName actuals)) = return [FormalPkg ident pkgName actuals]

-- | Backward-compatible alias for mapPortR.
mapPort
    :: MonadElaborate m
    => Maybe Ident -> Ident -> ST.VType -> Maybe Mode -> RAST.RExpr -> m PortProxyResult
mapPort = mapPortR

-- | Process a configuration item.
processConfigItem :: MonadElaborate m => Located AST.ConfigItem -> m ()
processConfigItem (L _ (AST.CompConfig instList compNameNode (Just unit) gMap pMap _)) = do
    rgMap <- mapM mkRAssoc gMap
    rpMap <- mapM mkRAssoc pMap
    case instList of
        AST.InstList ids ->
            mapM_
                ( \instId -> modify' $ \s ->
                    setEsCompConfigs
                        (Map.insert (T.toLower instId) (unit, rgMap, rpMap) (esCompConfigs s))
                        s
                )
                ids
        AST.InstAll ->
            modify' $ \s ->
                setEsCompConfigs
                    (Map.insert (T.toLower compName) (unit, rgMap, rpMap) (esCompConfigs s))
                    s
        _ -> return ()
    where
        compName = nameToIdent compNameNode
processConfigItem _ = return ()

-- | Apply port map association list to formal ports, returning aliases and resolved proxy connection statements.
applyPortMapR
    :: MonadElaborate m => Maybe Ident -> [FormalKind] -> [RAST.RAssocElem] -> m PortProxyResult
applyPortMapR mLabel formalInfo actuals =
    mconcat <$> mapM elabFormalConn formalInfo
    where
        (positional, named) = span (isNothing . fstElem) actuals
        fstElem (RAST.RAssocElem f _) = f

        posConns = zip (take (length positional) formalInfo) positional

        findFormalObj fn finfo
            | Just matching <- find matchesBase finfo = Just (matching, fn)
            | NIndexed _ [arg] <- stripNameAnnotRec fn
            , EName innerName <- stripExprAnnotRec arg =
                findFormalObj innerName finfo
            | otherwise = Nothing
            where
                baseName = T.toLower (nameToIdent fn)
                matchesBase (FormalObj n _ _ _) = T.toLower n == baseName
                matchesBase _ = False

        namedConns = mapMaybe matchNamed named
            where
                matchNamed (RAST.RAssocElem mFormal expr)
                    | Just (RAST.RExpr _ _ (RAST.RName formalName)) <- mFormal
                    , Just (matching, innerFormal) <- findFormalObj formalName formalInfo =
                        Just
                            ( matching
                            , RAST.RAssocElem
                                (Just (RAST.untypedRExpr (RAST.RName innerFormal)))
                                expr
                            )
                    | otherwise = Nothing

        allConns = posConns ++ namedConns
        connMap =
            Map.fromListWith (++) [(T.toLower n, [assoc]) | (FormalObj n _ _ _, assoc) <- allConns]
        getConns fName = Map.findWithDefault [] (T.toLower fName) connMap

        elabFormalConn (FormalObj n et m mDef) = do
            t <- either elabSubtypeInd return et
            let conns = getConns n
            case conns of
                [] -> maybe (return mempty) (mkRExpr >=> mapPortR mLabel n t m) mDef
                [RAST.RAssocElem mFormal actRExpr]
                    | isSimpleName mFormal ->
                        mapPortR mLabel n t m actRExpr
                _ -> do
                    u <- gets esNextMem
                    let proxyName =
                            "proxy_"
                                <> n
                                <> "_"
                                <> fromMaybe "inst" mLabel
                                <> "_"
                                <> T.pack (show u)
                    proxyIdx <- declareSignal proxyName t AST.ObjSignal
                    let alias = Map.singleton (T.toLower n) (proxyIdx, t)
                        mkConnStmts (RAST.RAssocElem _ (RAST.RExpr _ _ RAST.ROpen)) = []
                        mkConnStmts (RAST.RAssocElem mFormal actRExpr) =
                            mkDirectionalAssigns m proxyExpr actRExpr
                            where
                                formalName = case mFormal of
                                    Just (RAST.RExpr _ _ (RAST.RName fn)) -> fn
                                    _ -> NSimple n
                                proxyExpr =
                                    RAST.RExpr
                                        t
                                        ST.BindNone
                                        (RAST.RName (replaceBaseName formalName proxyName))
                    return (alias, concatMap mkConnStmts conns)
        elabFormalConn _ = return mempty

-- | Map a single formal port to an actual resolved expression.
mapPortR
    :: MonadElaborate m
    => Maybe Ident -> Ident -> ST.VType -> Maybe Mode -> RAST.RExpr -> m PortProxyResult
mapPortR _ _ _ _ (RAST.RExpr _ _ RAST.ROpen) = return mempty
mapPortR _ fName fType@(ST.VTerminal _) _ act
    | RAST.RName name <- RAST.rExprDesc act = do
        env <- ask
        let parentPath = reverse (drop 1 (reverse (eePath env)))
            formalPath = map T.toLower (eePath env ++ [fName])
        actualPath <- local (\e -> e{eePath = parentPath}) (resolveHierarchicalName name)
        fIdx <- allocMem
        modify' $ \s' ->
            setEsTerminals
                ( Map.insertWith
                    (\_ old -> old)
                    actualPath
                    actualPath
                    (Map.insertWith (\_ old -> old) formalPath formalPath (esTerminals s'))
                )
                $ overNameEnv
                    (insertGlobalObj formalPath (fIdx, fType, AST.ObjTerminal))
                    s'
        unionTerminals formalPath actualPath
        return (Map.singleton (T.toLower fName) (fIdx, fType), [])
mapPortR mLabel fName fType fMode act
    | RAST.RName name <- RAST.rExprDesc act
    , NSimple n <- stripNameAnnotRec name = do
        let lowerActual = T.toLower n
        s <- get
        case Map.lookup lowerActual (esEnv s) of
            Just srcIdx ->
                return (Map.singleton (T.toLower fName) (srcIdx, fType), [])
            Nothing -> createProxyRImpl mLabel fName fType fMode act
    | otherwise = createProxyRImpl mLabel fName fType fMode act

-- | Create proxy signal and connection statements for formal/actual port mismatch using RAST.
createProxyRImpl
    :: MonadElaborate m
    => Maybe Ident -> Ident -> ST.VType -> Maybe Mode -> RAST.RExpr -> m PortProxyResult
createProxyRImpl mLabel fName fType fMode act = do
    u <- gets esNextMem
    let proxyName = "proxy_" <> fName <> "_" <> fromMaybe "inst" mLabel <> "_" <> T.pack (show u)
    idx <- declareSignal proxyName fType AST.ObjSignal
    let proxyExpr = RAST.RExpr fType ST.BindNone (RAST.RName (NSimple proxyName))
        alias = Map.singleton (T.toLower fName) (idx, fType)
        stmts = mkDirectionalAssigns fMode proxyExpr act
    return (alias, stmts)

-- | Generate directional proxy connection assignments between formal and actual signals.
mkDirectionalAssigns :: Maybe Mode -> RAST.RExpr -> RAST.RExpr -> [Located RAST.RConcStmt]
mkDirectionalAssigns m proxy act = case m of
    Just ModeIn -> [makeAssign proxy act]
    Just ModeOut -> [makeAssign act proxy]
    Just ModeInOut -> [makeAssign proxy act, makeAssign act proxy]
    _ -> []
    where
        loc = AST.SrcSpan (AST.SrcLoc 0 0) (AST.SrcLoc 0 0)
        makeAssign tgt src =
            L
                loc
                ( RAST.RConcStmt
                    (RAST.RConcSigAssign False Nothing tgt Nothing [RAST.RWFElem src Nothing])
                )
