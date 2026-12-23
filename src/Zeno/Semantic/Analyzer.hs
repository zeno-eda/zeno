{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- |
-- Module      : Zeno.Semantic.Analyzer
-- Description : Semantic analyzer for VHDL AST
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements semantic analysis of decorated VHDL-AMS AST nodes,
-- constructing symbol tables, resolving names, and checking types across design units.
module Zeno.Semantic.Analyzer
    ( -- * Error Types
      AnalyzeError (..)

      -- * Analysis Entry Points
    , analyzeDesignFile
    , analyzeDesignFileWithMap
    , analyzeDecoratedUnits
    , defaultVisibleLibs

      -- * Uniform Analysis Class
    , Analyze (..)
    )
where

import Control.Monad (unless, void, when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (execStateT, get, gets, modify')
import Data.Foldable (forM_, mapM_)
import Data.List (find, foldl', nub, partition)
import qualified Data.Map as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T
import Prelude hiding (mapM_)

import Zeno.Frontend.AST
    ( ConcurrentStmt (..)
    , ConfigItem (..)
    , ContextItem (..)
    , Decl (..)
    , DesignFile (..)
    , DesignUnit (..)
    , EntityClass (..)
    , GenerateAlternative (..)
    , GenerateBody (..)
    , Ident
    , InstList (..)
    , InstUnit (..)
    , InterfaceDecl (..)
    , Located (..)
    , Name (..)
    , ObjectClass (..)
    , SeqStmt (..)
    , SimultaneousStmt (..)
    , stripNameAnnot
    )
import Zeno.Semantic.Decl
    ( checkGenericMap
    , checkPackageBodyCompliance
    , popScopeChecked
    , resolveParamType
    , resolvePortType
    , resolveRange
    , resolveSubtype
    , validateEntityAspectBinding
    , walkDecl
    , walkInterfaceDecl
    )
import Zeno.Semantic.Decorator (decorateDesignFile)
import Zeno.Semantic.Env
    ( AnalyzeError (..)
    , Analyzer
    , AnalyzerEnv (..)
    , ContextKind (..)
    , atSpan
    , concatMapM
    , inContext
    , inPassiveEntity
    , throwError
    , withEnclosingLabel
    )
import Zeno.Semantic.Expr (checkType, inferExpr)
import Zeno.Semantic.NameResolve (nameToHeadIdent, nameToIdent, resolveName, walkUseClause)
import Zeno.Semantic.Stmt
    ( checkDuplicateConcLabels
    , walkConcurrentStmt
    , walkSeqStmt
    , walkSimultaneousStmt
    )
import Zeno.Semantic.SymbolTable
    ( SymbolTable (..)
    , appendRootUsed
    , currentScope
    , insertSymbol
    , lookupSymbol
    , popScope
    , pushScope
    , rootScope
    , setRootUsed
    )
import Zeno.Semantic.Types
    ( FormalSpec
    , RExpr (..)
    , ResolutionMap
    , Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VType (..)
    , isDiscreteType
    )

-- | Uniform interface for semantic analysis of AST nodes.
class Analyze a where
    -- | Perform semantic analysis on an AST node.
    analyze :: a -> Analyzer ()

-- | Automatically propagate source spans from Located wrappers.
instance Analyze a => Analyze (Located a) where
    analyze (L sp item) = atSpan sp (analyze item)

instance Analyze DesignFile where
    analyze (DesignFile units) = do
        baseUsed <- gets (scUsed . rootScope)
        let go [] = pure ()
            go (lu@(L _ u) : rest) = case u of
                CtxItem _ -> analyze lu >> go rest
                _ -> do
                    analyze lu
                    modify' (setRootUsed baseUsed)
                    go rest
        go units

-- | Default libraries visible without an explicit library clause.
defaultVisibleLibs :: Set.Set Ident
defaultVisibleLibs = Set.fromList ["std", "work"]

-- | Reset visible libraries to defaults at design unit boundaries.
resetVisibleLibs :: Analyzer ()
resetVisibleLibs = modify' $ \s -> s{stVisibleLibs = defaultVisibleLibs}

-- | Check whether any 'ContextRef' inside context items targets @selfName@.
hasSelfContextRef :: Ident -> [Located ContextItem] -> Bool
hasSelfContextRef selfLower = any (matchesItem . unLoc)
    where
        unLoc (L _ x) = x
        matchesItem (ContextRef names) = any (matchesCtxName . stripNameAnnot) names
        matchesItem _ = False
        matchesCtxName (NSimple n) = T.toLower n == selfLower
        matchesCtxName (NSelected _ n) = T.toLower n == selfLower
        matchesCtxName _ = False

-- | Analyze a single 'ContextRef' name with cycle tracking.
analyzeContextRefName :: Set.Set Ident -> Name -> Analyzer ()
analyzeContextRefName visited rawName = case clean of
    NSimple ctxIdent -> lookupAndApply ctxIdent
    NSelected pref ctxIdent
        | NSimple libIdent <- stripNameAnnot pref -> do
            vis <- gets stVisibleLibs
            unless (T.toLower libIdent `Set.member` vis)
                $ throwError
                $ "Library '" ++ T.unpack libIdent ++ "' is not visible for context reference"
            lookupAndApply ctxIdent
    _ ->
        throwError $ "Invalid context reference name: " ++ show rawName
    where
        clean = stripNameAnnot rawName
        lookupAndApply ctxIdent = do
            let key = T.toLower ctxIdent
            when (key `Set.member` visited)
                $ throwError
                $ "Circular context reference: " ++ T.unpack ctxIdent
            mItems <- gets (Map.lookup key . stContexts)
            case mItems of
                Nothing -> throwError $ "Undeclared context: " ++ T.unpack ctxIdent
                Just items ->
                    let visited' = Set.insert key visited
                     in forM_ items $ \item -> case item of
                            ContextRef more -> mapM_ (analyzeContextRefName visited') more
                            other -> analyze other

-- | Run an analyzer action with an optional parent scope pushed below a fresh inner scope.
withParentAndCheckedScope :: Maybe Scope -> Analyzer a -> Analyzer a
withParentAndCheckedScope mScope action = do
    forM_ mScope $ \sc -> modify' (\s -> s{stStack = sc : stStack s})
    modify' pushScope
    res <- action
    popScopeChecked
    when (isJust mScope) $
        modify' popScope
    pure res

-- | Analyze and collect formal generic or port declarations.
analyzeAndCollectIntf :: Bool -> Located InterfaceDecl -> Analyzer [FormalSpec]
analyzeAndCollectIntf isPort declL@(L _ intf) = do
    infos <- if isPort then resolvePortType declL else resolveParamType declL
    when isPort $ case intf of
        IObjDecl (Just c) _ _ _
            | c == ObjConstant ->
                throwError "Port interface objects must have signal object class"
            | c == ObjVariable && not (all (\(_, t, _) -> isProtected t) infos) ->
                throwError "Port interface objects of class variable must have a protected type"
        _ -> pure ()
    unless isPort $ case intf of
        IObjDecl (Just c) _ _ _
            | c `elem` [ObjSignal, ObjVariable] ->
                throwError "Generic interface objects must have constant object class"
        _ -> pure ()
    analyze declL
    pure infos
    where
        isProtected (VProtected{}) = True
        isProtected _ = False

instance Analyze DesignUnit where
    analyze (EntityDecl name generics ports decls stmts) = do
        st0 <- get
        let lowerName = T.toLower name
            rootSyms = Map.findWithDefault [] lowerName (scSymbols (rootScope st0))
            isEnt s = case symKind s of
                SKEntity{} -> True
                _ -> False
        when (any isEnt rootSyms)
            $ throwError
            $ "Duplicate entity declaration: " ++ T.unpack name
        let entLibs = stVisibleLibs st0
            entUsed = scUsed (rootScope st0)
        modify' pushScope
        modify'
            (insertSymbol (SymbolInfo name (VInterface Nothing) (SKEntity [] []) Nothing Nothing))
        gInfos <- concatMapM (analyzeAndCollectIntf False) generics
        pInfos <- concatMapM (analyzeAndCollectIntf True) ports
        inContext CtxEntity $ mapM_ analyze decls
        checkDuplicateConcLabels stmts
        inPassiveEntity $ mapM_ analyze stmts
        entityScope <- currentScope <$> get
        popScopeChecked
        let entityInfo =
                SymbolInfo
                    name
                    (VInterface Nothing)
                    (SKEntity gInfos pInfos)
                    (Just entityScope)
                    Nothing
        modify' $ \s ->
            insertSymbol
                entityInfo
                ( s
                    { stUnitLibs = Map.insert lowerName entLibs (stUnitLibs s)
                    , stUnitUsed = Map.insert lowerName entUsed (stUnitUsed s)
                    }
                )
        resetVisibleLibs
    analyze (ArchBody archName entityName decls stmts) = do
        st <- get
        let mScope = find isEntity (lookupSymbol entityName st) >>= symScope
        case mScope of
            Nothing ->
                throwError $
                    "Architecture '"
                        ++ T.unpack archName
                        ++ "' references undeclared entity '"
                        ++ T.unpack entityName
                        ++ "'"
            Just _ -> pure ()
        let archKey = (T.toLower entityName, T.toLower archName)
        when (Set.member archKey (stArchs st))
            $ throwError
            $ "Duplicate architecture '"
                ++ T.unpack archName
                ++ "' for entity '"
                ++ T.unpack entityName
                ++ "'"
        let inheritedLibs = Map.findWithDefault Set.empty (T.toLower entityName) (stUnitLibs st)
            inheritedUsed = Map.findWithDefault [] (T.toLower entityName) (stUnitUsed st)
        modify' $ \s ->
            appendRootUsed inheritedUsed $
                collectConcTree archKey stmts $
                    s
                        { stArchs = Set.insert archKey (stArchs s)
                        , stVisibleLibs = Set.union (stVisibleLibs s) inheritedLibs
                        }
        archScope <- withParentAndCheckedScope mScope $ do
            modify'
                ( insertSymbol
                    (SymbolInfo archName (VInterface Nothing) SKArchitecture Nothing Nothing)
                )
            let isCfgSpec (L _ (ConfigurationSpec{})) = True
                isCfgSpec _ = False
                (cfgDecls, otherDecls) = partition isCfgSpec decls
            inContext CtxArchitecture $ mapM_ analyze otherDecls
            checkEntityArchConflicts mScope
            inContext CtxArchitecture $ mapM_ analyze cfgDecls
            topInstMap <- gets (Map.findWithDefault Map.empty archKey . stArchInsts)
            validateArchCfgSpecs topInstMap cfgDecls
            withEnclosingLabel (Just entityName) $ withEnclosingLabel (Just archName) $ do
                checkDuplicateConcLabels stmts
                mapM_ analyze stmts
            gets currentScope
        modify' $ \s -> s{stArchScopes = Map.insert archKey archScope (stArchScopes s)}
        resetVisibleLibs
        where
            isEntity s = case symKind s of
                SKEntity{} -> True
                _ -> False
            checkEntityArchConflicts Nothing = pure ()
            checkEntityArchConflicts (Just entSc) = do
                archCurr <- gets currentScope
                let nonOverloadEnt s = case symKind s of
                        SKSubprogram{} -> False
                        SKEnumLiteral -> False
                        SKEntity{} -> False
                        _ -> True
                    nonOverloadArch s = case symKind s of
                        SKSubprogram{} -> False
                        SKEnumLiteral -> False
                        SKArchitecture -> False
                        _ -> True
                    entNames =
                        Set.fromList
                            [k | (k, ss) <- Map.toList (scSymbols entSc), any nonOverloadEnt ss]
                    collisions =
                        [ k
                        | (k, ss) <- Map.toList (scSymbols archCurr)
                        , any nonOverloadArch ss
                        , Set.member k entNames
                        ]
                forM_ collisions $ \k ->
                    throwError $
                        "Declaration '"
                            ++ T.unpack k
                            ++ "' in architecture conflicts with declaration in entity '"
                            ++ T.unpack entityName
                            ++ "'"
            validateArchCfgSpecs instMap cfgSpecs = foldCfgSpecs (Set.empty, Set.empty) cfgSpecs
                where
                    foldCfgSpecs _ [] = pure ()
                    foldCfgSpecs stPair (L sp (ConfigurationSpec instList compName _ _ _) : rest) = atSpan sp $ do
                        let compLower = T.toLower (nameToIdent (stripNameAnnot compName))
                        stPair' <- checkOneCfgSpec stPair instList compLower
                        foldCfgSpecs stPair' rest
                    foldCfgSpecs stPair (_ : rest) = foldCfgSpecs stPair rest
                    checkOneCfgSpec (boundInsts, allBoundComps) instList compLower = case instList of
                        InstList names -> do
                            when (Set.member compLower allBoundComps)
                                $ throwError
                                $ "Duplicate configuration specification for component '"
                                    ++ T.unpack compLower
                                    ++ "'"
                            bound' <- foldNames boundInsts names
                            pure (bound', allBoundComps)
                        InstAll -> do
                            when
                                ( Set.member compLower allBoundComps
                                    || any
                                        (\(il, ic) -> ic == compLower && Set.member il boundInsts)
                                        (Map.toList instMap)
                                )
                                $ throwError
                                $ "Duplicate configuration specification for component '"
                                    ++ T.unpack compLower
                                    ++ "'"
                            pure (boundInsts, Set.insert compLower allBoundComps)
                        InstOthers -> pure (boundInsts, allBoundComps)
                        where
                            foldNames acc [] = pure acc
                            foldNames acc (nm : ns) = do
                                let ln = T.toLower nm
                                case Map.lookup ln instMap of
                                    Nothing ->
                                        throwError $
                                            "Undeclared instantiation label '"
                                                ++ T.unpack nm
                                                ++ "' in configuration specification"
                                    Just "" ->
                                        throwError $
                                            "Configuration specification cannot bind non-component instantiation '"
                                                ++ T.unpack nm
                                                ++ "'"
                                    Just actComp
                                        | actComp /= compLower ->
                                            throwError $
                                                "Component mismatch in configuration specification for instance '"
                                                    ++ T.unpack nm
                                                    ++ "'"
                                    Just _ ->
                                        when (Set.member ln acc)
                                            $ throwError
                                            $ "Duplicate configuration specification for instance '"
                                                ++ T.unpack nm
                                                ++ "'"
                                foldNames (Set.insert ln acc) ns
            instCompId (InstComponent cn) = T.toLower (nameToIdent (stripNameAnnot cn))
            instCompId _ = ""
            collectConcTree key concStmts st0 =
                let instMap =
                        Map.fromList
                            [ (T.toLower lbl, instCompId unit)
                            | L _ (InstStmt (Just lbl) unit _ _) <- concStmts
                            ]
                    blkSet =
                        Set.fromList $
                            [T.toLower lbl | L _ (BlockStmt (Just lbl) _ _ _ _) <- concStmts]
                                ++ [T.toLower lbl | L _ (GenerateStmt (Just lbl) _) <- concStmts]
                    st1 =
                        st0
                            { stArchInsts = Map.insert key instMap (stArchInsts st0)
                            , stArchBlocks = Map.insert key blkSet (stArchBlocks st0)
                            }
                    step stAcc (L _ (BlockStmt (Just lbl) _ _ _ inner)) =
                        collectConcTree (snd key, T.toLower lbl) inner stAcc
                    step stAcc (L _ (GenerateStmt (Just lbl) body)) =
                        let gKey = (snd key, T.toLower lbl)
                            inner = case body of
                                GenFor _ _ _ ss -> ss
                                GenIf branches melse ->
                                    concatMap (\(_, _, ss) -> ss) branches ++ maybe [] snd melse
                                GenCase _ _ alts ->
                                    concatMap (\(GenerateAlternative _ _ ss) -> ss) alts
                         in collectConcTree gKey inner stAcc
                    step stAcc _ = stAcc
                 in foldl' step st1 concStmts
    analyze (PackageDecl name generics decls) = do
        pkgLibs <- gets stVisibleLibs
        pkgUsed <- gets (scUsed . rootScope)
        modify' pushScope
        modify' (insertSymbol (SymbolInfo name (VInterface Nothing) (SKPackage []) Nothing Nothing))
        gInfos <- maybe (pure []) (concatMapM (analyzeAndCollectIntf False)) generics
        inContext CtxPackage $ mapM_ analyze decls
        pkgScope <- currentScope <$> get
        popScopeChecked
        let pkgInfo =
                SymbolInfo
                    name
                    (VInterface Nothing)
                    (SKPackage gInfos)
                    (Just pkgScope)
                    Nothing
        modify' $ \s ->
            insertSymbol
                pkgInfo
                ( s
                    { stUnitLibs = Map.insert (T.toLower name) pkgLibs (stUnitLibs s)
                    , stUnitUsed = Map.insert (T.toLower name) pkgUsed (stUnitUsed s)
                    }
                )
        resetVisibleLibs
    analyze (PackageBody name decls) = do
        st <- get
        case find isPkg (lookupSymbol name st) of
            Nothing ->
                throwError $
                    "package body \""
                        ++ T.unpack name
                        ++ "\" without corresponding package declaration"
            Just pkgSym -> do
                let mScope = symScope pkgSym
                    inheritedLibs = Map.findWithDefault Set.empty (T.toLower name) (stUnitLibs st)
                    inheritedUsed = Map.findWithDefault [] (T.toLower name) (stUnitUsed st)
                    savedProtBodies = stProtectedBodies st
                modify' $ \s ->
                    appendRootUsed inheritedUsed $
                        s{stVisibleLibs = Set.union (stVisibleLibs s) inheritedLibs}
                withParentAndCheckedScope mScope $ do
                    inContext CtxPackageBody $ mapM_ analyze decls
                    forM_ mScope $ \sc -> checkPackageBodyCompliance name sc decls
                modify' $ \s -> s{stProtectedBodies = savedProtBodies}
                resetVisibleLibs
        where
            isPkg s = case symKind s of
                SKPackage{} -> True
                _ -> False
    analyze (PackageInst name pkgName genericMap) = do
        syms <- resolveName resolveSubtype (stripNameAnnot pkgName)
        let isPkg s = case symKind s of
                SKPackage{} -> True
                _ -> False
        pkgSym <- case find isPkg syms of
            Just s -> pure s
            Nothing -> throwError $ "Undeclared package in package instantiation: " ++ show pkgName
        let (mScope, gInfos) = case symKind pkgSym of
                SKPackage gis -> (symScope pkgSym, gis)
                _ -> (symScope pkgSym, [])
        unless (null gInfos) $
            checkGenericMap checkType gInfos genericMap
        when (null gInfos && not (null genericMap))
            $ throwError
            $ "Cannot instantiate non-generic package " ++ show pkgName ++ " with generic map"
        modify' (insertSymbol (SymbolInfo name (VInterface Nothing) (SKPackage []) mScope Nothing))
        resetVisibleLibs
    analyze (ContextDecl name items) = do
        let lowerName = T.toLower name
        exists <- gets (Map.member lowerName . stContexts)
        when exists
            $ throwError
            $ "Duplicate context declaration: " ++ T.unpack name
        when (hasSelfContextRef lowerName items)
            $ throwError
            $ "Self-referential context declaration: " ++ T.unpack name
        modify' pushScope
        mapM_ analyze items
        modify' popScope
        let rawItems = [item | L _ item <- items]
        modify' $ \s ->
            s
                { stContexts = Map.insert lowerName rawItems (stContexts s)
                , stVisibleLibs = defaultVisibleLibs
                }
    analyze (ConfigurationDecl cfgName entityName decls items) = do
        st <- get
        let lowerCfg = T.toLower cfgName
            rootSyms = Map.findWithDefault [] lowerCfg (scSymbols (rootScope st))
            isCfg s = symKind s == SKConfiguration
        when (any isCfg rootSyms)
            $ throwError
            $ "Duplicate configuration declaration: " ++ T.unpack cfgName
        let cleanEnt = stripNameAnnot entityName
            rootEntSyms =
                Map.findWithDefault [] (T.toLower (nameToIdent cleanEnt)) (scSymbols (rootScope st))
        syms <- resolveName resolveSubtype cleanEnt
        let candidates = rootEntSyms ++ syms
            isEntity s = case symKind s of
                SKEntity{} -> True
                _ -> False
        entSym <- case find isEntity candidates of
            Just es -> pure es
            Nothing ->
                throwError $ "Configuration references undeclared entity: " ++ show entityName
        let mScope = symScope entSym
            entLower = T.toLower (symIdent entSym)
        forM_ decls $ \(L _ d) -> case d of
            SigDecl{} -> illegalCfgDecl
            VarDecl{} -> illegalCfgDecl
            SharedVarDecl{} -> illegalCfgDecl
            ConstDecl{} -> illegalCfgDecl
            CompDecl{} -> illegalCfgDecl
            SubprogBody{} -> illegalCfgDecl
            TypeDecl{} -> illegalCfgDecl
            SubtypeDecl{} -> illegalCfgDecl
            FileDecl{} -> illegalCfgDecl
            AttributeSpec _ _ ECLabel _ ->
                throwError
                    "Attribute specification for label is not allowed in configuration declaration"
            _ -> pure ()
        withParentAndCheckedScope mScope $ do
            mapM_ analyze decls
            mapM_ (walkTopConfigItem entLower) items
        modify'
            (insertSymbol (SymbolInfo cfgName (VInterface Nothing) SKConfiguration Nothing Nothing))
        resetVisibleLibs
        where
            illegalCfgDecl =
                throwError "Illegal declarative item in configuration declaration"
            walkTopConfigItem entLower (L sp item) = atSpan sp $ case item of
                BlockConfig bname useDecls subItems -> do
                    (mArchScope, mKey) <- case stripNameAnnot bname of
                        NSimple archNm -> do
                            st' <- get
                            let key = (entLower, T.toLower archNm)
                            unless (Set.member key (stArchs st'))
                                $ throwError
                                $ "Undeclared architecture '"
                                    ++ T.unpack archNm
                                    ++ "' in block configuration"
                            pure (Map.lookup key (stArchScopes st'), Just key)
                        _ -> pure (Nothing, Nothing)
                    withParentAndCheckedScope mArchScope $ do
                        mapM_ analyze useDecls
                        checkNestedConfigs mKey subItems
                CompConfig{} -> checkNestedConfigs Nothing [L sp item]
            checkNestedConfigs mCurKey cis = do
                _ <- foldM (checkAndTrackCompBindings mCurKey) Set.empty cis
                pure ()
            foldM _ acc [] = pure acc
            foldM f acc (x : xs) = f acc x >>= \acc' -> foldM f acc' xs
            checkAndTrackCompBindings mCurKey boundSet (L sp item) = atSpan sp $ case item of
                BlockConfig bname useDecls subItems -> do
                    let strippedB = stripNameAnnot bname
                    case strippedB of
                        NIndexed _ idxs ->
                            forM_ idxs $ \idx -> do
                                RExpr idxTy _ _ <- inferExpr idx
                                unless (isDiscreteType idxTy) $
                                    throwError
                                        "Generate specification index in block configuration must be of a discrete type"
                        NSlice _ rng -> void (resolveRange rng)
                        _ -> pure ()
                    let bLbl = T.toLower (nameToHeadIdent strippedB)
                    forM_ mCurKey $ \key -> do
                        st' <- get
                        forM_ (Map.lookup key (stArchBlocks st')) $ \bSet ->
                            unless (Set.member bLbl bSet)
                                $ throwError
                                $ "Undeclared block or generate label '"
                                    ++ T.unpack bLbl
                                    ++ "' in block configuration"
                    withParentAndCheckedScope Nothing $ do
                        mapM_ analyze useDecls
                        checkNestedConfigs (fmap (\k -> (snd k, bLbl)) mCurKey) subItems
                    pure boundSet
                CompConfig instList compName mUnit gMap pMap subItems -> do
                    compSyms <- resolveName resolveSubtype (stripNameAnnot compName)
                    st' <- get
                    let compLower = T.toLower (nameToIdent (stripNameAnnot compName))
                        allStackComps =
                            [ s
                            | sc <- stStack st'
                            , s <-
                                Map.findWithDefault [] compLower (scSymbols sc)
                                    ++ concatMap
                                        (Map.findWithDefault [] compLower . scSymbols)
                                        (scUsed sc)
                            ]
                        mCompInfo = case find
                            (\s -> case symKind s of SKComponent{} -> True; _ -> False)
                            (compSyms ++ allStackComps) of
                            Just s | SKComponent cg cp <- symKind s -> Just (cg, cp)
                            _ -> Nothing
                        hasBlockCompInst =
                            maybe
                                False
                                ( \key ->
                                    compLower
                                        `elem` Map.elems
                                            (Map.findWithDefault Map.empty key (stArchInsts st'))
                                )
                                mCurKey
                    when (isNothing mCompInfo && not hasBlockCompInst)
                        $ throwError
                        $ "Undeclared component in component configuration: " ++ show compName
                    boundSet' <- case instList of
                        InstList names -> do
                            let lowNames = map T.toLower names
                            when (length (nub lowNames) /= length lowNames) $
                                throwError
                                    "Duplicate instantiation label in component configuration"
                            forM_ mCurKey $ \key -> do
                                st' <- get
                                forM_ (Map.lookup key (stArchInsts st')) $ \instMap ->
                                    forM_ lowNames $ \ln -> case Map.lookup ln instMap of
                                        Nothing ->
                                            throwError $
                                                "Undeclared instantiation label '"
                                                    ++ T.unpack ln
                                                    ++ "' in component configuration"
                                        Just "" ->
                                            throwError $
                                                "Component configuration cannot bind non-component instantiation '"
                                                    ++ T.unpack ln
                                                    ++ "'"
                                        Just actComp
                                            | actComp /= compLower ->
                                                throwError $
                                                    "Component mismatch in component configuration for instance '"
                                                        ++ T.unpack ln
                                                        ++ "'"
                                        Just _ -> pure ()
                            forM_ lowNames $ \ln ->
                                when (Set.member ln boundSet)
                                    $ throwError
                                    $ "Duplicate component configuration binding for instance: "
                                        ++ T.unpack ln
                            pure (foldl' (flip Set.insert) boundSet lowNames)
                        _ -> pure boundSet
                    forM_ mUnit $ \unit ->
                        validateEntityAspectBinding checkType mCompInfo unit gMap pMap
                    checkNestedConfigs Nothing subItems
                    pure boundSet'
    analyze (CtxItem (L _ item)) = analyze item
    analyze (LDecl decl) = analyze decl

instance Analyze InterfaceDecl where
    analyze = walkInterfaceDecl checkType

instance Analyze Decl where
    analyze = walkDecl checkType inferExpr analyze analyze

instance Analyze ConcurrentStmt where
    analyze = walkConcurrentStmt analyze analyze analyze analyze

instance Analyze SeqStmt where
    analyze = walkSeqStmt analyze analyze

instance Analyze SimultaneousStmt where
    analyze = walkSimultaneousStmt analyze analyze analyze

instance Analyze ContextItem where
    analyze (UseClause names) = mapM_ (walkUseClause resolveSubtype) names
    analyze (LibraryClause idents) = do
        st <- get
        let rScope = rootScope st
        forM_ idents $ \ident -> do
            let lowerId = T.toLower ident
            modify' $ \s ->
                let libs' =
                        if Map.member lowerId (stLibraries s)
                            then stLibraries s
                            else Map.insert lowerId rScope (stLibraries s)
                 in s
                        { stLibraries = libs'
                        , stVisibleLibs = Set.insert lowerId (stVisibleLibs s)
                        }
    analyze (ContextRef names) = mapM_ (analyzeContextRefName Set.empty) names

-- | Analyze a design file with resolutions returned.
analyzeDesignFileWithMap
    :: DesignFile
    -> SymbolTable
    -> Either AnalyzeError (SymbolTable, ResolutionMap)
analyzeDesignFileWithMap df st = do
    st' <- execStateT (runReaderT (analyze decorated) env) st
    pure (st', stResolutions st')
    where
        decorated = decorateDesignFile df
        env = AnalyzerEnv Nothing CtxArchitecture Nothing False False [] 0 Set.empty

-- | Main entry point for semantic analysis.
analyzeDesignFile :: DesignFile -> SymbolTable -> Either AnalyzeError SymbolTable
analyzeDesignFile df st = fst <$> analyzeDesignFileWithMap df st

-- | Analyze decorated units sequentially, preserving file association on error.
analyzeDecoratedUnits
    :: [(FilePath, T.Text, Located DesignUnit)]
    -> SymbolTable
    -> Either (FilePath, T.Text, AnalyzeError) (SymbolTable, ResolutionMap)
analyzeDecoratedUnits units initSt = go units initSt
  where
    baseUsed = scUsed (rootScope initSt)
    env = AnalyzerEnv Nothing CtxArchitecture Nothing False False [] 0 Set.empty
    go [] st = Right (st, stResolutions st)
    go ((file, content, lu@(L _ u)) : rest) st =
        case execStateT (runReaderT (analyze lu) env) st of
            Left err -> Left (file, content, err)
            Right st' ->
                let stNext = case u of
                        CtxItem _ -> st'
                        _ -> setRootUsed baseUsed st'
                 in go rest stNext
