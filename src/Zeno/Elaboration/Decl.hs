{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.Decl
-- Description : Elaboration of VHDL-AMS declarations
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements the elaboration of declarative items in VHDL-AMS,
-- such as signals, variables, types, subtypes, and components.
module Zeno.Elaboration.Decl
    ( -- * Core Declaration Elaboration
      elabRDeclImpl
    , elabSubtypeIndImpl
    , resolvePrefixTypeImpl
    , declareSignalImpl
    , resolveHierarchicalNameImpl
    , resolveHierarchicalInstanceNameImpl
    , elabDefaultValueImpl
    , elabPkgInstanceImpl
    , elabRUnitImpl

      -- * Context and Structural Helpers
    , walkUseClause
    , applyCtxItems
    , importPkgInst
    , importAllPkgInsts
    , elabInterfaceDecl
    , findTerminal
    , unionTerminals
    , initDefaultValue
    , derefType
    )
where

import Control.Monad (foldM, unless, void, when, (>=>))
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (MonadState, get, gets, modify')
import Data.Foldable (forM_, mapM_)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', partition, tails, transpose)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , ForeignAbi (..)
    , ForeignTarget (..)
    , HierarchicalName
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , TextioOp (..)
    , TraceConfig (..)
    , TraceSignal (..)
    , Value (..)
    , toBitVector
    , toLogicVector
    )
import Zeno.Elaboration.Intrinsics (vtypeToTraceType)
import Zeno.Elaboration.Overload
    ( extractSubprogDefsM
    , resolveRSubprogDef
    , resolveSubprogDef
    )
import Zeno.Elaboration.Types
    ( AcSourceDesc (..)
    , BranchInfo (..)
    , ElabEnv (..)
    , ElabState (..)
    , InstanceKey (..)
    , MonadElaborate (..)
    , NameEnvState (..)
    , NatureDescriptor (..)
    , PkgInstance (..)
    , ResolvedSubprogDef (..)
    , SignalStructure (..)
    , StepLimitDesc (..)
    , ToRealDouble (..)
    , allocMem
    , allocMemN
    , emit
    , emitConst
    , esAcSources
    , esArchs
    , esAttributes
    , esBranches
    , esCompConfigs
    , esConfigs
    , esContexts
    , esEntities
    , esEnv
    , esFileInfos
    , esGlobalEnv
    , esGlobalIndex
    , esInitialValues
    , esLimits
    , esMergedAllPkgs
    , esNatures
    , esObjTypes
    , esPackageBodies
    , esPackages
    , esPkgInsts
    , ProtectedLocalEnv (..)
    , esProtectedBodies
    , esProtectedEnvs
    , esProtectedInstances
    , esProtectedSubprogs
    , esQuantities
    , esRefTerminals
    , esSignalStructure
    , esStaticEnv
    , esSubprogDefs
    , esSubprogEnv
    , esSubtypes
    , esTerminals
    , esTraceCfg
    , esTraceMap
    , esTracePaths
    , esTypeEnv
    , esUnitFilePaths
    , esPkgFilePaths
    , insertGlobalObj
    , overNameEnv
    , recordRegMeta
    , setEsAcSources
    , setEsArchs
    , setEsAttributes
    , setEsBranches
    , setEsCompConfigs
    , setEsConfigs
    , setEsContexts
    , setEsEntities
    , setEsEnv
    , setEsFileInfos
    , setEsInitialValues
    , setEsLimits
    , setEsMergedAllPkgs
    , setEsNatures
    , setEsObjTypes
    , setEsPackageBodies
    , setEsPackages
    , setEsPkgInsts
    , setEsProtectedBodies
    , setEsProtectedEnvs
    , setEsProtectedInstances
    , setEsProtectedSubprogs
    , setEsQuantities
    , setEsRefTerminals
    , setEsSignalStructure
    , setEsStaticEnv
    , setEsSubprogDefs
    , setEsTerminals
    , setEsTraceMap
    , setEsTracePaths
    , setEsTypeEnv
    , slotOffset
    , withExpectedType
    , withScopedNameEnv
    )
import Zeno.Elaboration.Utils
    ( applyGenericMapR
    , calcLen
    , derefTypeM
    , designatorToIdent
    , elabRange
    , elabRangeRecordAsRange
    , ensurePackageElaborated
    , extractRecordLeafValues
    , getProtectedTypeName
    , is1DBitVectorType
    , is1DLogicVectorType
    , isComplexName
    , isRangeRecordType
    , mkRExpr
    , nameToIdent
    , packLeafArrayVal
    , processToolDirective
    , recordFieldOffset
    , resolveAliasTarget
    , resolveElabType
    , simplifyIntRange
    , soaRecordArrayInfo
    , speculate
    , stripLibraryPrefix
    , stripNameAnnot
    , stripNameAnnotRec
    , typeSlotCount
    , typeSlotTypes
    )
import Zeno.Frontend.AST
    ( AssocElem (..)
    , BranchList (..)
    , Constraint (..)
    , ContextItem (..)
    , Decl (..)
    , Designator (..)
    , DiscreteRange (..)
    , EntityClass (..)
    , EntityNameList (..)
    , EnumLiteral (..)
    , Expr (..)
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
    , Range (..)
    , RecordElement (..)
    , ResolutionIndication (..)
    , SubnatureInd (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , TypeDef (..)
    , TypeMark (..)
    )
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Pretty (prettyStr)
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

derefType :: ST.VType -> ST.VType
derefType (ST.VAccess t _) = derefType t
derefType t = t

-- | Match a glob pattern with '*' wildcard
matchGlob :: String -> String -> Bool
matchGlob [] [] = True
matchGlob ('*' : ps) xs = any (matchGlob ps) (tails xs)
matchGlob (p : ps) (x : xs) = p == x && matchGlob ps xs
matchGlob _ _ = False

-- | Match an actual signal path against a pattern, segment by segment.
matchHierarchicalName :: HierarchicalName -> HierarchicalName -> Bool
matchHierarchicalName actual pat =
    length actual == length pat
        && and
            ( zipWith
                (\a p -> matchGlob (T.unpack (T.toLower p)) (T.unpack (T.toLower a)))
                actual
                pat
            )

-- | Check whether a given hierarchical path should be observed according to trace config or mark_debug.
isObservedPath :: ElabState -> HierarchicalName -> Bool
isObservedPath s fullName = matchesCfg || hasMarkDebug
    where
        hpath = map T.toLower fullName
        hasMarkDebug = Map.lookup (hpath, "mark_debug") (esAttributes s) == Just (VBool True)
        matchesCfg = case esTraceCfg s of
            TraceAll -> True
            TraceNone -> False
            TraceSignals patterns -> any (matchHierarchicalName fullName) patterns

-- | Register a signal into the elaboration trace map if not already registered.
registerTrace :: MonadElaborate m => HierarchicalName -> MemIndex -> ST.VType -> m ()
registerTrace fullName idx vtype = do
    let !hpath = map T.toLower fullName
    alreadySeen <- gets (Set.member hpath . esTracePaths)
    unless alreadySeen $ do
        let !sig =
                TraceSignal
                    hpath
                    idx
                    (vtypeToTraceType vtype)
                    (T.pack (prettyStr vtype))
                    (calcLen vtype)
        modify' $ \s ->
            setEsTracePaths
                (Set.insert hpath (esTracePaths s))
                (setEsTraceMap (sig : esTraceMap s) s)

-- | Register a signal into the elaboration trace map if it is observed.
registerTraceIfObserved :: MonadElaborate m => HierarchicalName -> MemIndex -> ST.VType -> m ()
registerTraceIfObserved fullName idx vtype = do
    s <- get
    when (isObservedPath s fullName) $
        registerTrace fullName idx vtype

-- | Compute the static length of a discrete range.
evalRangeLength :: MonadElaborate m => ST.VRange -> m Integer
evalRangeLength (ST.VRangeTo e1 e2) =
    (\v1 v2 -> max 0 (v2 - v1 + 1)) <$> evalStaticRInt e1 <*> evalStaticRInt e2
evalRangeLength (ST.VRangeDownto e1 e2) =
    (\v1 v2 -> max 0 (v1 - v2 + 1)) <$> evalStaticRInt e1 <*> evalStaticRInt e2

-- | Elaborate a resolved VHDL declaration item.
elabRDeclImpl :: MonadElaborate m => Located RAST.RDecl -> m ()
elabRDeclImpl (L loc (RAST.RDecl d)) = local (\env -> env{eeLoc = loc}) $ case d of
    RAST.RSigDecl idents subtype _kind mexpr -> lowerSigDecl idents subtype mexpr
    RAST.RVarDecl idents subtype mexpr -> lowerVarDecl idents subtype mexpr
    RAST.RSharedVarDecl idents subtype mexpr -> lowerSharedVarDecl idents subtype mexpr
    RAST.RConstDecl idents subtype mexpr -> lowerConstDecl idents subtype mexpr
    RAST.RAliasDecl name mSubtype target -> lowerAliasDecl name mSubtype target
    RAST.RFileDecl idents subtype mOpenMode mFileName ->
        lowerFileDecl idents subtype mOpenMode mFileName
    RAST.RSubprogDecl spec -> lowerSubprogDecl spec
    RAST.RSubprogBody spec decls stmts -> lowerSubprogBody spec decls stmts
    RAST.RIncompleteTypeDecl ident -> lowerIncompleteTypeDecl ident
    RAST.RTypeDecl ident def -> lowerTypeDecl ident def
    RAST.RSubtypeDecl ident subtyp -> lowerSubtypeDecl ident subtyp
    RAST.RPkgInst name pkgName actuals -> lowerPkgInstDecl name pkgName actuals
    RAST.RCondAnalyzeDecl cond thenDecls elsifs mElse ->
        lowerCondAnalyzeDecl cond thenDecls elsifs mElse
    RAST.RModeViewDecl name _ _ -> lowerModeViewDecl name
    RAST.RToolDirectiveDecl dir mText -> processToolDirective dir mText
    RAST.RTerminalDecl idents subnat -> lowerTerminalDecl idents subnat
    RAST.RFreeQuantityDecl idents subtype mInit mTol mLimit ->
        lowerFreeQuantityDecl idents subtype mInit mTol mLimit
    RAST.RBranchQuantityDecl mAcross mThrough plus minus ->
        lowerBranchQuantityDecl mAcross mThrough plus minus
    RAST.RSourceQuantityDecl idents subtype qSrc ->
        lowerSourceQuantityDecl idents subtype qSrc
    RAST.RNatureDecl ident nDef -> lowerNatureDecl ident nDef
    RAST.RSubnatureDecl ident subnat -> lowerSubnatureDecl ident subnat
    RAST.RStepLimitDecl name rExpr -> do
        qIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName name))
        limIdx <- elabRExpr rExpr
        modify' $ \s -> setEsLimits (StepLimitDesc qIdx limIdx : esLimits s) s
    RAST.RAttributeDecl _ _ -> return ()
    RAST.RAttributeSpec attrName nameList entityClass expr ->
        lowerAttrSpec attrName nameList entityClass expr
    RAST.RConfigurationSpec instList compName instUnit gMap pMap -> do
        let cName = nameToIdent compName
        case instList of
            AST.InstList ids ->
                mapM_
                    ( \instId -> modify' $ \s ->
                        setEsCompConfigs
                            (Map.insert (T.toLower instId) (instUnit, gMap, pMap) (esCompConfigs s))
                            s
                    )
                    ids
            _ ->
                lowerConfigSpec cName instUnit gMap pMap
    RAST.RUseDecl names -> mapM_ walkUseClause names
    _ -> return ()

-- | Store an initial value into the memory slots of a type.
-- Flattens record values into their individual field slots.
storeInitialValue :: MonadElaborate m => MemIndex -> ST.VType -> Value -> m ()
storeInitialValue idx vtype val = do
    actualType <- derefTypeM vtype
    case (actualType, val) of
        (ST.VRecord fields _, VRecordVal m) -> do
            forM_ (zip [0 ..] fields) $ \(fOrd, (fName, fType)) -> do
                case recordFieldOffset fields fName of
                    Just (fOff, _) ->
                        case IM.lookup fOrd m of
                            Just fVal -> storeInitialValue (slotOffset idx fOff) fType fVal
                            Nothing -> do
                                defVal <- elabDefaultValue fType
                                storeInitialValue (slotOffset idx fOff) fType defVal
                    Nothing -> return ()
        (ST.VRecord fields _, VMirrorVal m) -> do
            forM_ fields $ \(fName, fType) -> do
                case recordFieldOffset fields fName of
                    Just (fOff, _) ->
                        case Map.lookup (T.toLower fName) m of
                            Just fVal -> storeInitialValue (slotOffset idx fOff) fType fVal
                            Nothing -> do
                                defVal <- elabDefaultValue fType
                                storeInitialValue (slotOffset idx fOff) fType defVal
                    Nothing -> return ()
        (_, _)
            | Just (_, n, elemType) <- soaRecordArrayInfo actualType -> do
                defElem <- elabDefaultValue elemType
                let elems = case val of
                        VArray xs -> take n (xs ++ repeat defElem)
                        _ -> replicate n defElem
                    cols = transpose (map (extractRecordLeafValues elemType) elems)
                    leafArrTypes = typeSlotTypes actualType
                forM_ (zip3 [0 ..] leafArrTypes cols) $ \(k, leafArrType, colVals) ->
                    storeInitialValue
                        (slotOffset idx k)
                        leafArrType
                        (packLeafArrayVal leafArrType colVals)
        _ -> do
            emit (LoadConst val idx)
            modify' $ \s -> setEsInitialValues (Map.insert idx val (esInitialValues s)) s

-- | Lower a signal declaration with resolved initial value.
lowerSigDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> m ()
lowerSigDecl ["domain"] (SubtypeInd _ (NSimple "domain_type") _) _ = return ()
lowerSigDecl idents subtype mexpr = do
    vtype <- elabSubtypeInd subtype
    forM_ idents $ \i -> do
        idx <- declareSignal i vtype AST.ObjSignal
        forM_ mexpr (initObjWithRExpr idx vtype)

-- | Lower a variable or shared variable declaration with resolved initial value.
lowerVariableDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> m ()
lowerVariableDecl idents subtype mexpr = do
    vtype <- elabSubtypeInd subtype
    forM_ idents $ \i -> do
        idx <- declareSignal i vtype AST.ObjVariable
        forM_ mexpr (initObjWithRExpr idx vtype)

-- | Initialize a declared object statically when possible, falling back to
-- runtime elaboration in the current block (e.g. 'ldInitProcess').
initObjWithRExpr :: MonadElaborate m => MemIndex -> ST.VType -> RAST.RExpr -> m ()
initObjWithRExpr idx vtype rexpr = do
    actualType <- derefTypeM vtype
    let slots = typeSlotCount actualType
    res <- withExpectedType (Just vtype) $ speculate (evalStaticRExpr' (Just vtype) rexpr)
    case res of
        Right val -> storeInitialValue idx vtype val
        Left _ -> do
            valIdx <- withExpectedType (Just vtype) $ elabRExpr rexpr
            if slots == 1
                then emit (Move valIdx idx)
                else emit (CopyMem valIdx idx slots)

-- | Lower a variable declaration with resolved initial value.
lowerVarDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> m ()
lowerVarDecl = lowerVariableDecl

-- | Lower a shared variable declaration with resolved initial value.
lowerSharedVarDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> m ()
lowerSharedVarDecl = lowerVariableDecl

-- | Lower a constant declaration with resolved initial value.
lowerConstDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> m ()
lowerConstDecl idents subtype (Just rexpr) = do
    vtype <- elabSubtypeInd subtype
    actualType <- derefTypeM vtype
    let slots = typeSlotCount actualType
    res <- withExpectedType (Just vtype) $ speculate (evalStaticRExpr' (Just vtype) rexpr)
    case res of
        Right val -> forM_ idents $ \i -> do
            idx <- allocMemN slots
            env <- ask
            let lowerName = T.toLower i
                fullName = eePath env ++ [lowerName]
            modify' $ \s ->
                overNameEnv
                    ( \ne ->
                        insertGlobalObj (map T.toLower fullName) (idx, vtype, AST.ObjConstant) $
                            ne
                                { neStaticEnv = Map.insert lowerName val (neStaticEnv ne)
                                , neObjTypes = Map.insert lowerName vtype (neObjTypes ne)
                                , neEnv =
                                    if slots > 1
                                        then Map.insert lowerName idx (neEnv ne)
                                        else neEnv ne
                                }
                    )
                    s
            storeInitialValue idx vtype val
            recordRegMeta idx vtype
            registerTraceIfObserved fullName idx vtype
        Left _ -> do
            valIdx <- withExpectedType (Just vtype) $ elabRExpr rexpr
            forM_ idents $ \i -> do
                idx <- allocMemN slots
                env <- ask
                let lowerName = T.toLower i
                    fullName = eePath env ++ [lowerName]
                modify' $ \s ->
                    overNameEnv
                        ( \ne ->
                            insertGlobalObj (map T.toLower fullName) (idx, vtype, AST.ObjConstant) $
                                ne
                                    { neObjTypes = Map.insert lowerName vtype (neObjTypes ne)
                                    , neEnv = Map.insert lowerName idx (neEnv ne)
                                    , neStaticEnv = Map.delete lowerName (neStaticEnv ne)
                                    }
                        )
                        s
                if slots == 1
                    then emit (Move valIdx idx)
                    else emit (CopyMem valIdx idx slots)
                recordRegMeta idx vtype
                registerTraceIfObserved fullName idx vtype
lowerConstDecl _ _ Nothing = return ()

-- | Lower conditional analysis declaration construct with resolved sub-trees.
lowerCondAnalyzeDecl
    :: MonadElaborate m
    => RAST.RExpr
    -> [Located RAST.RDecl]
    -> [(RAST.RExpr, [Located RAST.RDecl])]
    -> Maybe [Located RAST.RDecl]
    -> m ()
lowerCondAnalyzeDecl cond thenDecls elsifs mElse = do
    condVal <- evalStaticRBool cond
    if condVal
        then mapM_ elabRDecl thenDecls
        else
            let evalElsifs [] = case mElse of
                    Just elseDecls -> mapM_ elabRDecl elseDecls
                    Nothing -> pure ()
                evalElsifs ((cond', decls) : rest) = do
                    c' <- evalStaticRBool cond'
                    if c' then mapM_ elabRDecl decls else evalElsifs rest
             in evalElsifs elsifs

-- | Lower a subprogram body with resolved local declarations and statements.
lowerSubprogBody
    :: MonadElaborate m => SubprogSpec -> [Located RAST.RDecl] -> [Located RAST.RSeqStmt] -> m ()
lowerSubprogBody spec decls stmts = do
    let name = designatorToIdent (case spec of ProcSpec n _ _ -> n; FuncSpec _ n _ _ _ _ -> n)
        lowerName = T.toLower name
    resolved <- resolveRSubprogDef spec decls stmts
    modify' $ \s ->
        let aliasKeys =
                [ aliasName
                | (aliasName, targetName) <- Map.toList (neAliases (nameEnv s))
                , T.toLower (nameToIdent targetName) == lowerName
                ]
            updateExistingAlias m k = case Map.lookup k m of
                Just existing
                    | any (`sameSubprogProfile` resolved) existing ->
                        upsertSubprogDef k resolved m
                _ -> m
            defs0 = upsertSubprogDef lowerName resolved (esSubprogDefs s)
            defs' = foldl' updateExistingAlias defs0 aliasKeys
         in setEsSubprogDefs defs' s

-- | Compare two resolved subprogram definitions by kind, lowercase name,
-- arity, and elaborated formal/return types (ignoring source 'SrcSpan's).
sameSubprogProfile :: ResolvedSubprogDef -> ResolvedSubprogDef -> Bool
sameSubprogProfile r1 r2 =
    specKey (rsdSpec r1) == specKey (rsdSpec r2)
        && formalTypes r1 == formalTypes r2
        && rsdRetType r1 == rsdRetType r2
    where
        formalTypes = map (\(_, t, _) -> t) . rsdFormals
        specKey (FuncSpec _ n _ ps _ _) = (True, T.toLower (designatorToIdent n), arity ps)
        specKey (ProcSpec n _ ps) = (False, T.toLower (designatorToIdent n), arity ps)
        arity ps = sum [length ids | L _ (IObjDecl _ ids _ _) <- ps]

-- | Insert or update a subprogram definition while preserving any attached
-- 'rsdForeign' attribute across forward declaration and body elaboration.
upsertSubprogDef
    :: Ident
    -> ResolvedSubprogDef
    -> Map.Map Ident [ResolvedSubprogDef]
    -> Map.Map Ident [ResolvedSubprogDef]
upsertSubprogDef key newDef = Map.insertWith (\_ -> merge) key [newDef]
    where
        merge old =
            let inherited =
                    listToMaybe
                        [f | r <- old, sameSubprogProfile r newDef, Just f <- [rsdForeign r]]
                d' =
                    newDef
                        { rsdForeign = case rsdForeign newDef of
                            Just f -> Just f
                            Nothing -> inherited
                        }
                isDeclStub r = null (rsdRDecls r) && null (rsdRStmts r)
                kept =
                    filter
                        ( \r ->
                            not
                                ( sameSubprogProfile r d'
                                    && (rsdSpec r == rsdSpec d' || isDeclStub r)
                                )
                        )
                        old
             in d' : kept

-- | Lower an alias declaration.
lowerAliasDecl :: MonadElaborate m => Name -> Maybe SubtypeInd -> Name -> m ()
lowerAliasDecl name mSubtype target
    | NSignature baseName _ <- stripNameAnnotRec target = do
        ident <- case stripNameAnnotRec name of
            NSimple i -> return i
            _ -> throwError $ "Unsupported alias designator: " ++ show name
        let lowerName = T.toLower ident
            baseLower = T.toLower (nameToIdent baseName)
        -- Avoid self-referencing alias / subprogEnv cycles such as
        -- `alias to_string is std.standard.to_string [...]`.
        unless (lowerName == baseLower) $
            modify' $ overNameEnv $ \ne ->
                let ne1 = ne{neAliases = Map.insert lowerName baseName (neAliases ne)}
                 in case Map.lookup baseLower (neSubprogDefs ne) of
                        Just defs ->
                            ne1
                                { neSubprogDefs =
                                    Map.insertWith (++) lowerName defs (neSubprogDefs ne)
                                }
                        Nothing ->
                            ne1{neSubprogEnv = Map.insert lowerName baseLower (neSubprogEnv ne)}
    | otherwise = do
        ident <- case stripNameAnnotRec name of
            NSimple i -> return i
            _ -> throwError $ "Unsupported alias designator: " ++ show name
        (idx, targetType, cls) <- resolveNameInfo target
        vtype <- case mSubtype of
            Just sub -> elabSubtypeInd sub
            Nothing -> return targetType
        env <- ask
        resolvedTarget <- resolveAliasTarget target
        s0 <- get
        let lowerName = T.toLower ident
            targetLower = T.toLower (nameToIdent resolvedTarget)
            fullName = map T.toLower (eePath env ++ [lowerName])
            -- Distinguish real negative subprogram-local indices (present in esEnv)
            -- from the -1 sentinel returned for esStaticEnv constants.
            isRealReg =
                not (isComplexName resolvedTarget)
                    && (idx >= 0 || Map.member targetLower (esEnv s0))
            mStaticTarget =
                if not isRealReg && not (isComplexName resolvedTarget)
                    then Map.lookup targetLower (esStaticEnv s0)
                    else Nothing
        (finalIdx, keepReg) <- case mStaticTarget of
            Just staticVal -> do
                actualVt <- derefTypeM vtype
                let slots = typeSlotCount actualVt
                aliasIdx <- allocMemN slots
                storeInitialValue aliasIdx vtype staticVal
                recordRegMeta aliasIdx vtype
                return (aliasIdx, True)
            Nothing ->
                return (idx, isRealReg)
        modify' $ \s' ->
            overNameEnv
                ( \ne ->
                    let ne1 =
                            ne
                                { neEnv =
                                    if keepReg
                                        then Map.insert lowerName finalIdx (neEnv ne)
                                        else neEnv ne
                                , neStaticEnv =
                                    if keepReg
                                        then Map.delete lowerName (neStaticEnv ne)
                                        else neStaticEnv ne
                                , neAliases = Map.insert lowerName target (neAliases ne)
                                , neObjTypes = Map.insert lowerName vtype (neObjTypes ne)
                                }
                     in if keepReg
                            then insertGlobalObj fullName (finalIdx, vtype, cls) ne1
                            else ne1
                )
                s'

-- | Lower a file declaration with resolved expressions.
lowerFileDecl
    :: MonadElaborate m => [Ident] -> SubtypeInd -> Maybe RAST.RExpr -> Maybe RAST.RExpr -> m ()
lowerFileDecl idents subtype mOpenMode mFileName = do
    vt <- elabSubtypeInd subtype
    env <- ask
    forM_ idents $ \i -> do
        let vtype = case vt of
                ST.VFile _ _ -> vt
                _ -> ST.VFile vt Nothing
        idx <- declareSignal i vtype AST.ObjFile
        if eeInSubprog env
            then case mFileName of
                Just rexpr -> do
                    nameReg <- elabRExpr rexpr
                    modeReg <- case mOpenMode of
                        Just mRExpr -> elabRExpr mRExpr
                        Nothing -> emitConst (VEnum 0)
                    emit
                        ( Call
                            (NativeIntrinsic (IntrinTextio TioFileOpen))
                            [idx, nameReg, modeReg]
                            (-1)
                        )
                Nothing ->
                    emit (LoadConst (VFile (-1)) idx)
            else do
                mOpenVal <- mapM evalStaticRExpr mOpenMode
                mNameVal <- mapM evalStaticRExpr mFileName
                modify' $ \s ->
                    setEsFileInfos (IM.insert idx (mOpenVal, mNameVal) (esFileInfos s)) s

-- | Lower a subprogram specification declaration.
lowerSubprogDecl :: MonadElaborate m => SubprogSpec -> m ()
lowerSubprogDecl spec = do
    let name = designatorToIdent (case spec of ProcSpec n _ _ -> n; FuncSpec _ n _ _ _ _ -> n)
    resolved <- resolveRSubprogDef spec [] []
    modify' $ \s ->
        setEsSubprogDefs (upsertSubprogDef (T.toLower name) resolved (esSubprogDefs s)) s

-- | Lower an incomplete type declaration.
lowerIncompleteTypeDecl :: MonadElaborate m => Ident -> m ()
lowerIncompleteTypeDecl ident =
    modify' $ \s ->
        setEsTypeEnv (Map.insert (T.toLower ident) (ST.VIncomplete ident) (esTypeEnv s)) s

-- | Lower a type definition declaration.
lowerTypeDecl :: MonadElaborate m => Ident -> TypeDef -> m ()
lowerTypeDecl ident def = do
    vtype <- case def of
        TRecord elems -> do
            let processElem (RElem ids subtyp _) = do
                    vt <- elabSubtypeInd subtyp
                    return $ map (\i -> (T.toLower i, vt)) ids
                processElem _ = return []
            fields <- concat <$> mapM processElem elems
            return $ ST.VRecord fields (Just ident)
        TArray ranges subtyp -> do
            vt <- elabSubtypeInd subtyp
            let elabConstr (IndexDiscrete dr) =
                    ST.VIndexDiscrete <$> (elabDiscreteRange dr >>= simplifyIntRange)
                elabConstr (IndexUnconstrained _) = return ST.VIndexUnconstrained
            constrs <- mapM elabConstr ranges
            return $ ST.VArray constrs vt (Just ident)
        TEnum lits -> do
            let vt = ST.VEnum lits (Just ident)
            forM_ (zip lits [0 ..]) $ \(lit, idx) -> case lit of
                ELId litIdent -> modify' $ \s ->
                    setEsStaticEnv (Map.insert (T.toLower litIdent) (VEnum idx) (esStaticEnv s)) $
                        setEsObjTypes (Map.insert (T.toLower litIdent) vt (esObjTypes s)) s
                ELChar _ -> return ()
            return vt
        TInteger _ -> return $ ST.VInteger Nothing (Just ident)
        TFloat _ -> return $ ST.VReal Nothing (Just ident)
        TInterface _ _ -> return $ ST.VInterface (Just ident)
        TView _ _ -> return $ ST.VInterface (Just ident)
        TAccess subtype -> do
            vt <- elabSubtypeInd subtype
            return $ ST.VAccess vt (Just ident)
        TPhysical _ _ _ -> return $ ST.VPhysical Nothing "" [] (Just ident)
        TProtected _ _ -> return $ ST.VProtected ident Nothing
        TInstantiated _ _ -> return $ ST.VProtected ident Nothing
        TProtectedBody decls -> do
            let lowerIdent = T.toLower ident
            (subprogs, localEnv) <- withScopedNameEnv id $ do
                baseNe <- gets nameEnv
                mapM_ (elabProtectedNonVarDecl True) decls
                afterNe <- gets nameEnv
                defs <- extractSubprogDefsM decls
                let ple =
                        ProtectedLocalEnv
                            { pleTypeEnv = Map.difference (neTypeEnv afterNe) (neTypeEnv baseNe)
                            , pleStaticEnv =
                                Map.difference (neStaticEnv afterNe) (neStaticEnv baseNe)
                            , pleObjTypes =
                                Map.difference (neObjTypes afterNe) (neObjTypes baseNe)
                            , pleSubtypes =
                                Map.difference (neSubtypes afterNe) (neSubtypes baseNe)
                            , pleSubprogEnv =
                                Map.difference (neSubprogEnv afterNe) (neSubprogEnv baseNe)
                            , pleAliases =
                                Map.difference (neAliases afterNe) (neAliases baseNe)
                            }
                return (defs, ple)
            modify' $ \s ->
                setEsProtectedBodies (Map.insert lowerIdent decls (esProtectedBodies s)) $
                    setEsProtectedEnvs (Map.insert lowerIdent localEnv (esProtectedEnvs s)) $
                        setEsProtectedSubprogs
                            (Map.insert lowerIdent subprogs (esProtectedSubprogs s))
                            s
            return $ ST.VProtected ident Nothing
        TFile (TypeMark _) ->
            return $ ST.VFile (ST.VString Nothing Nothing) Nothing
    modify' $ \s -> setEsTypeEnv (Map.insert (T.toLower ident) vtype (esTypeEnv s)) s

-- | Lower a subtype declaration.
lowerSubtypeDecl :: MonadElaborate m => Ident -> SubtypeInd -> m ()
lowerSubtypeDecl ident subtyp@(SubtypeInd mRes parentName _) = do
    s0 <- get
    vtypeRaw <- elabSubtypeInd subtyp
    let parentIdent = T.toLower (nameToIdent parentName)
        isOverloadedResFn = case mRes of
            Just (ResFunc rn) ->
                let lrn = T.toLower (nameToIdent rn)
                 in lrn `elem` ["resolved", "resolved_max", "resolved_min"]
                        || case Map.lookup lrn (esSubtypes s0) of
                            Just existing -> existing /= parentIdent
                            Nothing -> False
            _ -> False
        -- Preserve the subtype name instead of overwriting it with an overloaded
        -- resolution function name (which collides across std_logic, integer,
        -- boolean, etc. in OSVVM ResolutionPkg).
        vtype = if isOverloadedResFn then setResolution (Just ident) vtypeRaw else vtypeRaw
    modify' $ \s ->
        let sub1 = Map.insert (T.toLower ident) parentIdent (esSubtypes s)
            sub2 = case mRes of
                Just (ResFunc rn)
                    | not isOverloadedResFn ->
                        Map.insertWith
                            (\_ old -> old)
                            (T.toLower (nameToIdent rn))
                            parentIdent
                            sub1
                _ -> sub1
         in overNameEnv
                ( \ne ->
                    ne
                        { neTypeEnv = Map.insert (T.toLower ident) vtype (neTypeEnv ne)
                        , neSubtypes = sub2
                        }
                )
                s

-- | Lower a package instantiation declaration.
lowerPkgInstDecl :: MonadElaborate m => Ident -> Name -> [RAST.RAssocElem] -> m ()
lowerPkgInstDecl name pkgName actuals = do
    inst <- elabPkgInstance (nameToIdent pkgName) actuals
    modify' $ \s -> setEsPkgInsts (Map.insert (T.toLower name) inst (esPkgInsts s)) s

-- | Lower a mode view declaration.
lowerModeViewDecl :: MonadElaborate m => Ident -> m ()
lowerModeViewDecl name =
    modify' $ \s ->
        setEsTypeEnv (Map.insert (T.toLower name) (ST.VInterface Nothing) (esTypeEnv s)) s

-- | Lower a terminal declaration (AMS).
lowerTerminalDecl :: MonadElaborate m => [Ident] -> SubnatureInd -> m ()
lowerTerminalDecl idents (SubnatureInd subnatureName _) =
    forM_ idents $ \i -> do
        idx <- allocMem
        env <- ask
        let fullName = map T.toLower (eePath env ++ [i])
            vtype = ST.VTerminal (Just (nameToIdent subnatureName))
        modify' $ \s' ->
            setEsTerminals (Map.insertWith (\_ old -> old) fullName fullName (esTerminals s')) $
                overNameEnv
                    ( \ne ->
                        insertGlobalObj fullName (idx, vtype, AST.ObjTerminal) $
                            ne
                                { neEnv = Map.insert (T.toLower i) idx (neEnv ne)
                                , neObjTypes = Map.insert (T.toLower i) vtype (neObjTypes ne)
                                }
                    )
                    s'

-- | Lower a free quantity declaration (AMS).
lowerFreeQuantityDecl
    :: MonadElaborate m
    => [Ident]
    -> SubtypeInd
    -> Maybe RAST.RExpr
    -> Maybe RAST.RExpr
    -> Maybe RAST.RExpr
    -> m ()
lowerFreeQuantityDecl idents subtype mInit _mTol mLimit = do
    vt <- elabSubtypeInd subtype
    actualVt <- derefTypeM vt
    forM_ idents $ \i -> do
        idx <- declareSignal i vt AST.ObjQuantity
        env <- ask
        let fullName = map T.toLower (eePath env ++ [i])
        registerQuantitySlots fullName idx actualVt mInit
        forM_ mLimit $ \limRExpr -> do
            limIdx <- elabRExpr limRExpr
            modify' $ \s' -> setEsLimits (StepLimitDesc idx limIdx : esLimits s') s'

-- | Register scalar or composite quantity slots in 'esQuantities' and 'neGlobalEnv'.
registerQuantitySlots
    :: MonadElaborate m
    => HierarchicalName
    -> MemIndex
    -> ST.VType
    -> Maybe RAST.RExpr
    -> m ()
registerQuantitySlots fullName idx actualVt mInit = case actualVt of
    ST.VRecord fields _ -> do
        forM_ mInit $ \initRExpr -> do
            res <- speculate (evalStaticRExpr' (Just actualVt) initRExpr)
            case res of
                Right val -> storeInitialValue idx actualVt val
                Left _ -> return ()
        forM_ fields $ \(fName, fType) ->
            case recordFieldOffset fields fName of
                Just (fOff, _) -> do
                    let fSlot = slotOffset idx fOff
                        fPath = fullName ++ [T.toLower fName]
                    modify' $ \s' ->
                        setEsQuantities (fPath : esQuantities s') $
                            overNameEnv (insertGlobalObj fPath (fSlot, fType, AST.ObjQuantity)) s'
                Nothing -> return ()
    ST.VArray [ST.VIndexDiscrete rng] elemType _ -> do
        indices <- case rng of
            ST.VRangeTo e1 e2 ->
                (\v1 v2 -> [v1 .. v2]) <$> evalStaticRInt e1 <*> evalStaticRInt e2
            ST.VRangeDownto e1 e2 ->
                (\v1 v2 -> [v1, v1 - 1 .. v2]) <$> evalStaticRInt e1 <*> evalStaticRInt e2
        let n = length indices
        elemBase <- allocMemN n
        forM_ (zip [0 ..] indices) $ \(off, k) -> do
            let eSlot = slotOffset elemBase off
                ePath = fullName ++ [T.pack (show k)]
            emit (LoadConst (VReal 0.0) eSlot)
            modify' $ \s' ->
                setEsInitialValues (Map.insert eSlot (VReal 0.0) (esInitialValues s'))
                    $ setEsQuantities (ePath : esQuantities s')
                    $ overNameEnv (insertGlobalObj ePath (eSlot, elemType, AST.ObjQuantity)) s'
        let elemStructs = [SScalar (slotOffset elemBase off) | off <- [0 .. n - 1]]
        modify' $ \s' ->
            setEsSignalStructure (Map.insert idx (SArray elemStructs) (esSignalStructure s')) s'
    _ -> do
        forM_ mInit $ \initRExpr -> do
            res <- speculate (evalStaticRExpr' (Just actualVt) initRExpr)
            case res of
                Right val -> storeInitialValue idx actualVt val
                Left _ -> do
                    initIdx <- elabRExpr initRExpr
                    emit (Move initIdx idx)
        modify' $ \s' -> setEsQuantities (fullName : esQuantities s') s'

-- | Lower a branch quantity declaration (AMS).
lowerBranchQuantityDecl
    :: MonadElaborate m => Maybe BranchList -> Maybe BranchList -> Name -> Maybe Name -> m ()
lowerBranchQuantityDecl mAcross mThrough plus minus = do
    let vt = ST.VReal Nothing Nothing
        elabBranchList Nothing = return []
        elabBranchList (Just (BranchList ids _ mInit)) =
            forM ids $ \i -> do
                idx <- declareSignal i vt AST.ObjQuantity
                forM_ mInit $ \initExpr -> do
                    initRE <- mkRExpr initExpr
                    res <- speculate (evalStaticRExpr' (Just vt) initRE)
                    case res of
                        Right val -> storeInitialValue idx vt val
                        Left _ -> do
                            initIdx <- elabRExpr initRE
                            emit (Move initIdx idx)
                env <- ask
                let fullName = map T.toLower (eePath env ++ [i])
                modify' $ \s' -> setEsQuantities (fullName : esQuantities s') s'
                return fullName
    aPaths <- elabBranchList mAcross
    tPaths <- elabBranchList mThrough
    bInfo <-
        BranchInfo aPaths tPaths
            <$> resolveHierarchicalName plus
            <*> mapM resolveHierarchicalName minus
    modify' $ \s -> setEsBranches (bInfo : esBranches s) s

-- | Lower a nature declaration (AMS).
lowerNatureDecl :: MonadElaborate m => Ident -> AST.NatureDef -> m ()
lowerNatureDecl ident (AST.NBase (AST.TypeMark across) (AST.TypeMark through) mRef) = do
    let desc = NatureDescriptor (nameToIdent across) (nameToIdent through)
    modify' $ \s ->
        setEsNatures (Map.insert (T.toLower ident) desc (esNatures s)) s
    forM_ mRef $ \refIdent -> do
        modify' $ \s -> setEsRefTerminals (T.toLower refIdent : esRefTerminals s) s
        lowerTerminalDecl [refIdent] (SubnatureInd (NSimple ident) Nothing)
lowerNatureDecl _ _ = return ()

-- | Lower a subnature declaration (AMS).
lowerSubnatureDecl :: MonadElaborate m => Ident -> SubnatureInd -> m ()
lowerSubnatureDecl ident (SubnatureInd natureName _) = do
    mDef <- gets (Map.lookup (T.toLower (nameToIdent natureName)) . esNatures)
    forM_ mDef $ \def ->
        modify' $ \s' -> setEsNatures (Map.insert (T.toLower ident) def (esNatures s')) s'

-- | Lower a source quantity declaration (AMS).
lowerSourceQuantityDecl :: MonadElaborate m => [Ident] -> SubtypeInd -> AST.QuantitySource -> m ()
lowerSourceQuantityDecl idents subtype qSrc = do
    vtype <- elabSubtypeInd subtype
    let (magExpr, mPhaseExpr) = case qSrc of
            AST.QSpectrum mag phase -> (mag, phase)
            AST.QNoise mag -> (mag, Nothing)
    forM_ idents $ \i -> do
        idx <- declareSignal i vtype AST.ObjQuantity
        magRE <- mkRExpr magExpr
        res <- speculate (evalStaticRExpr' (Just vtype) magRE)
        case res of
            Right val -> storeInitialValue idx vtype val
            Left _ -> do
                magIdx <- elabRExpr magRE
                emit (Move magIdx idx)
        case qSrc of
            AST.QSpectrum _ _ -> do
                rMag <- speculate (evalStaticRExpr magRE)
                rPhase <-
                    maybe
                        (pure (Right (VReal 0.0)))
                        (\p -> mkRExpr p >>= speculate . evalStaticRExpr)
                        mPhaseExpr
                let magVal = case rMag of
                        Right v | Just m <- toRealDouble v -> m
                        _ -> 1.0
                    phaseVal = case rPhase of
                        Right v | Just p <- toRealDouble v -> p
                        _ -> 0.0
                modify' $ \s ->
                    setEsAcSources
                        (AcSourceDesc idx magVal phaseVal : esAcSources s)
                        s
            _ -> pure ()

-- | Lower an attribute specification with resolved expression.
lowerAttrSpec :: MonadElaborate m => Ident -> EntityNameList -> EntityClass -> RAST.RExpr -> m ()
lowerAttrSpec attrName nameList entityClass rexpr = do
    s <- get
    env <- ask
    val <- evalStaticRExpr rexpr
    let findObjects
            :: EntityClass
            -> Map.Map HierarchicalName (MemIndex, ST.VType, AST.ObjectClass)
            -> [HierarchicalName]
        findObjects cls globEnv = Map.keys $ Map.filter (matchClass cls) globEnv
        matchClass ECEntity _ = True
        matchClass ECSignal (_, _, AST.ObjSignal) = True
        matchClass ECVariable (_, _, AST.ObjVariable) = True
        matchClass ECConstant (_, _, AST.ObjConstant) = True
        matchClass _ _ = False
        targets = case nameList of
            EntityNameList names ->
                map
                    ( \tn -> case stripNameAnnotRec tn of
                        NSimple i -> eePath env ++ [T.toLower i]
                        _ -> []
                    )
                    names
            EntityOthers -> findObjects entityClass (esGlobalEnv s)
            EntityAll -> findObjects entityClass (esGlobalEnv s)
    forM_ (filter (not . null) targets) $ \hpath -> do
        modify' $ \s' ->
            setEsAttributes (Map.insert (hpath, T.toLower attrName) val (esAttributes s')) s'
        when (T.toLower attrName == "mark_debug" && val == VBool True) $ do
            st <- get
            case Map.lookup hpath (esGlobalEnv st) of
                Just (idx, vtype, _) -> registerTrace hpath idx vtype
                Nothing -> return ()
    when (T.toLower attrName == "foreign" && entityClass `elem` [ECFunction, ECProcedure]) $
        attachForeignAttr nameList entityClass val

-- | Extract text from an evaluated static attribute value.
attrValueToText :: Value -> Maybe T.Text
attrValueToText (VString t) = Just t
attrValueToText (VArray cs) = T.pack <$> mapM toChar cs
    where
        toChar (VEnum i) | i >= 0 && i <= fromEnum (maxBound :: Char) = Just (toEnum i)
        toChar _ = Nothing
attrValueToText _ = Nothing

-- | Parse GHDL/NVC @VHPIDIRECT [<lib>] <symbol>@ foreign attribute text.
parseVhpiDirectSpec :: T.Text -> Either String ForeignTarget
parseVhpiDirectSpec raw = case T.words (T.strip raw) of
    [kw, sym]
        | T.toUpper kw == "VHPIDIRECT"
        , not (T.null sym) ->
            Right (ForeignTarget AbiVhpiDirect Nothing sym)
    [kw, lib, sym]
        | T.toUpper kw == "VHPIDIRECT"
        , not (T.null lib)
        , not (T.null sym) ->
            Right (ForeignTarget AbiVhpiDirect (Just lib) sym)
    _ ->
        Left $ "Unsupported foreign attribute specification: " ++ show raw

-- | Attach parsed 'ForeignTarget' metadata to matching subprogram definitions.
attachForeignAttr :: MonadElaborate m => EntityNameList -> EntityClass -> Value -> m ()
attachForeignAttr nameList entityClass val = case attrValueToText val of
    Nothing -> throwError $ "Foreign attribute value must be a static string, got: " ++ show val
    Just specTxt -> case parseVhpiDirectSpec specTxt of
        Left err -> throwError err
        Right fTarget -> do
            s <- get
            let subNames = case nameList of
                    EntityNameList names ->
                        [T.toLower (nameToIdent (stripNameAnnotRec tn)) | tn <- names]
                    _ -> []
                matchesClass r = case (entityClass, rsdSpec r) of
                    (ECFunction, FuncSpec{}) -> True
                    (ECProcedure, ProcSpec{}) -> True
                    _ -> False
                attach r = if matchesClass r then r{rsdForeign = Just fTarget} else r
                keys =
                    concat
                        [ let mapped = Map.findWithDefault nm nm (esSubprogEnv s)
                           in if mapped == nm then [nm] else [nm, mapped]
                        | nm <- subNames
                        , not (T.null nm)
                        ]
                updateDefs defs = foldl' (\m k -> Map.adjust (map attach) k m) defs keys
            modify' $ \s' -> setEsSubprogDefs (updateDefs (esSubprogDefs s')) s'

-- | Lower a component configuration specification.
lowerConfigSpec
    :: MonadElaborate m => Ident -> InstUnit -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
lowerConfigSpec compName instUnit gMap pMap =
    modify' $ \s ->
        setEsCompConfigs
            (Map.insert (T.toLower compName) (instUnit, gMap, pMap) (esCompConfigs s))
            s

initDefaultValue :: MonadElaborate m => MemIndex -> ST.VType -> AST.ObjectClass -> m ()
initDefaultValue idx vtype cls = do
    s <- get
    actualType <- derefTypeM vtype
    case (getProtectedTypeName s vtype, getProtectedTypeName s actualType) of
        (Just typeName, _) -> do
            (instVal, varMap) <- instantiateProtected typeName
            emit (LoadConst instVal idx)
            modify' $ \s' ->
                setEsProtectedInstances
                    (Map.insert (InstIdx idx) varMap (esProtectedInstances s'))
                    s'
        (_, Just typeName) -> do
            emit (LoadConst (VInt 0) idx)
            (_, varMap) <- instantiateProtected typeName
            modify' $ \s' ->
                setEsProtectedInstances
                    (Map.insert (InstIdx idx) varMap (esProtectedInstances s'))
                    s'
        _ | cls == AST.ObjFile -> return ()
        _ -> do
            registerProtectedSubInstances (InstIdx idx) vtype
            case actualType of
                ST.VRecord fields _ -> do
                    forM_ fields $ \(fName, fType) -> do
                        case recordFieldOffset fields fName of
                            Just (fOff, _) -> initDefaultValue (slotOffset idx fOff) fType cls
                            Nothing -> return ()
                _
                    | Just _ <- soaRecordArrayInfo actualType ->
                        forM_ (zip [0 ..] (typeSlotTypes actualType)) $ \(k, leafArrType) ->
                            initDefaultValue (slotOffset idx k) leafArrType cls
                _ -> do
                    res <- speculate (elabDefaultValue vtype)
                    case res of
                        Right defVal -> do
                            emit (LoadConst defVal idx)
                            modify' $ \s' ->
                                setEsInitialValues (Map.insert idx defVal (esInitialValues s')) s'
                        Left err -> case vtype of
                            ST.VArray [ST.VIndexDiscrete rng] elemType _ ->
                                elabDynamicArrayInit idx rng elemType
                            ST.VString (Just rng) _ ->
                                elabDynamicArrayInit idx rng (ST.VString Nothing (Just "character"))
                            _ ->
                                throwError $
                                    "Unsupported dynamic array variable type: "
                                        ++ show vtype
                                        ++ " (underlying: "
                                        ++ err
                                        ++ ")"

declareSignalImpl :: MonadElaborate m => Ident -> ST.VType -> AST.ObjectClass -> m MemIndex
declareSignalImpl name vtype cls = do
    actualType <- derefTypeM vtype
    let slots = typeSlotCount actualType
    idx <- allocMemN slots
    env <- ask
    let lowerName = T.toLower name
        fullName = eePath env ++ [lowerName]
    modify' $ \s ->
        overNameEnv
            ( \ne ->
                insertGlobalObj (map T.toLower fullName) (idx, vtype, cls) $
                    ne
                        { neEnv = Map.insert lowerName idx (neEnv ne)
                        , neStaticEnv = Map.delete lowerName (neStaticEnv ne)
                        , neObjTypes = Map.insert lowerName vtype (neObjTypes ne)
                        }
            )
            s
    initDefaultValue idx vtype cls
    recordRegMeta idx vtype
    registerTraceIfObserved fullName idx vtype
    return idx

-- | Elaborate non-variable declarations inside a protected type body
-- (types, subtypes, constants, aliases, files) into the current scope.
-- During type-declaration phase (@isTypePhase = True@), non-static constant
-- initializers (such as impure constructor functions) are deferred to instantiation.
elabProtectedNonVarDecl :: MonadElaborate m => Bool -> Located Decl -> m ()
elabProtectedNonVarDecl isTypePhase (L _ d) = case d of
    TypeDecl ident def -> lowerTypeDecl ident def
    IncompleteTypeDecl ident -> lowerIncompleteTypeDecl ident
    SubtypeDecl ident sub -> lowerSubtypeDecl ident sub
    ConstDecl idents sub mExpr
        | isTypePhase -> do
            -- Ignore non-static/impure constructor constants during header scan.
            res <- speculate $ do
                mRExpr <- traverse mkRExpr mExpr
                case mRExpr of
                    Just rexpr -> do
                        vt <- elabSubtypeInd sub
                        val <- withExpectedType (Just vt) (evalStaticRExpr' (Just vt) rexpr)
                        return (Just (vt, val))
                    Nothing -> return Nothing
            case res of
                Right (Just (vt, val)) ->
                    modify' $ overNameEnv $ \ne ->
                        ne
                            { neStaticEnv =
                                foldl'
                                    (\m i -> Map.insert (T.toLower i) val m)
                                    (neStaticEnv ne)
                                    idents
                            , neObjTypes =
                                foldl'
                                    (\m i -> Map.insert (T.toLower i) vt m)
                                    (neObjTypes ne)
                                    idents
                            }
                _ -> return ()
        | otherwise -> do
            mRExpr <- traverse mkRExpr mExpr
            lowerConstDecl idents sub mRExpr
    SubprogBody spec ds ss
        | not isTypePhase -> do
            def <- resolveSubprogDef spec ds ss
            let lowerName = T.toLower $ case spec of
                    ProcSpec n _ _ -> designatorToIdent n
                    FuncSpec _ n _ _ _ _ -> designatorToIdent n
            modify' $ overNameEnv $ \ne ->
                ne{neSubprogDefs = Map.insertWith (++) lowerName [def] (neSubprogDefs ne)}
        | otherwise -> return ()
    AliasDecl name mSub target -> lowerAliasDecl name mSub target
    FileDecl idents sub mMode mName -> do
        mRMode <- traverse mkRExpr mMode
        mRName <- traverse mkRExpr mName
        lowerFileDecl idents sub mRMode mRName
    _ -> return ()

-- | Compute internal 0-based offset from a VHDL index and array type
instantiateProtected :: MonadElaborate m => Ident -> m (Value, Map.Map Text (MemIndex, ST.VType))
instantiateProtected typeName = do
    s <- get
    case Map.lookup (T.toLower typeName) (esProtectedBodies s) of
        Just decls -> do
            varInfo <- withScopedNameEnv id $ concat <$> mapM elabProtectedBodyDecl decls
            let varMap = Map.fromList [(name, idx) | (name, (idx, _)) <- varInfo]
                varInfoMap = Map.fromList varInfo
            return (VProtectedVal varMap, varInfoMap)
        Nothing -> return (VProtectedVal Map.empty, Map.empty)
  where
    elabProtectedBodyDecl ld@(L _ (VarDecl{})) = extractInternalVar ld
    elabProtectedBodyDecl ld@(L _ (ConstDecl{})) = do
        baseEnv <- gets esEnv
        elabProtectedNonVarDecl False ld
        afterNe <- gets nameEnv
        return
            [ (k, (idx, vt))
            | (k, idx) <- Map.toList (Map.difference (neEnv afterNe) baseEnv)
            , Just vt <- [Map.lookup k (neObjTypes afterNe)]
            ]
    elabProtectedBodyDecl ld = elabProtectedNonVarDecl False ld >> return []

applyConstraints :: ST.VType -> [ST.VIndexConstraint] -> ST.VType
applyConstraints (ST.VArray _ elemType name) newConstrs = ST.VArray newConstrs elemType name
applyConstraints (ST.VInteger _ r) [ST.VIndexDiscrete rng] = ST.VInteger (Just rng) r
applyConstraints (ST.VReal _ r) [ST.VIndexDiscrete rng] = ST.VReal (Just rng) r
applyConstraints (ST.VPhysical _ n u r) [ST.VIndexDiscrete rng] = ST.VPhysical (Just rng) n u r
applyConstraints t _ = t

findTerminal :: MonadState ElabState m => HierarchicalName -> m HierarchicalName
findTerminal name = do
    s <- get
    case Map.lookup name (esTerminals s) of
        Nothing -> return name -- Not in DSU yet, it's its own root
        Just parent | parent == name -> return name
        Just parent -> do
            root <- findTerminal parent
            -- Path compression
            modify' $ \s' -> setEsTerminals (Map.insert name root (esTerminals s')) s'
            return root

elabInterfaceDecl :: MonadElaborate m => Located InterfaceDecl -> m MemIndex
elabInterfaceDecl (L _ (IObjDecl mObjClass idents mode mExpr)) = case mode of
    IntfNature (SubnatureInd subnatureName _) -> do
        forM_ idents $ \i -> do
            s <- get
            env <- ask
            let lowerName = T.toLower i
                fullName = map T.toLower (eePath env ++ [i])
            case Map.lookup lowerName (esEnv s) of
                Just existingIdx | existingIdx >= 0 -> return ()
                _ -> do
                    idx <- allocMem
                    let vtype = ST.VTerminal (Just (nameToIdent subnatureName))
                    modify' $ \s' ->
                        setEsTerminals (Map.insertWith (\_ old -> old) fullName fullName (esTerminals s')) $
                            overNameEnv
                                ( \ne ->
                                    insertGlobalObj fullName (idx, vtype, AST.ObjTerminal) $
                                        ne
                                            { neEnv = Map.insert lowerName idx (neEnv ne)
                                            , neObjTypes =
                                                Map.insert lowerName vtype (neObjTypes ne)
                                            }
                                )
                                s'
        return (-1)
    IntfMode _ subtype -> do
        vtype <- elabSubtypeInd subtype
        forM_ mExpr $ \expr -> do
            re <- mkRExpr expr
            val <- evalStaticRExpr' (Just vtype) re
            forM_ idents $ \i ->
                modify' $ \s -> setEsStaticEnv (Map.insert (T.toLower i) val (esStaticEnv s)) s
        idxs <- forM idents $ \i -> do
            s <- get
            env <- ask
            let lowerName = T.toLower i
                fullName = eePath env ++ [lowerName]
            idx <- case Map.lookup lowerName (esEnv s) of
                Just existingIdx | existingIdx >= 0 -> return existingIdx
                _ -> do
                    let objCls = fromMaybe AST.ObjSignal mObjClass
                    newIdx <- declareSignal i vtype objCls
                    when (objCls == AST.ObjQuantity) $
                        modify' $
                            \s' -> setEsQuantities (map T.toLower fullName : esQuantities s') s'
                    return newIdx
            registerTraceIfObserved fullName idx vtype
            return idx
        return (case idxs of (x : _) -> x; [] -> (-1))
    _ -> throwError "Unsupported interface mode during elaboration"
elabInterfaceDecl i = throwError $ "Unsupported interface declaration kind: " ++ show i

unionTerminals :: MonadElaborate m => HierarchicalName -> HierarchicalName -> m ()
unionTerminals n1 n2 = do
    (root1, root2) <- (,) <$> findTerminal n1 <*> findTerminal n2
    when (root1 /= root2) $
        modify' $
            \s -> setEsTerminals (Map.insert root1 root2 (esTerminals s)) s

resolvePrefixTypeImpl :: MonadElaborate m => Name -> m ST.VType
resolvePrefixTypeImpl = fmap (\(_, vt, _) -> vt) . resolveNameInfo

elabExprAsDiscreteRange :: MonadElaborate m => Expr -> m ST.VRange
elabExprAsDiscreteRange (EAnnotated _ inner) = elabExprAsDiscreteRange inner
elabExprAsDiscreteRange (EName name) = case stripNameAnnot name of
    NAttr prefix attr mExpr -> elabRange (RangeAttr (NAttr prefix attr mExpr))
    _ -> do
        vtype <- resolveElabType name
        case vtype of
            ST.VInteger (Just rng) _ -> return rng
            ST.VInteger Nothing _ ->
                return $
                    ST.VRangeTo
                        (RAST.untypedRExpr (RAST.RLit (LInt (-2147483648) Nothing)))
                        (RAST.untypedRExpr (RAST.RLit (LInt 2147483647 Nothing)))
            ST.VReal (Just rng) _ -> return rng
            ST.VPhysical (Just rng) _ _ _ -> return rng
            ST.VArray [ST.VIndexDiscrete rng] _ _ -> return rng
            ST.VEnum lits _ ->
                return $
                    ST.VRangeTo
                        (RAST.untypedRExpr (RAST.RLit (LInt 0 Nothing)))
                        ( RAST.untypedRExpr
                            (RAST.RLit (LInt (fromIntegral $ length lits - 1) Nothing))
                        )
            ST.VRecord fields _ | isRangeRecordType fields -> elabRangeRecordAsRange name
            _ ->
                throwError $
                    "Expression as discrete range must resolve to discrete type, got: "
                        ++ show vtype
elabExprAsDiscreteRange e = throwError $ "Unsupported expression as discrete range: " ++ show e

elabAndApplyConstraint :: MonadElaborate m => ST.VType -> Constraint -> m ST.VType
elabAndApplyConstraint (ST.VInteger _ name) (CRange r) = do
    vrng <- elabRange r
    return $ ST.VInteger (Just vrng) name
elabAndApplyConstraint (ST.VReal _ name) (CRange r) = do
    vrng <- elabRange r
    return $ ST.VReal (Just vrng) name
elabAndApplyConstraint (ST.VArray _ elemTy name) (CRange r) = do
    vrng <- elabRange r >>= simplifyIntRange
    return $ ST.VArray [ST.VIndexDiscrete vrng] elemTy name
elabAndApplyConstraint (ST.VArray _ elemTy name) (CIndex ranges mElemConst) = do
    vrngs <- mapM (\r -> ST.VIndexDiscrete <$> (elabDiscreteRange r >>= simplifyIntRange)) ranges
    elemTy' <- case mElemConst of
        Just ec -> elabAndApplyConstraint elemTy ec
        Nothing -> return elemTy
    return $ ST.VArray vrngs elemTy' name
elabAndApplyConstraint (ST.VArray indices elemTy name) (CElement sub) = do
    constrainedElem <- elabAndApplyConstraint elemTy sub
    return $ ST.VArray indices constrainedElem name
elabAndApplyConstraint (ST.VRecord fields name) (CRecord fieldConstraints) = do
    let updateField (ident, ty) = do
            let mConst = lookupByLower ident fieldConstraints
            case mConst of
                Just c -> do
                    constrainedTy <- elabAndApplyConstraint ty c
                    return (ident, constrainedTy)
                Nothing -> return (ident, ty)
    newFields <- mapM updateField fields
    return $ ST.VRecord newFields name
    where
        lookupByLower key list =
            let lowerKey = T.toLower key
             in lookup lowerKey [(T.toLower k, v) | (k, v) <- list]
elabAndApplyConstraint t _ = return t

-- | Applies a resolution indication to a VType.
applyResolutionIndication :: Maybe ResolutionIndication -> ST.VType -> ST.VType
applyResolutionIndication Nothing t = t
applyResolutionIndication (Just (ResFunc fnName)) t =
    setResolution (Just (nameToIdent fnName)) t
applyResolutionIndication (Just (ResArray rInd)) (ST.VArray constrs elemType arrName) =
    let elemType' = applyResolutionIndication (Just rInd) elemType
     in ST.VArray constrs elemType' arrName
applyResolutionIndication (Just (ResArray (ResFunc fnName))) t =
    setResolution (Just (nameToIdent fnName)) t
applyResolutionIndication (Just (ResRecord resMap)) (ST.VRecord fields recName) =
    let lowerMap = [(T.toLower k, v) | (k, v) <- resMap]
        updateField (fName, fType) =
            case lookup (T.toLower fName) lowerMap of
                Just rInd -> (fName, applyResolutionIndication (Just rInd) fType)
                Nothing -> (fName, fType)
     in ST.VRecord (map updateField fields) recName
applyResolutionIndication _ t = t

elabSubtypeIndImpl :: MonadElaborate m => SubtypeInd -> m ST.VType
elabSubtypeIndImpl (SubtypeInd mRes name mConstr) = do
    let (baseName, extraRanges) = case stripNameAnnotRec name of
            NIndexed b exprs -> (b, Just (Left exprs))
            NSlice b rng -> (b, Just (Right rng))
            _ -> (name, Nothing)
    baseType <- resolveElabType baseName
    let typeWithRes = applyResolutionIndication mRes baseType
    res <- case (mConstr, extraRanges) of
        (Just constr, _) -> elabAndApplyConstraint typeWithRes constr
        (Nothing, Just (Left exprs)) -> do
            vrngs <-
                mapM
                    (\e -> ST.VIndexDiscrete <$> (elabExprAsDiscreteRange e >>= simplifyIntRange))
                    exprs
            return $ applyConstraints typeWithRes vrngs
        (Nothing, Just (Right rng)) -> do
            vrng <- elabRange rng >>= simplifyIntRange
            return $ applyConstraints typeWithRes [ST.VIndexDiscrete vrng]
        _ -> return typeWithRes
    return res

extractInternalVar :: MonadElaborate m => Located Decl -> m [(Text, (MemIndex, ST.VType))]
extractInternalVar (L _ (VarDecl idents subtyp mExpr)) = do
    vt <- elabSubtypeInd subtyp
    actualVt <- derefTypeM vt
    let slots = typeSlotCount actualVt
    indices <-
        mapM
            ( \i -> do
                idx <- allocMemN slots
                case mExpr of
                    Just expr -> do
                        re <- mkRExpr expr
                        initObjWithRExpr idx vt re
                    Nothing -> case actualVt of
                        ST.VRecord{} -> initDefaultValue idx vt AST.ObjVariable
                        ST.VProtected{} -> initDefaultValue idx vt AST.ObjVariable
                        _ -> do
                            res <- speculate (elabDefaultValue vt)
                            case res of
                                Right defVal -> storeInitialValue idx vt defVal
                                Left _ -> case actualVt of
                                    ST.VArray [ST.VIndexDiscrete rng] elemType _ ->
                                        elabDynamicArrayInit idx rng elemType
                                    ST.VString (Just rng) _ ->
                                        elabDynamicArrayInit
                                            idx
                                            rng
                                            (ST.VString Nothing (Just "character"))
                                    _ ->
                                        throwError $
                                            "Unsupported dynamic array variable type: " ++ show vt
                let lowerName = T.toLower i
                modify' $ overNameEnv $ \ne ->
                    ne
                        { neEnv = Map.insert lowerName idx (neEnv ne)
                        , neStaticEnv = Map.delete lowerName (neStaticEnv ne)
                        , neObjTypes = Map.insert lowerName vt (neObjTypes ne)
                        }
                return (lowerName, (idx, vt))
            )
            idents
    return indices
extractInternalVar _ = return []

elabDynamicArrayInit :: MonadElaborate m => MemIndex -> ST.VRange -> ST.VType -> m ()
elabDynamicArrayInit destIdx rng elemType = do
    defVal <- elabDefaultValue elemType
    let (low, high) = case rng of
            ST.VRangeTo e1 e2 -> (e1, e2)
            ST.VRangeDownto e1 e2 -> (e2, e1)
    idxLow <- elabRExpr low
    idxHigh <- elabRExpr high
    diffIdx <- allocMem
    emit (BinOp OpSubInt idxHigh idxLow diffIdx)
    oneIdx <- emitConst (VInt 1)
    lenIdx <- allocMem
    emit (BinOp OpAddInt diffIdx oneIdx lenIdx)
    emit (InitArray destIdx lenIdx defVal)

setResolution :: Maybe Ident -> ST.VType -> ST.VType
setResolution Nothing t = t
setResolution r t = case t of
    ST.VInteger rng _ -> ST.VInteger rng r
    ST.VReal rng _ -> ST.VReal rng r
    ST.VPhysical rng u s _ -> ST.VPhysical rng u s r
    ST.VEnum lits _ -> ST.VEnum lits r
    ST.VArray c it _ -> ST.VArray c it r
    ST.VRecord f _ -> ST.VRecord f r
    ST.VAccess it _ -> ST.VAccess it r
    ST.VFile it _ -> ST.VFile it r
    ST.VString rng _ -> ST.VString rng r
    ST.VInterface _ -> ST.VInterface r
    ST.VSubprogram p rt _ -> ST.VSubprogram p rt r
    ST.VNature _ -> ST.VNature r
    ST.VTerminal _ -> ST.VTerminal r
    ST.VQuantity it _ -> ST.VQuantity it r
    _ -> t

resolveHierarchicalPath :: MonadElaborate m => HierarchicalName -> Name -> m HierarchicalName
resolveHierarchicalPath currentPath origName =
    case mBaseName of
        Nothing -> return (map T.toLower startPath)
        Just baseName -> do
            relPath <- go baseName
            let path = if isAbs baseName then relPath else startPath ++ relPath
            return (map T.toLower path)
    where
        n' = stripNameAnnotRec (stripLibraryPrefix origName)
        basePath = stripProc currentPath
        (parents, mBaseName) = countParents n'
        startPath = dropParents parents basePath

        stripProc xs = case reverse xs of
            (lst : revRest) | "proc" `T.isPrefixOf` lst -> reverse revRest
            _ -> xs

        dropParents n xs
            | n <= 0 = xs
            | otherwise = reverse (drop n (reverse xs))

        isAbs (NSimple "") = True -- .path
        isAbs (NSimple "@") = True -- @lib.pkg
        isAbs (NSelected p _) = isAbs p
        isAbs (NIndexed p _) = isAbs p
        isAbs (NSlice p _) = isAbs p
        isAbs _ = False

        countParents (NSimple "^") = (1, Nothing)
        countParents (NSelected (NSimple "^") i) = (1, Just (NSimple i))
        countParents (NSelected p i)
            | c > 0 = (c, Just $ maybe (NSimple i) (`NSelected` i) mb)
            | otherwise = (0, Just $ NSelected p i)
            where
                (c, mb) = countParents p
        countParents other = (0, Just other)

        go (NSimple "@") = return []
        go (NSimple "") = return []
        go (NSimple i) = return [i]
        go (NSelected prefix i) = (++ [i]) <$> go prefix
        go (NIndexed prefix exprs) = do
            p <- go prefix
            idxs <- mapM (mkRExpr >=> evalStaticRInt) exprs
            let idxStr = T.intercalate "," (map (T.pack . show) idxs)
            return $ case reverse p of
                (lst : revRest) -> reverse revRest ++ [lst <> "(" <> idxStr <> ")"]
                [] -> []
        go _ = throwError $ "Unsupported hierarchical name: " ++ show origName

resolveHierarchicalNameImpl :: MonadElaborate m => Name -> m HierarchicalName
resolveHierarchicalNameImpl n = do
    s <- get
    env <- ask
    case stripNameAnnotRec (stripLibraryPrefix n) of
        NSimple name
            | Just idx <- Map.lookup (T.toLower name) (esEnv s)
            , idx >= 0
            , Just (path, _) <- IM.lookup idx (esGlobalIndex s) ->
                return path
        NSelected prefix field
            | NSimple baseName <- stripNameAnnotRec prefix
            , Just idx <- Map.lookup (T.toLower baseName) (esEnv s)
            , idx >= 0
            , Just (basePath, _) <- IM.lookup idx (esGlobalIndex s) ->
                return (basePath ++ [T.toLower field])
        NIndexed prefix exprs
            | NSimple baseName <- stripNameAnnotRec prefix
            , Just idx <- Map.lookup (T.toLower baseName) (esEnv s)
            , idx >= 0
            , Just (basePath, _) <- IM.lookup idx (esGlobalIndex s) -> do
                idxs <- mapM (mkRExpr >=> evalStaticRInt) exprs
                let idxStr = T.intercalate "," (map (T.pack . show) idxs)
                return $ case reverse basePath of
                    (lst : revRest) -> reverse revRest ++ [lst <> "(" <> idxStr <> ")"]
                    [] -> []
        _ -> resolveHierarchicalPath (eePath env) n

resolveHierarchicalInstanceNameImpl :: MonadElaborate m => Name -> m HierarchicalName
resolveHierarchicalInstanceNameImpl n = do
    env <- ask
    resolveHierarchicalPath (eeInstPath env) n

elabDefaultValueImpl :: MonadElaborate m => ST.VType -> m Value
elabDefaultValueImpl vt_raw = do
    vt <- derefTypeM vt_raw
    case vt of
        ST.VInteger _ _ -> return $ VInt 0
        ST.VReal _ _ -> return $ VReal 0.0
        ST.VPhysical _ _ _ _ -> return $ VTime 0
        ST.VEnum _ _ -> return $ VEnum 0
        ST.VString (Just rng) _ -> do
            len <- evalRangeLength rng
            return $ VString (T.replicate (fromIntegral len) " ")
        ST.VString Nothing _ -> return $ VString " "
        ST.VFile _ _ -> return $ VFile (-1)
        ST.VAccess _ _ -> return (VHeapRef 0)
        ST.VArray (ST.VIndexDiscrete rng : rest) elemType name -> do
            len <- evalRangeLength rng
            let subType = if null rest then elemType else ST.VArray rest elemType name
            val <- elabDefaultValueImpl subType
            let arrType = ST.VArray (ST.VIndexDiscrete rng : rest) elemType name
                elems = replicate (fromIntegral len) val
            return $ packArrayValue arrType elems
        arr@(ST.VArray _ _ _) -> return $ packArrayValue arr []
        ST.VRecord fields _ -> do
            vals <- IM.fromList . zip [0 ..] <$> mapM (\(_, t) -> elabDefaultValueImpl t) fields
            return $ VRecordVal vals
        _ -> do
            s <- get
            case getProtectedTypeName s vt of
                Just typeName -> fst <$> instantiateProtected typeName
                Nothing -> return $ VInt 0
    where
        packArrayValue arrType elems
            | is1DBitVectorType arrType = toBitVector elems
            | is1DLogicVectorType arrType = toLogicVector elems
            | otherwise = VArray elems

elabPkgInstanceImpl :: MonadElaborate m => Ident -> [RAST.RAssocElem] -> m PkgInstance
elabPkgInstanceImpl pkgName gMap = do
    s <- get
    let lowerPkg = T.toLower pkgName
    case Map.lookup lowerPkg (esPackages s) of
        Just (L loc (RAST.RPackageDecl _ mGenerics decls)) -> do
            let file =
                    Map.findWithDefault
                        (Map.findWithDefault "" loc (esUnitFilePaths s))
                        lowerPkg
                        (esPkgFilePaths s)
                oldPkgs = esPkgInsts s
                oldEnv = esEnv s
                oldProtBodies = esProtectedBodies s
                oldProtSubprogs = esProtectedSubprogs s
                oldProtEnvs = esProtectedEnvs s
                bodyDecls = Map.findWithDefault [] lowerPkg (esPackageBodies s)
                localProtNames =
                    Set.fromList
                        [ T.toLower tName
                        | L _ (RAST.RDecl (RAST.RTypeDecl tName (TProtected _ _))) <-
                            decls ++ bodyDecls
                        ]
                instPrefix =
                    lowerPkg <> "$" <> T.pack (show (Map.size oldProtSubprogs)) <> "."
                renameProt (ST.VProtected pn m)
                    | Set.member (T.toLower pn) localProtNames =
                        ST.VProtected (instPrefix <> T.toLower pn) m
                renameProt (ST.VAccess t m) = ST.VAccess (renameProt t) m
                renameProt (ST.VArray cs el m) = ST.VArray cs (renameProt el) m
                renameProt (ST.VRecord fs m) =
                    ST.VRecord [(fn, renameProt ft) | (fn, ft) <- fs] m
                renameProt t = t
                renameDef d =
                    d
                        { rsdFormals = [(fn, renameProt ft, fd) | (fn, ft, fd) <- rsdFormals d]
                        , rsdRetType = renameProt <$> rsdRetType d
                        }
            local (\e -> e{eeLoc = loc, eeFilePath = file}) $ do
                inst <- withScopedNameEnv id $ do
                    baseNe <- gets nameEnv
                    forM_ mGenerics (`applyGenericMapR` gMap)
                    mapM_ elabRDecl decls
                    let isSharedVarDecl (L _ (RAST.RDecl RAST.RSharedVarDecl{})) = True
                        isSharedVarDecl _ = False
                        isSubprogBodyDecl (L _ (RAST.RDecl RAST.RSubprogBody{})) = True
                        isSubprogBodyDecl _ = False
                        (earlyBodyDecls, restBodyDecls) = span (not . isSharedVarDecl) bodyDecls
                        (lateSubprogBodies, lateOtherDecls) = partition isSubprogBodyDecl restBodyDecls
                    mapM_ elabRDecl earlyBodyDecls
                    -- Register package-body subprogram definitions before
                    -- instantiating shared variables whose protected-body
                    -- initializers may call them (e.g. OSVVM AlertLogStruct).
                    mapM_ elabRDecl lateSubprogBodies
                    mapM_ elabRDecl lateOtherDecls
                    finalState <- get
                    let finalNe = nameEnv finalState
                        tagPkg d = case rsdPackage d of
                            Nothing -> d{rsdPackage = Just lowerPkg}
                            Just _ -> d
                        hasProts = not (Set.null localProtNames)
                        renameMap m =
                            if hasProts then Map.map renameProt m else m
                        renameDefMap m =
                            if hasProts then Map.map (map renameDef) m else m
                        pkgLocalEnv =
                            ProtectedLocalEnv
                                { pleTypeEnv =
                                    renameMap (Map.difference (neTypeEnv finalNe) (neTypeEnv baseNe))
                                , pleStaticEnv =
                                    Map.difference (neStaticEnv finalNe) (neStaticEnv baseNe)
                                , pleObjTypes =
                                    renameMap (Map.difference (neObjTypes finalNe) (neObjTypes baseNe))
                                , pleSubtypes =
                                    Map.difference (neSubtypes finalNe) (neSubtypes baseNe)
                                , pleSubprogEnv =
                                    Map.difference (neSubprogEnv finalNe) (neSubprogEnv baseNe)
                                , pleAliases =
                                    Map.difference (neAliases finalNe) (neAliases baseNe)
                                }
                        mergePle inner outer =
                            ProtectedLocalEnv
                                { pleTypeEnv = Map.union (pleTypeEnv inner) (pleTypeEnv outer)
                                , pleStaticEnv = Map.union (pleStaticEnv inner) (pleStaticEnv outer)
                                , pleObjTypes = Map.union (pleObjTypes inner) (pleObjTypes outer)
                                , pleSubtypes = Map.union (pleSubtypes inner) (pleSubtypes outer)
                                , pleSubprogEnv =
                                    Map.union (pleSubprogEnv inner) (pleSubprogEnv outer)
                                , pleAliases = Map.union (pleAliases inner) (pleAliases outer)
                                }
                    when hasProts $ do
                        let rekey f oldM curM =
                                foldl'
                                    ( \acc pt ->
                                        let acc1 = case Map.lookup pt curM of
                                                Just v -> Map.insert (instPrefix <> pt) (f v) acc
                                                Nothing -> acc
                                         in case Map.lookup pt oldM of
                                                Just oldV -> Map.insert pt oldV acc1
                                                Nothing -> Map.delete pt acc1
                                    )
                                    curM
                                    (Set.toList localProtNames)
                        modify' $ \st ->
                            setEsProtectedBodies
                                (rekey id oldProtBodies (esProtectedBodies st))
                                $ setEsProtectedEnvs
                                    (rekey (`mergePle` pkgLocalEnv) oldProtEnvs (esProtectedEnvs st))
                                $ setEsProtectedSubprogs
                                    ( rekey
                                        (Map.map (map tagPkg))
                                        oldProtSubprogs
                                        (esProtectedSubprogs st)
                                    )
                                    st
                    let ownStaticEnv =
                            Map.differenceWith
                                (\newV oldV -> if newV == oldV then Nothing else Just newV)
                                (neStaticEnv finalNe)
                                (neStaticEnv baseNe)
                    return
                        PkgInstance
                            { piStaticEnv = ownStaticEnv
                            , piTypeEnv = renameMap (esTypeEnv finalState)
                            , piSubprogDefs =
                                renameDefMap (Map.map (map tagPkg) (esSubprogDefs finalState))
                            , piObjTypes = renameMap (esObjTypes finalState)
                            , piEnv = Map.difference (esEnv finalState) oldEnv
                            }
                modify' $ setEsPkgInsts oldPkgs
                return inst
        _ -> throwError $ "Generic package not found: " ++ T.unpack pkgName

elabRUnitImpl :: MonadElaborate m => Located RAST.RDesignUnit -> m ()
elabRUnitImpl lu@(L loc u) = do
    s <- get
    let file = Map.findWithDefault "" loc (esUnitFilePaths s)
    local (\env -> env{eeLoc = loc, eeFilePath = file}) $ case u of
        RAST.REntityDecl name _ _ _ _ ->
            modify' $ \s' -> (setEsEntities (Map.insert (T.toLower name) lu (esEntities s')) s')
        RAST.RArchBody _ ent _ _ ->
            modify' $ \s' ->
                (setEsArchs (Map.insertWith (flip (++)) (T.toLower ent) [lu] (esArchs s')) s')
        RAST.RPackageDecl name _ _ ->
            modify' $ \s' -> (setEsPackages (Map.insert (T.toLower name) lu (esPackages s')) s')
        RAST.RPackageBody name ds ->
            modify' $ \s' ->
                (setEsPackageBodies (Map.insert (T.toLower name) ds (esPackageBodies s')) s')
        RAST.RConfigurationDecl name _ _ _ ->
            modify' $ \s' -> (setEsConfigs (Map.insert (T.toLower name) lu (esConfigs s')) s')
        RAST.RContextDecl name items ->
            modify' $ \s' ->
                setEsContexts (Map.insert (T.toLower name) items (esContexts s')) s'
        RAST.RPackageInst name pkgName actuals -> do
            ensurePackageElaborated pkgName
            inst <- elabPkgInstance (nameToIdent pkgName) actuals
            modify' $ \s' -> (setEsPkgInsts (Map.insert (T.toLower name) inst (esPkgInsts s')) s')
        RAST.RCtxItem (L _ (UseClause names)) -> mapM_ walkUseClause names
        RAST.RCtxItem (L _ (ContextRef names)) -> mapM_ (walkContextRef Set.empty) names
        RAST.RCtxItem (L _ (LibraryClause _)) -> return ()
        RAST.RLDecl decl -> elabRDecl decl

walkContextRef :: MonadElaborate m => Set.Set Text -> Name -> m ()
walkContextRef visited nameRaw = do
    let ctxName = T.toLower (nameToIdent (stripLibraryPrefix nameRaw))
    unless (Set.member ctxName visited) $ do
        s <- get
        case Map.lookup ctxName (esContexts s) of
            Just items -> mapM_ (elabItem (Set.insert ctxName visited)) items
            Nothing -> return ()
  where
    elabItem seen (L _ (UseClause names)) = mapM_ walkUseClause names
    elabItem seen (L _ (ContextRef names)) = mapM_ (walkContextRef seen) names
    elabItem _ (L _ (LibraryClause _)) = return ()

-- | Apply a unit's preceding context items (use clauses and context references)
-- in declaration order.
applyCtxItems :: MonadElaborate m => [Located ContextItem] -> m ()
applyCtxItems = mapM_ applyOne
  where
    applyOne (L _ (UseClause names)) = mapM_ walkUseClause names
    applyOne (L _ (ContextRef names)) = mapM_ (walkContextRef Set.empty) names
    applyOne (L _ (LibraryClause _)) = return ()

walkUseClause :: MonadElaborate m => Name -> m ()
walkUseClause name_raw = do
    let name = stripLibraryPrefix name_raw
    let (pkgName, selector, pkgPrefixName) = case stripNameAnnotRec name of
            NSelected prefix s -> (T.toLower (nameToIdent prefix), T.toLower s, prefix)
            NSimple n -> (T.toLower n, "all", NSimple n)
            _ -> ("", "", NSimple "")

    unless (T.null pkgName) $ do
        ensurePackageElaborated pkgPrefixName
        s <- get
        case Map.lookup pkgName (esPkgInsts s) of
            Just inst -> importPkgInst inst selector
            Nothing -> return ()

importPkgInst :: MonadElaborate m => PkgInstance -> Ident -> m ()
importPkgInst inst selector =
    modify' $ \s ->
        setEsStaticEnv (Map.union (pick (piStaticEnv inst)) (esStaticEnv s))
            $ setEsTypeEnv (Map.union (pick (piTypeEnv inst)) (esTypeEnv s))
            $ setEsSubprogDefs
                (Map.unionWith mergePkgSubprogs (pick (piSubprogDefs inst)) (esSubprogDefs s))
            $ setEsEnv (Map.union (pick (piEnv inst)) (esEnv s))
            $ setEsObjTypes (Map.union (pick (piObjTypes inst)) (esObjTypes s)) s
    where
        !isAll = selector == "all"
        pick :: Map.Map Ident a -> Map.Map Ident a
        pick m
            | isAll = m
            | otherwise = case Map.lookup selector m of
                Just v -> Map.singleton selector v
                Nothing -> Map.empty

mergePkgSubprogs :: [ResolvedSubprogDef] -> [ResolvedSubprogDef] -> [ResolvedSubprogDef]
mergePkgSubprogs preferred [] = preferred
mergePkgSubprogs preferred [old0] =
    let !key0 = subprogMergeKey old0
     in if any ((== key0) . subprogMergeKey) preferred
            then preferred
            else preferred ++ [old0]
mergePkgSubprogs preferred old =
    let prefKeys = Set.fromList (map subprogMergeKey preferred)
     in preferred ++ filter (\def -> not (Set.member (subprogMergeKey def) prefKeys)) old

subprogMergeKey :: ResolvedSubprogDef -> (Bool, Ident, [ST.VType], Maybe ST.VType)
subprogMergeKey def =
    (isFunc, T.toLower (designatorToIdent n), [ft | (_, ft, _) <- rsdFormals def], rsdRetType def)
  where
    (isFunc, n) = case rsdSpec def of
        FuncSpec _ nm _ _ _ _ -> (True, nm)
        ProcSpec nm _ _ -> (False, nm)

-- | Import fallback package declarations without overriding names already
-- brought into scope by explicit @use@ clauses.
importPkgInstFallback :: MonadElaborate m => PkgInstance -> m ()
importPkgInstFallback inst =
    modify' $ \s ->
        setEsStaticEnv (Map.union (esStaticEnv s) (piStaticEnv inst))
            $ setEsTypeEnv (Map.union (esTypeEnv s) (piTypeEnv inst))
            $ setEsSubprogDefs
                ( Map.unionWith
                    mergePkgSubprogs
                    (esSubprogDefs s)
                    (piSubprogDefs inst)
                )
            $ setEsEnv (Map.union (esEnv s) (piEnv inst))
            $ setEsObjTypes (Map.union (esObjTypes s) (piObjTypes inst)) s

-- | Import all elaborated packages (@\"all\"@) using a cached merged 'PkgInstance' when available.
importAllPkgInsts :: MonadElaborate m => m ()
importAllPkgInsts = do
    s <- get
    merged <- case esMergedAllPkgs s of
        Just p -> return p
        Nothing -> do
            let !p = foldl' mergePkg emptyPkg (Map.elems (esPkgInsts s))
            modify' (setEsMergedAllPkgs (Just p))
            return p
    importPkgInstFallback merged
    where
        emptyPkg = PkgInstance Map.empty Map.empty Map.empty Map.empty Map.empty
        mergePkg acc inst =
            PkgInstance
                { piStaticEnv = Map.union (piStaticEnv inst) (piStaticEnv acc)
                , piTypeEnv = Map.union (piTypeEnv inst) (piTypeEnv acc)
                , piSubprogDefs =
                    Map.unionWith mergePkgSubprogs (piSubprogDefs inst) (piSubprogDefs acc)
                , piObjTypes = Map.union (piObjTypes inst) (piObjTypes acc)
                , piEnv = Map.union (piEnv inst) (piEnv acc)
                }

containsProtected :: ST.VType -> Bool
containsProtected (ST.VProtected _ _) = True
containsProtected (ST.VRecord fields _) = any (containsProtected . snd) fields
containsProtected (ST.VArray _ elemType _) = containsProtected elemType
containsProtected (ST.VAccess t _) = containsProtected t
containsProtected _ = False

registerProtectedSubInstances :: MonadElaborate m => InstanceKey -> ST.VType -> m ()
registerProtectedSubInstances key vtype = do
    let hasProtected = containsProtected vtype
    when hasProtected $ do
        actualType <- derefTypeM vtype
        case actualType of
            ST.VProtected typeName _ -> do
                (_, varInfoMap) <- instantiateProtected typeName
                modify' $ \s' ->
                    ( setEsProtectedInstances
                        (Map.insert key varInfoMap (esProtectedInstances s'))
                        s'
                    )
            ST.VRecord fields _ ->
                mapM_
                    ( \(field, fieldType) ->
                        registerProtectedSubInstances (InstField key field) fieldType
                    )
                    fields
            ST.VArray (ST.VIndexDiscrete rng : rest) elemType name -> do
                len <- evalRangeLength rng
                subType <-
                    if null rest then return elemType else return $ ST.VArray rest elemType name
                mapM_
                    (\i -> registerProtectedSubInstances (InstIndex key i) subType)
                    [1 .. fromIntegral len]
            _ -> return ()
