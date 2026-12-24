{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- |
-- Module      : Zeno.Elaboration.Elaborator
-- Description : Elaborator implementation for VHDL-AMS.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module coordinates the elaboration of a VHDL-AMS DesignFile, instantiating
-- entities, resolving names, generating processes, and setting up initial states.
module Zeno.Elaboration.Elaborator
    ( elaborateDesign
    , elaborateDesignWithMap
    , elaborateRDesign
    , elaborateRDesignWithGenerics
    , elaborateRDesignWithGenericsPkgFiles
    , elaborateDesignState
    , elaborateRDesignState
    , elaborateRDesignStateWithGenerics
    , parseGenericOverrideArg
    , constrainType
    , compileSubprogramImpl
    )
where

import Control.Monad (foldM, unless, when, (>=>))
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (get, gets, modify', put)
import Data.Array (elems, listArray)
import Data.Char (isAlpha, isAlphaNum)
import Data.Foldable (forM_, mapM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (find, foldl', isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
-- Zeno Modules
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.AMS.BranchEquations (synthesizeBranchEquations)
import qualified Zeno.Elaboration.Decl as Decl
import Zeno.Elaboration.Expr
import qualified Zeno.Elaboration.Expr as Expr
import Zeno.Elaboration.IR
import Zeno.Elaboration.Intrinsics (toParamMode)
import qualified Zeno.Elaboration.Overload as Overload
import qualified Zeno.Elaboration.Resolver as Resolver
import qualified Zeno.Elaboration.StaticEval as StaticEval
import Zeno.Elaboration.Stmt
import qualified Zeno.Elaboration.Stmt as Stmt
import qualified Zeno.Elaboration.Structure as Structure
import qualified Zeno.Elaboration.TypeInference as TypeInference
import Zeno.Elaboration.Types
import Zeno.Elaboration.Utils
import Zeno.Frontend (parseExprText)
import Zeno.Frontend.AST hiding
    ( Add
    , And
    , Div
    , EqOp
    , Ge
    , Gt
    , Le
    , Lt
    , Mod
    , Mul
    , Nand
    , Neq
    , Nor
    , Or
    , Pow
    , Rem
    , Sub
    , Xnor
    , Xor
    )
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Pretty (Pretty (..))
import Zeno.Optimization (optimizeElaboratedProcesses, optimizeSubprograms)
import Zeno.Optimization.Allocator
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Elaborates a DesignFile given a TraceConfig and an optional top-level entity.
elaborateDesign :: Bool -> TraceConfig -> Maybe Ident -> DesignFile -> ElaboratedDesign
elaborateDesign optimize config mTopLevel df =
    elaborateDesignWithMap optimize config mTopLevel df Map.empty Map.empty

-- | Elaborates a DesignFile using a ResolutionMap and unit file path mapping,
-- returning the clean 'ElaboratedDesign' facade output.
elaborateDesignWithMap
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> DesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> ElaboratedDesign
elaborateDesignWithMap optimize config mTopLevel df resMap unitFilePaths =
    fst (elaborateDesignState optimize config mTopLevel df resMap unitFilePaths)

-- | Parse a CLI generic override argument of the form @NAME=VALUE@.
-- Splits on the first @=@ so values themselves may contain @=@ (such as VUnit's
-- @runner_cfg@ key-value pairs).
parseGenericOverrideArg :: String -> Either String (Ident, String)
parseGenericOverrideArg raw = case break (== '=') raw of
    ([], _) -> Left $ "Invalid generic override (missing name): " ++ raw
    (_, []) -> Left $ "Invalid generic override (expected NAME=VALUE): " ++ raw
    (nameStr, _ : valStr)
        | not (validIdent nameStr) -> Left $ "Invalid generic name in override: " ++ nameStr
        | otherwise -> Right (T.pack nameStr, valStr)
    where
        validIdent [] = False
        validIdent (c : cs) =
            (isAlpha c || c == '_') && all (\ch -> isAlphaNum ch || ch == '_') cs

-- | Deduplicate generic overrides case-insensitively, keeping the last value.
dedupGenericOverrides :: [(Ident, String)] -> [(Ident, String)]
dedupGenericOverrides = reverse . go Set.empty . reverse
    where
        go _ [] = []
        go seen ((k, v) : rest)
            | Set.member lk seen = go seen rest
            | otherwise = (k, v) : go (Set.insert lk seen) rest
            where
                lk = T.toLower k

-- | Check whether a string literal is already enclosed in double quotes.
isDoubleQuoted :: String -> Bool
isDoubleQuoted ('"' : rest) = case reverse rest of
    ('"' : _) -> True
    _ -> False
isDoubleQuoted _ = False

-- | Return @(lowerName, isStringType)@ for each formal generic object declaration.
extractGenericTypeFlags :: [Located InterfaceDecl] -> Map.Map Ident Bool
extractGenericTypeFlags =
    Map.fromList . concatMap extractOne
    where
        extractOne (L _ (IObjDecl _ names (IntfMode _ (SubtypeInd _ tyName _)) _)) =
            [(T.toLower n, T.toLower (nameToIdent tyName) == "string") | n <- names]
        extractOne _ = []

-- | Elaborates a pre-resolved 'RAST.RDesignFile' directly into 'ElaboratedDesign',
-- skipping any AST-to-RAST conversion inside Elaboration.
elaborateRDesign
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> ElaboratedDesign
elaborateRDesign optimize config mTopLevel rdf resMap unitFilePaths =
    elaborateRDesignWithGenerics optimize config mTopLevel [] rdf resMap unitFilePaths

-- | Elaborates a pre-resolved 'RAST.RDesignFile' with optional CLI generic overrides.
elaborateRDesignWithGenerics
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> [(Ident, String)]
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> ElaboratedDesign
elaborateRDesignWithGenerics optimize config mTopLevel topGenerics rdf resMap unitFilePaths =
    elaborateRDesignWithGenericsPkgFiles
        optimize
        config
        mTopLevel
        topGenerics
        rdf
        resMap
        unitFilePaths
        Map.empty

-- | Elaborates a pre-resolved 'RAST.RDesignFile' with CLI generic overrides
-- and a collision-free package-to-file mapping.
elaborateRDesignWithGenericsPkgFiles
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> [(Ident, String)]
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> Map.Map Ident FilePath
    -> ElaboratedDesign
elaborateRDesignWithGenericsPkgFiles
    optimize
    config
    mTopLevel
    topGenerics
    rdf
    resMap
    unitFilePaths
    pkgFilePaths =
        fst
            ( elaborateRDesignStateWithGenericsPkgFiles
                optimize
                config
                mTopLevel
                topGenerics
                rdf
                resMap
                unitFilePaths
                pkgFilePaths
            )

-- | Internal elaboration entry point returning both 'ElaboratedDesign' and raw
-- 'ElabState' (for white-box unit tests inspecting internal instance tables).
elaborateDesignState
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> DesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> (ElaboratedDesign, ElabState)
elaborateDesignState optimize config mTopLevel df resMap =
    elaborateRDesignState optimize config mTopLevel (RAST.designFileToRDesignFile resMap df) resMap

-- | Internal elaboration entry point operating directly on 'RAST.RDesignFile'.
elaborateRDesignState
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> (ElaboratedDesign, ElabState)
elaborateRDesignState optimize config mTopLevel =
    elaborateRDesignStateWithGenerics optimize config mTopLevel []

-- | Internal elaboration entry point accepting top-level CLI generic overrides.
elaborateRDesignStateWithGenerics
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> [(Ident, String)]
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> (ElaboratedDesign, ElabState)
elaborateRDesignStateWithGenerics
    optimize
    config
    mTopLevel
    topGenerics
    rdf
    resMap
    unitFilePaths =
        elaborateRDesignStateWithGenericsPkgFiles
            optimize
            config
            mTopLevel
            topGenerics
            rdf
            resMap
            unitFilePaths
            Map.empty

elaborateRDesignStateWithGenericsPkgFiles
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> [(Ident, String)]
    -> RAST.RDesignFile
    -> ST.ResolutionMap
    -> Map.Map AST.SrcSpan FilePath
    -> Map.Map Ident FilePath
    -> (ElaboratedDesign, ElabState)
elaborateRDesignStateWithGenericsPkgFiles
    optimize
    config
    mTopLevel
    topGenerics
    (RAST.RDesignFile runits)
    resMap
    unitFilePaths
    pkgFilePaths =
        case res of
            Left err -> error $ "Elaboration failed:\n" ++ err
            Right () -> finalizeResult
        where
            rentities =
                Map.fromList
                    [ (T.toLower name, lu)
                    | lu@(L _ (RAST.REntityDecl name _ _ _ _)) <- runits
                    ]
            rpackages =
                Map.fromList
                    [ (T.toLower name, lu)
                    | lu@(L _ (RAST.RPackageDecl name _ _)) <- runits
                    ]
            rpkgBodies =
                Map.fromList
                    [ (T.toLower name, decls)
                    | L _ (RAST.RPackageBody name decls) <- runits
                    ]
            rarchs =
                Map.fromListWith
                    (flip (++))
                    [ (T.toLower ent, [lu])
                    | lu@(L _ (RAST.RArchBody _ ent _ _)) <- runits
                    ]
            rconfigs =
                Map.fromList
                    [ (T.toLower name, lu)
                    | lu@(L _ (RAST.RConfigurationDecl name _ _ _)) <- runits
                    ]
            (entityCtxItems, archCtxItems) = collectUnitCtxItems runits
              where
                collectUnitCtxItems = go [] Map.empty Map.empty
                go _ eMap aMap [] = (eMap, aMap)
                go pending eMap aMap (L _ u : rest) = case u of
                    RAST.RCtxItem ci -> go (ci : pending) eMap aMap rest
                    RAST.REntityDecl name _ _ _ _ ->
                        go [] (Map.insert (T.toLower name) (reverse pending) eMap) aMap rest
                    RAST.RArchBody an ent _ _ ->
                        go
                            []
                            eMap
                            (Map.insert (T.toLower ent, T.toLower an) (reverse pending) aMap)
                            rest
                    _ -> go [] eMap aMap rest

            simToolVal = VArray (map (VEnum . fromEnum) "SIMULATION")

            initialState =
                overCacheState (\cs -> cs{csTraceCfg = config, csResolutionsMap = resMap})
                    . overUnitEnv
                        ( \ue ->
                            ue
                                { ueEntities = rentities
                                , uePackages = rpackages
                                , uePackageBodies = rpkgBodies
                                , ueArchs = rarchs
                                , ueConfigs = rconfigs
                                , ueEntityCtxItems = entityCtxItems
                                , ueArchCtxItems = archCtxItems
                                , ueUnitFilePaths = unitFilePaths
                                , uePkgFilePaths = pkgFilePaths
                                }
                        )
                    . overNameEnv (\ne -> ne{neStaticEnv = Map.singleton "tool_type" simToolVal})
                    . overIrState (\ir -> ir{irNextProc = 2})
                    $ emptyState

            findInsts = concatMap findInStmt
                where
                    findInStmt (L _ (RAST.RConcStmt (RAST.RInstStmt _ (AST.InstEntity n _) _ _))) =
                        [T.toLower $ nameToIdent n]
                    findInStmt (L _ (RAST.RConcStmt (RAST.RInstStmt _ (AST.InstComponent n) _ _))) =
                        [T.toLower $ nameToIdent n]
                    findInStmt
                        (L _ (RAST.RConcStmt (RAST.RInstStmt _ (AST.InstConfiguration n) _ _))) =
                            [T.toLower $ nameToIdent n]
                    findInStmt (L _ (RAST.RConcStmt (RAST.RGenerateStmt _ (RAST.RGenFor _ _ _ ss)))) =
                        concatMap findInStmt ss
                    findInStmt
                        (L _ (RAST.RConcStmt (RAST.RGenerateStmt _ (RAST.RGenIf conds mElse)))) =
                            concatMap (\(_, _, ss) -> concatMap findInStmt ss) conds
                                ++ maybe [] (\(_, ss) -> concatMap findInStmt ss) mElse
                    findInStmt
                        (L _ (RAST.RConcStmt (RAST.RGenerateStmt _ (RAST.RGenCase _ _ alts)))) =
                            concatMap
                                (\(RAST.RGenerateAlternative _ _ ss) -> concatMap findInStmt ss)
                                alts
                    findInStmt (L _ (RAST.RConcStmt (RAST.RBlockStmt _ _ _ _ ss))) =
                        concatMap findInStmt ss
                    findInStmt _ = []

            allInsts = Set.toList . Set.fromList $ concatMap extractUnits runits
                where
                    extractUnits (L _ (RAST.REntityDecl _ _ _ _ ss)) = findInsts ss
                    extractUnits (L _ (RAST.RArchBody _ _ _ ss)) = findInsts ss
                    extractUnits (L _ (RAST.RConfigurationDecl _ entName _ items)) =
                        T.toLower (nameToIdent entName) : concatMap extractFromConfig items
                    extractUnits _ = []

                    extractFromConfig (L _ (AST.BlockConfig _ _ items)) =
                        concatMap extractFromConfig items
                    extractFromConfig (L _ (AST.CompConfig _ _ mUnit _ _ items)) =
                        current ++ concatMap extractFromConfig items
                        where
                            current = case mUnit of
                                Just (AST.InstEntity n _) -> [T.toLower $ nameToIdent n]
                                Just (AST.InstComponent n) -> [T.toLower $ nameToIdent n]
                                Just (AST.InstConfiguration n) -> [T.toLower $ nameToIdent n]
                                Nothing -> []

            tops = Map.keys rentities ++ Map.keys rconfigs
            priorityTops = filter (`notElem` allInsts) tops
            finalTops
                | Just topName <- mTopLevel = [T.toLower topName]
                | null priorityTops = tops
                | otherwise = priorityTops

            dedupTopGenerics = dedupGenericOverrides topGenerics

            buildTopGenericMap :: Ident -> [Located InterfaceDecl] -> ElabM [RAST.RAssocElem]
            buildTopGenericMap targetName generics
                | null dedupTopGenerics = return []
                | otherwise = do
                    let formalFlags = extractGenericTypeFlags generics
                    mapM (convertOne formalFlags) dedupTopGenerics
                where
                    convertOne formalFlags (gName, rawVal) =
                        case Map.lookup (T.toLower gName) formalFlags of
                            Nothing ->
                                throwError $
                                    "Unknown top-level generic '"
                                        ++ T.unpack gName
                                        ++ "' on '"
                                        ++ T.unpack targetName
                                        ++ "'"
                            Just isStr -> do
                                actualExpr <-
                                    if isStr && not (isDoubleQuoted rawVal)
                                        then pure (AST.ELit (AST.LString (T.pack rawVal)))
                                        else case parseExprText (T.pack rawVal) of
                                            Right e -> pure e
                                            Left err ->
                                                throwError $
                                                    "Invalid value '"
                                                        ++ rawVal
                                                        ++ "' for generic '"
                                                        ++ T.unpack gName
                                                        ++ "': "
                                                        ++ show err
                                let formalRE = RAST.untypedRExpr (RAST.RName (AST.NSimple gName))
                                    actualRE = ST.exprToRExpr resMap actualExpr
                                pure (RAST.RAssocElem (Just formalRE) actualRE)

            elabTop name = do
                s_env <- get
                if Map.member name (esConfigs s_env)
                    then do
                        gMap <- case Map.lookup name (esConfigs s_env) of
                            Just (L _ (RAST.RConfigurationDecl _ entName _ _)) ->
                                case Map.lookup (T.toLower (nameToIdent entName)) (esEntities s_env) of
                                    Just (L _ (RAST.REntityDecl _ generics _ _ _)) ->
                                        buildTopGenericMap name generics
                                    _ -> return []
                            _ -> return []
                        elabConfig name (Just name) gMap []
                    else do
                        gMap <- case Map.lookup name (esEntities s_env) of
                            Just (L _ (RAST.REntityDecl _ generics _ _ _)) ->
                                buildTopGenericMap name generics
                            _ -> return []
                        elabEntity name (Just name) gMap [] Nothing

            elabAction = do
                ((), allInitInsts) <- gatherInstrs $ do
                    modify' (setEsProjectedFlagSlots [] . setEsProjectedValues Map.empty)
                    ensurePackageElaborated (AST.NSimple "standard")
                    Decl.walkUseClause (AST.NSelected (AST.NSimple "standard") "all")
                    mapM_ elabRUnit runits
                    mapM_ elabTop finalTops
                    synthesizeBranchEquations
                    coalesceAssignments
                optimizeSingleDrivers
                addInitProcess allInitInsts
                addResolutionProcess

            optimizeSingleDrivers :: ElabM ()
            optimizeSingleDrivers = do
                s_drv <- get
                let (singleDriversMap, multiDriversMap) =
                        IM.partition (\drvs -> IM.size drvs <= 1) (esDrivers s_drv)
                    singleDriverSubst =
                        Map.fromList
                            [ (driverIdx, sigIdx)
                            | (sigIdx, drvs) <- IM.toList singleDriversMap
                            , driverIdx <- IM.elems drvs
                            , driverIdx /= sigIdx
                            , driverIdx >= 0
                            , sigIdx >= 0
                            ]
                    substitutedProcs
                        | Map.null singleDriverSubst = esProcesses s_drv
                        | otherwise = renameRegs singleDriverSubst (esProcesses s_drv)
                    substitutedSubprogs
                        | Map.null singleDriverSubst = esSubprogIR s_drv
                        | otherwise = renameRegs singleDriverSubst (esSubprogIR s_drv)
                    filteredResolutions =
                        Map.filterWithKey
                            (\sigIdx _ -> IM.member sigIdx multiDriversMap)
                            (esResolutions s_drv)
                modify' $
                    setEsSubprogIR substitutedSubprogs
                        . setEsProcesses substitutedProcs
                        . setEsDrivers multiDriversMap
                        . setEsResolutions filteredResolutions

            addInitProcess :: [Instr] -> ElabM ()
            addInitProcess allInitInsts = do
                s <- get
                let driverInitInsts =
                        [ LoadConst val driverIdx
                        | (sigIdx, drivers) <- IM.toList (esDrivers s)
                        , driverIdx <- IM.elems drivers
                        , let val = Map.findWithDefault (VInt 0) sigIdx (esInitialValues s)
                        ]
                    finalInitInsts = allInitInsts ++ driverInitInsts
                unless (null finalInitInsts) $ do
                    let insts = finalInitInsts ++ [Wait [] Nothing]
                        newProc =
                            Process
                                0
                                ["initialization"]
                                ProcRunning
                                0
                                (listArray (0, length insts - 1) insts)
                                (listArray (0, -1) [])
                                (listArray (0, -1) [])
                                (listArray (0, -1) [])
                                []
                                0
                                0
                                Nothing
                                IS.empty
                                (esRegTypes s)
                                (esRegWidths s)
                    modify' $ \st -> setEsProcesses (newProc : esProcesses st) st

            addResolutionProcess :: ElabM ()
            addResolutionProcess = do
                s <- get
                unless (Map.null (esResolutions s)) $ do
                    let resInsts =
                            [ Resolve (resolveKindFromIdent resFn) (IM.elems drivers) sigIdx
                            | (sigIdx, drivers) <- IM.toList (esDrivers s)
                            , Just resFn <- [Map.lookup sigIdx (esResolutions s)]
                            ]
                        allDrivers = concatMap IM.elems (IM.elems (esDrivers s))
                    unless (null resInsts) $ do
                        let insts =
                                resInsts ++ [Wait allDrivers Nothing, Jump (-(length resInsts + 1))]
                            resProc =
                                Process
                                    1
                                    ["resolution"]
                                    ProcRunning
                                    0
                                    (listArray (0, length insts - 1) insts)
                                    (listArray (0, -1) [])
                                    (listArray (0, -1) [])
                                    (listArray (0, -1) [])
                                    []
                                    0
                                    0
                                    Nothing
                                    IS.empty
                                    (esRegTypes s)
                                    (esRegWidths s)
                        modify' $ \st -> setEsProcesses (resProc : esProcesses st) st

            (res, finalState) = runElabM elabAction emptyEnv initialState

            finalizeResult = (elabDesign, finalStateOut_)
                where
                    elabDesign =
                        ElaboratedDesign
                            { edMemSize = totalProcMem
                            , edProcesses = finalProcs
                            , edSubprograms = subprogMapOut
                            , edFileInfos = esFileInfos finalState_
                            , edDrivers = esDrivers finalState_
                            , edTraceMap = esTraceMap finalState_
                            , edGlobalSyms =
                                Map.fromList
                                    [ (path, reg)
                                    | (path, (reg, _, _)) <- Map.toList (esGlobalEnv finalState_)
                                    ]
                            , edInitialValues = esInitialValues finalState_
                            , edAttributes = esAttributes finalState_
                            , edAMS =
                                ElabAMSData
                                    { amsRawProcesses = esProcesses finalState_
                                    , amsQuantities = esQuantities finalState_
                                    , amsBranches = esBranches finalState_
                                    , amsDAEs = esDAEs finalState_
                                    , amsBranchDAEs = esBranchDAEs finalState_
                                    , amsNodePotentials = esNodePotentials finalState_
                                    , amsNodeContribs = esNodeContribs finalState_
                                    , amsTerminals = esTerminals finalState_
                                    , amsRefTerminals = esRefTerminals finalState_
                                    , amsLimits = esLimits finalState_
                                    , amsSlewDescs = esSlewDescs finalState_
                                    , amsRampDescs = esRampDescs finalState_
                                    , amsZtfDescs = esZtfDescs finalState_
                                    , amsAcSources = esAcSources finalState_
                                    , amsDotCanonical = esDotCanonical finalState_
                                    , amsDomainReg = esDomainReg finalState_
                                    , amsFreqReg = esFreqReg finalState_
                                    }
                            }
                    finalState_ =
                        setEsTraceMap (reverse (esTraceMap finalState))
                            . overIrState
                                ( \ir ->
                                    ir
                                        { irProcesses = reverse (esProcesses finalState)
                                        , irQuantities = reverse (esQuantities finalState)
                                        , irBranches = reverse (esBranches finalState)
                                        , irDAEs = reverse (esDAEs finalState)
                                        , irBranchDAEs = reverse (esBranchDAEs finalState)
                                        }
                                )
                            $ finalState
                    finalStateOut_
                        | optimize =
                            setEsSubprogIR
                                (optimizeSubprograms (esSubprogIR finalState_))
                                finalState_
                        | otherwise = finalState_
                    subprogMapOut
                        | optimize =
                            Map.fromList
                                [ (subRenderedName sub', sub')
                                | sub' <- Map.elems (esSubprogIR finalStateOut_)
                                ]
                        | otherwise = subprogMap
                    nextMem_initial = esNextMem finalState_
                    daeInstructions = concat (esDAEs finalState_ ++ esBranchDAEs finalState_)
                    daeRegs =
                        concatMap
                            (\inst -> getUses inst ++ maybe [] (: []) (getDef inst))
                            daeInstructions
                    amsExtraRegs =
                        [ idx
                        | qPath <- esQuantities finalState_
                        , Just (idx, _, _) <- [Map.lookup qPath (esGlobalEnv finalState_)]
                        ]
                            ++ Map.elems (esNodePotentials finalState_)
                            ++ Map.elems (esNodeContribs finalState_)
                            ++ IM.keys (esDotCanonical finalState_)
                            ++ IM.elems (esDotCanonical finalState_)
                            ++ concatMap (\l -> [sldQuantity l, sldLimit l]) (esLimits finalState_)
                            ++ concatMap
                                (\s -> [slewSrc s, slewRise s, slewFall s, slewDest s])
                                (esSlewDescs finalState_)
                            ++ concatMap
                                (\r -> [rampSig r, rampTr r, rampTf r, rampDest r])
                                (esRampDescs finalState_)
                            ++ concatMap
                                (\z -> [ztfSrcReg z, ztfDestReg z])
                                (esZtfDescs finalState_)
                            ++ [esDomainReg finalState_ | esDomainReg finalState_ >= 0]
                            ++ [esFreqReg finalState_ | esFreqReg finalState_ >= 0]
                    fixedIndices =
                        Set.fromList $
                            [ slot
                            | (idx, vt, cls) <- Map.elems (esGlobalEnv finalState_)
                            , cls
                                `elem` [ AST.ObjSignal
                                       , AST.ObjTerminal
                                       , AST.ObjQuantity
                                       , AST.ObjConstant
                                       , AST.ObjVariable
                                       , AST.ObjFile
                                       ]
                            , slot <- [idx .. idx + typeSlotCount vt - 1]
                            ]
                                ++ filter (>= 0) (daeRegs ++ amsExtraRegs)
                    tracedBaseSet = Set.fromList (map tsIndex (esTraceMap finalState_))
                    tracedAllSlots =
                        Set.fromList
                            [ slot
                            | (idx, vt, _) <- Map.elems (esGlobalEnv finalState_)
                            , Set.member idx tracedBaseSet
                            , slot <- [idx .. idx + typeSlotCount vt - 1]
                            ]
                    observableRoots =
                        Set.unions
                            [ tracedBaseSet
                            , tracedAllSlots
                            , Set.fromList (filter (>= 0) (daeRegs ++ amsExtraRegs))
                            , Set.fromList (IM.keys (esFileInfos finalState_))
                            ]
                    subprogMap =
                        Map.fromList
                            [ (subRenderedName sub', sub')
                            | sub' <- Map.elems (esSubprogIR finalState_)
                            ]
                    (nextMem, combinedProcessList) =
                        optimizeElaboratedProcesses
                            optimize
                            (config /= TraceNone)
                            nextMem_initial
                            subprogMap
                            fixedIndices
                            observableRoots
                            (esTraceMap finalState_)
                            (esProcesses finalState_)
                    !globalRegTypes = esRegTypes finalState_
                    !globalRegWidths = esRegWidths finalState_
                    (totalProcMem, finalProcsRev) =
                        foldl'
                            ( \(currOffset, acc) p ->
                                let req = max 100 (estimateSubprogramMemory p subprogMapOut * 2)
                                    !usedRegs = collectInstsRegs (elems (procInsts p))
                                    !pTypes = IM.restrictKeys globalRegTypes usedRegs
                                    !pWidths = IM.restrictKeys globalRegWidths usedRegs
                                    p' =
                                        p
                                            { procNextDynMem = currOffset
                                            , procRegTypes = pTypes
                                            , procRegWidths = pWidths
                                            }
                                 in (currOffset + req, p' : acc)
                            )
                            (nextMem, [])
                            combinedProcessList
                    finalProcs = reverse finalProcsRev

-- | Estimate the maximum stack memory needed for a process's subprogram calls
-- by summing frame sizes across the transitive call graph (with cycle
-- detection via a visited map).
estimateSubprogramMemory :: ProcessG step frame -> Map.Map Text (SubprogramG step2) -> Int
estimateSubprogramMemory proc subprogMap =
    max 1 (sum [frameSize sub | sub <- Map.elems reachable])
  where
    frameSize sub = subParamCount sub + subLocalCount sub
    reachable = go Map.empty [target | Call target _ _ <- elems (procInsts proc)]
    go seen [] = seen
    go seen (UserSubprog _ n : rest)
        | Map.member n seen = go seen rest
        | Just sub <- Map.lookup n subprogMap =
            let nextCalls = [t | Call t _ _ <- elems (subInsts sub)]
             in go (Map.insert n sub seen) (nextCalls ++ rest)
    go seen (_ : rest) = go seen rest

-- | Implements compilation of a subprogram body.
compileSubprogramImpl
    :: forall m
     . MonadElaborate m
    => SubprogSpec
    -> Map.Map AST.Ident Value
    -> [ST.VType]
    -> Maybe ST.VType
    -> [Located RAST.RDecl]
    -> [Located RAST.RSeqStmt]
    -> m IRSubprogram
compileSubprogramImpl spec genericsMap actualTypes mExpectedRetType rdecls rstmts = do
    callerEnv <- ask
    s <- get
    let mPtTag = protectedMethodCtx callerEnv s spec
        -- Compute the rendered name using the same cache key logic as callers
        -- (Expr.hs and Stmt.hs), so Call instructions and the IR map keys match.
        mExpected = case spec of
            AST.FuncSpec _ _ _ _ (Just _) _ -> mExpectedRetType
            _ -> Nothing
        cacheKey =
            SubprogCacheKey
                spec
                actualTypes
                genericsMap
                mExpected
                mPtTag
                (eePkgCtx callerEnv)
        renderedName = renderSubprogName cacheKey
        nextPtCtx = do
            _ <- mPtTag
            (activePt, activeVarInfo, activeSpecs) <- eeProtectedCtx callerEnv
            pure (activePt, activeVarInfo, spec : activeSpecs)
        oldNextLocal = esNextLocalMem s
        oldEnv = esEnv s
        oldStatic = esStaticEnv s
        oldReturn = esReturnIdx s
        oldReturnType = esReturnType s
        oldObjTypes = esObjTypes s
        oldAliases = neAliases (nameEnv s)
        oldExpected = esExpectedType s
        oldCache = esExprTypeCache s
        oldInferCache = esInferTypeCache s
        oldTypeEnv = esTypeEnv s
        oldRegTypes = esRegTypes s
        oldRegWidths = esRegWidths s
        keepGlobalRegs mp = snd (IM.split (-1) mp)

    -- Initialize subprogram elaboration environment.
    -- NOTE: we preserve the enclosing scope's neEnv/neObjTypes (oldEnv/oldObjTypes)
    -- rather than clearing them to Map.empty. In VHDL, a subprogram declared inside
    -- a process/architecture body has visibility of the enclosing declarative region
    -- (e.g. architecture-level signals). Clearing neEnv broke signal/variable
    -- references from enclosing scopes (e.g. psram_model.decode_f assigning `addr`).
    -- Formal parameters and local declarations added below take precedence via
    -- Map.insert, matching VHDL's shadowing rules.
    modify' $
        overCacheState
            ( \cs ->
                cs
                    { csReturnType = Nothing
                    , csReturnIdx = Nothing
                    , csExpectedType = Nothing
                    , csExprTypeCache = Map.empty
                    , csInferTypeCache = Map.empty
                    }
            )
            . overNameEnv
                ( \ne ->
                    ne
                        { neEnv = Map.filter (>= 0) oldEnv
                        , neStaticEnv = Map.union (Map.mapKeys T.toLower genericsMap) oldStatic
                        , neObjTypes = oldObjTypes
                        }
                )
            . overIrState
                ( \ir ->
                    ir
                        { irRegTypes = keepGlobalRegs (irRegTypes ir)
                        , irRegWidths = keepGlobalRegs (irRegWidths ir)
                        }
                )
            . setEsNextLocalMem (-1)

    ((pInfos, retSlots), bodyInsts) <- local
        ( \e ->
            e
                { eeInSubprog = True
                , eeInlining = False
                , eeProtectedCtx = nextPtCtx
                , eePath = [specName spec]
                , eeInstPath = [specName spec]
                }
        )
        $ gatherInstrs
        $ do
            -- 1. Declare parameters (will get negative indices: -1, -2, ...)
            let pFormals = case spec of
                    AST.ProcSpec _ _ ps -> ps
                    AST.FuncSpec _ _ _ ps _ _ -> ps

                processFormal
                    (L _ (AST.IObjDecl mCls ids (AST.IntfMode mm subtypeInd) _))
                    actualsRef = do
                        declaredType <- elabSubtypeInd subtypeInd
                        let (acts, remaining) = splitAt (length ids) actualsRef
                            mode = toParamMode (fromMaybe AST.ModeIn mm)
                            isSig = mCls == Just AST.ObjSignal
                            mapped =
                                [ ( T.toLower name
                                  , constrainType declaredType actualType
                                  , mode
                                  , isSig
                                  )
                                | (name, actualType) <- zip ids acts
                                ]
                        return (mapped, remaining)
                processFormal _ actualsRef = return ([], actualsRef)

                lowerGenerics = Map.mapKeys T.toLower genericsMap

                declareFormal :: (Text, ST.VType, ParamMode, Bool) -> m [ParamInfo]
                declareFormal (name, vt, mode, isSig) = do
                    actualType <- derefTypeM vt
                    let slots = typeSlotCount actualType
                        lowerName = T.toLower name
                    idx <- allocMemN slots
                    recordRegMeta idx vt
                    modify' $
                        overNameEnv
                            ( \ne ->
                                ne
                                    { neEnv = Map.insert lowerName idx (neEnv ne)
                                    , neStaticEnv = case Map.lookup lowerName lowerGenerics of
                                        Just val -> Map.insert lowerName val (neStaticEnv ne)
                                        Nothing -> Map.delete lowerName (neStaticEnv ne)
                                    , neObjTypes = Map.insert lowerName vt (neObjTypes ne)
                                    }
                            )
                    return (replicate slots (ParamInfo mode isSig))

            (pInfos, _) <-
                foldM
                    ( \(accInfos, remaining) f -> do
                        (mapped, remaining') <- processFormal f remaining
                        paramInfos <- fmap concat (mapM declareFormal mapped)
                        return (accInfos ++ paramInfos, remaining')
                    )
                    ([], actualTypes)
                    pFormals

            -- 2. If function, allocate return index and handle return type alias
            retSlots <- case spec of
                AST.FuncSpec _ _ _ _ mRv retTypeInd -> do
                    retType <- elabSubtypeInd retTypeInd
                    actualRetType <- derefTypeM retType
                    let slots = typeSlotCount actualRetType
                    retIdx <- allocMemN slots
                    modify' $
                        overCacheState
                            (\cs -> cs{csReturnIdx = Just retIdx, csReturnType = Just retType})
                    case mRv of
                        Just rvName -> do
                            let resolvedRvType = fromMaybe retType mExpectedRetType
                            modify' $
                                setEsTypeEnv
                                    (Map.insert (T.toLower rvName) resolvedRvType (esTypeEnv s))
                        Nothing -> return ()
                    return slots
                _ -> return 0

            mapM_ elabRDecl rdecls
            mapM_ elabRSeqStmt rstmts
            emit Return
            return (pInfos, retSlots)

    stCurrent <- get
    let curSubId = case Map.lookup cacheKey (esSubprogIR stCurrent) of
            Just existingStub -> subId existingStub
            Nothing -> SubprogId (esNextSubprogId stCurrent)
    when (isNothing (Map.lookup cacheKey (esSubprogIR stCurrent))) $
        modify' $
            \st -> setEsNextSubprogId (esNextSubprogId st + 1) st

    let localCount = abs (esNextLocalMem stCurrent) - 1
        retIdx = fromMaybe 0 (esReturnIdx stCurrent)
        !subUsed = collectInstsRegs bodyInsts
        !subTypes =
            IM.union
                (fst (IM.split 0 (esRegTypes stCurrent)))
                (IM.restrictKeys (esRegTypes stCurrent) subUsed)
        !subWidths =
            IM.union
                (fst (IM.split 0 (esRegWidths stCurrent)))
                (IM.restrictKeys (esRegWidths stCurrent) subUsed)

        sub =
            Subprogram
                curSubId
                (specName spec)
                (listArray (0, length bodyInsts - 1) bodyInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (length pInfos)
                pInfos
                localCount
                retIdx
                retSlots
                (pretty spec)
                renderedName
                subTypes
                subWidths

    -- Restore state
    modify' $
        overCacheState
            ( \cs ->
                cs
                    { csReturnIdx = oldReturn
                    , csReturnType = oldReturnType
                    , csExpectedType = oldExpected
                    , csExprTypeCache = oldCache
                    , csInferTypeCache = oldInferCache
                    }
            )
            . overNameEnv
                ( \ne ->
                    ne
                        { neEnv = oldEnv
                        , neStaticEnv = oldStatic
                        , neObjTypes = oldObjTypes
                        , neTypeEnv = oldTypeEnv
                        , neAliases = oldAliases
                        }
                )
            . overIrState
                ( \ir ->
                    ir
                        { irRegTypes = IM.union (keepGlobalRegs (irRegTypes ir)) oldRegTypes
                        , irRegWidths = IM.union (keepGlobalRegs (irRegWidths ir)) oldRegWidths
                        }
                )
            . setEsNextLocalMem oldNextLocal
    return sub

-- | Catches elaboration errors and adds location context (file/line/col) if available.
catchElabLoc :: ElabM a -> ElabM a
catchElabLoc action = catchError action $ \err -> do
    env <- ask
    s <- get
    let loc = eeLoc env
        -- The current file context (eeFilePath) drifts to the *caller's* file
        -- when elaboration descends into a non-protected subprogram body: the
        -- body's statements update eeLoc to their own source spans but leave
        -- eeFilePath stale (still the caller's file). Protected-type method
        -- inlining explicitly updates eeFilePath to the defining package's file,
        -- so prefer it there and avoid misattributing overlapping line spans.
        file
            | eeInlining env && not (null (eeFilePath env)) = eeFilePath env
            | otherwise =
                fromMaybe (eeFilePath env)
                    $ fmap snd
                    $ find (\(unitSpan, _) -> AST.spanContains unitSpan loc)
                    $ Map.toList (esUnitFilePaths s)
        line = slLine (spanStart loc)
        col = slCol (spanStart loc)
        annotatedErr
            | "Elaboration error at" `isPrefixOf` err = err
            | line > 0 && not (null file) =
                "Elaboration error at "
                    ++ file
                    ++ ":"
                    ++ show line
                    ++ ":"
                    ++ show col
                    ++ ":\n"
                    ++ err
            | otherwise = err
    throwError annotatedErr

instance MonadElaborate ElabM where
    elabRExpr = catchElabLoc . Expr.elabRExprImpl
    elabRSeqStmt = catchElabLoc . Stmt.elabRSeqStmtImpl
    elabRConcurrentStmt = catchElabLoc . Stmt.elabRConcurrentStmtImpl
    elabRDecl = catchElabLoc . Decl.elabRDeclImpl
    elabSubtypeInd = catchElabLoc . Decl.elabSubtypeIndImpl
    evalStaticRExpr = StaticEval.evalStaticRExprImpl
    evalStaticRBool = StaticEval.evalStaticRBoolImpl
    evalStaticRInt = StaticEval.evalStaticRIntImpl
    evalStaticRSeqStmt = StaticEval.evalStaticRSeqStmtImpl
    resolveExprType expr = do
        expandedExpr <- expandRExprAliases expr
        s <- get
        let key = (expandedExpr, esExpectedType s)
        case Map.lookup key (esExprTypeCache s) of
            Just vt -> return vt
            Nothing -> do
                vt <- catchElabLoc (TypeInference.resolveExprTypeImpl expandedExpr)
                modify' $ \s' -> setEsExprTypeCache (Map.insert key vt (esExprTypeCache s')) s'
                return vt
    inferExprType expr = do
        expandedExpr <- expandRExprAliases expr
        s <- get
        case Map.lookup expandedExpr (esInferTypeCache s) of
            Just vts -> return vts
            Nothing -> do
                vts <-
                    speculate $
                        withExpectedType Nothing (TypeInference.inferExprTypeImpl expandedExpr)
                let types = either (const []) id vts
                modify' $ \s' ->
                    setEsInferTypeCache (Map.insert expandedExpr types (esInferTypeCache s')) s'
                return types
    resolvePrefixType = expandNameAliases >=> catchElabLoc . Decl.resolvePrefixTypeImpl
    resolveNameInfo = expandNameAliases >=> catchElabLoc . Resolver.resolveNameInfoImpl
    extractSignalsR = expandRExprAliases >=> TypeInference.extractSignalsRImpl
    resolveSubprog name actuals mRet = do
        expandedName <- expandNameAliases name
        catchElabLoc (Overload.resolveSubprogImpl expandedName actuals mRet)
    resolveSubprogWithBinding binding name actuals mRet = do
        expandedName <- expandNameAliases name
        catchElabLoc (Overload.resolveSubprogWithBindingImpl binding expandedName actuals mRet)
    elabDiscreteRange = catchElabLoc . StaticEval.elabDiscreteRangeImpl
    declareSignal = Decl.declareSignalImpl
    evalStaticRExpr' = StaticEval.evalStaticRExpr'Impl
    resolveHierarchicalName = Decl.resolveHierarchicalNameImpl
    resolveHierarchicalInstanceName = Decl.resolveHierarchicalInstanceNameImpl
    elabDefaultValue = Decl.elabDefaultValueImpl
    compileSubprogram spec generics actuals mRet rdecls rstmts =
        catchElabLoc (compileSubprogramImpl spec generics actuals mRet rdecls rstmts)
    elabPkgInstance name actuals =
        catchElabLoc (Decl.elabPkgInstanceImpl name actuals)
    elabEntity entName mArch genAssoc portAssoc mConfig =
        catchElabLoc (Structure.elabEntityImpl entName mArch genAssoc portAssoc mConfig)
    elabConfig name mArch genAssoc portAssoc =
        catchElabLoc (Structure.elabConfigImpl name mArch genAssoc portAssoc)
    coalesceAssignments = Structure.coalesceAssignmentsImpl
    createProxyR mName name vt mMode expr =
        catchElabLoc (Structure.createProxyRImpl mName name vt mMode expr)
    elabRUnit = catchElabLoc . Decl.elabRUnitImpl
