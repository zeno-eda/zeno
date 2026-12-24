{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.Stmt
-- Description : Elaboration of VHDL-AMS sequential and concurrent statements
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module contains the implementation of statement elaboration for both
-- sequential and concurrent statements in the VHDL-AMS elaborator.
module Zeno.Elaboration.Stmt
    ( elabRSeqStmtImpl
    , elabRConcurrentStmtImpl
    )
where

import Control.Monad
    ( foldM
    , unless
    , void
    , when
    , zipWithM
    , zipWithM_
    )
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (get, gets, modify', put)
import Data.Array (listArray)
-- External Libraries
import qualified Data.ByteString as BS
import Data.Foldable (forM_, mapM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (concat, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
-- Zeno Modules
import Data.Traversable (mapM)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR
import Zeno.Elaboration.IR
    ( IRProcess
    , IRSubprogram
    , ParamMode (..)
    , ProcessG (..)
    , ProcessState (ProcRunning)
    , SubprogramG (..)
    )
import Zeno.Elaboration.Intrinsics (classifyIntrinsic)
import Zeno.Elaboration.Types
import Zeno.Elaboration.Utils
    ( applyGenericMapR
    , bindActualsR
    , calcLen
    , constrainType
    , derefTypeM
    , elabIndexOffset
    , elabProtectedTypeCall
    , elabRange
    , expandNameAliases
    , extractRSeverity
    , extractSeverity
    , extractTimeMR
    , getResolution
    , getResolutionM
    , getRootSignal
    , is1DVectorType
    , isBitType
    , isFlatRecordTarget
    , lookupIdent
    , lookupPkgFilePath
    , matchChoice
    , mkRExpr
    , emitWithAccessDirection
    , nameToIdent
    , normalizeAccessIndex
    , packRecordIfFlat
    , packSoAIfArray
    , prepareForeignCall
    , processToolDirective
    , protectedMethodCtx
    , recordFieldIndex
    , recordFieldOffset
    , resolveInstanceKey
    , resolveRecordFieldPath
    , soaRecordArrayInfo
    , specName
    , speculate
    , splitFieldChain
    , stripExprAnnot
    , stripExprAnnotRec
    , stripLibraryPrefix
    , stripNameAnnot
    , stripNameAnnotRec
    , typeSlotCount
    , typeSlotTypes
    , unpackRecordIfFlat
    , unpackSoAIfArray
    , withPackageContext
    )
import Zeno.Frontend.AST hiding
    ( BinaryOp (..)
    , UnaryOp (..)
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Elaborates the alternatives of a simultaneous case statement.
elabSimCaseAlts :: MonadElaborate m => SrcSpan -> MemIndex -> [RAST.RSimCaseAlternative] -> m ()
elabSimCaseAlts _ _ [] = pure ()
elabSimCaseAlts loc switchIdx (RAST.RSimCaseAlternative choices simStmts : rest)
    | any isOthers choices = mapM_ (elabSimultaneousStmt . L loc) simStmts
    | otherwise = do
        initCondIdx <- emitConst (VBool False)
        finalCondIdx <- foldM elabChoice initCondIdx choices
        ((), bodyInsts) <-
            gatherInstrs (mapM_ (elabSimultaneousStmt . L loc) simStmts)
        ((), restInsts) <-
            gatherInstrs (elabSimCaseAlts loc switchIdx rest)
        case restInsts of
            [] -> do
                emit (JumpIfNot finalCondIdx (length bodyInsts + 1))
                mapM_ emit bodyInsts
            _ -> do
                emit (JumpIfNot finalCondIdx (length bodyInsts + 2))
                mapM_ emit bodyInsts
                emit (Jump (length restInsts + 1))
                mapM_ emit restInsts
    where
        isOthers ChoiceOthers = True
        isOthers _ = False

        elabChoice currIdx (ChoiceExpr ce) = do
            cIdx <- mkRExpr ce >>= elabRExpr
            temp <- allocMem
            nextIdx <- allocMem
            emit (BinOp OpEq switchIdx cIdx temp)
            emit (BinOp OpOrBool currIdx temp nextIdx)
            pure nextIdx
        elabChoice currIdx (ChoiceDiscrete dr) = do
            vrng <- elabDiscreteRange dr
            (isDownto, e1, e2) <- case vrng of
                ST.VRangeTo a b -> pure (False, a, b)
                ST.VRangeDownto a b -> pure (True, a, b)
            idx1 <- elabRExpr e1
            idx2 <- elabRExpr e2
            t1 <- allocMem
            t2 <- allocMem
            res <- allocMem
            nextIdx <- allocMem
            case isDownto of
                True -> do
                    emit (BinOp OpLte switchIdx idx1 t1)
                    emit (BinOp OpGte switchIdx idx2 t2)
                False -> do
                    emit (BinOp OpGte switchIdx idx1 t1)
                    emit (BinOp OpLte switchIdx idx2 t2)
            emit (BinOp OpAndBool t1 t2 res)
            emit (BinOp OpOrBool currIdx res nextIdx)
            pure nextIdx
        elabChoice currIdx ChoiceOthers = pure currIdx

-- | Elaborates a single break element.
elabBreakElem :: MonadElaborate m => BreakElement -> m (MemIndex, MemIndex)
elabBreakElem (BreakElement name expr) = do
    qIdx <- lookupIdent (nameToIdent name)
    vIdx <- mkRExpr expr >>= elabRExpr
    pure (qIdx, vIdx)

-- | Resolves loop jumps (next, exit) for a given label.
resolveLoopJumps :: Maybe Ident -> Int -> Int -> [Instr] -> [Instr]
resolveLoopJumps mLabel nextPadding exitPadding instrs = go 0 instrs
    where
        n = length instrs

        go _ [] = []
        go i (inst : rest) = case inst of
            LoopNext mTarget
                | matchLabel mTarget ->
                    Jump (n - i - 1 + nextPadding) : go (i + 1) rest
                | otherwise ->
                    inst : go (i + 1) rest
            LoopExit mTarget
                | matchLabel mTarget ->
                    Jump (n - i - 1 + exitPadding) : go (i + 1) rest
                | otherwise ->
                    inst : go (i + 1) rest
            _ -> inst : go (i + 1) rest

        matchLabel Nothing = True
        matchLabel (Just target) = case mLabel of
            Just l -> T.toLower target == T.toLower l
            Nothing -> False

-- | Elaborates a resolved concurrent statement.
elabRConcurrentStmtImpl :: MonadElaborate m => Located RAST.RConcStmt -> m ()
elabRConcurrentStmtImpl (L loc (RAST.RConcStmt stmt)) =
    local (\env -> env{eeLoc = loc}) $ case stmt of
        RAST.RProcessStmt _postp lbl mSens decls seqStmts ->
            lowerProcessStmt lbl mSens decls seqStmts
        RAST.RGenerateStmt lbl body ->
            lowerGenerateStmt lbl body
        RAST.RInstStmt lbl unit gMap pMap ->
            lowerInstStmt lbl unit gMap pMap
        RAST.RConcBreakStmt lbl on use when ->
            lowerConcBreakStmt loc lbl on use when
        RAST.RSimultaneousStmt stmts ->
            lowerSimultaneousStmts loc stmts
        RAST.RConcSigAssign _postp lbl target delay waveforms ->
            lowerConcSigAssign loc lbl target delay waveforms
        RAST.RCondSigAssign _postp lbl target delay condWaveforms ->
            lowerCondSigAssign loc lbl target delay condWaveforms
        RAST.RSelectSigAssign _postp isMatch lbl sel target delay selWaveforms ->
            lowerSelectSigAssign loc isMatch lbl sel target delay selWaveforms
        RAST.RConcAssertStmt postp lbl cond report severity ->
            lowerConcAssertStmt loc postp lbl cond report severity
        RAST.RConcCallStmt postp lbl name generics params ->
            lowerConcCallStmt loc postp lbl name generics params
        RAST.RBlockStmt lbl mGuard _header decls stmts ->
            lowerBlockStmt lbl mGuard decls stmts
        RAST.RConcNull _ -> pure ()
        RAST.RConcLDecl decl -> elabRDecl decl
        RAST.RCondAnalyzeConc cond thenStmts elsifs mElse ->
            lowerCondAnalyzeConc cond thenStmts elsifs mElse
        RAST.RToolDirectiveConc dir mText ->
            lowerToolDirectiveConc dir mText

-- | Lower a process statement into a simulation Process IR node.
lowerProcessStmt
    :: MonadElaborate m
    => Maybe Ident
    -> Maybe SensitivityList
    -> [Located RAST.RDecl]
    -> [Located RAST.RSeqStmt]
    -> m ()
lowerProcessStmt lbl mSens decls seqStmts = do
    s <- get
    env <- ask
    let pid = esNextProc s
        oldPath = eePath env
        pathName = maybe (T.pack $ "proc" ++ show pid) T.toLower lbl
        newEnv env' =
            env'
                { eePath = oldPath ++ [pathName]
                , eeInstPath = eeInstPath env' ++ [pathName]
                }

    (declInsts, rawStmtInsts, flagSlots) <- local newEnv $ do
        modify' $ \s' -> setEsProjectedFlagSlots [] (setEsProjectedValues Map.empty s')
        ((), dInsts) <- gatherInstrs (mapM_ elabRDecl decls)
        ((), sInsts) <- gatherInstrs $ do
            mapM_ elabRSeqStmt seqStmts
            coalesceAssignments
        fSlots <- gets esProjectedFlagSlots
        pure (dInsts, sInsts, fSlots)

    let stmtInsts = [LoadConst (VBool False) f | f <- reverse flagSlots] ++ rawStmtInsts

    finalInsts <- case mSens of
        Just (SensList names) -> do
            sensIdxs <-
                Set.toList . Set.fromList . concat
                    <$> mapM (extractSignalsR . RAST.untypedRExpr . RAST.RName) names
            pure $
                declInsts
                    ++ stmtInsts
                    ++ [Wait sensIdxs Nothing, Jump (-(length stmtInsts + 1))]
        Just SensAll -> do
            s' <- get
            allSigs <- Set.fromList <$> expandAllSignals (esGlobalEnv s')
            let readSigs =
                    Set.toList $
                        Set.intersection
                            (Set.fromList (concatMap getUses stmtInsts))
                            allSigs
            pure $
                declInsts
                    ++ stmtInsts
                    ++ [Wait readSigs Nothing, Jump (-(length stmtInsts + 1))]
        Nothing -> pure $ case reverse stmtInsts of
            [] -> if null declInsts then [Halt] else declInsts ++ [Halt]
            (Halt : _) -> declInsts ++ stmtInsts
            _ -> declInsts ++ stmtInsts ++ [Jump (-(length stmtInsts))]

    let newProc s' =
            Process
                pid
                (oldPath ++ [pathName])
                ProcRunning
                0
                (listArray (0, length finalInsts - 1) finalInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
    modify' $ \s' ->
        ( overIrState
            (\ir -> ir{irNextProc = pid + 1, irProcesses = newProc s' : esProcesses s'})
            s'
        )

-- | Lower a generate statement with resolved components.
lowerGenerateStmt :: MonadElaborate m => Maybe Ident -> RAST.RGenerateBody -> m ()
lowerGenerateStmt lbl (RAST.RGenFor var discreteRng decls stmts) = do
    vrng <- elabDiscreteRange discreteRng
    let (isDownto, e1, e2) = case vrng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
    v1 <- evalStaticRInt e1
    v2 <- evalStaticRInt e2
    let rangeList = if isDownto then [v1, v1 - 1 .. v2] else [v1 .. v2]
    env <- ask
    let genBase = maybe "gen" T.toLower lbl
    forM_ rangeList $ \val -> do
        let genPath = genBase <> "(" <> T.pack (show val) <> ")"
            newEnv env' =
                env'
                    { eePath = eePath env' ++ [genPath]
                    , eeInstPath = eeInstPath env' ++ [genPath]
                    }
        local newEnv $ do
            oldStatic <- gets esStaticEnv
            modify' $ \s ->
                setEsStaticEnv
                    (Map.insert (T.toLower var) (VInt (fromIntegral val)) (esStaticEnv s))
                    s
            mapM_ elabRDecl decls
            mapM_ elabRConcurrentStmt stmts
            modify' $ \s -> setEsStaticEnv oldStatic s
lowerGenerateStmt lbl (RAST.RGenIf branches mElse) = do
    let elabScope defaultName decls stmts = do
            let genBase = maybe defaultName T.toLower lbl
                newEnv env' =
                    env'
                        { eePath = eePath env' ++ [genBase]
                        , eeInstPath = eeInstPath env' ++ [genBase]
                        }
            local newEnv $ do
                mapM_ elabRDecl decls
                mapM_ elabRConcurrentStmt stmts

        evalBranches [] = case mElse of
            Just (decls, stmts) -> elabScope "gen_else" decls stmts
            Nothing -> pure ()
        evalBranches ((cond, decls, stmts) : rest) = do
            isTrue <- evalStaticRBool cond
            if isTrue
                then elabScope "gen_if" decls stmts
                else evalBranches rest
    evalBranches branches
lowerGenerateStmt lbl (RAST.RGenCase _isMatch expr alts) = do
    caseVal <- evalStaticRExpr expr
    let elabScope decls stmts = do
            let genBase = maybe "gen_case" T.toLower lbl
                newEnv env' =
                    env'
                        { eePath = eePath env' ++ [genBase]
                        , eeInstPath = eeInstPath env' ++ [genBase]
                        }
            local newEnv $ do
                mapM_ elabRDecl decls
                mapM_ elabRConcurrentStmt stmts

        evalAlts [] = pure ()
        evalAlts (RAST.RGenerateAlternative choices decls stmts : rest) = do
            matches <- or <$> mapM (matchChoice caseVal) choices
            if matches
                then elabScope decls stmts
                else evalAlts rest
    evalAlts alts

-- | Lower a block statement with resolved declarations and concurrent statements.
lowerBlockStmt
    :: MonadElaborate m
    => Maybe Ident -> Maybe RAST.RExpr -> [Located RAST.RDecl] -> [Located RAST.RConcStmt] -> m ()
lowerBlockStmt lbl mGuard decls stmts = do
    s <- get
    env <- ask
    let oldEnv = esEnv s
        oldStatic = esStaticEnv s
        oldType = esTypeEnv s
        oldPath = eePath env
        pathName = maybe "anonymous_block" T.toLower lbl
        newEnv env' =
            env'
                { eePath = oldPath ++ [pathName]
                , eeInstPath = eeInstPath env' ++ [pathName]
                }

    local newEnv $ do
        case mGuard of
            Just gExpr -> do
                let guardType =
                        ST.VEnum
                            [ELId "false", ELId "true"]
                            Nothing
                gIdx <- declareSignal "guard" guardType AST.ObjSignal

                s' <- get
                env' <- ask
                let pid = esNextProc s'
                    procPath = eePath env' ++ [T.pack "guard"]
                ((), insts) <- gatherInstrs $ do
                    valIdx <- elabRExpr gExpr
                    emit (ScheduleAssign valIdx gIdx 0)
                    sens <- extractSignalsR gExpr
                    emit (Wait sens Nothing)

                let guardProc s'' =
                        Process
                            pid
                            procPath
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
                            IM.empty
                            IM.empty
                modify' $ \s'' ->
                    ( overIrState
                        ( \ir ->
                            ir
                                { irNextProc = esNextProc s'' + 1
                                , irProcesses = guardProc s'' : esProcesses s''
                                }
                        )
                        s''
                    )
            Nothing -> pure ()

        mapM_ elabRDecl decls
        mapM_ elabRConcurrentStmt stmts
        modify' $ \s' ->
            ( overNameEnv
                (\ne -> ne{neEnv = oldEnv, neStaticEnv = oldStatic, neTypeEnv = oldType})
                s'
            )

-- | Helper for static conditional analysis.
evalCondAnalyze
    :: MonadElaborate m
    => (s -> m ()) -> RAST.RExpr -> [s] -> [(RAST.RExpr, [s])] -> Maybe [s] -> m ()
evalCondAnalyze elabOne cond thenStmts elsifs mElse = do
    isTrue <- evalStaticRBool cond
    if isTrue
        then mapM_ elabOne thenStmts
        else go elsifs
    where
        go [] = maybe (pure ()) (mapM_ elabOne) mElse
        go ((c, stmts) : rest) = do
            ct <- evalStaticRBool c
            if ct then mapM_ elabOne stmts else go rest

-- | Lower conditional analysis concurrent construct with resolved bodies.
lowerCondAnalyzeConc
    :: MonadElaborate m
    => RAST.RExpr
    -> [Located RAST.RConcStmt]
    -> [(RAST.RExpr, [Located RAST.RConcStmt])]
    -> Maybe [Located RAST.RConcStmt]
    -> m ()
lowerCondAnalyzeConc = evalCondAnalyze elabRConcurrentStmt

-- | Lower a component or entity instantiation statement.
lowerInstStmt
    :: MonadElaborate m => Maybe Ident -> InstUnit -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
lowerInstStmt lbl unit gMap pMap = do
    s <- get
    case unit of
        InstOpen -> pure ()
        InstEntity name mArch ->
            elabEntity
                (nameToIdent name)
                lbl
                gMap
                pMap
                (fmap T.toLower mArch)
        InstComponent name -> do
            let cName = T.toLower (nameToIdent name)
                mLabelLower = fmap T.toLower lbl
                lookupConfig = case mLabelLower of
                    Just l -> case Map.lookup l (esCompConfigs s) of
                        Just cfg -> Just cfg
                        Nothing -> Map.lookup cName (esCompConfigs s)
                    Nothing -> Map.lookup cName (esCompConfigs s)
            case lookupConfig of
                Just (InstOpen, _, _) -> pure ()
                Just (bindUnit, cGMap, cPMap) -> do
                    let combGMap = cGMap ++ gMap
                        combPMap = cPMap ++ pMap
                    case bindUnit of
                        InstEntity eName mArch ->
                            elabEntity
                                (nameToIdent eName)
                                lbl
                                combGMap
                                combPMap
                                (fmap T.toLower mArch)
                        InstComponent cName2 ->
                            elabEntity
                                (nameToIdent cName2)
                                lbl
                                combGMap
                                combPMap
                                Nothing
                        InstConfiguration cfgName ->
                            elabConfig
                                (nameToIdent cfgName)
                                lbl
                                combGMap
                                combPMap
                Nothing ->
                    elabEntity (nameToIdent name) lbl gMap pMap Nothing
        InstConfiguration name ->
            elabConfig (nameToIdent name) lbl gMap pMap

-- | Helper to extract sensitivity signals from a list of names, elaborating any 'above attributes.
extractSensList :: MonadElaborate m => [Name] -> m [MemIndex]
extractSensList names = do
    idxs <-
        mapM
            ( \n ->
                let rn = RAST.untypedRExpr (RAST.RName n)
                 in case stripNameAnnot n of
                        NAttr _ attr (Just _) | T.toLower attr == "above" -> do
                            dIdx <- elabRExpr rn
                            baseSigs <- extractSignalsR rn
                            pure (dIdx : baseSigs)
                        _ -> extractSignalsR rn
            )
            names
    pure (Set.toList (Set.fromList (concat idxs)))

-- | Lower a concurrent break statement.
lowerConcBreakStmt
    :: MonadElaborate m
    => SrcSpan -> Maybe Ident -> Maybe [Name] -> Maybe [BreakElement] -> Maybe RAST.RExpr -> m ()
lowerConcBreakStmt loc lbl on use when =
    makeConcurrentProcess "break_" lbl $ do
        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RBreakStmt lbl on use when)))
        sens <- case on of
            Just names -> extractSensList names
            Nothing -> case when of
                Just expr -> extractSignalsR expr
                Nothing -> pure []
        emit (Wait sens Nothing)

-- | Lower a list of simultaneous statements.
lowerSimultaneousStmts :: MonadElaborate m => SrcSpan -> [RAST.RSimultaneousStmt] -> m ()
lowerSimultaneousStmts loc stmts =
    mapM_
        ( \s -> do
            ((), insts) <- gatherInstrs (elabSimultaneousStmt (L loc s))
            modify' $ \s' -> (setEsDAEs (insts : esDAEs s') s')
        )
        stmts

-- | Helper to wrap concurrent statement elaboration into a simulation process.
makeConcurrentProcess :: MonadElaborate m => String -> Maybe Ident -> m () -> m ()
makeConcurrentProcess defaultPrefix lbl buildBody = do
    s <- get
    env <- ask
    let pid = esNextProc s
        oldPath = eePath env
        pathName = maybe (T.pack $ defaultPrefix ++ show pid) T.toLower lbl
        procPath = oldPath ++ [pathName]
    ((), rawInsts) <- gatherInstrs $ do
        modify' $ \s' -> setEsProjectedFlagSlots [] (setEsProjectedValues Map.empty s')
        buildBody
    flagSlots <- gets esProjectedFlagSlots
    let insts = [LoadConst (VBool False) f | f <- reverse flagSlots] ++ rawInsts
        finalInsts = insts ++ [Jump (-(length insts))]
        newProc s' =
            Process
                pid
                procPath
                ProcRunning
                0
                (listArray (0, length finalInsts - 1) finalInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
    modify' $ \s' ->
        overIrState (\ir -> ir{irNextProc = pid + 1, irProcesses = newProc s' : esProcesses s'}) s'

-- | Extract signal dependencies from waveform elements.
extractWaveformSigs :: MonadElaborate m => [RAST.RWaveformElement] -> m [MemIndex]
extractWaveformSigs wf =
    concat
        <$> mapM
            ( \case
                RAST.RWFElem e _ -> extractSignalsR e
                RAST.RWFElemUnaffected -> pure []
            )
            wf

-- | Lower a concurrent simple signal assignment.
lowerConcSigAssign
    :: MonadElaborate m
    => SrcSpan
    -> Maybe Ident
    -> RAST.RExpr
    -> Maybe DelayMechanism
    -> [RAST.RWaveformElement]
    -> m ()
lowerConcSigAssign loc lbl target delay waveforms =
    makeConcurrentProcess "sig_assign" lbl $ do
        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RSigAssign lbl target delay waveforms)))
        coalesceAssignments
        rhsSigs <- extractWaveformSigs waveforms
        emit (Wait rhsSigs Nothing)

-- | Lower a concurrent conditional signal assignment.
lowerCondSigAssign
    :: MonadElaborate m
    => SrcSpan -> Maybe Ident -> RAST.RExpr -> Maybe DelayMechanism -> [RAST.RCondWaveform] -> m ()
lowerCondSigAssign loc lbl target delay condWaveforms =
    makeConcurrentProcess "cond_sig_assign" lbl $ do
        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RSeqCondAssign lbl target delay condWaveforms)))
        coalesceAssignments
        rhsSigs <-
            concat
                <$> mapM
                    ( \(RAST.RCondWaveform wf mc) ->
                        (++) <$> extractWaveformSigs wf <*> maybe (pure []) extractSignalsR mc
                    )
                    condWaveforms
        emit (Wait rhsSigs Nothing)

-- | Lower a concurrent selected signal assignment.
lowerSelectSigAssign
    :: MonadElaborate m
    => SrcSpan
    -> IsMatching
    -> Maybe Ident
    -> RAST.RExpr
    -> RAST.RExpr
    -> Maybe DelayMechanism
    -> [RAST.RSelectWaveform]
    -> m ()
lowerSelectSigAssign loc isMatch lbl sel target delay selWaveforms =
    makeConcurrentProcess "select_sig_assign" lbl $ do
        elabRSeqStmt
            ( L
                loc
                (RAST.RSeqStmt (RAST.RSeqSelectAssign lbl isMatch sel target delay selWaveforms))
            )
        coalesceAssignments
        rhsSigs <-
            (++)
                <$> extractSignalsR sel
                <*> ( concat
                        <$> mapM
                            (\(RAST.RSelectWaveform wf _) -> extractWaveformSigs wf)
                            selWaveforms
                    )
        emit (Wait rhsSigs Nothing)

-- | Lower a concurrent assertion statement.
lowerConcAssertStmt
    :: MonadElaborate m
    => SrcSpan -> Bool -> Maybe Ident -> RAST.RExpr -> Maybe RAST.RExpr -> Maybe RAST.RExpr -> m ()
lowerConcAssertStmt loc _postp lbl cond report severity =
    makeConcurrentProcess "assert_" lbl $ do
        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RAssertStmt lbl cond report severity)))
        coalesceAssignments
        sens <- extractSignalsR cond
        emit (Wait sens Nothing)

-- | Lower a concurrent procedure call statement.
lowerConcCallStmt
    :: MonadElaborate m
    => SrcSpan -> Bool -> Maybe Ident -> Name -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
lowerConcCallStmt loc _postp lbl name generics params =
    makeConcurrentProcess "call_" lbl $ do
        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RCallStmt lbl name generics params)))
        coalesceAssignments
        sens <- concat <$> mapM (\(RAST.RAssocElem _ e) -> extractSignalsR e) params
        emit (Wait sens Nothing)

-- | Lower tool directives for concurrent contexts.
lowerToolDirectiveConc :: MonadElaborate m => Ident -> Maybe T.Text -> m ()
lowerToolDirectiveConc dir mText = do
    let msg = maybe "" T.unpack mText
    case T.toLower dir of
        "note" -> emit (Report (Left (T.pack msg)) 0)
        "warning" -> emit (Report (Left (T.pack msg)) 1)
        "error" -> throwError $ "Tool directive error: " ++ msg
        _ -> pure ()

-- | Elaborates a resolved simultaneous statement.
elabSimultaneousStmt :: MonadElaborate m => Located RAST.RSimultaneousStmt -> m ()
elabSimultaneousStmt (L loc stmt) = case stmt of
    RAST.RSimEquExpr _ lhs rhs _tol ->
        lowerSimEqu lhs rhs
    RAST.RSimIf _ _ cond thenStmts elsifs mElse ->
        lowerSimIf loc cond thenStmts elsifs mElse
    RAST.RSimCase _ _ expr alts ->
        lowerSimCase loc expr alts
    RAST.RSimProcedural _ _ decls stmts ->
        lowerSimProcedural decls stmts
    RAST.RSimLimit _ qExpr limExpr -> do
        qIdx <- elabRExpr qExpr
        limIdx <- elabRExpr limExpr
        modify' $ \s -> setEsLimits (StepLimitDesc qIdx limIdx : esLimits s) s
    RAST.RSimNull _ -> pure ()

-- | Lower a simultaneous equation statement.
lowerSimEqu :: MonadElaborate m => RAST.RExpr -> RAST.RExpr -> m ()
lowerSimEqu lhs rhs = do
    mLType <- case RAST.rExprType lhs of
        ST.VUndefined -> speculate (resolveExprType lhs >>= derefTypeM)
        vt -> speculate (derefTypeM vt)
    let unwrapQ (ST.VQuantity inner _) = inner
        unwrapQ t = t
    case fmap unwrapQ mLType of
        Right (ST.VArray [ST.VIndexDiscrete vrng] _ _) -> do
            let (isDownto, a, b) = case vrng of
                    ST.VRangeTo e1 e2 -> (False, e1, e2)
                    ST.VRangeDownto e1 e2 -> (True, e1, e2)
            rBounds <- speculate ((,) <$> evalStaticRInt a <*> evalStaticRInt b)
            case rBounds of
                Right (va, vb) -> do
                    let indices = if isDownto then [va, va - 1 .. vb] else [va .. vb]
                    forM_ (zip [0 ..] indices) $ \(pos, idxVal) ->
                        lowerSimEqu
                            (projectSimArrayExpr pos idxVal lhs)
                            (projectSimArrayExpr pos idxVal rhs)
                _ -> lowerScalarEqu lhs rhs
        Right (ST.VRecord fields _) ->
            forM_ (zip [0 ..] fields) $ \(pos, (fName, _)) ->
                lowerSimEqu
                    (projectSimRecordExpr pos fName lhs)
                    (projectSimRecordExpr pos fName rhs)
        _ -> lowerScalarEqu lhs rhs
    where
        lowerScalarEqu lExpr rExpr = do
            lIdx <- elabRExpr lExpr
            rIdx <- elabRExpr rExpr
            resIdx <- allocMem
            emit (Equ lIdx rIdx resIdx)

-- | Project an element at static index from a simultaneous array expression.
projectSimArrayExpr :: Int -> Integer -> RAST.RExpr -> RAST.RExpr
projectSimArrayExpr pos idxVal expr@(RAST.RExpr _ bind desc) = case desc of
    RAST.RName n ->
        RAST.RExpr ST.VUndefined bind (RAST.RName (NIndexed n [ELit (LInt idxVal Nothing)]))
    RAST.RAggregate assocs
        | Just e <- lookupPositionalOrOthers pos assocs -> e
    RAST.RBinary op e1 e2 ->
        RAST.RExpr
            ST.VUndefined
            bind
            ( RAST.RBinary
                op
                (projectSimArrayExpr pos idxVal e1)
                (projectSimArrayExpr pos idxVal e2)
            )
    RAST.RUnary op e1 ->
        RAST.RExpr ST.VUndefined bind (RAST.RUnary op (projectSimArrayExpr pos idxVal e1))
    RAST.RQual _ inner ->
        projectSimArrayExpr pos idxVal inner
    _ -> expr
    where
        lookupPositionalOrOthers i as =
            case drop i [e | RAST.RElemAssoc Nothing e <- as] of
                (e : _) -> Just e
                [] -> listToMaybe [e | RAST.RElemAssoc (Just [ChoiceOthers]) e <- as]

-- | Project a field from a simultaneous record expression.
projectSimRecordExpr :: Int -> Ident -> RAST.RExpr -> RAST.RExpr
projectSimRecordExpr pos fName expr@(RAST.RExpr _ bind desc) = case desc of
    RAST.RName n ->
        RAST.RExpr ST.VUndefined bind (RAST.RName (NSelected n fName))
    RAST.RAggregate assocs
        | Just e <- lookupFieldAssoc pos fName assocs -> e
    RAST.RQual _ inner ->
        projectSimRecordExpr pos fName inner
    _ -> expr
    where
        lookupFieldAssoc i fn as =
            let byName =
                    [ e
                    | RAST.RElemAssoc (Just cs) e <- as
                    , ChoiceExpr ce <- cs
                    , EName (NSimple cIdent) <- [stripExprAnnot ce]
                    , T.toLower cIdent == T.toLower fn
                    ]
                byPos = drop i [e | RAST.RElemAssoc Nothing e <- as]
                byOthers = [e | RAST.RElemAssoc (Just [ChoiceOthers]) e <- as]
             in listToMaybe (byName ++ byPos ++ byOthers)

-- | Lower a simultaneous if statement.
lowerSimIf
    :: MonadElaborate m
    => SrcSpan
    -> RAST.RExpr
    -> [RAST.RSimultaneousStmt]
    -> [(RAST.RExpr, [RAST.RSimultaneousStmt])]
    -> Maybe [RAST.RSimultaneousStmt]
    -> m ()
lowerSimIf loc cond thenStmts elsifs mElse = do
    cIdx <- elabRExpr cond
    ((), thenInsts) <-
        gatherInstrs $
            mapM_ (elabSimultaneousStmt . L loc) thenStmts

    let elabSimElsifs [] mE = case mE of
            Just eStmts -> do
                ((), eInsts) <-
                    gatherInstrs $
                        mapM_ (elabSimultaneousStmt . L loc) eStmts
                pure eInsts
            Nothing -> pure []
        elabSimElsifs ((c, s) : rest) mE = do
            ((), sInsts) <- gatherInstrs $ do
                cIdx' <- elabRExpr c
                ((), innerInsts) <-
                    gatherInstrs $
                        mapM_ (elabSimultaneousStmt . L loc) s
                restInsts <- elabSimElsifs rest mE
                case restInsts of
                    [] -> do
                        emit (JumpIfNot cIdx' (length innerInsts + 1))
                        mapM_ emit innerInsts
                    _ -> do
                        emit (JumpIfNot cIdx' (length innerInsts + 2))
                        mapM_ emit innerInsts
                        emit (Jump (length restInsts + 1))
                        mapM_ emit restInsts
            pure sInsts

    elsifInsts <- elabSimElsifs elsifs mElse
    case elsifInsts of
        [] -> do
            emit (JumpIfNot cIdx (length thenInsts + 1))
            mapM_ emit thenInsts
        _ -> do
            emit (JumpIfNot cIdx (length thenInsts + 2))
            mapM_ emit thenInsts
            emit (Jump (length elsifInsts + 1))
            mapM_ emit elsifInsts

-- | Lower a simultaneous case statement.
lowerSimCase :: MonadElaborate m => SrcSpan -> RAST.RExpr -> [RAST.RSimCaseAlternative] -> m ()
lowerSimCase loc expr alts = do
    valIdx <- elabRExpr expr
    elabSimCaseAlts loc valIdx alts

-- | Lower a simultaneous procedural block.
lowerSimProcedural :: MonadElaborate m => [Located RAST.RDecl] -> [Located RAST.RSeqStmt] -> m ()
lowerSimProcedural decls stmts = do
    s0 <- get
    let quantSet =
            IS.fromList
                [ idx
                | qPath <- esQuantities s0
                , Just (idx, _, _) <- [Map.lookup qPath (esGlobalEnv s0)]
                ]
        assignedIdents =
            Set.toList (Set.fromList (concatMap (collectAssignedIdents . locItem) stmts))
    quantTargets <-
        concat
            <$> mapM
                ( \ident -> do
                    mIdx <- speculate (lookupIdent ident)
                    case mIdx of
                        Right qIdx
                            | IS.member qIdx quantSet -> do
                                qProcIdx <- allocMem
                                emit (Move qIdx qProcIdx)
                                pure [(ident, qIdx, qProcIdx)]
                        _ -> pure []
                )
                assignedIdents
    withScopedNameEnv
        ( \ne ->
            ne
                { neEnv =
                    foldl'
                        (\env (ident, _, qProcIdx) -> Map.insert ident qProcIdx env)
                        (neEnv ne)
                        quantTargets
                }
        )
        $ do
            mapM_ elabRDecl decls
            ((), bodyInsts) <- gatherInstrs $ mapM_ elabRSeqStmt stmts
            let bodyLen = length bodyInsts
                rewriteRet (idx, Return) = Jump (bodyLen - idx)
                rewriteRet (_, inst) = inst
            mapM_ (emit . rewriteRet) (zip [0 ..] bodyInsts)
    forM_ quantTargets $ \(_, qIdx, qProcIdx) -> do
        resIdx <- allocMem
        emit (Equ qIdx qProcIdx resIdx)
    where
        locItem (L _ x) = x

        collectAssignedIdents :: RAST.RSeqStmt -> [Ident]
        collectAssignedIdents (RAST.RSeqStmt stmt) = case stmt of
            RAST.RVarAssign _ target _ -> targetRootIdent target
            RAST.RSeqSelectVarAssign _ _ _ target _ -> targetRootIdent target
            RAST.RIfStmt _ _ _ tStmts eStmts mElse ->
                concatMap (collectAssignedIdents . locItem) tStmts
                    ++ concatMap (concatMap (collectAssignedIdents . locItem) . snd) eStmts
                    ++ maybe [] (concatMap (collectAssignedIdents . locItem)) mElse
            RAST.RCaseStmt _ _ _ alts ->
                concatMap
                    (\(RAST.RCaseAlternative _ s) -> concatMap (collectAssignedIdents . locItem) s)
                    alts
            RAST.RLoopStmt _ _ s ->
                concatMap (collectAssignedIdents . locItem) s
            RAST.RSeqBlockStmt _ _ s ->
                concatMap (collectAssignedIdents . locItem) s
            _ -> []

        targetRootIdent :: RAST.RExpr -> [Ident]
        targetRootIdent e = case RAST.rExprDesc e of
            RAST.RName n -> [T.toLower (nameToIdent (stripNameAnnot n))]
            _ -> []

-- | Elaborates a resolved sequential statement.
elabRSeqStmtImpl :: MonadElaborate m => Located RAST.RSeqStmt -> m ()
elabRSeqStmtImpl (L loc (RAST.RSeqStmt stmtDesc)) =
    local (\env -> env{eeLoc = loc}) $ case stmtDesc of
        RAST.RWaitStmt _ mSens mUntil mFor ->
            lowerWaitStmt mSens mUntil mFor
        RAST.RSigAssign _ targetExpr delay waveforms ->
            lowerSigAssign targetExpr delay waveforms
        RAST.RSeqCondAssign lbl target delay condWaveforms ->
            lowerSeqCondAssign loc lbl target delay condWaveforms
        RAST.RSeqSelectAssign lbl isMatch sel target delay selWaveforms ->
            lowerSeqSelectAssign loc lbl isMatch sel target delay selWaveforms
        RAST.RSeqSelectVarAssign lbl isMatch sel target selWaveforms ->
            lowerSeqSelectVarAssign loc lbl isMatch sel target selWaveforms
        RAST.RForceStmt _ target val _mode ->
            lowerForceStmt target val
        RAST.RReleaseStmt _ _ _mode ->
            pure ()
        RAST.RVarAssign _ targetExpr valExpr ->
            lowerVarAssign targetExpr valExpr
        RAST.RIfStmt _ _ cond thenStmts elsifs mElse ->
            lowerIfStmt cond thenStmts elsifs mElse
        RAST.RLoopStmt mLabel mScheme seqStmts ->
            lowerLoopStmt mLabel mScheme seqStmts
        RAST.RNextStmt _ mTarget mCond ->
            lowerNextStmt mTarget mCond
        RAST.RExitStmt _ mTarget mCond ->
            lowerExitStmt mTarget mCond
        RAST.RReturnStmt _ mExpr ->
            lowerReturnStmt mExpr
        RAST.RAssertStmt _ cond report mSeverity ->
            lowerAssertStmt cond report mSeverity
        RAST.RReportStmt _ report mSeverity ->
            lowerReportStmt report mSeverity
        RAST.RCaseStmt _ isMatch expr alts ->
            lowerCaseStmt isMatch expr alts
        RAST.RCondAnalyzeSeq cond thenStmts elsifs mElse ->
            lowerCondAnalyzeSeq cond thenStmts elsifs mElse
        RAST.RToolDirectiveSeq dir mText ->
            processToolDirective dir mText
        RAST.RBreakStmt _ on use when ->
            lowerBreakStmt on use when
        RAST.RCallStmt _ subprogName gActuals pActuals ->
            lowerCallStmt subprogName gActuals pActuals
        RAST.RSeqBlockStmt lbl decls stmts ->
            lowerSeqBlockStmt lbl decls stmts
        _ -> pure ()

-- | Lower a resolved wait statement into IR.
lowerWaitStmt
    :: MonadElaborate m => Maybe SensitivityList -> Maybe RAST.RExpr -> Maybe RAST.RExpr -> m ()
lowerWaitStmt mSens mUntil mFor = do
    coalesceAssignments
    s <- get
    sensIdxs <- case mSens of
        Just (SensList names) -> extractSensList names
        Just SensAll -> expandAllSignals (esGlobalEnv s)
        Nothing -> maybe (pure []) extractSignalsR mUntil

    mTimeout <- mapM extractTimeMR mFor

    case mUntil of
        Nothing -> emit (Wait sensIdxs mTimeout)
        Just cond -> do
            ((condIdx, waitI), condInsts) <- gatherInstrs $ do
                ((), waitInst) <- gatherInstrs $ emit (Wait sensIdxs mTimeout)
                c <- elabRExpr cond
                pure (c, waitInst)

            mapM_ emit waitI
            mapM_ emit condInsts

            let jumpBack = -(length condInsts + length waitI)
            emit (JumpIfNot condIdx jumpBack)

-- | Expand every signal entry in the global environment across all flattened slots.
expandAllSignals
    :: MonadElaborate m => Map.Map k (MemIndex, ST.VType, AST.ObjectClass) -> m [MemIndex]
expandAllSignals globalEnv =
    concat
        <$> mapM
            ( \case
                (idx, sigType, AST.ObjSignal) -> do
                    actualType <- derefTypeM sigType
                    let nSlots = typeSlotCount actualType
                    pure [slotOffset idx k | k <- [0 .. nSlots - 1]]
                _ -> pure []
            )
            (Map.elems globalEnv)

-- | Helper to evaluate a static literal or elaborate an expression.
elabStaticLitOrExpr :: MonadElaborate m => ST.VType -> RAST.RExpr -> m MemIndex
elabStaticLitOrExpr targetType valExpr = case RAST.rExprDesc valExpr of
    RAST.RLit (AST.LChar c) -> emitStaticLit (AST.LChar c)
    RAST.RLit (AST.LString s) -> emitStaticLit (AST.LString s)
    RAST.RLit (AST.LBitString sz b s) -> emitStaticLit (AST.LBitString sz b s)
    _ -> elabRExpr valExpr
    where
        emitStaticLit lit = do
            idx <- allocMem
            val <- evalStaticRExpr' (Just targetType) (RAST.untypedRExpr (RAST.RLit lit))
            emit (LoadConst val idx)
            pure idx

-- | Lower a resolved sequential simple signal assignment.
lowerSigAssign
    :: MonadElaborate m => RAST.RExpr -> Maybe DelayMechanism -> [RAST.RWaveformElement] -> m ()
lowerSigAssign targetExpr _ waveforms = do
    targetType <- case RAST.rExprType targetExpr of
        ST.VUndefined -> resolveExprType targetExpr
        t -> pure t
    withExpectedType (Just targetType) $
        forM_ waveforms $ \case
            RAST.RWFElem valExpr mDelay -> do
                valIdx <- elabStaticLitOrExpr targetType valExpr
                d <- maybe (pure 0) extractTimeMR mDelay
                elabAssignmentR targetExpr valIdx d
            RAST.RWFElemUnaffected -> pure ()

-- | Look up the elaborated runtime type of a plain object/index/field name
-- chain purely from 'esObjTypes', returning 'Nothing' for calls or protected
-- methods.
lookupElabNameType :: ElabState -> Name -> Maybe ST.VType
lookupElabNameType s = go . stripNameAnnotRec
  where
    lookupField fields field =
        lookup (T.toLower field) [(T.toLower fn, ft) | (fn, ft) <- fields]
    go (AST.NSimple ident) = Map.lookup (T.toLower ident) (esObjTypes s)
    go (AST.NIndexed base [_]) = do
        baseTy <- go base
        case baseTy of
            ST.VArray (_ : rest) elemTy nm ->
                Just $ if null rest then elemTy else ST.VArray rest elemTy nm
            ST.VAccess (ST.VArray (_ : rest) elemTy nm) _ ->
                Just $ if null rest then elemTy else ST.VArray rest elemTy nm
            _ -> Nothing
    go (AST.NSelected prefix field) = do
        prefixTy <- go prefix
        case prefixTy of
            ST.VRecord fields _ -> lookupField fields field
            ST.VAccess (ST.VRecord fields _) _ -> lookupField fields field
            _ -> Nothing
    go _ = Nothing

-- | Resolve the elaborated runtime type of an expression, preferring
-- 'lookupElabNameType' for 'RName' chains so evaluated bounds and SoA layout
-- match what 'elabRExpr' actually allocated.
resolveElabExprType :: MonadElaborate m => RAST.RExpr -> m ST.VType
resolveElabExprType expr = case RAST.rExprDesc expr of
    RAST.RName n -> do
        s <- get
        case lookupElabNameType s n of
            Just vt -> derefTypeM vt
            Nothing -> resolveExprType expr >>= derefTypeM
    _ -> resolveExprType expr >>= derefTypeM

-- | Lower a resolved sequential variable assignment.
lowerVarAssign :: MonadElaborate m => RAST.RExpr -> RAST.RExpr -> m ()
lowerVarAssign targetExpr valExpr = do
    targetType <- case RAST.rExprType targetExpr of
        ST.VUndefined -> resolveExprType targetExpr
        t -> pure t
    rawValIdx <- withExpectedType (Just targetType) (elabStaticLitOrExpr targetType valExpr)
    valIdx <- coerceAssignSoA targetExpr targetType valExpr rawValIdx
    elabAssignmentR targetExpr valIdx (-1)

-- | Coerce a lowered RHS value between SoA and AoS record-array layouts when
-- assigning to a variable or slice whose representation differs from the RHS.
coerceAssignSoA
    :: MonadElaborate m
    => RAST.RExpr -> ST.VType -> RAST.RExpr -> MemIndex -> m MemIndex
coerceAssignSoA targetExpr targetType valExpr rawValIdx
    | RAST.RName targetName <- RAST.rExprDesc targetExpr
    , AST.NSlice base _ <- stripNameAnnotRec targetName = do
        s <- get
        resValTy <- speculate (withExpectedType Nothing (resolveElabExprType valExpr))
        case (lookupElabNameType s base, resValTy) of
            (Just rawBaseTy, Right valTy) -> do
                baseTy <- derefTypeM rawBaseTy
                if not (isJust (soaRecordArrayInfo baseTy))
                    && isJust (soaRecordArrayInfo valTy)
                    then packSoAIfArray valTy rawValIdx
                    else pure rawValIdx
            _ -> pure rawValIdx
    | isNameOrCall valExpr = do
        s <- get
        tgtTy <- case RAST.rExprDesc targetExpr of
            RAST.RName targetName
                | Just rawT <- lookupElabNameType s targetName -> derefTypeM rawT
            _ -> derefTypeM targetType
        if isJust (soaRecordArrayInfo tgtTy)
            then do
                let untypedVal = valExpr{RAST.rExprType = ST.VUndefined}
                resValTy <- speculate (withExpectedType Nothing (resolveElabExprType untypedVal))
                case resValTy of
                    Right valTy@ST.VArray{}
                        | typeSlotCount valTy == 1 -> unpackSoAIfArray tgtTy rawValIdx
                    _ -> pure rawValIdx
            else pure rawValIdx
    | otherwise = pure rawValIdx
  where
    isNameOrCall e = case RAST.rExprDesc e of
        RAST.RName _ -> True
        RAST.RFuncCall{} -> True
        _ -> False

-- | Lower a resolved force assignment.
lowerForceStmt :: MonadElaborate m => RAST.RExpr -> RAST.RExpr -> m ()
lowerForceStmt target val = elabRExpr val >>= \valIdx -> elabAssignmentR target valIdx 0

-- | Emits standard if-then-else branch jumps.
emitIfBranch :: MonadElaborate m => MemIndex -> [Instr] -> [Instr] -> m ()
emitIfBranch condIdx thenInsts elseInsts = case elseInsts of
    [] -> do
        emit (JumpIfNot condIdx (length thenInsts + 1))
        mapM_ emit thenInsts
    _ -> do
        emit (JumpIfNot condIdx (length thenInsts + 2))
        mapM_ emit thenInsts
        emit (Jump (length elseInsts + 1))
        mapM_ emit elseInsts

-- | Lower a resolved if statement.
lowerIfStmt
    :: MonadElaborate m
    => RAST.RExpr
    -> [Located RAST.RSeqStmt]
    -> [(RAST.RExpr, [Located RAST.RSeqStmt])]
    -> Maybe [Located RAST.RSeqStmt]
    -> m ()
lowerIfStmt cond thenStmts elsifs mElse =
    elabElsifs ((cond, thenStmts) : elsifs) mElse

-- | Lower resolved elsif branches.
elabElsifs
    :: MonadElaborate m
    => [(RAST.RExpr, [Located RAST.RSeqStmt])] -> Maybe [Located RAST.RSeqStmt] -> m ()
elabElsifs [] mElse = maybe (pure ()) (mapM_ elabRSeqStmt) mElse
elabElsifs ((cond, stmts) : rest) mElse = do
    condIdx <-
        withExpectedType Nothing $
            elabRExpr
                ( RAST.RExpr
                    (ST.VEnum [AST.ELId "false", AST.ELId "true"] Nothing)
                    ST.BindNone
                    (RAST.RUnary AST.UCondition cond)
                )
    ((), thenInsts) <- gatherInstrs (mapM_ elabRSeqStmt stmts)
    ((), elseInsts) <- gatherInstrs (elabElsifs rest mElse)
    emitIfBranch condIdx thenInsts elseInsts

-- | Lower a resolved case statement.
lowerCaseStmt :: MonadElaborate m => IsMatching -> RAST.RExpr -> [RAST.RCaseAlternative] -> m ()
lowerCaseStmt isMatch expr alts = do
    switchIdx <- elabRExpr expr
    switchType <- case RAST.rExprType expr of
        ST.VUndefined -> resolveExprType expr
        t -> pure t
    elabCaseAlts switchType isMatch switchIdx alts

-- | Lower resolved case alternatives.
elabCaseAlts
    :: MonadElaborate m
    => ST.VType
    -> IsMatching
    -> MemIndex
    -> [RAST.RCaseAlternative]
    -> m ()
elabCaseAlts _ _ _ [] = pure ()
elabCaseAlts switchType isMatch switchIdx (RAST.RCaseAlternative choices seqStmts : rest)
    | any isOthers choices = mapM_ elabRSeqStmt seqStmts
    | otherwise = do
        initCondIdx <- emitConst (VBool False)

        finalCondIdx <- withExpectedType (Just switchType) (foldM elabChoice initCondIdx choices)

        ((), bodyInsts) <- gatherInstrs (mapM_ elabRSeqStmt seqStmts)
        ((), restInsts) <-
            gatherInstrs (elabCaseAlts switchType isMatch switchIdx rest)
        emitIfBranch finalCondIdx bodyInsts restInsts
    where
        isOthers ChoiceOthers = True
        isOthers _ = False

        elabChoice currIdx (ChoiceExpr ce) = do
            cIdx <- mkRExpr ce >>= elabRExpr
            temp <- allocMem
            nextIdx <- allocMem
            emit (BinOp (if isMatch then OpMatchEq else OpEq) switchIdx cIdx temp)
            condBoolIdx <-
                if isMatch
                    then do
                        cb <- allocMem
                        emit (UnOp OpCondition temp cb)
                        pure cb
                    else pure temp
            emit (BinOp OpOrBool currIdx condBoolIdx nextIdx)
            pure nextIdx
        elabChoice currIdx (ChoiceDiscrete dr) = do
            vrng <- elabDiscreteRange dr
            (isDownto, e1, e2) <- case vrng of
                ST.VRangeTo a b -> pure (False, a, b)
                ST.VRangeDownto a b -> pure (True, a, b)
            idx1 <- elabRExpr e1
            idx2 <- elabRExpr e2
            t1 <- allocMem
            t2 <- allocMem
            res <- allocMem
            nextIdx <- allocMem
            case (isDownto, isMatch) of
                (True, True) -> do
                    emit (BinOp OpMatchLte switchIdx idx1 t1)
                    emit (BinOp OpMatchGte switchIdx idx2 t2)
                (True, False) -> do
                    emit (BinOp OpLte switchIdx idx1 t1)
                    emit (BinOp OpGte switchIdx idx2 t2)
                (False, True) -> do
                    emit (BinOp OpMatchGte switchIdx idx1 t1)
                    emit (BinOp OpMatchLte switchIdx idx2 t2)
                (False, False) -> do
                    emit (BinOp OpGte switchIdx idx1 t1)
                    emit (BinOp OpLte switchIdx idx2 t2)

            let getCond :: MonadElaborate m => Int -> m Int
                getCond t
                    | isMatch = do
                        cb <- allocMem
                        emit (UnOp OpCondition t cb)
                        pure cb
                    | otherwise = pure t
            cb1 <- getCond t1
            cb2 <- getCond t2
            emit (BinOp OpAndBool cb1 cb2 res)
            emit (BinOp OpOrBool currIdx res nextIdx)
            pure nextIdx
        elabChoice currIdx _ = pure currIdx

-- | Lower a resolved loop statement.
lowerLoopStmt
    :: MonadElaborate m => Maybe Ident -> Maybe IterationScheme -> [Located RAST.RSeqStmt] -> m ()
lowerLoopStmt mLabel mScheme seqStmts = case mScheme of
    Nothing -> do
        ((), rawBodyInsts) <- gatherInstrs (mapM_ elabRSeqStmt seqStmts)
        let bodyInsts = resolveLoopJumps mLabel 1 2 rawBodyInsts
        mapM_ emit bodyInsts
        emit (Jump (-(length bodyInsts)))
    Just (ForLoop loopVar discreteRng) -> do
        vrng <- elabDiscreteRange discreteRng
        (isDownto, e1, e2) <- case vrng of
            ST.VRangeTo a b -> pure (False, a, b)
            ST.VRangeDownto a b -> pure (True, a, b)

        e1Idx <- elabRExpr e1
        e2Idx <- elabRExpr e2

        varIdx <- allocMem
        emit (Move e1Idx varIdx)

        s <- get
        let oldEnv = esEnv s
        put (setEsEnv (Map.insert (T.toLower loopVar) varIdx oldEnv) s)

        condIdx <- allocMem
        ((), rawBodyInsts) <- gatherInstrs (mapM_ elabRSeqStmt seqStmts)
        let bodyInsts = resolveLoopJumps mLabel 1 4 rawBodyInsts

        emit (BinOp (if isDownto then OpLt else OpGt) varIdx e2Idx condIdx)
        emit (JumpIf condIdx (length bodyInsts + 4))
        mapM_ emit bodyInsts

        oneIdx <- emitConst (VInt 1)
        emit (BinOp (if isDownto then OpSub else OpAdd) varIdx oneIdx varIdx)

        emit (Jump (-(length bodyInsts + 4)))

        s' <- get
        put (setEsEnv oldEnv s')
    Just (WhileLoop cond) -> do
        ((), rawBodyInsts) <- gatherInstrs (mapM_ elabRSeqStmt seqStmts)
        ((), condInsts) <- gatherInstrs $ do
            rCond <- mkRExpr cond
            condIdx <-
                elabRExpr
                    ( RAST.RExpr
                        (ST.VEnum [ELId "false", ELId "true"] Nothing)
                        ST.BindNone
                        (RAST.RUnary AST.UCondition rCond)
                    )
            let jumpForward = length rawBodyInsts + 2
            emit (JumpIfNot condIdx jumpForward)

        let bodyInsts = resolveLoopJumps mLabel 1 2 rawBodyInsts
        mapM_ emit condInsts
        mapM_ emit bodyInsts
        emit (Jump (-(length condInsts + length bodyInsts)))

-- | Lower a resolved next statement.
lowerNextStmt :: MonadElaborate m => Maybe Ident -> Maybe RAST.RExpr -> m ()
lowerNextStmt mTarget mCond = case mCond of
    Just cond -> do
        condIdx <-
            withExpectedType Nothing $
                elabRExpr
                    ( RAST.RExpr
                        (ST.VEnum [AST.ELId "false", AST.ELId "true"] Nothing)
                        ST.BindNone
                        (RAST.RUnary AST.UCondition cond)
                    )
        emit (JumpIfNot condIdx 2)
        emit (LoopNext mTarget)
    Nothing -> emit (LoopNext mTarget)

-- | Lower a resolved exit statement.
lowerExitStmt :: MonadElaborate m => Maybe Ident -> Maybe RAST.RExpr -> m ()
lowerExitStmt mTarget mCond = case mCond of
    Just cond -> do
        condIdx <-
            withExpectedType Nothing $
                elabRExpr
                    ( RAST.RExpr
                        (ST.VEnum [AST.ELId "false", AST.ELId "true"] Nothing)
                        ST.BindNone
                        (RAST.RUnary AST.UCondition cond)
                    )
        emit (JumpIfNot condIdx 2)
        emit (LoopExit mTarget)
    Nothing -> emit (LoopExit mTarget)

-- | Lower a resolved return statement.
lowerReturnStmt :: MonadElaborate m => Maybe RAST.RExpr -> m ()
lowerReturnStmt mExpr = case mExpr of
    Just expr -> do
        mRetType <- gets esReturnType
        valIdx <- withExpectedType mRetType (elabRExpr expr)
        (slots, finalValIdx) <- case mRetType of
            Just vt -> do
                actType <- derefTypeM vt
                let retSlots = typeSlotCount actType
                    isArrayRet = case actType of
                        ST.VArray{} -> True
                        _ -> False
                    needSoACheck = isJust (soaRecordArrayInfo actType) || (retSlots == 1 && isArrayRet)
                converted <-
                    if needSoACheck
                        then do
                            exprType <- withExpectedType Nothing (resolveElabExprType expr)
                            let exprSlots = typeSlotCount exprType
                            if retSlots == 1 && isJust (soaRecordArrayInfo exprType)
                                then packSoAIfArray exprType valIdx
                                else
                                    if isJust (soaRecordArrayInfo actType) && exprSlots == 1
                                        then unpackSoAIfArray actType valIdx
                                        else pure valIdx
                        else pure valIdx
                return (retSlots, converted)
            Nothing -> return (1, valIdx)
        s'' <- get
        env <- ask
        case esReturnIdx s'' of
            Just retIdx -> do
                if slots == 1
                    then emit (Move finalValIdx retIdx)
                    else forM_ [0 .. slots - 1] $ \i ->
                        emit (Move (slotOffset finalValIdx i) (slotOffset retIdx i))
                when (eeInSubprog env || eeInlining env) $ emit Return
            Nothing ->
                throwError "Return statement with value outside of function"
    Nothing -> do
        env <- ask
        when (eeInSubprog env || eeInlining env) $ emit Return

-- | Helper to evaluate and format assertion and report messages.
elabReportMessage :: MonadElaborate m => RAST.RExpr -> m (Either T.Text MemIndex)
elabReportMessage report = do
    res <- speculate (evalStaticRExpr report)
    case res of
        Right (VString val) -> pure (Left val)
        Right (VArray items) ->
            let toChar (VEnum c) = toEnum c
                toChar _ = '?'
             in pure (Left (T.pack (map toChar items)))
        _ -> Right <$> elabRExpr report

-- | Lower a resolved assertion statement.
lowerAssertStmt :: MonadElaborate m => RAST.RExpr -> Maybe RAST.RExpr -> Maybe RAST.RExpr -> m ()
lowerAssertStmt cond report mSeverity = do
    condIdx <- elabRExpr cond
    mIdx <- maybe (pure (Left "Assertion violation")) elabReportMessage report
    let sev = maybe 2 extractRSeverity mSeverity
    emit (Assert condIdx mIdx sev)

-- | Lower a resolved report statement.
lowerReportStmt :: MonadElaborate m => RAST.RExpr -> Maybe RAST.RExpr -> m ()
lowerReportStmt report mSeverity = do
    mIdx <- elabReportMessage report
    let sev = maybe 0 extractRSeverity mSeverity
    emit (Report mIdx sev)

-- | Lower a resolved sequential conditional signal assignment.
lowerSeqCondAssign
    :: MonadElaborate m
    => SrcSpan -> Maybe Ident -> RAST.RExpr -> Maybe DelayMechanism -> [RAST.RCondWaveform] -> m ()
lowerSeqCondAssign loc lbl target delay condWaveforms = do
    let buildIf [] = pure ()
        buildIf (RAST.RCondWaveform wf mc : rest) = case mc of
            Just cond -> do
                condIdx <- elabRExpr cond
                ((), thenInsts) <-
                    gatherInstrs $ do
                        elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RSigAssign lbl target delay wf)))
                        coalesceAssignments
                ((), elseInsts) <- gatherInstrs (buildIf rest)
                emitIfBranch condIdx thenInsts elseInsts
            Nothing -> do
                elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RSigAssign lbl target delay wf)))
                coalesceAssignments
    buildIf condWaveforms

-- | Lower a resolved sequential selected signal assignment.
lowerSeqSelectAssign
    :: MonadElaborate m
    => SrcSpan
    -> Maybe Ident
    -> IsMatching
    -> RAST.RExpr
    -> RAST.RExpr
    -> Maybe DelayMechanism
    -> [RAST.RSelectWaveform]
    -> m ()
lowerSeqSelectAssign loc lbl isMatch sel target delay selWaveforms = do
    let alts =
            map
                ( \(RAST.RSelectWaveform wf choices) ->
                    RAST.RCaseAlternative
                        choices
                        [L loc (RAST.RSeqStmt (RAST.RSigAssign lbl target delay wf))]
                )
                selWaveforms
    elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RCaseStmt lbl isMatch sel alts)))

-- | Lower a resolved sequential selected variable assignment.
lowerSeqSelectVarAssign
    :: MonadElaborate m
    => SrcSpan -> Maybe Ident -> IsMatching -> RAST.RExpr -> RAST.RExpr -> [SelectVarExpr] -> m ()
lowerSeqSelectVarAssign loc lbl isMatch sel target selWaveforms = do
    alts <-
        mapM
            ( \(SelectVarExpr val choices) -> do
                rVal <- mkRExpr val
                pure
                    ( RAST.RCaseAlternative
                        choices
                        [L loc (RAST.RSeqStmt (RAST.RVarAssign lbl target rVal))]
                    )
            )
            selWaveforms
    elabRSeqStmt (L loc (RAST.RSeqStmt (RAST.RCaseStmt lbl isMatch sel alts)))

-- | Lower resolved conditional analysis sequential construct.
lowerCondAnalyzeSeq
    :: MonadElaborate m
    => RAST.RExpr
    -> [Located RAST.RSeqStmt]
    -> [(RAST.RExpr, [Located RAST.RSeqStmt])]
    -> Maybe [Located RAST.RSeqStmt]
    -> m ()
lowerCondAnalyzeSeq = evalCondAnalyze elabRSeqStmt

-- | Lower a resolved sequential block statement.
lowerSeqBlockStmt
    :: MonadElaborate m => Maybe Ident -> [Located Decl] -> [Located RAST.RSeqStmt] -> m ()
lowerSeqBlockStmt lbl decls stmts = do
    s <- get
    env <- ask
    let oldEnv = esEnv s
        oldStatic = esStaticEnv s
        oldType = esTypeEnv s
        oldPath = eePath env
        pathName = maybe "anonymous_seq_block" T.toLower lbl
        newEnv env' =
            env'
                { eePath = oldPath ++ [pathName]
                , eeInstPath = eeInstPath env' ++ [pathName]
                }

    local newEnv $ do
        resMap <- gets esResolutionsMap
        mapM_ (\(L l d) -> elabRDecl (L l (RAST.declToRDecl resMap d))) decls
        mapM_ elabRSeqStmt stmts
        modify' $ \s' ->
            overNameEnv (\ne -> ne{neEnv = oldEnv, neStaticEnv = oldStatic, neTypeEnv = oldType}) s'

-- | Lower a break statement in sequential context.
lowerBreakStmt
    :: MonadElaborate m => Maybe [Name] -> Maybe [BreakElement] -> Maybe RAST.RExpr -> m ()
lowerBreakStmt on use when = do
    sensIdxs <- case on of
        Just names ->
            Set.toList . Set.fromList . concat
                <$> mapM (extractSignalsR . RAST.untypedRExpr . RAST.RName) names
        Nothing -> pure []

    breakElems <- maybe (pure []) (mapM elabBreakElem) use

    mCondIdx <- case when of
        Just e ->
            Just
                <$> elabRExpr
                    ( RAST.RExpr
                        (ST.VEnum [ELId "false", ELId "true"] Nothing)
                        ST.BindNone
                        (RAST.RUnary AST.UCondition e)
                    )
        Nothing -> pure Nothing

    emit (Break sensIdxs breakElems mCondIdx)

-- | Lower a procedure call statement.
lowerCallStmt :: MonadElaborate m => Name -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
lowerCallStmt subprogName gActuals pActuals = do
    (baseCallName, extraActuals) <- case stripNameAnnot subprogName of
        AST.NIndexed base es -> do
            as <- mapM (fmap (RAST.RAssocElem Nothing) . mkRExpr) es
            pure (base, as)
        other -> pure (other, [])
    let allActuals = extraActuals ++ pActuals
    case allActuals of
        [RAST.RAssocElem _ targetExpr]
            | isUnqualifiedDeallocate baseCallName gActuals allActuals -> do
                mTargetType <- speculate (resolveElabExprType targetExpr)
                case mTargetType of
                    Right ST.VAccess{} ->
                        lowerVarAssign targetExpr (RAST.untypedRExpr (RAST.RLit AST.LNull))
                    _ -> lowerUserCallStmt subprogName gActuals pActuals
        _ -> lowerUserCallStmt subprogName gActuals pActuals

-- | Recognize an unqualified or @std.standard.deallocate@ call with one actual.
isUnqualifiedDeallocate :: Name -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> Bool
isUnqualifiedDeallocate nm gActuals pActuals =
    null gActuals
        && length pActuals == 1
        && case stripNameAnnotRec nm of
            AST.NSimple ident -> T.toLower ident == "deallocate"
            AST.NSelected (AST.NSelected (AST.NSimple lib) pkg) ident ->
                T.toLower lib == "std"
                    && T.toLower pkg == "standard"
                    && T.toLower ident == "deallocate"
            _ -> False

-- | Lower a user-defined or built-in non-@deallocate@ procedure call statement.
lowerUserCallStmt :: MonadElaborate m => Name -> [RAST.RAssocElem] -> [RAST.RAssocElem] -> m ()
lowerUserCallStmt subprogName gActuals pActuals =
    withPackageContext subprogName $ do
        extraActuals <- case stripNameAnnot subprogName of
            AST.NIndexed _ es -> mapM (fmap (RAST.RAssocElem Nothing) . mkRExpr) es
            _ -> pure []
        let allActuals = extraActuals ++ pActuals

        s <- get
        resolvedDef <- resolveSubprog subprogName allActuals Nothing
        let spec = rsdSpec resolvedDef
            rdecls = rsdRDecls resolvedDef
            rstmts = rsdRStmts resolvedDef

        -- Check if it's a protected method.
        mProtectedResult <-
            elabProtectedTypeCall s subprogName spec gActuals allActuals rdecls rstmts
        case mProtectedResult of
            Just _ -> pure ()
            Nothing -> do
                let gFormals = case spec of
                        AST.ProcSpec _ (Just gs) _ -> gs
                        AST.FuncSpec _ _ (Just gs) _ _ _ -> gs
                        _ -> []
                    getIds (AST.IObjDecl _ ids _ _) = map T.toLower ids
                    getIds _ = []
                    gNames = concat [getIds f | L _ f <- gFormals]
                oldStatic <- gets esStaticEnv
                applyGenericMapR gFormals gActuals
                sCurrent <- get
                let genericsMap =
                        Map.filterWithKey
                            (\k _ -> Set.member k (Set.fromList gNames))
                            (esStaticEnv sCurrent)
                modify' $ \s' -> setEsStaticEnv oldStatic s'

                let pFormals = case spec of
                        ProcSpec _ _ ps -> ps
                        FuncSpec _ _ _ ps _ _ -> ps
                oldEnv <- gets esEnv
                oldObjTypes <- gets esObjTypes
                let goCallFormals [] = pure []
                    goCallFormals (L _ (AST.IObjDecl _ ids (AST.IntfMode _ st) mDef) : rest) = do
                        vt <- elabSubtypeInd st
                        modify' $ \s' ->
                            overNameEnv
                                ( \ne ->
                                    ne
                                        { neEnv =
                                            foldr
                                                ( \ident env' ->
                                                    Map.insert (T.toLower ident) (-1) env'
                                                )
                                                (esEnv s')
                                                ids
                                        , neObjTypes =
                                            foldr
                                                ( \ident env' ->
                                                    Map.insert (T.toLower ident) vt env'
                                                )
                                                (esObjTypes s')
                                                ids
                                        }
                                )
                                s'
                        resids <- goCallFormals rest
                        pure (map (\ident -> (T.toLower ident, vt, mDef)) ids ++ resids)
                    goCallFormals (_ : rest) = goCallFormals rest
                formals <- goCallFormals pFormals
                modify' $ \s' ->
                    overNameEnv (\ne -> ne{neEnv = oldEnv, neObjTypes = oldObjTypes}) s'

                mBound <- bindActualsR False formals allActuals
                case mBound of
                    Nothing ->
                        throwError
                            "Internal Error: Could not bind actuals after resolution"
                    Just boundExprs -> do
                        actualTypes <-
                            zipWithM
                                ( \act (_, formalType, _) ->
                                    withExpectedType (Just formalType) (resolveExprType act)
                                )
                                boundExprs
                                formals

                        let findFormalInfo name =
                                listToMaybe
                                    [ (mClass, mMode)
                                    | L _ (AST.IObjDecl mClass idents (AST.IntfMode mMode _) _) <-
                                        pFormals
                                    , T.toLower name `elem` map T.toLower idents
                                    ]
                        zipWithM_
                            ( \expr (formalName, _, _) ->
                                case findFormalInfo formalName of
                                    Just (Just AST.ObjSignal, Just mode)
                                        | mode == AST.ModeOut || mode == AST.ModeInOut -> do
                                            actualIdx <- elabRExpr expr
                                            baseType <- resolveExprType expr >>= derefTypeM
                                            forM_ (zip [0 ..] (typeSlotTypes baseType)) $ \(k, lt) ->
                                                void $
                                                    getOrCreateDriverIdx (slotOffset actualIdx k) lt
                                    _ -> pure ()
                            )
                            boundExprs
                            formals

                        rawIdxs <-
                            zipWithM
                                (\expr (_, vt, _) -> withExpectedType (Just vt) (elabRExpr expr))
                                boundExprs
                                formals

                        perFormalIdxs <-
                            zipWithM
                                ( \baseIdx ((_, vt, _), actTy) -> do
                                    effFormalType <- derefTypeM (constrainType vt actTy)
                                    actValType <- derefTypeM actTy
                                    let effSlots = typeSlotCount effFormalType
                                        actSlots = typeSlotCount actValType
                                    if isJust (soaRecordArrayInfo effFormalType) && actSlots == 1
                                        then do
                                            unpacked <- unpackSoAIfArray effFormalType baseIdx
                                            return
                                                [slotOffset unpacked i | i <- [0 .. effSlots - 1]]
                                        else
                                            if effSlots == 1
                                                && isJust (soaRecordArrayInfo actValType)
                                                then do
                                                    packed <- packSoAIfArray actValType baseIdx
                                                    return [packed]
                                                else
                                                    return
                                                        [ slotOffset baseIdx i
                                                        | i <- [0 .. effSlots - 1]
                                                        ]
                                )
                                rawIdxs
                                (zip formals actualTypes)
                        let actualIdxs = concat perFormalIdxs

                        case ( rsdForeign resolvedDef
                             , classifyIntrinsic (rsdPackage resolvedDef) spec actualTypes Nothing
                             ) of
                            (Just fTarget, _) -> do
                                (fSpec, modesAndTypes) <-
                                    prepareForeignCall fTarget pFormals formals actualTypes Nothing
                                argGroups <-
                                    zipWithM
                                        ( \(mode, effTy) ((fName, _, _), (expr, actIdxs)) -> case mode of
                                            ParamIn -> pure (actIdxs, Nothing)
                                            _ -> do
                                                let nSlots = length actIdxs
                                                    isSigFormal = case findFormalInfo fName of
                                                        Just (Just AST.ObjSignal, _) -> True
                                                        _ -> False
                                                    wbDelay = if isSigFormal then 0 else (-1)
                                                tmpBase <- allocMemN nSlots
                                                recordRegMeta tmpBase effTy
                                                let tmpIdxs =
                                                        [ slotOffset tmpBase i
                                                        | i <- [0 .. nSlots - 1]
                                                        ]
                                                when (mode == ParamInOut) $
                                                    zipWithM_
                                                        (\sIdx tIdx -> emit (Move sIdx tIdx))
                                                        actIdxs
                                                        tmpIdxs
                                                pure (tmpIdxs, Just (expr, tmpBase, wbDelay))
                                        )
                                        modesAndTypes
                                        (zip formals (zip boundExprs perFormalIdxs))
                                let callIdxs = concatMap fst argGroups
                                    writebacks = [wb | (_, Just wb) <- argGroups]
                                emit (Call (NativeIntrinsic (IntrinForeign fSpec)) callIdxs (-1))
                                forM_ writebacks $ \(tgtExpr, tmpBase, wbDelay) ->
                                    elabAssignmentR tgtExpr tmpBase wbDelay
                            (Nothing, Just intrin) -> do
                                emit (Call (NativeIntrinsic intrin) actualIdxs (-1))
                                let isSimpleNameExpr e = case RAST.rExprDesc e of
                                        RAST.RName n
                                            | AST.NSimple _ <- stripNameAnnotRec n -> True
                                        _ -> False
                                when (intrin == IntrinUniform) $
                                    forM_ (zip formals (zip boundExprs perFormalIdxs)) $
                                        \((fName, _, _), (expr, actIdxs)) ->
                                            case (findFormalInfo fName, actIdxs) of
                                                (Just (_, mMode), [actIdx])
                                                    | mMode
                                                        `elem` [ Just AST.ModeOut
                                                               , Just AST.ModeInOut
                                                               ]
                                                    , not (isSimpleNameExpr expr) ->
                                                        elabAssignmentR expr actIdx (-1)
                                                _ -> pure ()
                            (Nothing, Nothing) -> do
                                callerEnv <- ask
                                curState <- get
                                delayParams <-
                                    if stmtsHaveNonLitDelay rstmts
                                        then collectStaticDelayParams findFormalInfo formals boundExprs
                                        else pure Map.empty
                                let effGenericsMap = Map.union delayParams genericsMap
                                    mPtTag = protectedMethodCtx callerEnv curState spec
                                    mPkgTag = case eePkgCtx callerEnv of
                                        Just p -> Just p
                                        Nothing -> rsdPackage resolvedDef
                                    cacheKey =
                                        SubprogCacheKey
                                            spec
                                            actualTypes
                                            effGenericsMap
                                            Nothing
                                            mPtTag
                                            mPkgTag
                                curSubprogIR <- gets esSubprogIR
                                sub <- case Map.lookup cacheKey curSubprogIR of
                                    Just compiled -> pure compiled
                                    Nothing -> do
                                        curId <- gets esNextSubprogId
                                        modify' $ \st -> setEsNextSubprogId (curId + 1) st
                                        let subNameText = renderSubprogName cacheKey
                                            stub =
                                                Subprogram
                                                    (SubprogId curId)
                                                    subNameText
                                                    (listArray (0, -1) [])
                                                    (listArray (0, -1) [])
                                                    (listArray (0, -1) [])
                                                    0
                                                    []
                                                    0
                                                    0
                                                    0
                                                    T.empty
                                                    subNameText
                                                    IM.empty
                                                    IM.empty
                                        modify' $ \s' ->
                                            setEsSubprogIR
                                                (Map.insert cacheKey stub (esSubprogIR s'))
                                                s'
                                        let mCalleeFile =
                                                lookupPkgFilePath
                                                    curState
                                                    (rsdPackage resolvedDef)
                                        compiled <-
                                            local
                                                ( \e ->
                                                    e
                                                        { eePkgCtx = mPkgTag
                                                        , eeFilePath =
                                                            fromMaybe
                                                                (eeFilePath e)
                                                                mCalleeFile
                                                        }
                                                )
                                                $ compileSubprogram
                                                    spec
                                                    effGenericsMap
                                                    actualTypes
                                                    Nothing
                                                    rdecls
                                                    rstmts
                                        modify' $ \s' ->
                                            setEsSubprogIR
                                                (Map.insert cacheKey compiled (esSubprogIR s'))
                                                s'
                                        pure compiled
                                emit
                                    ( Call
                                        (UserSubprog (subId sub) (subRenderedName sub))
                                        actualIdxs
                                        (-1)
                                    )

-- | Check whether a resolved expression is a physical time literal.
isLiteralTimeExpr :: RAST.RExpr -> Bool
isLiteralTimeExpr (RAST.RExpr _ _ (RAST.RLit (AST.LPhysical _ _))) = True
isLiteralTimeExpr _ = False

-- | Check whether any waveform element contains a non-literal delay expression.
waveformsHaveNonLitDelay :: [RAST.RWaveformElement] -> Bool
waveformsHaveNonLitDelay = any hasNonLit
  where
    hasNonLit (RAST.RWFElem _ (Just e)) = not (isLiteralTimeExpr e)
    hasNonLit _ = False

-- | Check whether a list of sequential statements contains any @wait for@ or
-- waveform @after@ clause whose delay is not a physical literal.
stmtsHaveNonLitDelay :: [Located RAST.RSeqStmt] -> Bool
stmtsHaveNonLitDelay = any (stmtHasNonLitDelay . unLoc)
  where
    unLoc (L _ s) = s
    stmtHasNonLitDelay (RAST.RSeqStmt desc) = case desc of
        RAST.RWaitStmt _ _ _ (Just e) -> not (isLiteralTimeExpr e)
        RAST.RSigAssign _ _ _ wfs -> waveformsHaveNonLitDelay wfs
        RAST.RSeqCondAssign _ _ _ cwfs ->
            any (\(RAST.RCondWaveform wfs _) -> waveformsHaveNonLitDelay wfs) cwfs
        RAST.RSeqSelectAssign _ _ _ _ _ swfs ->
            any (\(RAST.RSelectWaveform wfs _) -> waveformsHaveNonLitDelay wfs) swfs
        RAST.RIfStmt _ _ _ thenStmts elsifs mElse ->
            stmtsHaveNonLitDelay thenStmts
                || any (stmtsHaveNonLitDelay . snd) elsifs
                || maybe False stmtsHaveNonLitDelay mElse
        RAST.RCaseStmt _ _ _ alts ->
            any (\(RAST.RCaseAlternative _ body) -> stmtsHaveNonLitDelay body) alts
        RAST.RLoopStmt _ _ body -> stmtsHaveNonLitDelay body
        RAST.RSeqBlockStmt _ _ body -> stmtsHaveNonLitDelay body
        RAST.RCondAnalyzeSeq _ thenStmts elsifs mElse ->
            stmtsHaveNonLitDelay thenStmts
                || any (stmtsHaveNonLitDelay . snd) elsifs
                || maybe False stmtsHaveNonLitDelay mElse
        _ -> False

-- | Check whether a static value is a compact scalar suitable for specializing
-- procedures with non-literal delays (avoiding code bloat on strings/arrays).
isStaticDelayParamVal :: Value -> Bool
isStaticDelayParamVal VTime{} = True
isStaticDelayParamVal VReal{} = True
isStaticDelayParamVal VInt{} = True
isStaticDelayParamVal VBool{} = True
isStaticDelayParamVal VEnum{} = True
isStaticDelayParamVal _ = False

-- | Collect statically evaluable scalar @constant@ (or default mode-@in@)
-- actuals so procedures with non-literal @wait for@ / @after@ expressions can
-- resolve static delays (e.g. OSVVM @CreateClock@ / @CreateReset@).
collectStaticDelayParams
    :: MonadElaborate m
    => (Ident -> Maybe (Maybe AST.ObjectClass, Maybe AST.Mode))
    -> [(Ident, ST.VType, Maybe Expr)]
    -> [RAST.RExpr]
    -> m (Map.Map Ident Value)
collectStaticDelayParams findFormalInfo formals boundExprs =
    foldM step Map.empty (zip formals boundExprs)
  where
    isConstInFormal name = case findFormalInfo name of
        Just (Just AST.ObjConstant, _) -> True
        Just (Nothing, Nothing) -> True
        Just (Nothing, Just AST.ModeIn) -> True
        _ -> False
    step acc ((fName, fType, _), expr)
        | not (isConstInFormal fName) = pure acc
        | otherwise = do
            res <- withExpectedType (Just fType) (speculate (evalStaticRExpr' (Just fType) expr))
            pure $ case res of
                Right val | isStaticDelayParamVal val -> Map.insert (T.toLower fName) val acc
                _ -> acc

-- | Assigns a value to a resolved target expression.
elabAssignmentR :: MonadElaborate m => RAST.RExpr -> MemIndex -> Time -> m ()
elabAssignmentR tgt valIdx d =
    withExpectedType Nothing (elabAssignmentRImpl tgt valIdx d)

-- | Internal implementation of resolved assignment.
elabAssignmentRImpl :: MonadElaborate m => RAST.RExpr -> MemIndex -> Time -> m ()
elabAssignmentRImpl (RAST.RExpr vtype bind desc) valIdx d = case desc of
    RAST.ROpen -> return ()
    RAST.RName name
        | name /= stripLibraryPrefix name ->
            elabAssignmentR (RAST.RExpr vtype bind (RAST.RName (stripLibraryPrefix name))) valIdx d
        | otherwise -> do
            expandedName <- expandNameAliases name
            case stripNameAnnot expandedName of
                NSimple simpleName ->
                    lowerSimpleAssignment simpleName valIdx d
                NSelected prefix field ->
                    lowerSelectedAssignment prefix field valIdx d
                NIndexed base exprs ->
                    lowerIndexedAssignment base exprs valIdx d
                NSlice base rng ->
                    lowerSliceAssignment base rng valIdx d
                _ ->
                    throwError $
                        "Unsupported assignment target: "
                            ++ show (EName name)
    RAST.RAggregate elems ->
        lowerAggregateAssignment elems valIdx d
    RAST.RQual _ expr ->
        elabAssignmentR expr valIdx d
    RAST.RFuncCall{} ->
        throwError "Function call on LHS not yet fully supported"
    _ ->
        throwError $
            "Unsupported assignment target: "
                ++ show desc

-- | Lower an assignment to a simple signal or variable name.
-- | Given a signal index and its type, register or retrieve the driver index for the current process
-- if the signal type has a resolution function.
getOrCreateDriverIdx :: MonadElaborate m => MemIndex -> ST.VType -> m MemIndex
getOrCreateDriverIdx sigIdx baseType
    | sigIdx < 0 = pure sigIdx
    | otherwise = do
        mRes <- getResolutionM baseType
        case mRes of
            Nothing -> pure sigIdx
            Just resFn -> do
                s <- get
                let pid = esNextProc s
                    procDrivers = IM.findWithDefault IM.empty sigIdx (esDrivers s)
                case IM.lookup pid procDrivers of
                    Just idx -> pure idx
                    Nothing -> do
                        idx <- do
                            env <- ask
                            if eeInSubprog env
                                then do
                                    st <- get
                                    let dIdx = esNextMem st
                                    modify' (setEsNextMem (dIdx + 1))
                                    return dIdx
                                else allocMem
                        let newProcDrivers = IM.insert pid idx procDrivers
                            finalResFn =
                                if isBitType baseType
                                    && ( T.toLower resFn == "resolved"
                                            || T.toLower resFn == "resolved_bit"
                                       )
                                    then "resolved_bit"
                                    else resFn
                        modify' $ \s' ->
                            setEsResolutions
                                (Map.insert sigIdx finalResFn (esResolutions s'))
                                (setEsDrivers (IM.insert sigIdx newProcDrivers (esDrivers s')) s')
                        pure idx

-- | Lower an assignment to a simple signal or variable name.
lowerSimpleAssignment :: MonadElaborate m => Ident -> MemIndex -> Time -> m ()
lowerSimpleAssignment simpleName valIdx d = do
    destIdx <- lookupIdent simpleName
    baseType <- resolvePrefixType (NSimple simpleName)
    actualBaseType <- derefTypeM baseType
    case actualBaseType of
        _
            | isFlatRecordOrSoA actualBaseType -> do
                let slots = typeSlotCount actualBaseType
                    slotTypes = typeSlotTypes actualBaseType
                    isSoA = isJust (soaRecordArrayInfo actualBaseType)
                if d < 0
                    then do
                        if slots == 1
                            then emit (Move valIdx destIdx)
                            else emit (CopyMem valIdx destIdx slots)
                    else do
                        forM_ (zip [0 .. slots - 1] slotTypes) $ \(i, slotType) -> do
                            let sIdx = slotOffset destIdx i
                                vIdx = slotOffset valIdx i
                            targetIdx <- getOrCreateDriverIdx sIdx slotType
                            slotDeref <- derefTypeM slotType
                            let needProj = case slotDeref of
                                    ST.VArray{} -> isSoA
                                    _ -> False
                            if needProj
                                then moveToProjectedHolder sIdx vIdx targetIdx d
                                else emit (ScheduleAssign vIdx targetIdx d)
        _ -> do
            if d < 0
                then emit (Move valIdx destIdx)
                else do
                    targetIdx <- getOrCreateDriverIdx destIdx baseType
                    let isComposite = case actualBaseType of
                            ST.VArray{} -> True
                            _ -> False
                    if isComposite
                        then moveToProjectedHolder destIdx valIdx targetIdx d
                        else emit (ScheduleAssign valIdx targetIdx d)
    where
        isFlatRecordOrSoA (ST.VRecord _ _) = True
        isFlatRecordOrSoA t = isJust (soaRecordArrayInfo t)

-- | Allocate a projected signal slot, using a persistent global slot if inside
-- a subprogram for a non-negative signal index.
allocProjectedSlot :: MonadElaborate m => MemIndex -> m MemIndex
allocProjectedSlot keyIdx = do
    env <- ask
    if eeInSubprog env && keyIdx >= 0
        then do
            st <- get
            let hIdx = esNextMem st
            modify' (setEsNextMem (hIdx + 1))
            return hIdx
        else allocMem

-- | Ensure a lazily allocated projected holder is initialized from its target
-- before any partial read or slice/element modification in this cycle.
ensureProjectedHolderInit :: MonadElaborate m => ProjectedSignalInfo -> m ()
ensureProjectedHolderInit psi = do
    emit (JumpIf (psiWrittenFlag psi) 3)
    emit (Move (psiTarget psi) (psiHolder psi))
    emit (LoadConst (VBool True) (psiWrittenFlag psi))

-- | Store a composite value into a projected subprogram signal holder (allocating
-- a persistent global slot if inside a subprogram for a non-negative signal index).
moveToProjectedHolder :: MonadElaborate m => MemIndex -> MemIndex -> MemIndex -> Int -> m ()
moveToProjectedHolder keyIdx srcValIdx targetIdx d = do
    s' <- get
    case Map.lookup keyIdx (esProjectedValues s') of
        Just psi -> do
            emit (Move srcValIdx (psiHolder psi))
            emit (LoadConst (VBool True) (psiWrittenFlag psi))
        Nothing -> do
            holder <- allocProjectedSlot keyIdx
            flag <- allocProjectedSlot keyIdx
            env <- ask
            if eeInSubprog env && keyIdx >= 0
                then modify' $ \st ->
                    setEsInitialValues (Map.insert flag (VBool False) (esInitialValues st)) st
                else modify' $ \st -> setEsProjectedFlagSlots (flag : esProjectedFlagSlots st) st
            emit (Move srcValIdx holder)
            emit (LoadConst (VBool True) flag)
            let psi = ProjectedSignalInfo targetIdx holder d flag
            modify' $ \s'' ->
                setEsProjectedValues (Map.insert keyIdx psi (esProjectedValues s'')) s''

-- | Resolve an indexed-then-selected name chain targeting a Struct-of-Arrays
-- record array field, returning @(arrBase, lastIdx, arrType, fOff, leafType)@.
resolveSoAFieldTarget
    :: MonadElaborate m
    => AST.Name
    -> m (Maybe (AST.Name, AST.Expr, ST.VType, Int, ST.VType))
resolveSoAFieldTarget targetName =
    let (soaRoot, soaFieldPath) = splitFieldChain targetName
     in case stripNameAnnotRec soaRoot of
            NIndexed arrBase [lastIdx] | not (null soaFieldPath) -> do
                resT <- speculate (resolvePrefixType arrBase >>= derefTypeM)
                case resT of
                    Right arrType
                        | Just (_, _, elemType) <- soaRecordArrayInfo arrType
                        , Just (fOff, leafType) <- resolveRecordFieldPath elemType soaFieldPath ->
                            pure (Just (arrBase, lastIdx, arrType, fOff, leafType))
                    _ -> pure Nothing
            _ -> pure Nothing

-- | Emit per-slot stores or scheduled element assignments for @nSlots@ adjacent
-- SoA column arrays rooted at @baseArrSlot@.
emitSoASlotArrayStores
    :: MonadElaborate m
    => MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> MemIndex
    -> Int
    -> Int
    -> m ()
emitSoASlotArrayStores baseArrSlot valSlotBase idxIdx baseValIdx isArrayDownto offsetIdx d nSlots = do
    s <- get
    forM_ [0 .. nSlots - 1] $ \k -> do
        let fSlot = slotOffset baseArrSlot k
            vSlot = slotOffset valSlotBase k
        if d < 0
            then emit (StoreArray fSlot idxIdx baseValIdx isArrayDownto vSlot)
            else case Map.lookup fSlot (esProjectedValues s) of
                Just psi -> do
                    ensureProjectedHolderInit psi
                    emit (StoreArray (psiHolder psi) idxIdx baseValIdx isArrayDownto vSlot)
                Nothing ->
                    emit (ScheduleArrayAssign vSlot offsetIdx fSlot d)

-- | Helper to determine the base value index and downto direction for array bounds.
elabArrayBoundInfo :: MonadElaborate m => ST.VType -> m MemIndex -> m (MemIndex, Bool)
elabArrayBoundInfo prefixType getBaseIdx = case prefixType of
    ST.VArray (ST.VIndexDiscrete (ST.VRangeTo l _) : _) _ _ -> do
        li <- elabRExpr l
        pure (li, False)
    ST.VArray (ST.VIndexDiscrete (ST.VRangeDownto l _) : _) _ _ -> do
        li <- elabRExpr l
        pure (li, True)
    ST.VAccess inner _ -> case inner of
        ST.VArray (ST.VIndexDiscrete (ST.VRangeTo l _) : _) _ _ -> do
            li <- elabRExpr l
            pure (li, False)
        ST.VArray (ST.VIndexDiscrete (ST.VRangeDownto l _) : _) _ _ -> do
            li <- elabRExpr l
            pure (li, True)
        _ -> do
            let isDowntoDefault = is1DVectorType inner
            li <- allocMem
            baseIdx <- getBaseIdx
            emit (Zeno.Elaboration.IR.LoadArrayAttr baseIdx AttrLeft isDowntoDefault li)
            pure (li, isDowntoDefault)
    _ -> do
        let isDowntoDefault = is1DVectorType prefixType
        li <- allocMem
        if isDowntoDefault
            then do
                baseIdx <- getBaseIdx
                emit (Zeno.Elaboration.IR.LoadArrayAttr baseIdx AttrLeft True li)
            else emit (Zeno.Elaboration.IR.LoadConst (VInt 0) li)
        pure (li, isDowntoDefault)

-- | Resolve the current value of a name, taking into account any partially projected
-- composite signal values currently being modified within the process.
elabProjectedSubName :: MonadElaborate m => Name -> m MemIndex
elabProjectedSubName name = case stripNameAnnot name of
    NSelected prefix field
        | isFlatRecordTarget prefix -> do
            prefixType <- resolvePrefixType prefix
            actualPrefixType <- derefTypeM prefixType
            case actualPrefixType of
                ST.VRecord fields _
                    | Just (off, _) <- recordFieldOffset fields field -> do
                        prefixIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
                        let fieldSlot = slotOffset prefixIdx off
                        s <- get
                        case Map.lookup fieldSlot (esProjectedValues s) of
                            Just psi -> do
                                ensureProjectedHolderInit psi
                                pure (psiHolder psi)
                            Nothing -> elabRExpr (RAST.untypedRExpr (RAST.RName name))
                _ -> elabRExpr (RAST.untypedRExpr (RAST.RName name))
    _ -> do
        mRoot <- getRootSignal name
        s <- get
        case mRoot of
            Just rootIdx
                | Map.member rootIdx (esProjectedValues s) ->
                    projectFromRoot rootIdx name
            _ -> do
                nameType <- resolvePrefixType name
                actualType <- derefTypeM nameType
                case actualType of
                    ST.VRecord fields _ -> case stripNameAnnot name of
                        NIndexed arrBase [lastIdx]
                            | NSimple simpleArrName <- stripNameAnnot arrBase -> do
                                arrIdx <- lookupIdent simpleArrName
                                arrBaseType <- resolvePrefixType arrBase
                                actualArrBaseType <- derefTypeM arrBaseType
                                (baseValIdx, isArrayDownto) <-
                                    elabArrayBoundInfo actualArrBaseType (pure arrIdx)
                                idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                elemKey <- getElemKey arrIdx lastIdx
                                s' <- get
                                case Map.lookup elemKey (esProjectedElements s') of
                                    Just existingRec -> pure existingRec
                                    Nothing -> do
                                        let nullRec =
                                                VRecordVal
                                                    ( IM.fromList
                                                        [(i, VNull) | i <- [0 .. length fields - 1]]
                                                    )
                                        loadedRec <- allocMem
                                        emit (LoadConst nullRec loadedRec)
                                        pure loadedRec
                        _ -> do
                            let nullRec =
                                    VRecordVal
                                        (IM.fromList [(i, VNull) | i <- [0 .. length fields - 1]])
                            idx <- allocMem
                            emit (LoadConst nullRec idx)
                            pure idx
                    _ -> elabRExpr (RAST.untypedRExpr (RAST.RName name))
    where
        projectFromRoot rootIdx n = case stripNameAnnot n of
            NSimple _ -> do
                s <- get
                case Map.lookup rootIdx (esProjectedValues s) of
                    Just psi -> do
                        ensureProjectedHolderInit psi
                        pure (psiHolder psi)
                    Nothing -> elabRExpr (RAST.untypedRExpr (RAST.RName n))
            NSelected prefix field -> do
                prefixIdx <- projectFromRoot rootIdx prefix
                prefixType <- resolvePrefixType prefix
                actualPrefixType <- derefTypeM prefixType
                case actualPrefixType of
                    ST.VRecord fields _
                        | isFlatRecordTarget prefix
                        , Just (off, _) <- recordFieldOffset fields field ->
                            pure (slotOffset prefixIdx off)
                        | Just fIdx <- recordFieldIndex fields field -> do
                            fieldIdx <- allocMem
                            emit (Zeno.Elaboration.IR.LoadRecordField prefixIdx fIdx fieldIdx)
                            pure fieldIdx
                    _ ->
                        throwError $
                            "Cannot project field "
                                ++ T.unpack field
                                ++ " from non-record type: "
                                ++ show actualPrefixType
            NIndexed prefix exprs -> do
                prefixIdx <- projectFromRoot rootIdx prefix
                prefixType <- resolvePrefixType prefix
                case exprs of
                    [idxExpr] -> do
                        (baseValIdx, isArrayDownto) <-
                            elabArrayBoundInfo prefixType (pure prefixIdx)
                        idxIdx <- mkRExpr idxExpr >>= elabRExpr
                        elemIdx <- allocMem
                        emit
                            ( Zeno.Elaboration.IR.LoadArray
                                prefixIdx
                                idxIdx
                                baseValIdx
                                isArrayDownto
                                elemIdx
                            )
                        pure elemIdx
                    _ -> elabRExpr (RAST.untypedRExpr (RAST.RName n))
            NSlice prefix rng -> do
                prefixIdx <- projectFromRoot rootIdx prefix
                prefixType <- resolvePrefixType prefix >>= derefTypeM
                (baseValIdx, isArrayDownto) <- elabArrayBoundInfo prefixType (pure prefixIdx)
                vrng <- elabRange rng
                let (isDownto, e1, e2) = case vrng of
                        ST.VRangeTo a b -> (False, a, b)
                        ST.VRangeDownto a b -> (True, a, b)
                sIdx <- elabRExpr e1
                eIdx <- elabRExpr e2
                sliceIdx <- allocMem
                emitWithAccessDirection prefixType prefixIdx baseValIdx isArrayDownto $ \effArrDownto ->
                    emit
                        ( Zeno.Elaboration.IR.LoadSlice
                            prefixIdx
                            sIdx
                            eIdx
                            baseValIdx
                            effArrDownto
                            isDownto
                            sliceIdx
                        )
                pure sliceIdx
            _ -> elabRExpr (RAST.untypedRExpr (RAST.RName n))

-- | Build a stable element key for a projected array element.
getElemKey :: MonadElaborate m => MemIndex -> Expr -> m (MemIndex, Either Int AST.Expr)
getElemKey arrIdx idxExpr = do
    res <- speculate (mkRExpr idxExpr >>= evalStaticRInt)
    case res of
        Right i -> pure (arrIdx, Left (fromIntegral i))
        Left _ -> pure (arrIdx, Right (stripExprAnnotRec idxExpr))

-- | Lower an assignment to a selected record field or access pointer.
lowerSelectedAssignment :: MonadElaborate m => Name -> Ident -> MemIndex -> Time -> m ()
lowerSelectedAssignment prefix field valIdx d
    | T.toLower field == "all" = do
        prefixIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
        emit (StoreGCElem prefixIdx 0 valIdx)
    | otherwise = do
        prefixType <- resolvePrefixType prefix
        actualPrefixType <- derefTypeM prefixType
        case actualPrefixType of
            ST.VAccess inner _ -> do
                actualInner <- derefTypeM inner
                prefixIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
                case actualInner of
                    ST.VRecord fields _
                        | Just (off, fType) <- recordFieldOffset fields field -> do
                            let fSlots = typeSlotCount fType
                            if fSlots == 1
                                then emit (StoreGCField prefixIdx off valIdx)
                                else forM_ [0 .. fSlots - 1] $ \i ->
                                    emit (StoreGCField prefixIdx (off + i) (valIdx + i))
                        | Just fIdx <- recordFieldIndex fields field -> do
                            derefIdx <- allocMem
                            emit (Zeno.Elaboration.IR.LoadGCElem prefixIdx 0 derefIdx)
                            emit (StoreRecordField derefIdx fIdx valIdx)
                            emit (StoreGCElem prefixIdx 0 derefIdx)
                    _ ->
                        throwError $
                            "Cannot assign field "
                                ++ T.unpack field
                                ++ " on access to non-record type: "
                                ++ show actualInner
            ST.VRecord fields _
                | isFlatRecordTarget prefix
                , Just (off, fType) <- recordFieldOffset fields field -> do
                    prefixIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
                    let targetBase = slotOffset prefixIdx off
                        fSlots = typeSlotCount fType
                        fSlotTypes = typeSlotTypes fType
                    if d < 0
                        then do
                            if fSlots == 1
                                then emit (Move valIdx targetBase)
                                else forM_ [0 .. fSlots - 1] $ \i ->
                                    emit (Move (slotOffset valIdx i) (slotOffset targetBase i))
                        else do
                            forM_ (zip [0 .. fSlots - 1] fSlotTypes) $ \(i, slotType) -> do
                                let slotIdx = slotOffset targetBase i
                                targetDriverIdx <- getOrCreateDriverIdx slotIdx slotType
                                emit (ScheduleAssign (slotOffset valIdx i) targetDriverIdx d)
            ST.VRecord fields _ -> do
                mSoA <- resolveSoAFieldTarget (NSelected prefix field)
                handledSoA <- case mSoA of
                    Just (arrBase, lastIdx, arrType, fOff, leafType) -> do
                        arrSlotBase <- elabRExpr (RAST.untypedRExpr (RAST.RName arrBase))
                        let leafArrSlot = slotOffset arrSlotBase fOff
                        leafSlots <- typeSlotCount <$> derefTypeM leafType
                        (baseValIdx, isArrayDownto) <- elabArrayBoundInfo arrType (pure arrSlotBase)
                        idxIdx <- mkRExpr lastIdx >>= elabRExpr
                        offsetIdx <- elabIndexOffset arrType idxIdx
                        emitSoASlotArrayStores
                            leafArrSlot
                            valIdx
                            idxIdx
                            baseValIdx
                            isArrayDownto
                            offsetIdx
                            d
                            leafSlots
                        pure True
                    Nothing -> pure False
                unless handledSoA $ do
                    fIdx <- case recordFieldIndex fields field of
                        Just i -> pure i
                        Nothing -> throwError $ "Unknown record field: " ++ T.unpack field
                    let mFInfo = recordFieldOffset fields field
                    packedFieldVal <- case mFInfo of
                        Just (_, fType) -> do
                            actualFType <- derefTypeM fType
                            case actualFType of
                                ST.VRecord{} -> packRecordIfFlat actualFType valIdx
                                _ -> pure valIdx
                        Nothing -> pure valIdx
                    case stripNameAnnot prefix of
                        NIndexed arrBase [lastIdx]
                            | NSimple simpleArrName <- stripNameAnnot arrBase -> do
                                arrIdx <- lookupIdent simpleArrName
                                arrBaseType <- resolvePrefixType arrBase
                                actualArrBaseType <- derefTypeM arrBaseType
                                (baseValIdx, isArrayDownto) <-
                                    elabArrayBoundInfo actualArrBaseType (pure arrIdx)
                                idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                offsetIdx <- elabIndexOffset arrBaseType idxIdx
                                elemKey <- getElemKey arrIdx lastIdx
                                if d < 0
                                    then case actualArrBaseType of
                                        ST.VAccess _ _ -> do
                                            (effIdx, effBase, effDownto) <-
                                                normalizeAccessIndex
                                                    actualArrBaseType
                                                    arrIdx
                                                    idxIdx
                                                    baseValIdx
                                                    isArrayDownto
                                            arrTmp <- allocMem
                                            elemIdx <- allocMem
                                            emit (Zeno.Elaboration.IR.LoadGCElem arrIdx 0 arrTmp)
                                            emit (LoadArray arrTmp effIdx effBase effDownto elemIdx)
                                            emit (StoreRecordField elemIdx fIdx packedFieldVal)
                                            emit (StoreArray arrTmp effIdx effBase effDownto elemIdx)
                                            emit (StoreGCElem arrIdx 0 arrTmp)
                                        _ -> do
                                            elemIdx <- allocMem
                                            emit (LoadArray arrIdx idxIdx baseValIdx isArrayDownto elemIdx)
                                            emit (StoreRecordField elemIdx fIdx packedFieldVal)
                                            emit (StoreArray arrIdx idxIdx baseValIdx isArrayDownto elemIdx)
                                    else do
                                        s <- get
                                        recToUpdate <- case Map.lookup elemKey (esProjectedElements s) of
                                            Just existingRec -> pure existingRec
                                            Nothing -> do
                                                let nullRec =
                                                        VRecordVal
                                                            ( IM.fromList
                                                                [ (i, VNull)
                                                                | i <- [0 .. length fields - 1]
                                                                ]
                                                            )
                                                loadedRec <- allocMem
                                                emit (LoadConst nullRec loadedRec)
                                                pure loadedRec
                                        emit (StoreRecordField recToUpdate fIdx packedFieldVal)
                                        emit (ScheduleArrayAssign recToUpdate offsetIdx arrIdx d)
                                        modify' $ \s' ->
                                            setEsProjectedElements
                                                ( Map.insert
                                                    elemKey
                                                    recToUpdate
                                                    (esProjectedElements s')
                                                )
                                                s'
                        _
                            | d < 0 -> do
                                rawIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
                                tempIdx <- packRecordIfFlat actualPrefixType rawIdx
                                emit (StoreRecordField tempIdx fIdx packedFieldVal)
                                flatIdx <- unpackRecordIfFlat actualPrefixType tempIdx
                                elabAssignmentR (RAST.untypedRExpr (RAST.RName prefix)) flatIdx (-1)
                            | otherwise -> do
                                baseValIdx <- elabProjectedSubName prefix
                                tempIdx <- allocMem
                                emit (Move baseValIdx tempIdx)
                                emit (StoreRecordField tempIdx fIdx packedFieldVal)
                                elabAssignmentR (RAST.untypedRExpr (RAST.RName prefix)) tempIdx d
            _ ->
                throwError $
                    "Cannot assign field "
                        ++ T.unpack field
                        ++ " on non-record type: "
                        ++ show actualPrefixType

-- | Resolve a flat record field slot, its field type, and any active
-- projected waveform metadata for @prefix.field@.
resolveFlatFieldSlot
    :: MonadElaborate m
    => Name
    -> Ident
    -> m (Maybe (MemIndex, ST.VType, Maybe ProjectedSignalInfo))
resolveFlatFieldSlot prefix field
    | not (isFlatRecordTarget prefix) = pure Nothing
    | otherwise = do
        prefixIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName prefix))
        prefixType <- resolvePrefixType prefix
        actualPrefixType <- derefTypeM prefixType
        case actualPrefixType of
            ST.VRecord fields _
                | Just (off, fType) <- recordFieldOffset fields field -> do
                    let fieldSlot = slotOffset prefixIdx off
                    mProj <- Map.lookup fieldSlot . esProjectedValues <$> get
                    pure (Just (fieldSlot, fType, mProj))
            _ -> pure Nothing

-- | Lower an assignment to an indexed array element.
lowerIndexedAssignment :: MonadElaborate m => Name -> [Expr] -> MemIndex -> Time -> m ()
lowerIndexedAssignment base exprs valIdx d = case reverse exprs of
    [] -> throwError "Empty index list in NIndexed"
    (lastIdx : others)
        | not (null others) -> do
            let prefixName = NIndexed base (reverse others)
                prefixExpr = RAST.untypedRExpr (RAST.RName prefixName)
            baseValIdx <- elabProjectedSubName prefixName
            tempIdx <- allocMem
            emit (Move baseValIdx tempIdx)
            idxIdx <- mkRExpr lastIdx >>= elabRExpr
            zeroIdx <- emitConst (VInt 0)
            emit (StoreArray tempIdx idxIdx zeroIdx False valIdx)
            elabAssignmentR prefixExpr tempIdx d
        | otherwise -> do
            mSoA <- resolveSoAFieldTarget base
            handledSoAElemIdx <- case mSoA of
                Just (arrBase, arrIdx, arrType, fOff, leafType) -> do
                    arrSlotBase <- elabRExpr (RAST.untypedRExpr (RAST.RName arrBase))
                    let leafArrSlot = slotOffset arrSlotBase fOff
                    (outerBaseValIdx, isOuterDownto) <-
                        elabArrayBoundInfo arrType (pure arrSlotBase)
                    arrIdxIdx <- mkRExpr arrIdx >>= elabRExpr
                    idxIdx <- mkRExpr lastIdx >>= elabRExpr
                    (elemBaseValIdx, isElemDownto) <-
                        elabArrayBoundInfo
                            leafType
                            ( do
                                tmpB <- allocMem
                                emit
                                    ( LoadArray
                                        leafArrSlot
                                        arrIdxIdx
                                        outerBaseValIdx
                                        isOuterDownto
                                        tmpB
                                    )
                                pure tmpB
                            )
                    s <- get
                    let mProj = Map.lookup leafArrSlot (esProjectedValues s)
                    if d < 0 || isJust mProj
                        then do
                            targetArr <- case mProj of
                                Just psi -> ensureProjectedHolderInit psi >> pure (psiHolder psi)
                                Nothing -> pure leafArrSlot
                            tmp <- allocMem
                            emit (LoadArray targetArr arrIdxIdx outerBaseValIdx isOuterDownto tmp)
                            emit (StoreArray tmp idxIdx elemBaseValIdx isElemDownto valIdx)
                            emit (StoreArray targetArr arrIdxIdx outerBaseValIdx isOuterDownto tmp)
                        else do
                            offsetIdx <- elabIndexOffset arrType arrIdxIdx
                            emit
                                ( ScheduleArraySliceAssign
                                    valIdx
                                    offsetIdx
                                    idxIdx
                                    idxIdx
                                    elemBaseValIdx
                                    isElemDownto
                                    False
                                    leafArrSlot
                                    d
                                )
                    pure True
                Nothing -> pure False
            unless handledSoAElemIdx $ do
                baseType <- resolvePrefixType base
                actualBaseType <- derefTypeM baseType
                case actualBaseType of
                    ST.VAccess inner _ -> do
                        actualInner <- derefTypeM inner
                        ptrIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName base))
                        arrTmp <- allocMem
                        emit (Zeno.Elaboration.IR.LoadGCElem ptrIdx 0 arrTmp)
                        (baseValIdx, isArrayDownto) <-
                            elabArrayBoundInfo actualBaseType (pure ptrIdx)
                        mElemRecordType <- case actualInner of
                            ST.VArray _ elemType _ -> do
                                actualElemType <- derefTypeM elemType
                                case actualElemType of
                                    ST.VRecord{} -> pure (Just actualElemType)
                                    _ -> pure Nothing
                            _ -> pure Nothing
                        actualValIdx <- case mElemRecordType of
                            Just recType -> packRecordIfFlat recType valIdx
                            Nothing -> pure valIdx
                        idxIdx <- mkRExpr lastIdx >>= elabRExpr
                        (effIdx, effBase, effDownto) <-
                            normalizeAccessIndex
                                actualBaseType
                                ptrIdx
                                idxIdx
                                baseValIdx
                                isArrayDownto
                        emit
                            ( StoreArray
                                arrTmp
                                effIdx
                                effBase
                                effDownto
                                actualValIdx
                            )
                        emit (StoreGCElem ptrIdx 0 arrTmp)
                    _ | isJust (soaRecordArrayInfo actualBaseType) -> do
                        let mSlots = typeSlotCount actualBaseType
                        arrSlotBase <- elabRExpr (RAST.untypedRExpr (RAST.RName base))
                        (baseValIdx, isArrayDownto) <-
                            elabArrayBoundInfo baseType (pure arrSlotBase)
                        idxIdx <- mkRExpr lastIdx >>= elabRExpr
                        offsetIdx <- elabIndexOffset baseType idxIdx
                        emitSoASlotArrayStores
                            arrSlotBase
                            valIdx
                            idxIdx
                            baseValIdx
                            isArrayDownto
                            offsetIdx
                            d
                            mSlots
                    _ -> do
                        (baseValIdx, isArrayDownto) <- case stripNameAnnotRec base of
                            NSelected ptr field
                                | T.toLower field == "all" -> do
                                    ptrType <- resolvePrefixType ptr >>= derefTypeM
                                    elabArrayBoundInfo
                                        ptrType
                                        (elabRExpr (RAST.untypedRExpr (RAST.RName ptr)))
                            _ -> elabArrayBoundInfo baseType (elabProjectedSubName base)
                        mElemRecordType <- case actualBaseType of
                            ST.VArray _ elemType _ -> do
                                actualElemType <- derefTypeM elemType
                                case actualElemType of
                                    ST.VRecord{} -> pure (Just actualElemType)
                                    _ -> pure Nothing
                            _ -> pure Nothing
                        actualValIdx <- case mElemRecordType of
                            Just recType -> packRecordIfFlat recType valIdx
                            Nothing -> pure valIdx
                        let emitIndexedStore = do
                                baseValIdx' <- elabProjectedSubName base
                                tempIdx <- allocMem
                                emit (Move baseValIdx' tempIdx)
                                idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                emit
                                    ( StoreArray
                                        tempIdx
                                        idxIdx
                                        baseValIdx
                                        isArrayDownto
                                        actualValIdx
                                    )
                                elabAssignmentR (RAST.untypedRExpr (RAST.RName base)) tempIdx d
                        if d < 0
                            then case stripNameAnnot base of
                                NSimple simpleName -> do
                                    destIdx <- lookupIdent simpleName
                                    idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                    emit
                                        ( StoreArray
                                            destIdx
                                            idxIdx
                                            baseValIdx
                                            isArrayDownto
                                            actualValIdx
                                        )
                                _ -> do
                                    tempIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName base))
                                    idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                    emit
                                        ( StoreArray
                                            tempIdx
                                            idxIdx
                                            baseValIdx
                                            isArrayDownto
                                            actualValIdx
                                        )
                                    elabAssignmentR
                                        (RAST.untypedRExpr (RAST.RName base))
                                        tempIdx
                                        (-1)
                            else
                                if is1DVectorType baseType
                                    then case stripNameAnnot base of
                                        NSimple simpleName -> do
                                            target <- lookupIdent simpleName
                                            s <- get
                                            case Map.lookup target (esProjectedValues s) of
                                                Just psi -> do
                                                    ensureProjectedHolderInit psi
                                                    idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                                    emit
                                                        ( StoreArray
                                                            (psiHolder psi)
                                                            idxIdx
                                                            baseValIdx
                                                            isArrayDownto
                                                            actualValIdx
                                                        )
                                                Nothing -> do
                                                    idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                                    emit
                                                        ( ScheduleSliceAssign
                                                            actualValIdx
                                                            idxIdx
                                                            idxIdx
                                                            baseValIdx
                                                            isArrayDownto
                                                            False
                                                            target
                                                            d
                                                        )
                                        NSelected prefix field
                                            | isFlatRecordTarget prefix -> do
                                                mField <- resolveFlatFieldSlot prefix field
                                                case mField of
                                                    Just (fieldSlot, fType, mProj) -> do
                                                        idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                                        case mProj of
                                                            Just psi -> do
                                                                ensureProjectedHolderInit psi
                                                                emit
                                                                    ( StoreArray
                                                                        (psiHolder psi)
                                                                        idxIdx
                                                                        baseValIdx
                                                                        isArrayDownto
                                                                        actualValIdx
                                                                    )
                                                            Nothing -> do
                                                                targetDriverIdx <-
                                                                    getOrCreateDriverIdx
                                                                        fieldSlot
                                                                        fType
                                                                emit
                                                                    ( ScheduleSliceAssign
                                                                        actualValIdx
                                                                        idxIdx
                                                                        idxIdx
                                                                        baseValIdx
                                                                        isArrayDownto
                                                                        False
                                                                        targetDriverIdx
                                                                        d
                                                                    )
                                                    Nothing -> emitIndexedStore
                                        NIndexed arrBase [arrIdx] -> case stripNameAnnot arrBase of
                                            NSimple arrSimpleName -> do
                                                rootIdx <- lookupIdent arrSimpleName
                                                arrBaseType <- resolvePrefixType arrBase
                                                arrIdxIdx <- mkRExpr arrIdx >>= elabRExpr
                                                offsetIdx <- elabIndexOffset arrBaseType arrIdxIdx
                                                idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                                emit
                                                    ( ScheduleArraySliceAssign
                                                        actualValIdx
                                                        offsetIdx
                                                        idxIdx
                                                        idxIdx
                                                        baseValIdx
                                                        isArrayDownto
                                                        False
                                                        rootIdx
                                                        d
                                                    )
                                            _ -> emitIndexedStore
                                        _ -> emitIndexedStore
                                    else case stripNameAnnot base of
                                        NSimple simpleName -> do
                                            rootIdx <- lookupIdent simpleName
                                            idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                            offsetIdx <- elabIndexOffset baseType idxIdx
                                            emit
                                                ( ScheduleArrayAssign
                                                    actualValIdx
                                                    offsetIdx
                                                    rootIdx
                                                    d
                                                )
                                            when (isJust mElemRecordType) $ do
                                                elemKey <- getElemKey rootIdx lastIdx
                                                modify' $ \s' ->
                                                    setEsProjectedElements
                                                        ( Map.insert
                                                            elemKey
                                                            actualValIdx
                                                            (esProjectedElements s')
                                                        )
                                                        s'
                                        NSelected prefix field
                                            | isFlatRecordTarget prefix -> do
                                                mField <- resolveFlatFieldSlot prefix field
                                                case mField of
                                                    Just (fieldSlot, fType, mProj) -> do
                                                        idxIdx <- mkRExpr lastIdx >>= elabRExpr
                                                        offsetIdx <- elabIndexOffset baseType idxIdx
                                                        case mProj of
                                                            Just psi -> do
                                                                ensureProjectedHolderInit psi
                                                                emit
                                                                    ( StoreArray
                                                                        (psiHolder psi)
                                                                        offsetIdx
                                                                        baseValIdx
                                                                        isArrayDownto
                                                                        actualValIdx
                                                                    )
                                                            Nothing -> do
                                                                targetDriverIdx <-
                                                                    getOrCreateDriverIdx
                                                                        fieldSlot
                                                                        fType
                                                                emit
                                                                    ( ScheduleArrayAssign
                                                                        actualValIdx
                                                                        offsetIdx
                                                                        targetDriverIdx
                                                                        d
                                                                    )
                                                                when (isJust mElemRecordType) $ do
                                                                    elemKey <-
                                                                        getElemKey
                                                                            targetDriverIdx
                                                                            lastIdx
                                                                    modify' $ \s' ->
                                                                        setEsProjectedElements
                                                                            ( Map.insert
                                                                                elemKey
                                                                                actualValIdx
                                                                                ( esProjectedElements
                                                                                    s'
                                                                                )
                                                                            )
                                                                            s'
                                                    Nothing -> emitIndexedStore
                                        _ -> emitIndexedStore

-- | Lower an assignment to an array slice.
lowerSliceAssignment :: MonadElaborate m => Name -> Range -> MemIndex -> Time -> m ()
lowerSliceAssignment base rng valIdx d = do
    let strippedBase = stripNameAnnot base
    (boundsBase, boundsType) <- case stripNameAnnotRec base of
        NSelected ptr field | T.toLower field == "all" -> do
            pt <- resolvePrefixType ptr >>= derefTypeM
            pure (ptr, pt)
        _ -> do
            bt <- resolvePrefixType base >>= derefTypeM
            pure (base, bt)
    baseType <- resolvePrefixType base
    actualBaseType <- derefTypeM baseType
    let soaSlots = case soaRecordArrayInfo actualBaseType of
            Just (_, _, elemType) -> typeSlotCount elemType
            Nothing -> 1
    boundsIdx <- elabProjectedSubName boundsBase
    (baseValIdx, isArrayDownto) <- elabArrayBoundInfo boundsType (pure boundsIdx)
    vrng <- elabRange rng
    let (isDownto, e1, e2) = case vrng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
    sIdx <- elabRExpr e1
    eIdx <- elabRExpr e2
    let mkSliceInstrs effArrDownto tgtIdx =
            [ StoreSlice
                (slotOffset tgtIdx k)
                sIdx
                eIdx
                baseValIdx
                effArrDownto
                isDownto
                (slotOffset valIdx k)
            | k <- [0 .. soaSlots - 1]
            ]
        emitSliceStoreTo tgtIdx =
            emitWithAccessDirection boundsType boundsIdx baseValIdx isArrayDownto $ \effArrDownto ->
                mapM_ emit (mkSliceInstrs effArrDownto tgtIdx)
        emitSliceStore = do
            baseValIdx' <- elabProjectedSubName base
            tempIdx <- allocMemN soaSlots
            forM_ [0 .. soaSlots - 1] $ \k ->
                emit (Move (slotOffset baseValIdx' k) (slotOffset tempIdx k))
            emitSliceStoreTo tempIdx
            elabAssignmentR (RAST.untypedRExpr (RAST.RName base)) tempIdx d
    if d < 0
        then case strippedBase of
            NSimple simpleName -> do
                destIdx <- lookupIdent simpleName
                emitSliceStoreTo destIdx
            _ -> do
                tempIdx <- elabRExpr (RAST.untypedRExpr (RAST.RName base))
                emitSliceStoreTo tempIdx
                elabAssignmentR (RAST.untypedRExpr (RAST.RName base)) tempIdx (-1)
        else case strippedBase of
            NSimple simpleName -> do
                target <- lookupIdent simpleName
                s <- get
                case Map.lookup target (esProjectedValues s) of
                    Just psi -> do
                        ensureProjectedHolderInit psi
                        emit
                            ( StoreSlice
                                (psiHolder psi)
                                sIdx
                                eIdx
                                baseValIdx
                                isArrayDownto
                                isDownto
                                valIdx
                            )
                    Nothing ->
                        emit
                            ( ScheduleSliceAssign
                                valIdx
                                sIdx
                                eIdx
                                baseValIdx
                                isArrayDownto
                                isDownto
                                target
                                d
                            )
            NSelected prefix field
                | isFlatRecordTarget prefix -> do
                    mField <- resolveFlatFieldSlot prefix field
                    case mField of
                        Just (fieldSlot, fType, mProj) ->
                            case mProj of
                                Just psi -> do
                                    ensureProjectedHolderInit psi
                                    emit
                                        ( StoreSlice
                                            (psiHolder psi)
                                            sIdx
                                            eIdx
                                            baseValIdx
                                            isArrayDownto
                                            isDownto
                                            valIdx
                                        )
                                Nothing -> do
                                    targetDriverIdx <- getOrCreateDriverIdx fieldSlot fType
                                    emit
                                        ( ScheduleSliceAssign
                                            valIdx
                                            sIdx
                                            eIdx
                                            baseValIdx
                                            isArrayDownto
                                            isDownto
                                            targetDriverIdx
                                            d
                                        )
                        Nothing -> emitSliceStore
            NIndexed arrBase [idx] -> case stripNameAnnot arrBase of
                NSimple arrSimpleName -> do
                    rootIdx <- lookupIdent arrSimpleName
                    arrBaseType <- resolvePrefixType arrBase
                    idxIdx <- mkRExpr idx >>= elabRExpr
                    offsetIdx <- elabIndexOffset arrBaseType idxIdx
                    emit
                        ( ScheduleArraySliceAssign
                            valIdx
                            offsetIdx
                            sIdx
                            eIdx
                            baseValIdx
                            isArrayDownto
                            isDownto
                            rootIdx
                            d
                        )
                NSelected prefix field
                    | isFlatRecordTarget prefix -> do
                        mField <- resolveFlatFieldSlot prefix field
                        case mField of
                            Just (fieldSlot, fType, mProj) -> do
                                arrBaseType <- resolvePrefixType arrBase
                                idxIdx <- mkRExpr idx >>= elabRExpr
                                offsetIdx <- elabIndexOffset arrBaseType idxIdx
                                case mProj of
                                    Just psi -> do
                                        ensureProjectedHolderInit psi
                                        let holder = psiHolder psi
                                        (outerBaseValIdx, isOuterDownto) <-
                                            elabArrayBoundInfo arrBaseType (pure holder)
                                        tmp <- allocMem
                                        emit
                                            ( LoadArray
                                                holder
                                                idxIdx
                                                outerBaseValIdx
                                                isOuterDownto
                                                tmp
                                            )
                                        emit
                                            ( StoreSlice
                                                tmp
                                                sIdx
                                                eIdx
                                                baseValIdx
                                                isArrayDownto
                                                isDownto
                                                valIdx
                                            )
                                        emit
                                            ( StoreArray
                                                holder
                                                idxIdx
                                                outerBaseValIdx
                                                isOuterDownto
                                                tmp
                                            )
                                    Nothing -> do
                                        targetDriverIdx <- getOrCreateDriverIdx fieldSlot fType
                                        emit
                                            ( ScheduleArraySliceAssign
                                                valIdx
                                                offsetIdx
                                                sIdx
                                                eIdx
                                                baseValIdx
                                                isArrayDownto
                                                isDownto
                                                targetDriverIdx
                                                d
                                            )
                            Nothing -> emitSliceStore
                _ -> emitSliceStore
            _ -> do
                mSoA <- resolveSoAFieldTarget strippedBase
                case mSoA of
                    Just (arrBase, idx, arrType, fOff, _) -> do
                        arrSlotBase <- elabRExpr (RAST.untypedRExpr (RAST.RName arrBase))
                        let leafArrSlot = slotOffset arrSlotBase fOff
                        idxIdx <- mkRExpr idx >>= elabRExpr
                        offsetIdx <- elabIndexOffset arrType idxIdx
                        s <- get
                        case Map.lookup leafArrSlot (esProjectedValues s) of
                            Just psi -> do
                                ensureProjectedHolderInit psi
                                let holder = psiHolder psi
                                (outerBaseValIdx, isOuterDownto) <-
                                    elabArrayBoundInfo arrType (pure holder)
                                tmp <- allocMem
                                emit (LoadArray holder idxIdx outerBaseValIdx isOuterDownto tmp)
                                emit
                                    ( StoreSlice
                                        tmp
                                        sIdx
                                        eIdx
                                        baseValIdx
                                        isArrayDownto
                                        isDownto
                                        valIdx
                                    )
                                emit (StoreArray holder idxIdx outerBaseValIdx isOuterDownto tmp)
                            Nothing ->
                                emit
                                    ( ScheduleArraySliceAssign
                                        valIdx
                                        offsetIdx
                                        sIdx
                                        eIdx
                                        baseValIdx
                                        isArrayDownto
                                        isDownto
                                        leafArrSlot
                                        d
                                    )
                    Nothing -> emitSliceStore

-- | Lower an assignment to an aggregate.
lowerAggregateAssignment
    :: MonadElaborate m => [RAST.RElementAssociation] -> MemIndex -> Time -> m ()
lowerAggregateAssignment elems valIdx d = do
    let isArrayType (ST.VArray _ _ _) = True
        isArrayType (ST.VString _ _) = True
        isArrayType _ = False

        calcRngLen rng = case rng of
            ST.VRangeTo e1 e2 -> do
                v1 <- evalStaticRInt e1
                v2 <- evalStaticRInt e2
                pure $ fromIntegral $ max 0 (v2 - v1 + 1)
            ST.VRangeDownto e1 e2 -> do
                v1 <- evalStaticRInt e1
                v2 <- evalStaticRInt e2
                pure $ fromIntegral $ max 0 (v1 - v2 + 1)

        getTypeLength (ST.VArray (ST.VIndexDiscrete rng : _) _ _) = calcRngLen rng
        getTypeLength (ST.VString (Just rng) _) = calcRngLen rng
        getTypeLength _ = pure 1

        go _ [] = pure ()
        go offset (RAST.RElemAssoc _ targetExpr : rest) = case RAST.rExprDesc targetExpr of
            RAST.ROpen -> go (offset + 1) rest
            _ -> do
                targetType <- case RAST.rExprType targetExpr of
                    ST.VUndefined -> resolveExprType targetExpr
                    t -> pure t
                len <- getTypeLength targetType
                elemIdx <- allocMem
                if isArrayType targetType
                    then do
                        sIdx <- emitConst (VInt (fromIntegral offset))
                        eIdx <- emitConst (VInt (fromIntegral (offset + len - 1)))
                        bIdx <- emitConst (VInt 0)
                        emit (LoadSlice valIdx sIdx eIdx bIdx False False elemIdx)
                    else do
                        idxIdx <- emitConst (VInt (fromIntegral offset))
                        zIdx <- emitConst (VInt 0)
                        emit (LoadArray valIdx idxIdx zIdx False elemIdx)
                elabAssignmentR targetExpr elemIdx d
                go (offset + len) rest

    go 0 elems
