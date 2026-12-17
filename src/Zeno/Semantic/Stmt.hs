{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Stmt
-- Description : Semantic analysis and validation of VHDL-AMS statements
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements semantic analysis of concurrent, sequential, and simultaneous
-- statements, along with contextual validation (case exhaustiveness, port direction
-- and mode validation, assignment context validation).
module Zeno.Semantic.Stmt
    ( -- * Statement Semantic Walkers
      walkConcurrentStmt
    , walkSeqStmt
    , walkSimultaneousStmt

      -- * Case Statement Validation
    , walkCaseAlternative
    , checkChoice
    , checkCaseExhaustive
    , checkDuplicateConcLabels

      -- * Contextual & Port Mode Validation
    , checkAssignmentContext
    , checkPortMode
    , checkExprPortMode
    )
where

import Control.Monad (unless, void, when)
import Control.Monad.Reader (asks)
import Control.Monad.State (get, gets, modify')
import Data.Foldable (forM_, mapM_)
import Data.List (find, foldl', intersect, nub)
import qualified Data.Map as Map
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Prelude hiding (mapM_)

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BlockHeader (..)
    , BreakElement (..)
    , CaseAlternative (..)
    , Choice (..)
    , ConcurrentStmt (..)
    , CondWaveform (..)
    , Constraint (..)
    , Decl
    , DelayMechanism (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , EnumLiteral (..)
    , Expr (..)
    , ExternalClass (..)
    , ForceMode (..)
    , GenerateAlternative (..)
    , GenerateBody (..)
    , Ident
    , InstUnit (..)
    , IterationScheme (..)
    , Literal (..)
    , Located (..)
    , Mode (..)
    , Name (..)
    , ObjectClass (..)
    , Range (..)
    , SelectVarExpr (..)
    , SelectWaveform (..)
    , SensitivityList (..)
    , SeqStmt (..)
    , SimCaseAlternative (..)
    , SimultaneousStmt (..)
    , SubtypeInd (..)
    , stripExprAnnot
    )
import Zeno.Frontend.Pretty (prettyStr)
import Zeno.Semantic.Decl
    ( findFormalIdx
    , resolveParamType
    , resolvePortType
    , resolveSubtype
    , walkInterfaceDecl
    )
import Zeno.Semantic.Env
    ( Analyzer
    , ContextKind (..)
    , SubprogKind (..)
    , concatMapM
    , envContext
    , envEnclosingLabels
    , envHasSensitivity
    , envLoopDepth
    , envLoopLabels
    , envPassiveEntity
    , envSubprog
    , inContext
    , inLoop
    , inProcess
    , throwError
    , withEnclosingLabel
    )
import Zeno.Semantic.Expr
    ( checkCondition
    , checkMap
    , checkNoPositionalAfterNamed
    , checkType
    , inferExpr
    , walkWaveformElement
    )
import Zeno.Semantic.NameResolve
    ( isScalarType
    , nameToHeadIdent
    , nameToIdent
    , resolveName
    , stripNameAnnot
    , symTypeFromRExpr
    )
import Zeno.Semantic.Overload (resolveOverloadBest)
import Zeno.Semantic.RAST (RElementAssociation (..), RExpr (..), RExprDesc (..))
import Zeno.Semantic.SymbolTable
    ( SymbolTable (..)
    , currentScope
    , insertSymbol
    , lookupSymbol
    , popScope
    , pushCondAnalyzeScope
    , pushScope
    )
import Zeno.Semantic.TypeCompatibility (isCompatible)
import Zeno.Semantic.Types
    ( Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VType (..)
    , extractLitInt
    , extractRangeBounds
    , isDiscreteType
    )

-- | Execute an analyzer action inside a newly pushed scope, popping on exit.
withScope :: Analyzer a -> Analyzer a
withScope action = do
    modify' pushScope
    res <- action
    modify' popScope
    pure res

-- | Standard boolean type for condition checks.
boolType :: VType
boolType = VEnum [ELId "false", ELId "true"] Nothing

-- | Standard severity_level type for assert/report checks.
severityType :: VType
severityType =
    VEnum [ELId "note", ELId "warning", ELId "error", ELId "failure"] (Just "severity_level")

-- | Check if assignment context is valid.
checkAssignmentContext :: ContextKind -> RExpr -> ObjectClass -> Analyzer ()
checkAssignmentContext ctx re ObjSignal
    | ctx `elem` [CtxArchitecture, CtxProcess, CtxProcedure] = checkTargetObject re ObjSignal
    | otherwise = throwError "Signal assignment not allowed in this context (e.g., in a function)"
checkAssignmentContext ctx re ObjVariable
    | ctx `elem` [CtxProcess, CtxProcedure, CtxFunction] = checkTargetObject re ObjVariable
    | otherwise =
        throwError
            "Variable assignment not allowed in this context (e.g., concurrently in architecture)"
checkAssignmentContext _ _ _ = pure ()

-- | Check target object compatibility for assignments.
checkTargetObject :: RExpr -> ObjectClass -> Analyzer ()
checkTargetObject (RExpr _ _ (RName name)) expectedClass =
    checkExprPortModeWithClass (EName name) expectedClass
checkTargetObject (RExpr _ _ (RAggregate alts)) expectedClass =
    mapM_ (\(RElemAssoc _ e) -> checkTargetObject e expectedClass) alts
checkTargetObject _ _ = pure ()

-- | Check mode compatibility for port assignments.
checkPortMode :: RExpr -> Analyzer ()
checkPortMode re = checkTargetObject re ObjSignal

-- | Helper to check if an expression references an IN-mode port.
checkExprPortMode :: Expr -> Analyzer ()
checkExprPortMode e = checkExprPortModeWithClass e ObjSignal

-- | Helper to check if an expression references an IN-mode port or incompatible object class.
checkExprPortModeWithClass :: Expr -> ObjectClass -> Analyzer ()
checkExprPortModeWithClass (EName name) expectedClass = do
    let ident = nameToHeadIdent name
    loopLbls <- asks envLoopLabels
    when (T.toLower ident `elem` map T.toLower loopLbls)
        $ throwError
        $ "Illegal assignment to enclosing loop label: " ++ T.unpack ident
    syms <- lookupSymbol ident <$> get
    case syms of
        (s : _)
            | Just ModeIn <- symMode s ->
                throwError $ "Illegal assignment to IN mode object: " ++ T.unpack ident
            | SKObject ObjConstant <- symKind s ->
                throwError $ "Illegal assignment to constant or loop parameter: " ++ T.unpack ident
            | SKEnumLiteral <- symKind s ->
                throwError $ "Illegal assignment to enumeration literal: " ++ T.unpack ident
            | expectedClass == ObjSignal && symKind s == SKObject ObjVariable ->
                throwError $ "Cannot use signal assignment (<=) on variable: " ++ T.unpack ident
            | expectedClass == ObjVariable && symKind s == SKObject ObjSignal ->
                throwError $ "Cannot use variable assignment (:=) on signal: " ++ T.unpack ident
        _ -> pure ()
checkExprPortModeWithClass (EAggregate agg) expectedClass =
    mapM_ (\(ElemAssoc _ e) -> checkExprPortModeWithClass e expectedClass) agg
checkExprPortModeWithClass _ _ = pure ()

-- | Validate sequential and concurrent procedure call statements against visible declarations.
validateCallStmt :: Name -> [AssocElem] -> Analyzer ()
validateCallStmt name args = do
    let (callName, callArgs) = case stripNameAnnot name of
            NIndexed prefix exprs | null args -> (prefix, map (AssocElem Nothing) exprs)
            _ -> (name, args)
    checkNoPositionalAfterNamed callArgs
    let rawIdent = T.toLower (nameToIdent (stripNameAnnot callName))
    ctx <- asks envContext
    isPassive <- asks envPassiveEntity
    st <- get
    when (ctx == CtxFunction && Set.member rawIdent (stSignalAssignProcs st))
        $ throwError
        $ "Function cannot call procedure '"
            ++ T.unpack rawIdent
            ++ "' containing a signal assignment"
    when ((isPassive || ctx == CtxEntity) && Set.member rawIdent (stSignalAssignProcs st))
        $ throwError
        $ "Passive statement cannot call procedure '"
            ++ T.unpack rawIdent
            ++ "' containing a signal assignment"
    unless (rawIdent `elem` ["deallocate", "file_open", "file_close"]) $ do
        res <- resolveOverloadBest (resolveName resolveSubtype) checkType Nothing callName callArgs
        case res of
            Right sym -> case symKind sym of
                SKSubprogram _ paramInfos _ -> do
                    let sigIdxs = case Map.lookup rawIdent (stSubprogSignalParams st) of
                            Just (xs : rest) -> foldl' intersect xs rest
                            _ -> []
                    forM_ sigIdxs $ \idx ->
                        forM_ (findActualAt idx paramInfos callArgs) $ \actualExpr ->
                            when (stripExprAnnot actualExpr /= EOpen) $ do
                                ok <- isSignalActualExpr actualExpr
                                unless ok $
                                    throwError
                                        "Actual parameter associated with formal signal parameter must be a signal"
                _ -> pure ()
            Left "Ambiguous overload" -> pure ()
            Left err -> throwError err
    where
        findActualAt idx formals actuals =
            let positional = [e | AssocElem Nothing e <- actuals]
             in case listToMaybe (drop idx positional) of
                    Just e -> Just e
                    Nothing ->
                        foldr
                            ( \(AssocElem mf e) acc -> case fmap stripExprAnnot mf of
                                Just (EName fn) | findFormalIdx fn formals == Just idx -> Just e
                                _ -> acc
                            )
                            Nothing
                            actuals
        isSignalActualExpr e = case stripExprAnnot e of
            EName n -> checkSigName (stripNameAnnot n)
            _ -> pure False
            where
                checkSigName (NExternal ExtSignal _ _) = pure True
                checkSigName (NExternal{}) = pure False
                checkSigName (NAttr _ attr _) =
                    pure (T.toLower attr `elem` ["delayed", "stable", "quiet", "transaction"])
                checkSigName (NIndexed prefix [arg]) = do
                    syms <- resolveName resolveSubtype prefix
                    case syms of
                        (s : _) | SKType <- symKind s -> isSignalActualExpr arg
                        _ -> checkHeadSig prefix
                checkSigName n = checkHeadSig n
                checkHeadSig n = do
                    syms <- resolveName resolveSubtype n
                    allSyms <-
                        if null syms
                            then lookupSymbol (nameToHeadIdent n) <$> get
                            else pure syms
                    pure (null allSyms || any (\s -> symKind s == SKObject ObjSignal) allSyms)

-- | Walk a case alternative, checking choices against expected type.
walkCaseAlternative :: (Located SeqStmt -> Analyzer ()) -> VType -> CaseAlternative -> Analyzer ()
walkCaseAlternative walkSeqStmtL expectedTy (CaseAlternative choices stmts) = do
    mapM_ (checkChoice expectedTy) choices
    mapM_ walkSeqStmtL stmts

-- | Check if a single case statement choice is compatible with the expected type.
checkChoice :: VType -> Choice -> Analyzer VType
checkChoice _ ChoiceOthers = pure VUndefined
checkChoice expectedTy (ChoiceExpr expr) = checkType expectedTy expr
checkChoice _ _ = pure VUndefined

-- | Verify that 'others' appears only as the sole choice of the final alternative.
validateChoicesOthers :: [[Choice]] -> Analyzer ()
validateChoicesOthers choiceLists = case reverse choiceLists of
    [] -> pure ()
    (lastCs : earlier) -> do
        when (any (ChoiceOthers `elem`) earlier) $
            throwError "Choice 'others' must be the last alternative"
        when (ChoiceOthers `elem` lastCs && lastCs /= [ChoiceOthers]) $
            throwError "Choice 'others' must appear alone in an alternative"

-- | Verify there are no duplicate static literal, character, bit-string, or range
-- choices across alternatives.
checkChoicesNoDuplicates :: [[Choice]] -> Analyzer ()
checkChoicesNoDuplicates choiceLists = go [] [] [] (concat choiceLists)
    where
        go _ _ _ [] = pure ()
        go intRanges chars ids (ChoiceExpr e : rest) = case stripExprAnnot e of
            ELit (LChar ch) ->
                if ch `elem` chars
                    then throwError $ "Duplicate character choice: '" ++ [ch] ++ "'"
                    else go intRanges (ch : chars) ids rest
            ELit (LString s) ->
                let key = "__str:" <> s
                 in if key `elem` ids
                        then throwError $ "Duplicate string choice: \"" ++ T.unpack s ++ "\""
                        else go intRanges chars (key : ids) rest
            EName n
                | Just ident <- simpleIdent n ->
                    let lid = T.toLower ident
                     in if lid `elem` ids
                            then throwError $ "Duplicate choice: " ++ T.unpack ident
                            else go intRanges chars (lid : ids) rest
            _ -> case extractLitInt e of
                Just v -> checkIntRange (v, v) intRanges chars ids rest
                Nothing -> go intRanges chars ids rest
        go intRanges chars ids (ChoiceDiscrete (DiscreteRange (RangeTo e1 e2)) : rest) =
            case (extractLitInt e1, extractLitInt e2) of
                (Just lo, Just hi) | lo <= hi -> checkIntRange (lo, hi) intRanges chars ids rest
                _ -> go intRanges chars ids rest
        go intRanges chars ids (ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2)) : rest) =
            case (extractLitInt e1, extractLitInt e2) of
                (Just hi, Just lo) | lo <= hi -> checkIntRange (lo, hi) intRanges chars ids rest
                _ -> go intRanges chars ids rest
        go intRanges chars ids (_ : rest) = go intRanges chars ids rest

        checkIntRange rng@(lo, hi) intRanges chars ids rest
            | any (\(a, b) -> max lo a <= min hi b) intRanges =
                throwError "Duplicate integer or range choice"
            | otherwise = go (rng : intRanges) chars ids rest

        simpleIdent n = case stripNameAnnot n of
            NSimple i -> Just i
            _ -> Nothing

-- | Verify a generate statement label does not duplicate any enclosing label.
checkGenerateEnclosingLabel :: Maybe Ident -> Analyzer ()
checkGenerateEnclosingLabel Nothing = pure ()
checkGenerateEnclosingLabel (Just lbl) = do
    enclosing <- asks envEnclosingLabels
    when (Set.member (T.toLower lbl) enclosing)
        $ throwError
        $ "Generate statement label '" ++ T.unpack lbl ++ "' conflicts with enclosing label"

-- | Check whether a discrete range references any signal.
discreteRangeRefsSignal :: DiscreteRange -> Analyzer Bool
discreteRangeRefsSignal (DiscreteRange rng) = rangeRefsSignal rng
discreteRangeRefsSignal (DiscreteSubtype (SubtypeInd _ _ (Just (CRange rng)))) = rangeRefsSignal rng
discreteRangeRefsSignal _ = pure False

-- | Check whether an AST range references any signal.
rangeRefsSignal :: Range -> Analyzer Bool
rangeRefsSignal (RangeTo e1 e2) = (||) <$> exprRefsSignal e1 <*> exprRefsSignal e2
rangeRefsSignal (RangeDownto e1 e2) = (||) <$> exprRefsSignal e1 <*> exprRefsSignal e2
rangeRefsSignal (RangeAttr n) = exprRefsSignal (EName n)

-- | Check whether an expression references a signal (ignoring static attributes).
exprRefsSignal :: Expr -> Analyzer Bool
exprRefsSignal e = case stripExprAnnot e of
    EName n -> case stripNameAnnot n of
        NAttr{} -> pure False
        _ -> do
            let hd = nameToHeadIdent n
            syms <- lookupSymbol hd <$> get
            pure
                ( any ((== SKObject ObjSignal) . symKind) syms
                    && not (any ((== SKObject ObjConstant) . symKind) syms)
                )
    EBinary _ a b -> (||) <$> exprRefsSignal a <*> exprRefsSignal b
    EUnary _ a -> exprRefsSignal a
    _ -> pure False

-- | Reject non-static signal references inside choice expressions.
checkChoicesNotSignal :: [[Choice]] -> Analyzer ()
checkChoicesNotSignal choiceLists =
    forM_ (concat choiceLists) $ \case
        ChoiceExpr e -> do
            isSig <- exprRefsSignal e
            when isSig $
                throwError "Choice expression must be locally static (cannot reference a signal)"
        _ -> pure ()

-- | Check choice exhaustiveness over a list of branch choice lists.
checkChoicesExhaustive :: VType -> [[Choice]] -> Analyzer ()
checkChoicesExhaustive (VEnum literals _) choiceLists =
    unless (hasOthers || allLiteralsCovered) $
        throwError
            "Choices are not exhaustive (missing enumeration literals and no 'others' clause)"
    where
        hasOthers = any (ChoiceOthers `elem`) choiceLists
        covered = concatMap (concatMap getLit) choiceLists
        allLiteralsCovered = all (\lit -> any (compareLit lit) covered) literals
        compareLit (ELId i1) (ELId i2) = T.toLower i1 == T.toLower i2
        compareLit l1 l2 = l1 == l2
        getLit (ChoiceExpr expr) = extractLit (getExpr expr)
        getLit _ = []
        extractLit (EName name) = maybe [] (\ident -> [ELId ident]) (getIdent name)
        extractLit (ELit (LChar c)) = [ELChar c]
        extractLit _ = []
        getExpr (EAnnotated _ e) = getExpr e
        getExpr e = e
        getIdent (NSimple ident) = Just ident
        getIdent (NSelected _ ident) = Just ident
        getIdent (NAnnotated _ n) = getIdent n
        getIdent _ = Nothing
checkChoicesExhaustive (VInteger (Just vr) _) choiceLists
    | Just (lo, hi) <- extractRangeBounds vr
    , lo <= hi
    , hi - lo <= 1024 = do
        let hasOthers = any (ChoiceOthers `elem`) choiceLists
            allChoices = concat choiceLists
            intervals = concatMap extractInterval allChoices
            extractInterval (ChoiceExpr e) = case extractLitInt e of
                Just v -> [(v, v)]
                Nothing -> []
            extractInterval (ChoiceDiscrete (DiscreteRange (RangeTo e1 e2))) =
                case (extractLitInt e1, extractLitInt e2) of
                    (Just a, Just b) | a <= b -> [(a, b)]
                    _ -> []
            extractInterval (ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2))) =
                case (extractLitInt e1, extractLitInt e2) of
                    (Just b, Just a) | a <= b -> [(a, b)]
                    _ -> []
            extractInterval _ = []
        forM_ intervals $ \(a, b) ->
            when (a < lo || b > hi)
                $ throwError
                $ "Choice "
                    ++ show a
                    ++ ".."
                    ++ show b
                    ++ " outside case expression bounds "
                    ++ show lo
                    ++ ".."
                    ++ show hi
        unless (hasOthers || null allChoices || hasDynamic) $ do
            let uncovered = [x | x <- [lo .. hi], not (any (\(a, b) -> x >= a && x <= b) intervals)]
            unless (null uncovered) $
                throwError "Case choices do not cover all values of constrained integer subtype"
    where
        hasDynamic = any isNonLitChoice (concat choiceLists)
        isNonLitChoice (ChoiceExpr e) = case extractLitInt e of
            Nothing -> True
            _ -> False
        isNonLitChoice ChoiceOthers = False
        isNonLitChoice (ChoiceDiscrete (DiscreteRange (RangeTo e1 e2))) =
            case (extractLitInt e1, extractLitInt e2) of
                (Just _, Just _) -> False
                _ -> True
        isNonLitChoice (ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2))) =
            case (extractLitInt e1, extractLitInt e2) of
                (Just _, Just _) -> False
                _ -> True
        isNonLitChoice _ = True
checkChoicesExhaustive (VArray [VIndexDiscrete vr] (VEnum lits _) _) choiceLists
    | not (null lits)
    , all isBitChar lits
    , length lits == 2
    , Just (lo, hi) <- extractRangeBounds vr
    , let width = fromIntegral (hi - lo + 1) :: Int
    , width >= 1
    , width <= 4 = do
        let hasOthers = any (ChoiceOthers `elem`) choiceLists
            patterns =
                [ T.unpack s
                | ChoiceExpr e <- concat choiceLists
                , ELit (LString s) <- [stripExprAnnot e]
                , T.length s == width
                ]
            hasNonStr = any isNonStr (concat choiceLists)
            allBits = sequence (replicate width ("01" :: String))
            matches pat concrete = and (zipWith (\p c -> p == '-' || p == c) pat concrete)
        unless (hasOthers || hasNonStr || all (\c -> any (`matches` c) patterns) allBits) $
            throwError
                "Bit-vector choices are not exhaustive (missing patterns and no 'others' clause)"
    where
        isNonStr ChoiceOthers = False
        isNonStr (ChoiceExpr e)
            | ELit (LString _) <- stripExprAnnot e = False
        isNonStr _ = True
        isBitChar (ELChar '0') = True
        isBitChar (ELChar '1') = True
        isBitChar _ = False
checkChoicesExhaustive _ _ = pure ()

-- | Check if a case statement is exhaustive for enum or bounded scalar types.
checkCaseExhaustive :: VType -> [CaseAlternative] -> Analyzer ()
checkCaseExhaustive ty alts =
    checkChoicesExhaustive ty [cs | CaseAlternative cs _ <- alts]

-- | Validate delay mechanism reject expression type.
checkDelayMechanism :: Maybe DelayMechanism -> Analyzer ()
checkDelayMechanism (Just (Inertial (Just rejExpr))) = do
    RExpr ty _ _ <- inferExpr rejExpr
    case ty of
        VPhysical{} -> pure ()
        VUndefined -> pure ()
        _ ->
            throwError $
                "Reject pulse limit expression must be of physical type TIME, got " ++ prettyStr ty
checkDelayMechanism _ = pure ()

-- | Validate that names in a sensitivity list refer to declared signals (not variables/constants).
checkSensitivityNames :: [Name] -> Analyzer ()
checkSensitivityNames = mapM_ checkOne
    where
        rootName (NAnnotated _ inner) = rootName inner
        rootName (NSelected p _) = rootName p
        rootName (NIndexed p _) = rootName p
        rootName (NSlice p _) = rootName p
        rootName (NAttr p _ _) = rootName p
        rootName (NSignature p _) = rootName p
        rootName other = other
        checkOne n = case rootName n of
            NExternal ExtSignal _ _ -> pure ()
            NExternal _ _ _ ->
                throwError "Sensitivity list object must be a signal, not variable/constant"
            _ -> do
                let clean = stripNameAnnot n
                    hd = nameToHeadIdent clean
                syms <- lookupSymbol hd <$> get
                case syms of
                    [] -> throwError $ "Undeclared object in sensitivity list: " ++ T.unpack hd
                    (s : _)
                        | symKind s `elem` [SKObject ObjVariable, SKObject ObjConstant] ->
                            throwError $
                                "Sensitivity list object must be a signal, not variable/constant: "
                                    ++ T.unpack hd
                        | otherwise -> pure ()

-- | Extract label from a concurrent statement if present.
concStmtLabel :: ConcurrentStmt -> Maybe Ident
concStmtLabel (ProcessStmt _ l _ _ _) = l
concStmtLabel (ConcAssertStmt _ l _ _ _) = l
concStmtLabel (ConcCallStmt _ l _ _ _) = l
concStmtLabel (ConcSigAssign _ l _ _ _) = l
concStmtLabel (CondSigAssign _ l _ _ _) = l
concStmtLabel (SelectSigAssign _ _ l _ _ _ _) = l
concStmtLabel (InstStmt l _ _ _) = l
concStmtLabel (GenerateStmt l _) = l
concStmtLabel (BlockStmt l _ _ _ _) = l
concStmtLabel (ConcBreakStmt l _ _ _) = l
concStmtLabel _ = Nothing

-- | Extract label from a sequential statement if present.
seqStmtLabel :: SeqStmt -> Maybe Ident
seqStmtLabel (WaitStmt l _ _ _) = l
seqStmtLabel (AssertStmt l _ _ _) = l
seqStmtLabel (ReportStmt l _ _) = l
seqStmtLabel (SigAssign l _ _ _) = l
seqStmtLabel (SeqCondAssign l _ _ _) = l
seqStmtLabel (SeqSelectAssign l _ _ _ _ _) = l
seqStmtLabel (SeqSelectVarAssign l _ _ _ _) = l
seqStmtLabel (ForceStmt l _ _ _) = l
seqStmtLabel (ReleaseStmt l _ _) = l
seqStmtLabel (VarAssign l _ _) = l
seqStmtLabel (CallStmt l _ _ _) = l
seqStmtLabel (IfStmt l _ _ _ _ _) = l
seqStmtLabel (CaseStmt l _ _ _) = l
seqStmtLabel (LoopStmt l _ _) = l
seqStmtLabel (NextStmt l _ _) = l
seqStmtLabel (ExitStmt l _ _) = l
seqStmtLabel (ReturnStmt l _) = l
seqStmtLabel (BreakStmt l _ _ _) = l
seqStmtLabel (SeqSimAssign l _ _ _) = l
seqStmtLabel (SeqBlockStmt l _ _) = l
seqStmtLabel (DeallocateStmt l _) = l
seqStmtLabel (NullStmt l) = l
seqStmtLabel _ = Nothing

-- | Verify no duplicate concurrent statement labels exist in the same statement list.
checkDuplicateConcLabels :: [Located ConcurrentStmt] -> Analyzer ()
checkDuplicateConcLabels stmts = go Set.empty stmts
    where
        go _ [] = pure ()
        go seen (L _ s : rest) = case concStmtLabel s of
            Just lbl ->
                let low = T.toLower lbl
                 in if Set.member low seen
                        then throwError $ "Duplicate concurrent statement label: " ++ T.unpack lbl
                        else go (Set.insert low seen) rest
            Nothing -> go seen rest

-- | Verify no duplicate sequential statement labels or collisions with local objects.
checkDuplicateSeqLabels :: [Located SeqStmt] -> Analyzer ()
checkDuplicateSeqLabels stmts = do
    curr <- gets currentScope
    go curr Set.empty stmts
    where
        go _ _ [] = pure ()
        go curr seen (L _ s : rest) = case seqStmtLabel s of
            Just lbl -> do
                let low = T.toLower lbl
                when (Set.member low seen)
                    $ throwError
                    $ "Duplicate sequential statement label: " ++ T.unpack lbl
                let localObjs =
                        [ sym
                        | sym <- Map.findWithDefault [] low (scSymbols curr)
                        , case symKind sym of SKObject{} -> True; _ -> False
                        ]
                unless (null localObjs)
                    $ throwError
                    $ "Statement label '" ++ T.unpack lbl ++ "' conflicts with local declaration"
                go curr (Set.insert low seen) rest
            Nothing -> go curr seen rest

-- | Validate choice-bearing selected constructs uniformly.
validateSelectedChoices :: VType -> [([Choice], Analyzer ())] -> Analyzer ()
validateSelectedChoices selTy branches = do
    let choiceLists = map fst branches
    validateChoicesOthers choiceLists
    checkChoicesNoDuplicates choiceLists
    checkChoicesNotSignal choiceLists
    forM_ branches $ \(cs, checkBranch) -> do
        mapM_ (checkChoice selTy) cs
        checkBranch
    checkChoicesExhaustive selTy choiceLists

-- | Validate conditional waveform branches uniformly.
validateCondWaveforms :: VType -> [CondWaveform] -> Analyzer ()
validateCondWaveforms targetTy =
    mapM_ $ \(CondWaveform wfs mCond) -> do
        mapM_ checkCondition mCond
        mapM_ (walkWaveformElement targetTy) wfs

checkDiscreteRangeHelper :: DiscreteRange -> Analyzer VType
checkDiscreteRangeHelper (DiscreteSubtype sub) = do
    ty <- resolveSubtype sub
    unless (isDiscreteType ty) $
        throwError "Range must be of a discrete type"
    pure ty
checkDiscreteRangeHelper (DiscreteRange rng) = case rng of
    RangeTo e1 e2 -> checkRange e1 e2
    RangeDownto e1 e2 -> checkRange e1 e2
    RangeAttr n -> case stripNameAnnot n of
        NAttr prefix attr _ -> do
            unless (T.toLower attr `elem` ["range", "reverse_range"])
                $ throwError
                $ "Invalid attribute '" ++ T.unpack attr ++ "' in discrete range"
            pt <- case stripNameAnnot prefix of
                NSimple ident -> do
                    syms <- lookupSymbol ident <$> get
                    case [symType s | s <- syms, symKind s == SKType] of
                        (ty : _) -> pure ty
                        [] -> rExprType <$> inferExpr (EName prefix)
                _ -> rExprType <$> inferExpr (EName prefix)
            when (isScalarType pt)
                $ throwError
                $ "Attribute '" ++ T.unpack attr ++ "' cannot be applied to scalar object"
            pure (VInteger Nothing Nothing)
        _ -> pure (VInteger Nothing Nothing)
    where
        checkRange e1 e2 = do
            RExpr t1 _ _ <- inferExpr e1
            RExpr t2 _ _ <- inferExpr e2
            unless (isDiscreteType t1 && isDiscreteType t2) $
                throwError "Range bounds must be of a discrete type"
            subs <- gets stSubtypes
            when (t1 /= VUndefined && t2 /= VUndefined)
                $ unless (isCompatible subs t1 t2 || isCompatible subs t2 t1)
                $ throwError "Range bounds must have compatible discrete types"
            pure t1

-- | Walk a concurrent statement.
walkConcurrentStmt
    :: (Located Decl -> Analyzer ())
    -> (Located ConcurrentStmt -> Analyzer ())
    -> (Located SeqStmt -> Analyzer ())
    -> (SimultaneousStmt -> Analyzer ())
    -> ConcurrentStmt
    -> Analyzer ()
walkConcurrentStmt walkDeclL walkConcL walkSeqL walkSimL stmt = do
    ctx <- asks envContext
    let requireNonEntity msg =
            when (ctx == CtxEntity) $ throwError msg
    case stmt of
        ProcessStmt _ _ sens decls stmts -> do
            case sens of
                Just (SensList names) -> checkSensitivityNames names
                _ -> pure ()
            withScope $
                inProcess (isJust sens) $ do
                    mapM_ walkDeclL decls
                    checkDuplicateSeqLabels stmts
                    mapM_ walkSeqL stmts
        ConcSigAssign _ _ target mDelay waveforms -> do
            requireNonEntity
                "Concurrent signal assignment is not allowed in an entity statement part"
            checkDelayMechanism mDelay
            rt <- inferExpr target
            checkAssignmentContext ctx rt ObjSignal
            mapM_ (walkWaveformElement (symTypeFromRExpr rt)) waveforms
        CondSigAssign _ _ target mDelay condWfs -> do
            requireNonEntity
                "Conditional signal assignment is not allowed in an entity statement part"
            checkDelayMechanism mDelay
            rt <- inferExpr target
            checkAssignmentContext ctx rt ObjSignal
            validateCondWaveforms (symTypeFromRExpr rt) condWfs
        SelectSigAssign _ _ _ sel target mDelay selWfs -> do
            requireNonEntity "Selected signal assignment is not allowed in an entity statement part"
            checkDelayMechanism mDelay
            RExpr selTy _ _ <- inferExpr sel
            rt <- inferExpr target
            checkAssignmentContext ctx rt ObjSignal
            let targetTy = symTypeFromRExpr rt
            validateSelectedChoices
                selTy
                [ (cs, mapM_ (walkWaveformElement targetTy) elems)
                | SelectWaveform elems cs <- selWfs
                ]
        ConcAssertStmt _ _ cond mRep mSev -> do
            void (checkType boolType cond)
            mapM_ (checkType (VString Nothing (Just "string"))) mRep
            mapM_ (checkType severityType) mSev
        ConcCallStmt _ _ name _ args ->
            validateCallStmt name args
        ConcLDecl d -> walkDeclL d
        ConcNull _ -> pure ()
        GenerateStmt mlbl (GenFor ident dr decls stmts) -> do
            requireNonEntity "Generate statement is not allowed in an entity statement part"
            checkGenerateEnclosingLabel mlbl
            isSig <- discreteRangeRefsSignal dr
            when isSig $
                throwError "For-generate range must be static (cannot reference a signal)"
            loopTy <- checkDiscreteRangeHelper dr
            withEnclosingLabel mlbl $ withScope $ do
                modify'
                    (insertSymbol (SymbolInfo ident loopTy (SKObject ObjConstant) Nothing Nothing))
                mapM_ walkDeclL decls
                checkDuplicateConcLabels stmts
                mapM_ walkConcL stmts
        GenerateStmt mlbl (GenIf branches melse) -> do
            requireNonEntity "Generate statement is not allowed in an entity statement part"
            checkGenerateEnclosingLabel mlbl
            withEnclosingLabel mlbl $ do
                mapM_ checkBranch branches
                mapM_ runBlock melse
            where
                runBlock (decls, stmts) = withScope $ do
                    mapM_ walkDeclL decls
                    checkDuplicateConcLabels stmts
                    mapM_ walkConcL stmts
                checkBranch (cond, decls, stmts) = do
                    isSig <- exprRefsSignal cond
                    when isSig $
                        throwError "Generate condition must be static (cannot reference a signal)"
                    void (checkType boolType cond)
                    runBlock (decls, stmts)
        GenerateStmt mlbl (GenCase _ expr alts) -> do
            requireNonEntity "Generate statement is not allowed in an entity statement part"
            checkGenerateEnclosingLabel mlbl
            isSig <- exprRefsSignal expr
            when isSig $
                throwError "Case generate expression must be static (cannot reference a signal)"
            RExpr exprTy _ _ <- inferExpr expr
            let wideIntRange vr = case extractRangeBounds vr of
                    Just (lo, hi) -> hi - lo > 1024
                    Nothing -> True
            case exprTy of
                VInteger Nothing _
                    | not (any (\(GenerateAlternative cs _ _) -> ChoiceOthers `elem` cs) alts) ->
                        throwError
                            "Case generate over unconstrained integer requires an 'others' alternative"
                VInteger (Just vr) _
                    | not (any (\(GenerateAlternative cs _ _) -> ChoiceOthers `elem` cs) alts)
                    , wideIntRange vr ->
                        throwError
                            "Case generate over wide integer range requires an 'others' alternative"
                _ -> pure ()
            withEnclosingLabel mlbl $
                validateSelectedChoices
                    exprTy
                    [ ( cs
                      , withScope $ do
                            mapM_ walkDeclL decls
                            checkDuplicateConcLabels stmts
                            mapM_ walkConcL stmts
                      )
                    | GenerateAlternative cs decls stmts <- alts
                    ]
        BlockStmt mlbl mGuard (BlockHeader gens gMap ports pMap) decls stmts -> do
            requireNonEntity "Block statement is not allowed in an entity statement part"
            mapM_ checkCondition mGuard
            let unLoc (L _ a) = a
            gInfos <- concatMapM resolveParamType gens
            unless (null gMap) $ checkMap gInfos gMap
            pInfos <- withScope $ do
                mapM_ (walkInterfaceDecl checkType . unLoc) gens
                concatMapM resolvePortType ports
            if not (null ports) && null pMap
                then throwError "Block header with port clause requires a port map"
                else unless (null pMap) $ checkMap pInfos pMap
            withEnclosingLabel mlbl $ withScope $ do
                mapM_ (walkInterfaceDecl checkType . unLoc) gens
                mapM_ (walkInterfaceDecl checkType . unLoc) ports
                mapM_ walkDeclL decls
                forM_ mlbl $ \lbl -> do
                    blockSc <- gets currentScope
                    modify'
                        ( insertSymbol
                            ( SymbolInfo
                                lbl
                                (VInterface Nothing)
                                (SKObject ObjConstant)
                                (Just blockSc)
                                Nothing
                            )
                        )
                checkDuplicateConcLabels stmts
                mapM_ walkConcL stmts
        SimultaneousStmt stmts -> mapM_ walkSimL stmts
        InstStmt _ unit gMap pMap -> do
            requireNonEntity "Instantiation statement is not allowed in an entity statement part"
            case unitName unit of
                Just name -> do
                    st <- get
                    syms <- resolveName resolveSubtype name
                    let isMatch s = case (unit, symKind s) of
                            (InstEntity{}, SKEntity{}) -> True
                            (InstComponent{}, SKComponent{}) -> True
                            (InstComponent{}, SKEntity{}) -> True
                            _ -> False
                        targetSym = listToMaybe (filter isMatch syms ++ syms)
                    case unit of
                        InstEntity entName mArch ->
                            case find (\s -> case symKind s of SKEntity{} -> True; _ -> False) syms of
                                Nothing ->
                                    throwError $
                                        "Undeclared entity in instantiation: " ++ show entName
                                Just entSym -> forM_ mArch $ \archNm -> do
                                    let key = (T.toLower (symIdent entSym), T.toLower archNm)
                                    unless (Set.member key (stArchs st))
                                        $ throwError
                                        $ "Undeclared architecture '"
                                            ++ T.unpack archNm
                                            ++ "' for entity '"
                                            ++ T.unpack (symIdent entSym)
                                            ++ "'"
                        _ -> pure ()
                    case symKind <$> targetSym of
                        Just (SKEntity gFormals pFormals) ->
                            checkMap gFormals gMap >> checkMap pFormals pMap
                        Just (SKComponent gFormals pFormals) ->
                            checkMap gFormals gMap >> checkMap pFormals pMap
                        _ -> pure ()
                Nothing -> pure ()
            where
                unitName (InstComponent n) = Just n
                unitName (InstEntity n _) = Just n
                unitName (InstConfiguration n) = Just n
                unitName InstOpen = Nothing
        ConcBreakStmt _ on use cond -> do
            mapM_ (mapM_ (void . inferExpr . EName)) on
            mapM_
                ( mapM_
                    ( \(BreakElement name expr) ->
                        void (inferExpr (EName name)) >> void (inferExpr expr)
                    )
                )
                use
            mapM_ checkCondition cond
        CondAnalyzeConc cond _ _ _ -> do
            modify' pushCondAnalyzeScope
            void (inferExpr cond)
            modify' popScope
        ToolDirectiveConc _ _ -> pure ()

-- | Validate loop control statements ('next' and 'exit').
checkLoopControl :: String -> Maybe Ident -> Maybe Expr -> Analyzer ()
checkLoopControl stmtName mlbl cond = do
    depth <- asks envLoopDepth
    when (depth == 0) $
        throwError (stmtName ++ " statement must be inside a loop")
    case mlbl of
        Just lbl -> do
            activeLabels <- asks envLoopLabels
            unless (T.toLower lbl `elem` map T.toLower activeLabels)
                $ throwError
                $ "Loop label does not reference an enclosing loop: " ++ T.unpack lbl
        Nothing -> pure ()
    mapM_ checkCondition cond

-- | Walk a sequential statement.
walkSeqStmt
    :: (Located Decl -> Analyzer ())
    -> (Located SeqStmt -> Analyzer ())
    -> SeqStmt
    -> Analyzer ()
walkSeqStmt walkDeclL walkSeqL stmt = case stmt of
    WaitStmt _ mOn cond timeout -> do
        hasSens <- asks envHasSensitivity
        when hasSens $
            throwError "Wait statement not allowed in process with sensitivity list"
        ctx <- asks envContext
        when (ctx == CtxFunction) $
            throwError "Wait statement not allowed in a function"
        case mOn of
            Just (SensList names) -> checkSensitivityNames names
            Just SensAll -> throwError "'all' is not allowed in a wait sensitivity clause"
            Nothing -> pure ()
        mapM_ checkCondition cond
        case timeout of
            Just toExpr -> do
                RExpr toTy _ _ <- inferExpr toExpr
                case toTy of
                    VPhysical{} -> pure ()
                    VUndefined -> pure ()
                    _ ->
                        throwError $
                            "Timeout expression must be of physical type TIME, got "
                                ++ prettyStr toTy
            Nothing -> pure ()
    AssertStmt _ cond report mSev -> do
        _ <- checkType boolType cond
        mapM_ (checkType (VString Nothing (Just "string"))) report
        mapM_ (checkType severityType) mSev
    ReportStmt _ report mSev -> do
        _ <- checkType (VString Nothing (Just "string")) report
        mapM_ (checkType severityType) mSev
    SigAssign _ target mDelay waveforms -> do
        isPassive <- asks envPassiveEntity
        when isPassive $
            throwError "Signal assignment is not allowed in a passive entity process"
        checkDelayMechanism mDelay
        rt <- inferExpr target
        ctx <- asks envContext
        checkAssignmentContext ctx rt ObjSignal
        mapM_ (walkWaveformElement (symTypeFromRExpr rt)) waveforms
    SeqCondAssign _ target mDelay condWfs -> do
        isPassive <- asks envPassiveEntity
        when isPassive $
            throwError "Signal assignment is not allowed in a passive entity process"
        checkDelayMechanism mDelay
        rt <- inferExpr target
        ctx <- asks envContext
        checkAssignmentContext ctx rt ObjSignal
        validateCondWaveforms (symTypeFromRExpr rt) condWfs
    SeqSelectAssign _ _ sel target mDelay selWfs -> do
        isPassive <- asks envPassiveEntity
        when isPassive $
            throwError "Signal assignment is not allowed in a passive entity process"
        checkDelayMechanism mDelay
        RExpr selTy _ _ <- inferExpr sel
        rt <- inferExpr target
        ctx <- asks envContext
        checkAssignmentContext ctx rt ObjSignal
        let targetTy = symTypeFromRExpr rt
        validateSelectedChoices
            selTy
            [(cs, mapM_ (walkWaveformElement targetTy) elems) | SelectWaveform elems cs <- selWfs]
    SeqSelectVarAssign _ _ sel target selVars -> do
        RExpr selTy _ _ <- inferExpr sel
        rt <- inferExpr target
        ctx <- asks envContext
        checkAssignmentContext ctx rt ObjVariable
        let targetTy = symTypeFromRExpr rt
        validateSelectedChoices
            selTy
            [(cs, void (checkType targetTy e)) | SelectVarExpr e cs <- selVars]
    VarAssign _ target expr -> do
        rt <- inferExpr target
        ctx <- asks envContext
        checkAssignmentContext ctx rt ObjVariable
        void (checkType (symTypeFromRExpr rt) expr)
    CallStmt _ name _ args ->
        validateCallStmt name args
    IfStmt _ _ cond thenStmts elsifs elseStmts -> do
        checkCondition cond
        mapM_ walkSeqL thenStmts
        mapM_ (\(c, s) -> checkCondition c >> mapM_ walkSeqL s) elsifs
        mapM_ (mapM_ walkSeqL) elseStmts
    CaseStmt _ _ expr alts -> do
        RExpr t _ _ <- inferExpr expr
        let choiceLists = [cs | CaseAlternative cs _ <- alts]
        validateChoicesOthers choiceLists
        checkChoicesNoDuplicates choiceLists
        checkChoicesNotSignal choiceLists
        mapM_ (walkCaseAlternative walkSeqL t) alts
        checkCaseExhaustive t alts
    LoopStmt mlbl mscheme stmts -> inLoop mlbl $ case mscheme of
        Just (ForLoop ident dr) -> do
            loopTy <- checkDiscreteRangeHelper dr
            withScope $ do
                modify'
                    (insertSymbol (SymbolInfo ident loopTy (SKObject ObjConstant) Nothing Nothing))
                mapM_ walkSeqL stmts
        Just (WhileLoop cond) -> checkCondition cond >> mapM_ walkSeqL stmts
        Nothing -> mapM_ walkSeqL stmts
    NextStmt _ mlbl cond -> checkLoopControl "Next" mlbl cond
    ExitStmt _ mlbl cond -> checkLoopControl "Exit" mlbl cond
    ReturnStmt _ mexpr -> do
        mSub <- asks envSubprog
        case (mSub, mexpr) of
            (Nothing, _) ->
                throwError "Return statement only permitted inside a subprogram"
            (Just SubprogProcedure, Just _) ->
                throwError "Return statement in procedure cannot have an expression"
            (Just SubprogProcedure, Nothing) ->
                pure ()
            (Just (SubprogFunction _), Nothing) ->
                throwError "Return statement in function must have an expression"
            (Just (SubprogFunction retTy), Just expr) ->
                void (checkType retTy expr)
    BreakStmt _ on use cond -> do
        mapM_ (mapM_ (void . inferExpr . EName)) on
        mapM_
            ( mapM_
                ( \(BreakElement name expr) ->
                    void (inferExpr (EName name)) >> void (inferExpr expr)
                )
            )
            use
        mapM_ checkCondition cond
    NullStmt _ -> pure ()
    ForceStmt _ target val mMode -> do
        rt <- inferExpr target
        checkForceTarget target mMode
        case stripExprAnnot val of
            ECond{} -> void (inferExpr val)
            _ -> void (checkType (symTypeFromRExpr rt) val)
    ReleaseStmt _ target _ -> do
        void (inferExpr target)
        checkForceTarget target Nothing
    SeqSimAssign _ e1 e2 _ -> void (inferExpr e1 >> inferExpr e2)
    SeqBlockStmt _ decls stmts ->
        withScope $ do
            mapM_ walkDeclL decls
            checkDuplicateSeqLabels stmts
            mapM_ walkSeqL stmts
    DeallocateStmt _ name -> void (inferExpr (EName name))
    CondAnalyzeSeq cond _ _ _ -> do
        modify' pushCondAnalyzeScope
        void (inferExpr cond)
        modify' popScope
    ToolDirectiveSeq _ _ -> pure ()

-- | Walk a simultaneous statement.
walkSimultaneousStmt
    :: (Located Decl -> Analyzer ())
    -> (SimultaneousStmt -> Analyzer ())
    -> (Located SeqStmt -> Analyzer ())
    -> SimultaneousStmt
    -> Analyzer ()
walkSimultaneousStmt walkDeclL walkSimL walkSeqL stmt = case stmt of
    SimEquExpr _ e1 e2 _ -> void (inferExpr e1 >> inferExpr e2)
    SimIf _ _ cond thenStmts elsifs mElse -> do
        void (checkType boolType cond)
        mapM_ walkSimL thenStmts
        mapM_ (\(c, s) -> void (checkType boolType c) >> mapM_ walkSimL s) elsifs
        mapM_ (mapM_ walkSimL) mElse
    SimCase _ _ expr alts -> do
        void (inferExpr expr)
        mapM_ (\(SimCaseAlternative _ s) -> mapM_ walkSimL s) alts
    SimProcedural _ _ decls stmts ->
        withScope $ inContext CtxProcess (mapM_ walkDeclL decls >> mapM_ walkSeqL stmts)
    SimLimit _ e1 e2 -> void (inferExpr e1 >> inferExpr e2)
    _ -> pure ()

-- | Validate target object of force/release statements (must be signal; IN ports cannot use force in).
checkForceTarget :: Expr -> Maybe ForceMode -> Analyzer ()
checkForceTarget (EAnnotated _ inner) mMode = checkForceTarget inner mMode
checkForceTarget (EName name) mMode = do
    let ident = nameToHeadIdent name
    syms <- lookupSymbol ident <$> get
    case syms of
        (s : _)
            | symKind s == SKObject ObjVariable ->
                throwError $ "Cannot force/release variable: " ++ T.unpack ident
            | symKind s == SKObject ObjConstant ->
                throwError $ "Cannot force/release constant: " ++ T.unpack ident
            | mMode == Just ForceIn
            , symMode s == Just ModeIn ->
                throwError $ "Cannot use 'force in' on IN mode port: " ++ T.unpack ident
        _ -> pure ()
checkForceTarget _ _ = pure ()
