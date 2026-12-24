{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.StaticEval
-- Description : Static evaluation combinators for VHDL expressions and statements
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements compile-time static evaluation of VHDL constants,
-- expressions, attributes, aggregates, subprograms, and sequential statements.
module Zeno.Elaboration.StaticEval
    ( evalStaticRExprImpl
    , evalStaticRBoolImpl
    , evalStaticRIntImpl
    , evalStaticRSeqStmtImpl
    , evalStaticRExpr'Impl
    , evalStaticRDecl
    , evalStaticSubprog
    , getStaticVRange
    , elabDiscreteRangeImpl
    , evalStaticCaseAltsR
    , serializeVType
    , isTypeName
    , elabRecordAggregateR
    , elabAttrDiscreteRange
    , elabUnconstrainedAttr
    , isPureOthersR
    , elabPureOthersAggregateR
    , constrainUnconstrainedArrayR
    , concatOperandExpectedType
    , inferUntypedRangeArrayType
    , expandAggregateR
    , packVectorValue
    , lookupExpectedEnumLit
    , lookupStaticExpectedEnum
    )
where

import Control.Monad (foldM, unless, (>=>))
import Control.Monad.Except (MonadError (..))
import Control.Monad.State (MonadState (..), get, gets, modify', put)
import qualified Data.ByteString as BS
import Data.Foldable (forM_, mapM_)
import qualified Data.IntMap.Strict as IM
import Data.List (find, findIndex, foldl')
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR
    ( Instr (CopyMem, LoadConst, Move)
    , MemIndex
    , Value (..)
    , absValue
    , addValues
    , andValues
    , concatValues
    , conditionValue
    , divValues
    , fromBitVector
    , fromLogicVector
    , gtValues
    , gteValues
    , ltValues
    , lteValues
    , modValues
    , mulValues
    , negValue
    , notValue
    , orValues
    , powValues
    , remValues
    , rotateLeft
    , rotateRight
    , shiftLeftArithmetic
    , shiftLeftLogical
    , shiftRightArithmetic
    , shiftRightLogical
    , subValues
    , toBitVector
    , toLogicVector
    , xorValues
    )
import qualified Zeno.Elaboration.IR as IR
import Zeno.Elaboration.Intrinsics (specReturnsReal)
import Zeno.Elaboration.Types
    ( CacheState (..)
    , ElabState (..)
    , MonadElaborate (..)
    , NameEnvState (..)
    , PkgInstance (..)
    , ResolvedSubprogDef (..)
    , StaticControl (..)
    , allocMem
    , allocMemN
    , emit
    , emitConst
    , esAttributes
    , esEnv
    , esExpectedType
    , esPkgInsts
    , esResolutionsMap
    , esReturnType
    , esStaticControl
    , esStaticEnv
    , esSubprogDefs
    , esSubprogEnv
    , esTypeEnv
    , overCacheState
    , overNameEnv
    , setEsExpectedType
    , setEsStaticControl
    , setEsStaticEnv
    , setEsTypeEnv
    , slotOffset
    , withExpectedType
    )
import Zeno.Elaboration.Utils
    ( applyGenericMapR
    , bindActualsR
    , derefTypeM
    , elabRange
    , elabRangeRecordAsRange
    , expandNameAliases
    , is1DBitVectorType
    , is1DLogicVectorType
    , is1DVectorType
    , isRangeRecordType
    , matchChoice
    , mkRExpr
    , nameToIdent
    , processToolDirective
    , recordFieldIndex
    , recordFieldOffset
    , resolveElabType
    , soaRecordArrayInfo
    , speculate
    , stripExprAnnotRec
    , stripNameAnnot
    , stripNameAnnotRec
    , typeSlotCount
    , typeSlotTypes
    )
import Zeno.Frontend.AST
import Zeno.Frontend.Pretty (Pretty (..))
import Zeno.Semantic.BitStrings (expandBitString)
import Zeno.Semantic.RAST
    ( RAssocElem (..)
    , RCaseAlternative (..)
    , RCondExprPart (..)
    , RDecl (..)
    , RDeclDesc (..)
    , RElementAssociation (..)
    , RExpr (..)
    , RExprDesc (..)
    , RSeqStmt (..)
    , RSeqStmtDesc (..)
    , declToRDecl
    , untypedRExpr
    )
import qualified Zeno.Semantic.Types as ST

-- | Total 0-based list lookup.
lookupAt :: Int -> [a] -> Maybe a
lookupAt i xs
    | i < 0 = Nothing
    | otherwise = listToMaybe (drop i xs)

-- | Extract a lowercase field identifier from a record choice, if possible.
extractRecordChoiceIdent :: Choice -> Maybe Ident
extractRecordChoiceIdent (ChoiceExpr expr) = case stripExprAnnotRec expr of
    EName n -> case stripNameAnnotRec n of
        NSimple i -> Just (T.toLower i)
        _ -> Nothing
    _ -> Nothing
extractRecordChoiceIdent (ChoiceDiscrete (DiscreteSubtype (SubtypeInd Nothing n Nothing))) =
    case stripNameAnnotRec n of
        NSimple i -> Just (T.toLower i)
        _ -> Nothing
extractRecordChoiceIdent _ = Nothing

-- | Pack a list of element values into bit vector, logic vector, or general array based on target type.
packVectorValue :: ST.VType -> [Value] -> Value
packVectorValue vt vals
    | is1DBitVectorType vt = toBitVector vals
    | is1DLogicVectorType vt = toLogicVector vals
    | otherwise = VArray vals

-- | Resolve the base index and downto direction for static array slicing/indexing.
resolveStaticArrayBounds :: MonadElaborate m => Name -> Value -> m (Integer, Bool)
resolveStaticArrayBounds base arrVal = do
    resType <- speculate (resolvePrefixType base)
    case resType of
        Right vtype -> do
            actualBaseType <- derefTypeM vtype
            case actualBaseType of
                ST.VArray (ST.VIndexDiscrete (ST.VRangeTo l _) : _) _ _ ->
                    (\lVal -> (lVal, False)) <$> evalStaticRInt l
                ST.VArray (ST.VIndexDiscrete (ST.VRangeDownto l _) : _) _ _ ->
                    (\lVal -> (lVal, True)) <$> evalStaticRInt l
                ST.VString (Just (ST.VRangeTo l _)) _ ->
                    (\lVal -> (lVal, False)) <$> evalStaticRInt l
                ST.VString (Just (ST.VRangeDownto l _)) _ ->
                    (\lVal -> (lVal, True)) <$> evalStaticRInt l
                ST.VString Nothing _ -> return (1, False)
                _ -> return (defaultBound (is1DVectorType vtype), is1DVectorType vtype)
        Left _ -> do
            let isVec = case arrVal of VLogicVector _ -> True; _ -> False
            return (defaultBound isVec, isVec)
    where
        defaultBound isVec = case arrVal of
            VArray items -> if isVec then fromIntegral (length items - 1) else 0
            VLogicVector bs -> fromIntegral (BS.length bs - 1)
            VString _ -> 1
            _ -> 0

-- | Compute low index, high index, slice length, and direction inversion for array slicing.
calcSliceOffsets :: Bool -> Integer -> Integer -> Integer -> (Int, Int, Int, Bool)
calcSliceOffsets isArrayDownto b s e = (low, high, len, isReversed)
    where
        startOffset = if isArrayDownto then b - s else s - b
        endOffset = if isArrayDownto then b - e else e - b
        low = fromIntegral (min startOffset endOffset)
        high = fromIntegral (max startOffset endOffset)
        len = high - low + 1
        isReversed = startOffset > endOffset

-- | Bind subprogram actual parameters to formal parameter expressions statically.
bindSubprogActuals :: MonadElaborate m => String -> SubprogSpec -> [RAssocElem] -> m [RExpr]
bindSubprogActuals desc spec actuals = do
    let pFormals = case spec of
            ProcSpec _ _ ps -> ps
            FuncSpec _ _ _ ps _ _ -> ps
    formals <-
        concat
            <$> mapM
                ( \(L _ i) -> case i of
                    IObjDecl _ ids (IntfMode _ st) mDef -> do
                        vt <- elabSubtypeInd st
                        return $ map (\ident -> (T.toLower ident, vt, mDef)) ids
                    _ -> return []
                )
                pFormals
    mBound <- bindActualsR False formals actuals
    case mBound of
        Nothing -> throwError $ "Could not bind actuals for " ++ desc
        Just boundExprs -> return boundExprs

-- | Constrain an unconstrained array type based on resolved aggregate element associations.
constrainUnconstrainedArrayR :: ST.VType -> [RElementAssociation] -> ST.VType
constrainUnconstrainedArrayR (ST.VArray (u : rest) elemType name) elems
    | isUnconstrained u =
        go (findRange elems)
    where
        isUnconstrained ST.VIndexUnconstrained = True
        isUnconstrained (ST.VIndexUnconstrainedSubtype _) = True
        isUnconstrained _ = False

        go (Just vrng) = ST.VArray (ST.VIndexDiscrete vrng : rest) elemType name
        go Nothing =
            let isNamed (RElemAssoc (Just _) _) = True
                isNamed _ = False
                hasOthers = any (\case RElemAssoc (Just [ChoiceOthers]) _ -> True; _ -> False) elems
             in case elems of
                    (firstElem : _)
                        | not (isNamed firstElem) && not hasOthers ->
                            let len = length elems
                                idx =
                                    ST.VIndexDiscrete
                                        ( ST.VRangeTo
                                            (untypedRExpr (RLit (LInt 0 Nothing)))
                                            ( untypedRExpr
                                                (RLit (LInt (fromIntegral (len - 1)) Nothing))
                                            )
                                        )
                             in ST.VArray (idx : rest) elemType name
                    _ -> ST.VArray (u : rest) elemType name

        findRange [] = Nothing
        findRange (RElemAssoc (Just choices) _ : xs) =
            case listToMaybe [ST.astRangeToVRange r | ChoiceDiscrete (DiscreteRange r) <- choices] of
                Just vrng -> Just vrng
                Nothing -> findRange xs
        findRange (_ : xs) = findRange xs
constrainUnconstrainedArrayR vt _ = vt

-- | Infer an expected type for an operand of concatenation (@&@)
-- without imposing the enclosing expression's constrained bounds.
concatOperandExpectedType
    :: Maybe ST.VType -> Maybe ST.VType -> RExpr -> Maybe ST.VType
concatOperandExpectedType mOuter mPeer operand = case rExprDesc operand of
    RAggregate _ -> unconArr
    RLit (LString _) -> unconArr
    RLit (LChar _) -> elemTy
    RBinary Concat _ _ -> unconArr
    _ -> Nothing
    where
        toUncon (ST.VArray (_ : rest) el nm) =
            Just (ST.VArray (ST.VIndexUnconstrained : rest) el nm)
        toUncon _ = Nothing
        -- Ignore synthetic unnamed [0,1] fallback from untyped bit-string literals
        -- when an outer type (e.g. std_ulogic_vector) or peer logic type exists.
        toExplicitUncon (ST.VArray (_ : _) (ST.VEnum [ELChar '0', ELChar '1'] Nothing) Nothing) =
            Nothing
        toExplicitUncon vt = toUncon vt
        toElem (ST.VArray _ el _) = Just el
        toElem el@(ST.VEnum{}) = Just el
        toElem _ = Nothing
        unconArr = case mPeer >>= toExplicitUncon of
            Just a -> Just a
            Nothing -> case mOuter >>= toUncon of
                Just a -> Just a
                Nothing -> case mPeer of
                    Just el@(ST.VEnum{}) ->
                        Just (ST.VArray [ST.VIndexUnconstrained] el Nothing)
                    _ -> Nothing
        elemTy = case mPeer >>= toElem of
            Just el -> Just el
            Nothing -> mOuter >>= toElem

-- | Infer an array 'ST.VType' for an untyped discrete-range aggregate
-- when no outer expected type is available.
inferUntypedRangeArrayType :: [RElementAssociation] -> Maybe ST.VType
inferUntypedRangeArrayType elems
    | any hasOthers elems = Nothing
    | Just vrng <- findDiscreteRange elems
    , Just elemT <- inferElemType elems =
        Just (ST.VArray [ST.VIndexDiscrete vrng] elemT Nothing)
    | otherwise = Nothing
    where
        hasOthers (RElemAssoc (Just cs) _) = ChoiceOthers `elem` cs
        hasOthers _ = False
        findDiscreteRange [] = Nothing
        findDiscreteRange (RElemAssoc (Just cs) _ : xs) =
            case listToMaybe [ST.astRangeToVRange r | ChoiceDiscrete (DiscreteRange r) <- cs] of
                Just vrng -> Just vrng
                Nothing -> findDiscreteRange xs
        findDiscreteRange (_ : xs) = findDiscreteRange xs
        inferElemType [] = Nothing
        inferElemType (RElemAssoc _ e : _) = case rExprType e of
            ST.VUndefined -> case rExprDesc e of
                RLit (LChar c)
                    | c `elem` ("UX01ZWLH-" :: String) -> Just stdUlogicType
                _ -> Nothing
            t -> Just t
        stdUlogicType =
            ST.VEnum
                [ ELId "u"
                , ELId "x"
                , ELId "0"
                , ELId "1"
                , ELId "z"
                , ELId "w"
                , ELId "l"
                , ELId "h"
                , ELId "-"
                ]
                (Just "std_ulogic")

-- | Evaluate a resolved expression to a static boolean.
evalStaticRBoolImpl :: MonadElaborate m => RExpr -> m Bool
evalStaticRBoolImpl = evalStaticRExpr >=> go
    where
        go (VBool b) = return b
        go (VEnum 1) = return True
        go (VEnum 0) = return False
        go _ = throwError "Expression not a static boolean"

-- | Evaluate a resolved expression statically.
evalStaticRExprImpl :: MonadElaborate m => RExpr -> m Value
evalStaticRExprImpl = evalStaticRExpr'Impl Nothing

-- | Evaluate a resolved expression to a static integer.
evalStaticRIntImpl :: MonadElaborate m => RExpr -> m Integer
evalStaticRIntImpl = evalStaticRExpr >=> go
    where
        go (VInt i) = return (fromIntegral i)
        go (VReal r) = return (round r)
        go (VEnum i) = return (fromIntegral i)
        go (VTime t) = return (fromIntegral t)
        go (VBool b) = return (if b then 1 else 0)
        go (VString s) = case reads (T.unpack s) of
            [(i, "")] -> return i
            _ -> throwError "Expression not a static integer"
        go _ = throwError "Expression not a static integer"

-- | Assign a value to an array slice in the static environment.
assignStaticSlice :: MonadElaborate m => Name -> Range -> RExpr -> m ()
assignStaticSlice base rng valExpr = do
    let name = T.toLower $ nameToIdent base
    arrVal <- evalStaticRExpr (untypedRExpr (RName base))
    val <- evalStaticRExpr valExpr
    vrng <- elabRange rng
    let (isSliceDownto, e1, e2) = case vrng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
    sIdx <- evalStaticRInt e1
    eIdx <- evalStaticRInt e2
    (bVal, isArrayDownto) <- resolveStaticArrayBounds base arrVal
    let s = sIdx
        e = eIdx
        b = bVal
        isNullSlice = if isSliceDownto then s < e else s > e
    if isNullSlice
        then modify' $ \s' -> setEsStaticEnv (Map.insert name arrVal (esStaticEnv s')) s'
        else do
            let (low, _, len, isReversed) = calcSliceOffsets isArrayDownto b s e
            case (arrVal, val) of
                (VArray items, VArray srcSlice) ->
                    if len /= length srcSlice
                        then throwError "Static slice assignment size mismatch"
                        else do
                            let (before, rest) = splitAt low items
                                (_, after) = splitAt len rest
                                normSrc = if isReversed then reverse srcSlice else srcSlice
                                newArr = VArray (before ++ normSrc ++ after)
                            modify' $ \s' ->
                                setEsStaticEnv (Map.insert name newArr (esStaticEnv s')) s'
                (VLogicVector bs, VLogicVector srcSlice) ->
                    if len /= BS.length srcSlice
                        then throwError "Static slice assignment size mismatch"
                        else do
                            let (before, after) = BS.splitAt low bs
                                normSrc = if isReversed then BS.reverse srcSlice else srcSlice
                                newBs = BS.concat [before, normSrc, BS.drop len after]
                            modify' $ \s' ->
                                setEsStaticEnv
                                    (Map.insert name (VLogicVector newBs) (esStaticEnv s'))
                                    s'
                (VString text, VString srcStr) ->
                    if len /= T.length srcStr
                        then throwError "Static slice assignment size mismatch"
                        else do
                            let str = T.unpack text
                                (before, rest) = splitAt low str
                                (_, after) = splitAt len rest
                                normSrc =
                                    if isReversed
                                        then reverse (T.unpack srcStr)
                                        else T.unpack srcStr
                                newStr = before ++ normSrc ++ after
                            modify' $ \s' ->
                                setEsStaticEnv
                                    (Map.insert name (VString (T.pack newStr)) (esStaticEnv s'))
                                    s'
                _ -> throwError "Static assignment to non-array slice"

-- | Assign a value to an array index in the static environment.
assignStaticIndexed :: MonadElaborate m => Name -> [Expr] -> RExpr -> m ()
assignStaticIndexed base exprs valExpr = do
    let name = T.toLower $ nameToIdent base
    arrVal <- evalStaticRExpr (untypedRExpr (RName base))
    val <- evalStaticRExpr valExpr
    resType <- speculate (resolvePrefixType base)
    case arrVal of
        VArray items -> do
            idxVals <- mapM (mkRExpr >=> evalStaticRInt) exprs
            pos <- case resType of
                Right vtype -> do
                    actualBaseType <- derefTypeM vtype
                    case actualBaseType of
                        ST.VArray (ST.VIndexDiscrete rng : _) _ _ -> do
                            (start, end, isDownto) <- case rng of
                                ST.VRangeTo e1 e2 ->
                                    (\v1 v2 -> (v1, v2, False))
                                        <$> evalStaticRInt e1
                                        <*> evalStaticRInt e2
                                ST.VRangeDownto e1 e2 ->
                                    (\v1 v2 -> (v2, v1, True))
                                        <$> evalStaticRInt e1
                                        <*> evalStaticRInt e2
                            let i = case idxVals of { (x : _) -> x; [] -> 0 }
                            return $
                                if isDownto
                                    then fromIntegral (end - i)
                                    else fromIntegral (i - start)
                        _ -> do
                            let isVec = is1DVectorType vtype
                                i = case idxVals of { (x : _) -> x; [] -> 0 }
                            return $
                                if isVec
                                    then fromIntegral (length items - 1 - fromIntegral i)
                                    else fromIntegral i
                Left _ -> do
                    let i = case idxVals of { (x : _) -> x; [] -> 0 }
                    return (fromIntegral i)
            if pos < 0 || pos >= length items
                then throwError $ "Static index out of bounds: " ++ show pos
                else do
                    let (before, rest) = splitAt pos items
                        after = drop 1 rest
                        newArr = VArray (before ++ [val] ++ after)
                    modify' $ \s' -> setEsStaticEnv (Map.insert name newArr (esStaticEnv s')) s'
        _ -> throwError "Assignment to non-array value statically"

-- | Statically evaluate a resolved sequential statement.
evalStaticRSeqStmtImpl :: MonadElaborate m => Located RSeqStmt -> m ()
evalStaticRSeqStmtImpl (L _ (RSeqStmt stmt)) = do
    s <- get
    goControl (esStaticControl s)
    where
        execStmts [] = return ()
        execStmts (st : sts) = do
            evalStaticRSeqStmt st
            s' <- get
            case esStaticControl s' of
                Nothing -> execStmts sts
                _ -> return ()

        checkControl mLabel afterIter breakLoop = do
            s' <- get
            go (esStaticControl s')
            where
                go Nothing = afterIter
                go (Just (SReturn _)) = breakLoop
                go (Just (SNext lbl))
                    | lbl == mLabel = do
                        modify' $ \st -> setEsStaticControl Nothing st
                        afterIter
                    | otherwise = breakLoop
                go (Just (SExit lbl))
                    | lbl == mLabel = do
                        modify' $ \st -> setEsStaticControl Nothing st
                        breakLoop
                    | otherwise = breakLoop

        goControl (Just _) = return ()
        goControl Nothing = goStmt stmt

        -- Strip source-location annotations (NAnnotated) from the assignment
        -- target so that the dispatch below matches.  Without this, a simple
        -- variable assignment like `res_v := 0` fails to match because the name
        -- is wrapped in `NAnnotated _ (NSimple "res_v")`.
        goStmt (RVarAssign lab (RExpr ty bind (RName (NAnnotated _ n))) valExpr) =
            goStmt (RVarAssign lab (RExpr ty bind (RName (stripNameAnnot n))) valExpr)
        goStmt (RVarAssign _ (RExpr _ _ (RName (NSimple name))) valExpr) = do
            val <- evalStaticRExpr valExpr
            sCurr <- get
            let newStatic = Map.insert (T.toLower name) val (esStaticEnv sCurr)
            put (setEsStaticEnv newStatic sCurr)
        goStmt (RVarAssign _ (RExpr _ _ (RName (NSelected base field))) valExpr) = do
            let name = T.toLower $ nameToIdent base
            recVal <- evalStaticRExpr (untypedRExpr (RName base))
            val <- evalStaticRExpr valExpr
            case recVal of
                VMirrorVal fields -> do
                    let newRec = VMirrorVal (Map.insert (T.toLower field) val fields)
                    modify' $ \s' -> (setEsStaticEnv (Map.insert name newRec (esStaticEnv s')) s')
                VRecordVal fields -> do
                    prefixType <- resolvePrefixType base >>= derefTypeM
                    case prefixType of
                        ST.VRecord recFields _ -> case recordFieldIndex recFields field of
                            Just fOrd -> do
                                let newRec = VRecordVal (IM.insert fOrd val fields)
                                modify' $ \s' ->
                                    (setEsStaticEnv (Map.insert name newRec (esStaticEnv s')) s')
                            Nothing ->
                                throwError $ "Field " ++ T.unpack field ++ " not found in record"
                        _ -> throwError "Assignment to non-record value statically"
                _ -> throwError "Assignment to non-record value statically"
        goStmt (RVarAssign _ (RExpr _ _ (RName (NSlice base rng))) valExpr) =
            assignStaticSlice base rng valExpr
        goStmt (RVarAssign _ (RExpr _ _ (RName (NIndexed base exprs))) valExpr) =
            assignStaticIndexed base exprs valExpr
        goStmt (RLoopStmt mLabel mScheme loopStmts) = do
            case mScheme of
                Just (ForLoop loopVar discreteRng) -> do
                    vrng <- elabDiscreteRangeImpl discreteRng
                    (isDownto, e1, e2) <- case vrng of
                        ST.VRangeTo a b -> return (False, a, b)
                        ST.VRangeDownto a b -> return (True, a, b)
                    startVal <- evalStaticRInt e1
                    endVal <- evalStaticRInt e2
                    let rangeList =
                            if isDownto
                                then [startVal, startVal - 1 .. endVal]
                                else [startVal .. endVal]
                    let loopIter [] = return ()
                        loopIter (idx : rest) = do
                            s' <- get
                            let oldEnv = esStaticEnv s'
                            put
                                ( setEsStaticEnv
                                    ( Map.insert
                                        (T.toLower loopVar)
                                        (VInt (fromIntegral idx))
                                        oldEnv
                                    )
                                    s'
                                )
                            execStmts loopStmts
                            s'' <- get
                            put
                                ( setEsStaticEnv
                                    ( Map.insert
                                        (T.toLower loopVar)
                                        (Map.findWithDefault (VInt 0) (T.toLower loopVar) oldEnv)
                                        (esStaticEnv s'')
                                    )
                                    s''
                                )
                            checkControl mLabel (loopIter rest) (return ())
                    loopIter rangeList
                Just (WhileLoop cond) -> do
                    let loopIter = do
                            condVal <- mkRExpr cond >>= evalStaticRBool
                            if condVal
                                then do
                                    execStmts loopStmts
                                    checkControl mLabel loopIter (return ())
                                else return ()
                    loopIter
                Nothing -> do
                    let loopIter = do
                            execStmts loopStmts
                            checkControl mLabel loopIter (return ())
                    loopIter
        goStmt (RNextStmt _ mTarget mCond) = do
            doJump <- case mCond of
                Just c -> evalStaticRBool c
                Nothing -> return True
            if doJump
                then modify' $ \s' -> (setEsStaticControl (Just (SNext mTarget)) s')
                else return ()
        goStmt (RExitStmt _ mTarget mCond) = do
            doJump <- case mCond of
                Just c -> evalStaticRBool c
                Nothing -> return True
            if doJump
                then modify' $ \s' -> (setEsStaticControl (Just (SExit mTarget)) s')
                else return ()
        goStmt (RReturnStmt _ mExpr) = do
            mRt <- gets esReturnType
            val <- case mExpr of
                Just e -> evalStaticRExpr' mRt e
                Nothing -> return (VInt 0)
            modify' $ \s' -> (setEsStaticControl (Just (SReturn val)) s')
        goStmt (RIfStmt _ _ cond thenStmts elsifs mElse) = do
            condVal <- evalStaticRBool cond
            if condVal
                then execStmts thenStmts
                else do
                    let evalElsifs [] = case mElse of
                            Just e -> execStmts e
                            Nothing -> return ()
                        evalElsifs ((c, sts) : rest) = do
                            cv <- evalStaticRBool c
                            if cv then execStmts sts else evalElsifs rest
                    evalElsifs elsifs
        goStmt (RCaseStmt _ _ expr alts) = do
            val <- evalStaticRExpr expr
            let mSwitchTy = case rExprType expr of
                    ST.VUndefined -> Nothing
                    t -> Just t
            withExpectedType mSwitchTy (evalStaticCaseAltsR val alts)
        goStmt (RNullStmt _) = return ()
        goStmt (RAssertStmt _ cond report severity) = do
            condVal <- evalStaticRBool cond
            unless condVal $ do
                msg <- maybe (pure "Assertion violation") extractRString report
                sev <- maybe (pure 2) (pure . extractRSeverity) severity
                emit (IR.Report (Left (T.pack msg)) sev)
        goStmt (RReportStmt _ report severity) = do
            msg <- extractRString report
            sev <- maybe (pure 0) (pure . extractRSeverity) severity
            emit (IR.Report (Left (T.pack msg)) sev)
        goStmt (RSeqBlockStmt _ decls stmts) = do
            resMap <- gets esResolutionsMap
            mapM_ (\(L l d) -> elabRDecl (L l (declToRDecl resMap d))) decls
            execStmts stmts
        goStmt (RToolDirectiveSeq dir mText) = processToolDirective dir mText
        goStmt _ =
            throwError $ "Unsupported sequential statement for static evaluation: " ++ show stmt

-- | Helper to extract a String from a resolved expression statically.
extractRString :: MonadElaborate m => RExpr -> m String
extractRString (RExpr _ _ (RLit (LString s))) = return (T.unpack s)
extractRString rexpr = do
    val <- evalStaticRExpr rexpr
    case val of
        VString s -> return (T.unpack s)
        VArray vals -> do
            let toChar (VEnum i) = Just (toEnum i :: Char)
                toChar (VInt i) = Just (toEnum (fromIntegral i) :: Char)
                toChar _ = Nothing
            case mapM toChar vals of
                Just str -> return str
                Nothing -> return (show val)
        _ -> return (show val)

-- | Helper to extract an integer severity from a resolved expression statically.
extractRSeverity :: RExpr -> Int
extractRSeverity (RExpr _ _ (RLit (LInt n _))) = fromIntegral n
extractRSeverity (RExpr _ _ (RName (NSimple name))) = case T.toLower name of
    "note" -> 0
    "warning" -> 1
    "error" -> 2
    "failure" -> 3
    _ -> 2
extractRSeverity _ = 2

-- | Evaluate a subprogram statically, computing its return value.
evalStaticSubprog :: MonadElaborate m => Name -> [RAssocElem] -> m Value
evalStaticSubprog name actuals
    | null actuals
    , T.toLower (nameToIdent (stripNameAnnotRec name)) == "resolution_limit" =
        return (VTime 1)
    | otherwise = do
    resolvedDef <- resolveSubprog name actuals (Just Nothing)
    case rsdForeign resolvedDef of
        Just _ -> throwError $ "Cannot statically evaluate foreign subprogram: " ++ show name
        Nothing -> pure ()
    let spec = rsdSpec resolvedDef
        rdecls = rsdRDecls resolvedDef
        rstmts = rsdRStmts resolvedDef
        designatorName = case spec of
            ProcSpec des _ _ -> des
            FuncSpec _ des _ _ _ _ -> des
    case getMathRealName designatorName of
        Just fn | specReturnsReal spec -> evalMathReal fn spec
        _ -> evalCustomSubprog spec rdecls rstmts
    where
        evalMathReal fn spec = do
            boundExprs <- bindSubprogActuals ("math_real function " ++ T.unpack fn) spec actuals
            vals <- mapM evalStaticRExpr boundExprs
            args <- mapM getDouble vals
            case (fn, args) of
                ("sin", [x]) -> return (VReal (sin x))
                ("cos", [x]) -> return (VReal (cos x))
                ("tan", [x]) -> return (VReal (tan x))
                ("asin", [x]) -> return (VReal (asin x))
                ("acos", [x]) -> return (VReal (acos x))
                ("atan", [x]) -> return (VReal (atan x))
                ("atan2", [y, x]) -> return (VReal (atan2 y x))
                ("sinh", [x]) -> return (VReal (sinh x))
                ("cosh", [x]) -> return (VReal (cosh x))
                ("tanh", [x]) -> return (VReal (tanh x))
                ("asinh", [x]) -> return (VReal (asinh x))
                ("acosh", [x]) -> return (VReal (acosh x))
                ("atanh", [x]) -> return (VReal (atanh x))
                ("exp", [x]) -> return (VReal (exp x))
                ("log", [x]) -> return (VReal (log x))
                ("log10", [x]) -> return (VReal (log x / log 10.0))
                ("log2", [x]) -> return (VReal (log x / log 2.0))
                ("sqrt", [x]) -> return (VReal (sqrt x))
                ("cbrt", [x]) -> return (VReal (x ** (1.0 / 3.0)))
                ("ceil", [x]) -> return (VReal (fromIntegral (ceiling x :: Integer)))
                ("floor", [x]) -> return (VReal (fromIntegral (floor x :: Integer)))
                ("round", [x]) -> return (VReal (fromIntegral (round x :: Integer)))
                ("trunc", [x]) -> return (VReal (fromIntegral (truncate x :: Integer)))
                ("sign", [x]) ->
                    return (VReal (if x > 0.0 then 1.0 else if x < 0.0 then -1.0 else 0.0))
                ("real_max", [x, y]) -> return (VReal (max x y))
                ("real_min", [x, y]) -> return (VReal (min x y))
                _ -> err fn args

        err fn args =
            throwError $
                "Invalid arguments for math_real function " ++ T.unpack fn ++ ": " ++ show args

        evalCustomSubprog spec rdecls rstmts
            | actualName == "to_string" = evalToString spec
            | actualName `elem` ["minimum", "maximum"] = evalMinMax spec actualName
            | otherwise = evalStandardSubprog spec rdecls rstmts
            where
                actualName = case spec of
                    ProcSpec (DId ident) _ _ -> T.toLower ident
                    ProcSpec (DString t) _ _ -> T.toLower t
                    FuncSpec _ (DId ident) _ _ _ _ -> T.toLower ident
                    FuncSpec _ (DString t) _ _ _ _ -> T.toLower t

        evalToString spec = do
            boundExprs <- bindSubprogActuals "static to_string" spec actuals
            vals <- mapM evalStaticRExpr boundExprs
            case vals of
                (v : _) -> case v of
                    VInt i -> return $ VArray (map (VEnum . fromEnum) (show i))
                    VReal r -> return $ VArray (map (VEnum . fromEnum) (show r))
                    VBool b ->
                        return $ VArray (map (VEnum . fromEnum) (if b then "true" else "false"))
                    VEnum idx ->
                        return $
                            VArray (map (VEnum . fromEnum) (if idx == 0 then "false" else "true"))
                    VString s -> return $ VArray (map (VEnum . fromEnum) (T.unpack s))
                    VArray items -> do
                        let itemToChar (VEnum i) = Just (toEnum i :: Char)
                            itemToChar (VInt i) = Just (toEnum (fromIntegral i) :: Char)
                            itemToChar _ = Nothing
                        case mapM itemToChar items of
                            Just (chars :: String) -> return $ VArray (map (VEnum . fromEnum) chars)
                            Nothing ->
                                throwError
                                    "Cannot evaluate to_string statically for this non-string array"
                    _ -> throwError "Cannot evaluate to_string statically for this type"
                [] -> throwError "Cannot evaluate to_string statically with no arguments"

        evalMinMax spec actualName = do
            boundExprs <- bindSubprogActuals "static min/max" spec actuals
            vals <- mapM evalStaticRExpr boundExprs
            case vals of
                [v1, v2] -> do
                    let isMin = actualName == "minimum"
                    case (v1, v2) of
                        (VInt a, VInt b) -> return $ VInt (if isMin then min a b else max a b)
                        (VReal a, VReal b) -> return $ VReal (if isMin then min a b else max a b)
                        _ -> throwError "Cannot evaluate minimum/maximum statically for this type"
                _ -> throwError "Expected 2 arguments for minimum/maximum statically"

        evalStandardSubprog spec rdecls rstmts = do
            s <- get
            let oldStatic = esStaticEnv s
                oldObjTypes = neObjTypes (nameEnv s)
                oldReturn = esStaticControl s
                oldReturnType = esReturnType s
                oldTypeEnv = esTypeEnv s
                pFormals = case spec of
                    ProcSpec _ _ ps -> ps
                    FuncSpec _ _ _ ps _ _ -> ps
                actualNameIdent = nameToIdent name

            mRetType <- case spec of
                FuncSpec _ _ _ _ _ rt -> Just <$> elabSubtypeInd rt
                _ -> return Nothing

            case spec of
                FuncSpec _ _ _ _ (Just rvName) rt -> do
                    vt <- elabSubtypeInd rt
                    let resolvedRvType = fromMaybe vt (esExpectedType s)
                    modify' $ \s' ->
                        setEsTypeEnv
                            (Map.insert (T.toLower rvName) resolvedRvType (esTypeEnv s'))
                            s'
                _ -> return ()

            -- Clear return value and set return type
            modify' $ \s' ->
                overCacheState (\cs -> cs{csStaticControl = Nothing, csReturnType = mRetType}) s'

            -- Map parameters to static env
            applyGenericMapR pFormals actuals

            -- Execute declarations and body statically
            mapM_ evalStaticRDecl rdecls
            mapM_ evalStaticRSeqStmt rstmts

            s' <- get
            let restore =
                    put
                        ( overCacheState
                            (\cs -> cs{csStaticControl = oldReturn, csReturnType = oldReturnType})
                            ( overNameEnv
                                ( \ne ->
                                    ne
                                        { neStaticEnv = oldStatic
                                        , neObjTypes = oldObjTypes
                                        , neTypeEnv = oldTypeEnv
                                        }
                                )
                                s'
                            )
                        )
            res <- case esStaticControl s' of
                Just (SReturn v) -> return v
                _ -> do
                    restore
                    throwError $
                        "Static function did not return a value: " ++ T.unpack actualNameIdent
            restore
            return res

-- | Extract a Double from a Value.
getDouble :: MonadElaborate m => Value -> m Double
getDouble (VReal d) = return d
getDouble (VInt i) = return (fromIntegral i)
getDouble _ = throwError "Expected real value"

-- | Identify math_real function names from a designator.
getMathRealName :: Designator -> Maybe Text
getMathRealName des
    | name `elem` mathNames = Just name
    | otherwise = Nothing
    where
        name = getLowerName des
        getLowerName (DId ident) = T.toLower ident
        getLowerName (DString t) = T.toLower t
        mathNames =
            [ "sin"
            , "cos"
            , "tan"
            , "asin"
            , "acos"
            , "atan"
            , "atan2"
            , "sinh"
            , "cosh"
            , "tanh"
            , "asinh"
            , "acosh"
            , "atanh"
            , "exp"
            , "log"
            , "log10"
            , "log2"
            , "sqrt"
            , "cbrt"
            , "ceil"
            , "floor"
            , "round"
            , "trunc"
            , "sign"
            , "real_max"
            , "real_min"
            ]

-- | Check whether an identifier is a builtin type or present in the elaboration type environment.
isBuiltinOrType :: Text -> ElabState -> Bool
isBuiltinOrType name s =
    let lowerName = T.toLower name
        builtins =
            [ "integer"
            , "natural"
            , "positive"
            , "time"
            , "real"
            , "boolean"
            , "character"
            , "string"
            , "text"
            , "line"
            , "bit"
            , "std_logic"
            , "std_ulogic"
            , "std_logic_vector"
            , "std_ulogic_vector"
            , "bit_vector"
            , "integer_vector"
            ]
     in lowerName `elem` builtins || Map.member lowerName (esTypeEnv s)

-- | Check if a given name refers to a type name.
isTypeName :: MonadElaborate m => Name -> m Bool
isTypeName name = do
    s <- get
    check (stripNameAnnotRec name) s
    where
        check (NSimple i) s = return (isBuiltinOrType i s)
        check (NSelected _ i) s = return (isBuiltinOrType i s)
        check _ _ = return False

-- | Statically evaluate a literal value.
evalStaticLit :: MonadElaborate m => Maybe ST.VType -> Literal -> m Value
evalStaticLit _ (LInt v _) = return (VInt (fromIntegral v))
evalStaticLit _ (LFloat v _) = return (VReal v)
evalStaticLit _ (LPhysical v unitName) = do
    let unit = T.toLower (nameToIdent unitName)
        scale = case unit of
            "fs" -> 1.0
            "ps" -> 1000.0
            "ns" -> 1000000.0
            "us" -> 1000000000.0
            "ms" -> 1000000000000.0
            "sec" -> 1000000000000000.0
            "min" -> 60000000000000000.0
            "hr" -> 3600000000000000000.0
            _ -> 1.0
    return (VTime (round (v * scale)))
evalStaticLit _ LNull = return (VHeapRef 0)
evalStaticLit mType (LChar c) = do
    let defaultMapping :: Char -> Int
        defaultMapping 'U' = 0
        defaultMapping 'X' = 1
        defaultMapping '0' = 2
        defaultMapping '1' = 3
        defaultMapping 'Z' = 4
        defaultMapping 'W' = 5
        defaultMapping 'L' = 6
        defaultMapping 'H' = 7
        defaultMapping '-' = 8
        defaultMapping ch = if ch == '1' then 1 else 0
    case mType of
        Just (ST.VEnum lits _) ->
            case findIndex (== ELChar c) lits of
                Just i -> return (VEnum i)
                Nothing -> return $ VEnum (defaultMapping c)
        _ -> return $ VEnum (defaultMapping c)
evalStaticLit mType (LString s) = do
    let str = T.unpack s
        isLogicChar c = c `elem` ("UX01ZWLH-" :: String)
        allLogic =
            not (null str)
                && (all (\c -> c == '0' || c == '1') str || (length str > 1 && all isLogicChar str))
        logicMapping :: Char -> Int
        logicMapping 'U' = 0
        logicMapping 'u' = 0
        logicMapping 'X' = 1
        logicMapping 'x' = 1
        logicMapping '0' = 2
        logicMapping '1' = 3
        logicMapping 'Z' = 4
        logicMapping 'z' = 4
        logicMapping 'W' = 5
        logicMapping 'w' = 5
        logicMapping 'L' = 6
        logicMapping 'l' = 6
        logicMapping 'H' = 7
        logicMapping 'h' = 7
        logicMapping '-' = 8
        logicMapping _ = 0
    case mType of
        Just arrType
            | is1DBitVectorType arrType ->
                return (VBitVector (BS.pack (map (\c -> if c == '1' then 1 else 0) str)))
        Just (ST.VArray _ (ST.VEnum _ (Just r)) _)
            | r `elem` ["std_logic", "std_ulogic"] ->
                return (VLogicVector (BS.pack (map (fromIntegral . logicMapping) str)))
        Just (ST.VArray _ elemType _) -> do
            vals <- mapM (\c -> evalStaticLit (Just elemType) (LChar c)) str
            case elemType of
                ST.VEnum _ (Just r)
                    | r `elem` ["std_logic", "std_ulogic"] ->
                        return (toLogicVector vals)
                ST.VEnum _ (Just "bit") ->
                    return (toBitVector vals)
                ST.VEnum [ELChar '0', ELChar '1'] _ ->
                    return (toBitVector vals)
                _ -> return (VArray vals)
        Nothing
            | allLogic ->
                return (VLogicVector (BS.pack (map (fromIntegral . logicMapping) str)))
        _ -> return (VArray (map (\c -> VEnum (fromEnum c)) str))
evalStaticLit mType (LBitString sz mSign s) = do
    let expanded = expandBitString sz mSign s
        defaultMapping :: Char -> Int
        defaultMapping 'U' = 0
        defaultMapping 'X' = 1
        defaultMapping '0' = 2
        defaultMapping '1' = 3
        defaultMapping 'Z' = 4
        defaultMapping 'W' = 5
        defaultMapping 'L' = 6
        defaultMapping 'H' = 7
        defaultMapping '-' = 8
        defaultMapping ch = if ch == '1' then 3 else 2
        bitMapping :: Char -> Int
        bitMapping '1' = 1
        bitMapping _ = 0
        vals = map (\c -> VEnum (defaultMapping c)) expanded
    case mType of
        Just (ST.VArray [ST.VIndexDiscrete _] (ST.VEnum _ (Just "bit")) _) ->
            return (VBitVector (BS.pack (map (fromIntegral . bitMapping) expanded)))
        Just (ST.VArray [ST.VIndexDiscrete _] (ST.VEnum [ELChar '0', ELChar '1'] _) _) ->
            return (VBitVector (BS.pack (map (fromIntegral . bitMapping) expanded)))
        Just (ST.VArray [ST.VIndexDiscrete _] (ST.VEnum _ _) _) ->
            return (VLogicVector (BS.pack (map (fromIntegral . defaultMapping) expanded)))
        Just (ST.VArray [ST.VIndexDiscrete _] _ _) ->
            return (VArray vals)
        _ ->
            return (VLogicVector (BS.pack (map (fromIntegral . defaultMapping) expanded)))

-- | Statically evaluate an indexed name expression.
evalStaticIndexed :: MonadElaborate m => Name -> [Expr] -> m Value
evalStaticIndexed base exprs = do
    isTypeNameVal <- isTypeName base
    if isTypeNameVal
        then case exprs of
            [expr] -> do
                targetType <- resolveElabType base
                val <- mkRExpr expr >>= evalStaticRExpr' (Just targetType)
                return $ case (val, targetType) of
                    (VInt i, ST.VInteger _ _) -> VInt i
                    (VReal r, ST.VInteger _ _) -> VInt (round r)
                    (VInt i, ST.VReal _ _) -> VReal (fromIntegral i)
                    (VBool b, _) -> VBool b
                    (VEnum i, ST.VEnum [ELId "false", ELId "true"] _) -> VBool (i /= 0)
                    (v, _) -> v
            _ -> throwError "Static type conversion must have exactly one argument"
        else do
            s <- get
            let name = T.toLower $ nameToIdent base
                actualName = Map.findWithDefault name name (esSubprogEnv s)
            case Map.lookup (T.toLower actualName) (esSubprogDefs s) of
                Just _ ->
                    mapM (fmap (RAssocElem Nothing) . mkRExpr) exprs >>= evalStaticSubprog base
                Nothing -> do
                    arrVal <- evalStaticName base
                    vtype <- resolvePrefixType base
                    actualBaseType <- derefTypeM vtype
                    case (arrVal, actualBaseType) of
                        (VArray items, ST.VArray (ST.VIndexDiscrete rng : _) _ _) -> do
                            pos <- computeDiscretePos rng
                            lookupItem pos items
                        (VLogicVector bs, ST.VArray (ST.VIndexDiscrete rng : _) _ _) -> do
                            pos <- computeDiscretePos rng
                            lookupLogicByte pos bs
                        (VString text, ST.VString (Just rng) _) -> do
                            pos <- computeDiscretePos rng
                            lookupChar pos (T.unpack text)
                        (VArray items, _) -> do
                            pos <- computeFallbackPos (is1DVectorType vtype) (length items)
                            lookupItem pos items
                        (VLogicVector bs, _) -> do
                            pos <- computeFallbackPos True (BS.length bs)
                            lookupLogicByte pos bs
                        (VString text, _) -> do
                            idxVals <- mapM (mkRExpr >=> evalStaticRInt) exprs
                            let i = case idxVals of { (x : _) -> x; [] -> 1 }
                                pos = fromIntegral (i - 1)
                            lookupChar pos (T.unpack text)
                        _ ->
                            throwError $
                                "Cannot statically index non-array value or unknown range: "
                                    ++ show arrVal
    where
        computeFallbackPos isVec len = do
            idxVals <- mapM (mkRExpr >=> evalStaticRExpr) exprs
            case idxVals of
                (VEnum i : _) -> return i
                (VInt i : _) ->
                    return $ if isVec then len - 1 - fromIntegral i else fromIntegral i
                _ -> do
                    i <- case exprs of
                        (e : _) -> mkRExpr e >>= evalStaticRInt
                        [] -> return 0
                    return $ if isVec then len - 1 - fromIntegral i else fromIntegral i
        computeDiscretePos rng = do
            idxVals <- mapM (mkRExpr >=> evalStaticRInt) exprs
            (start, end, isDownto) <- case rng of
                ST.VRangeTo e1 e2 ->
                    (\v1 v2 -> (v1, v2, False)) <$> evalStaticRInt e1 <*> evalStaticRInt e2
                ST.VRangeDownto e1 e2 ->
                    (\v1 v2 -> (v2, v1, True)) <$> evalStaticRInt e1 <*> evalStaticRInt e2
            let i = case idxVals of { (x : _) -> x; [] -> 0 }
            return $ if isDownto then fromIntegral (end - i) else fromIntegral (i - start)

        lookupItem pos items = case lookupAt pos items of
            Just item -> return item
            Nothing -> throwError $ "Static index out of bounds: " ++ show pos

        lookupLogicByte pos bs
            | pos >= 0 && pos < BS.length bs = return (VEnum (fromIntegral (BS.index bs pos)))
            | otherwise = throwError $ "Static index out of bounds: " ++ show pos

        lookupChar pos str = case lookupAt pos str of
            Just ch -> return (VEnum (fromEnum ch))
            Nothing -> throwError $ "Static index out of bounds: " ++ show pos

-- | Statically evaluate a slice name expression.
evalStaticSlice :: MonadElaborate m => Name -> Range -> m Value
evalStaticSlice base rng = do
    s <- get
    let name = T.toLower $ nameToIdent base
        actualName = Map.findWithDefault name name (esSubprogEnv s)
    case Map.lookup (T.toLower actualName) (esSubprogDefs s) of
        Just _ -> case rng of
            RangeAttr (NSimple "") -> evalStaticSubprog base []
            _ -> throwError $ "Cannot evaluate slice as function call with range: " ++ show rng
        Nothing -> do
            arrVal <- evalStaticName base
            vrng <- elabRange rng
            let (isSliceDownto, e1, e2) = case vrng of
                    ST.VRangeTo a b -> (False, a, b)
                    ST.VRangeDownto a b -> (True, a, b)
            startIdx <- evalStaticRInt e1
            endIdx <- evalStaticRInt e2
            (bVal, isArrayDownto) <- resolveStaticArrayBounds base arrVal
            let sIdx = startIdx
                eIdx = endIdx
                b = bVal
                isNullSlice = if isSliceDownto then sIdx < eIdx else sIdx > eIdx
            if isNullSlice
                then case arrVal of
                    VArray _ -> return (VArray [])
                    VLogicVector _ -> return (VLogicVector BS.empty)
                    VString _ -> return (VString T.empty)
                    _ -> return (VArray [])
                else do
                    let (low, _, len, isReversed) = calcSliceOffsets isArrayDownto b sIdx eIdx
                    case arrVal of
                        VArray items -> do
                            let slice = take len (drop low items)
                                finalSlice = if isReversed then reverse slice else slice
                            return $ VArray finalSlice
                        VLogicVector bs -> do
                            let slice = BS.take len (BS.drop low bs)
                                finalSlice = if isReversed then BS.reverse slice else slice
                            return $ VLogicVector finalSlice
                        VString text -> do
                            let str = T.unpack text
                                slice = take len (drop low str)
                                finalSlice = if isReversed then reverse slice else slice
                            return $ VString (T.pack finalSlice)
                        _ -> throwError $ "Cannot statically slice non-array value: " ++ show arrVal

-- | Statically evaluate an attribute reference name expression.
evalStaticAttr :: MonadElaborate m => Name -> Text -> Maybe Expr -> m Value
evalStaticAttr prefix attr mExpr = do
    let lowerAttr = T.toLower attr
    vtype' <- resolvePrefixType prefix
    vtype <- derefTypeM vtype'
    let lookupConstr n constrs = case lookupAt n constrs of
            Just (ST.VIndexDiscrete rng) -> return rng
            Just ST.VIndexUnconstrained ->
                throwError $
                    "Attribute '"
                        ++ T.unpack lowerAttr
                        ++ " on unconstrained array ("
                        ++ show prefix
                        ++ "): dynamic range resolution required"
            Just (ST.VIndexUnconstrainedSubtype _) ->
                throwError $
                    "Attribute '"
                        ++ T.unpack lowerAttr
                        ++ " on unconstrained array ("
                        ++ show prefix
                        ++ "): dynamic range resolution required"
            Nothing -> throwError $ "Array dimension out of bounds: " ++ show (n + 1)

        getRng mIdx = do
            n <- case mIdx of
                Nothing -> return 0
                Just e -> (\val -> fromIntegral val - 1) <$> (mkRExpr e >>= evalStaticRInt)
            case vtype of
                ST.VArray [ST.VIndexUnconstrained] _ _ | n == 0 -> do
                    mVal <- speculate (evalStaticName prefix)
                    case mVal of
                        Right (VString text) ->
                            return $
                                ST.VRangeTo
                                    (untypedRExpr (RLit (LInt 1 Nothing)))
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (T.length text)) Nothing))
                                    )
                        Right (VArray items) ->
                            return $
                                ST.VRangeTo
                                    (untypedRExpr (RLit (LInt 1 Nothing)))
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (length items)) Nothing))
                                    )
                        Right (VBitVector bits) ->
                            return $
                                ST.VRangeDownto
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (BS.length bits - 1)) Nothing))
                                    )
                                    (untypedRExpr (RLit (LInt 0 Nothing)))
                        Right (VLogicVector ls) ->
                            return $
                                ST.VRangeDownto
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (BS.length ls - 1)) Nothing))
                                    )
                                    (untypedRExpr (RLit (LInt 0 Nothing)))
                        _ -> lookupConstr n [ST.VIndexUnconstrained]
                ST.VArray constrs _ _ -> lookupConstr n constrs
                ST.VInteger (Just rng) _ | n == 0 -> return rng
                ST.VInteger Nothing _
                    | n == 0 ->
                        return $
                            ST.VRangeTo
                                (untypedRExpr (RLit (LInt (-2147483648) Nothing)))
                                (untypedRExpr (RLit (LInt 2147483647 Nothing)))
                ST.VReal (Just rng) _ | n == 0 -> return rng
                ST.VPhysical (Just rng) _ _ _ | n == 0 -> return rng
                ST.VEnum lits _
                    | n == 0 ->
                        return $
                            ST.VRangeTo
                                (untypedRExpr (RLit (LInt 0 Nothing)))
                                ( untypedRExpr
                                    (RLit (LInt (fromIntegral $ length lits - 1) Nothing))
                                )
                ST.VString (Just rng) _ | n == 0 -> return rng
                ST.VString Nothing _ | n == 0 -> do
                    val <- evalStaticName prefix
                    case val of
                        VString text ->
                            return $
                                ST.VRangeTo
                                    (untypedRExpr (RLit (LInt 1 Nothing)))
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (T.length text)) Nothing))
                                    )
                        VArray items ->
                            return $
                                ST.VRangeTo
                                    (untypedRExpr (RLit (LInt 1 Nothing)))
                                    ( untypedRExpr
                                        (RLit (LInt (fromIntegral (length items)) Nothing))
                                    )
                        _ ->
                            throwError $
                                "Could not statically evaluate string value for attribute '"
                                    ++ T.unpack lowerAttr
                                    ++ "'"
                ST.VAccess t _ -> do
                    let go (ST.VArray constrs _ _) = lookupConstr n constrs
                        go (ST.VAccess inner _) = derefTypeM inner >>= go
                        go _ =
                            throwError $
                                "Attribute '"
                                    ++ T.unpack lowerAttr
                                    ++ " requires array or discrete type"
                    derefTypeM t >>= go
                _ ->
                    throwError $
                        "Attribute '" ++ T.unpack lowerAttr ++ " requires array or discrete type"

    case lowerAttr of
        "length" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo e1 e2 -> do
                    v1 <- evalStaticRInt e1
                    v2 <- evalStaticRInt e2
                    let len = if v1 > v2 then 0 else abs (v2 - v1) + 1
                    return $ VInt (fromIntegral len)
                ST.VRangeDownto e1 e2 -> do
                    v1 <- evalStaticRInt e1
                    v2 <- evalStaticRInt e2
                    let len = if v1 < v2 then 0 else abs (v1 - v2) + 1
                    return $ VInt (fromIntegral len)
        "low" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo e1 _ -> evalStaticRExpr' Nothing e1
                ST.VRangeDownto _ e2 -> evalStaticRExpr' Nothing e2
        "high" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo _ e2 -> evalStaticRExpr' Nothing e2
                ST.VRangeDownto e1 _ -> evalStaticRExpr' Nothing e1
        "left" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo e1 _ -> evalStaticRExpr' Nothing e1
                ST.VRangeDownto e1 _ -> evalStaticRExpr' Nothing e1
        "right" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo _ e2 -> evalStaticRExpr' Nothing e2
                ST.VRangeDownto _ e2 -> evalStaticRExpr' Nothing e2
        "ascending" -> do
            rng <- getRng mExpr
            case rng of
                ST.VRangeTo _ _ -> return $ VBool True
                ST.VRangeDownto _ _ -> return $ VBool False
        "value" -> case mExpr of
            Just _ -> throwError "Static evaluate of standard 'value(string) is not supported yet"
            Nothing -> do
                let isRangeAttr = case prefix of
                        NAnnotated _ (NAttr _ attrName _) ->
                            T.toLower attrName `elem` ["range", "reverse_range"]
                        NAttr _ attrName _ -> T.toLower attrName `elem` ["range", "reverse_range"]
                        _ -> False
                rng <-
                    if isRangeAttr
                        then elabRange (RangeAttr prefix)
                        else elabRange (RangeAttr (NAttr prefix "range" Nothing))
                let (eL, eR, dirIdxVal) = case rng of
                        ST.VRangeTo l r -> (l, r, 0 :: Int)
                        ST.VRangeDownto l r -> (l, r, 1 :: Int)
                valL <- evalStaticRExpr' Nothing eL
                valR <- evalStaticRExpr' Nothing eR
                return
                    $ VRecordVal
                    $ IM.fromList
                        [ (0, VEnum dirIdxVal)
                        , (1, valL)
                        , (2, valR)
                        ]
        "pos" -> case mExpr of
            Just e -> do
                vtypeVal <- resolvePrefixType prefix
                v <- mkRExpr e >>= evalStaticRExpr' (Just vtypeVal)
                case v of
                    VEnum i -> return (VInt i)
                    VInt i -> return (VInt i)
                    _ -> throwError "Static evaluate: Attribute 'pos requires discrete value"
            Nothing -> throwError "Static evaluate: Attribute 'pos requires an expression"
        "val" -> case mExpr of
            Just e -> do
                i <-
                    withExpectedType
                        (Just (ST.VInteger Nothing Nothing))
                        (mkRExpr e >>= evalStaticRInt)
                vtypeMirror <- resolvePrefixType prefix
                case vtypeMirror of
                    ST.VEnum _ _ -> return (VEnum (fromIntegral i))
                    ST.VInteger _ _ -> return (VInt (fromIntegral i))
                    _ -> throwError "Static evaluate: Attribute 'val requires discrete type prefix"
            Nothing -> throwError "Static evaluate: Attribute 'val requires an expression"
        "succ" -> case mExpr of
            Just e -> do
                vtypeVal <- resolvePrefixType prefix
                v <- mkRExpr e >>= evalStaticRExpr' (Just vtypeVal)
                case v of
                    VEnum i -> return (VEnum (i + 1))
                    VInt i -> return (VInt (i + 1))
                    VReal i -> return (VReal (i + 1.0))
                    VTime i -> return (VTime (i + 1))
                    _ -> throwError "Static evaluate: Attribute 'succ requires scalar value"
            Nothing -> throwError "Static evaluate: Attribute 'succ requires an expression"
        "pred" -> case mExpr of
            Just e -> do
                vtypeVal <- resolvePrefixType prefix
                v <- mkRExpr e >>= evalStaticRExpr' (Just vtypeVal)
                case v of
                    VEnum i -> return (VEnum (i - 1))
                    VInt i -> return (VInt (i - 1))
                    VReal i -> return (VReal (i - 1.0))
                    VTime i -> return (VTime (i - 1))
                    _ -> throwError "Static evaluate: Attribute 'pred requires scalar value"
            Nothing -> throwError "Static evaluate: Attribute 'pred requires an expression"
        "leftof" -> case mExpr of
            Just e -> do
                vtypeVal <- resolvePrefixType prefix
                v <- mkRExpr e >>= evalStaticRExpr' (Just vtypeVal)
                return $ subValues v (VInt 1)
            Nothing -> throwError "Static evaluate: Attribute 'leftof requires an expression"
        "rightof" -> case mExpr of
            Just e -> do
                vtypeVal <- resolvePrefixType prefix
                v <- mkRExpr e >>= evalStaticRExpr' (Just vtypeVal)
                return $ addValues v (VInt 1)
            Nothing -> throwError "Static evaluate: Attribute 'rightof requires an expression"
        "simple_name" -> return $ VString (nameToIdent prefix)
        "path_name" -> do
            hpath <- resolveHierarchicalName prefix
            return $ VString (":" <> T.intercalate ":" hpath)
        "instance_name" -> do
            hpath <- resolveHierarchicalInstanceName prefix
            return $ VString (":" <> T.intercalate ":" hpath)
        _ -> do
            s <- get
            hpath <- resolveHierarchicalName prefix
            case Map.lookup (hpath, lowerAttr) (esAttributes s) of
                Just val -> return val
                Nothing ->
                    throwError $
                        "Static evaluate: Attribute '" ++ T.unpack attr ++ "' is not supported"

-- | Resolve an enumeration literal index using an expected 'VEnum' type.
lookupExpectedEnumLit :: MonadElaborate m => Maybe ST.VType -> Text -> m (Maybe Value)
lookupExpectedEnumLit Nothing _ = return Nothing
lookupExpectedEnumLit (Just expectedTy) name = do
    actualTy <- derefTypeM expectedTy
    let lowerName = T.toLower name
        matches (ELId litIdent) = T.toLower litIdent == lowerName
        matches (ELChar _) = False
    case actualTy of
        ST.VEnum lits _ -> return (VEnum <$> findIndex matches lits)
        _ -> return Nothing

-- | Resolve an overloaded enumeration literal from the current expected type
-- when no non-enum static constant shadows @name@.
lookupStaticExpectedEnum :: MonadElaborate m => Maybe Value -> Ident -> m (Maybe Value)
lookupStaticExpectedEnum staticEntry name = case staticEntry of
    Just (VEnum _) -> gets esExpectedType >>= flip lookupExpectedEnumLit name
    Nothing -> gets esExpectedType >>= flip lookupExpectedEnumLit name
    _ -> return Nothing

-- | Statically evaluate a name expression.
evalStaticName :: MonadElaborate m => Name -> m Value
evalStaticName (NAnnotated _ n) = evalStaticName n
evalStaticName (NSimple "true") = return (VBool True)
evalStaticName (NSimple "false") = return (VBool False)
evalStaticName (NSimple "ascending") = return (VEnum 0)
evalStaticName (NSimple "descending") = return (VEnum 1)
evalStaticName n@(NSimple name) = do
    s <- get
    let lowerName = T.toLower name
        actualName = Map.findWithDefault name name (esSubprogEnv s)
        staticEntry = Map.lookup lowerName (esStaticEnv s)
    mExpEnum <-
        if Map.member lowerName (esEnv s)
            then return Nothing
            else lookupStaticExpectedEnum staticEntry name
    case mExpEnum of
        Just enumVal -> return enumVal
        Nothing -> case staticEntry of
            Just val -> return val
            Nothing -> do
                let isType = isBuiltinOrType lowerName s
                if isType
                    then return (VString name)
                    else case Map.lookup (T.toLower actualName) (esSubprogDefs s) of
                        Just _ -> evalStaticSubprog n []
                        Nothing -> do
                            let isLocalObj = Map.member lowerName (esEnv s)
                            if isLocalObj
                                then throwError $ "Identifier " ++ T.unpack name ++ " is not static"
                                else case lookupStdTimeUnitFs lowerName of
                                    Just fs -> return (VTime fs)
                                    Nothing -> throwError $ "Identifier not found: " ++ T.unpack name
  where
    lookupStdTimeUnitFs "fs" = Just 1
    lookupStdTimeUnitFs "ps" = Just 1000
    lookupStdTimeUnitFs "ns" = Just 1000000
    lookupStdTimeUnitFs "us" = Just 1000000000
    lookupStdTimeUnitFs "ms" = Just 1000000000000
    lookupStdTimeUnitFs "sec" = Just 1000000000000000
    lookupStdTimeUnitFs "min" = Just 60000000000000000
    lookupStdTimeUnitFs "hr" = Just 3600000000000000000
    lookupStdTimeUnitFs _ = Nothing
evalStaticName (NSelected prefix field) = do
    let prefix' = stripNameAnnotRec prefix
        isStdEnvPrefix (NSimple n) = T.toLower n == "env"
        isStdEnvPrefix (NSelected (NSimple lib) pkg) =
            T.toLower lib == "std" && T.toLower pkg == "env"
        isStdEnvPrefix _ = False
    s <- get
    let pkgName = T.toLower (nameToIdent prefix')
    if T.toLower field == "resolution_limit" && isStdEnvPrefix prefix'
        then return (VTime 1)
        else case Map.lookup pkgName (esPkgInsts s) of
        Just inst -> case Map.lookup (T.toLower field) (piStaticEnv inst) of
            Just val -> return val
            Nothing ->
                throwError $
                    "Member "
                        ++ T.unpack field
                        ++ " not found in package instance "
                        ++ T.unpack pkgName
        Nothing -> do
            v <- evalStaticName prefix'
            case v of
                VMirrorVal m -> case Map.lookup (T.toLower field) m of
                    Just val -> return val
                    Nothing -> throwError $ "Field " ++ T.unpack field ++ " not found in record"
                VRecordVal m -> do
                    prefixType <- resolvePrefixType prefix' >>= derefTypeM
                    case prefixType of
                        ST.VRecord recFields _ -> case recordFieldIndex recFields field of
                            Just fOrd -> case IM.lookup fOrd m of
                                Just val -> return val
                                Nothing ->
                                    throwError $
                                        "Field " ++ T.unpack field ++ " not found in record"
                            Nothing ->
                                throwError $ "Field " ++ T.unpack field ++ " not found in record"
                        _ ->
                            throwError $
                                "Field " ++ T.unpack field ++ " accessed on non-record type"
                VProtectedVal m -> case Map.lookup (T.toLower field) m of
                    Just _ -> case Map.lookup (T.toLower field) (esStaticEnv s) of
                        Just val -> return val
                        Nothing ->
                            throwError $ "Protected variable " ++ T.unpack field ++ " not static"
                    Nothing -> throwError $ "Protected field " ++ T.unpack field ++ " not found"
                _ ->
                    throwError $
                        "Cannot statically access field of non-record/protected value: " ++ show v
evalStaticName (NIndexed base exprs) = evalStaticIndexed base exprs
evalStaticName (NSlice base rng) = evalStaticSlice base rng
evalStaticName (NAttr prefix attr mExpr) = evalStaticAttr prefix attr mExpr
evalStaticName n = throwError $ "Unsupported name in static evaluation: " ++ show n

-- | Pure evaluation of binary operators on static values.
evalPureBinaryOp :: BinaryOp -> Value -> Value -> Maybe Value
evalPureBinaryOp op vL vR =
    let isNum (VInt _) = True
        isNum (VReal _) = True
        isNum (VTime _) = True
        isNum _ = False
        isEnum (VEnum _) = True
        isEnum _ = False
        isBool (VBool _) = True
        isBool _ = False
        isInt (VInt _) = True
        isInt _ = False
        isShiftable (VInt _) = True
        isShiftable (VBitVector _) = True
        isShiftable (VLogicVector _) = True
        isShiftable (VArray _) = True
        isShiftable _ = False
     in case op of
            Add | isNum vL && isNum vR -> Just (addValues vL vR)
            Sub | isNum vL && isNum vR -> Just (subValues vL vR)
            Mul | isNum vL && isNum vR -> Just (mulValues vL vR)
            Div | isNum vL && isNum vR -> Just (divValues vL vR)
            Mod | isNum vL && isNum vR -> Just (modValues vL vR)
            Rem | isNum vL && isNum vR -> Just (remValues vL vR)
            Pow | isNum vL && isNum vR -> Just (powValues vL vR)
            Concat -> Just (concatValues vL vR)
            EqOp -> Just (VBool (vL == vR))
            Neq -> Just (VBool (vL /= vR))
            Lt
                | isNum vL && isNum vR -> Just (ltValues vL vR)
                | isEnum vL && isEnum vR -> Just (VBool (vL < vR))
            Le
                | isNum vL && isNum vR -> Just (lteValues vL vR)
                | isEnum vL && isEnum vR -> Just (VBool (vL <= vR))
            Gt
                | isNum vL && isNum vR -> Just (gtValues vL vR)
                | isEnum vL && isEnum vR -> Just (VBool (vL > vR))
            Ge
                | isNum vL && isNum vR -> Just (gteValues vL vR)
                | isEnum vL && isEnum vR -> Just (VBool (vL >= vR))
            MatchEq -> Just (IR.evalMatchEq vL vR)
            MatchNeq -> Just (IR.evalMatchNeq vL vR)
            MatchLt -> Just (IR.evalMatchLt vL vR)
            MatchLe -> Just (IR.evalMatchLe vL vR)
            MatchGt -> Just (IR.evalMatchGt vL vR)
            MatchGe -> Just (IR.evalMatchGe vL vR)
            And | isBool vL && isBool vR -> Just (andValues vL vR)
            Or | isBool vL && isBool vR -> Just (orValues vL vR)
            Xor | isBool vL && isBool vR -> Just (xorValues vL vR)
            Nand | isBool vL && isBool vR -> Just (notValue (andValues vL vR))
            Nor | isBool vL && isBool vR -> Just (notValue (orValues vL vR))
            Xnor | isBool vL && isBool vR -> Just (notValue (xorValues vL vR))
            Sll | isShiftable vL && isInt vR -> Just (shiftLeftLogical vL vR)
            Srl | isShiftable vL && isInt vR -> Just (shiftRightLogical vL vR)
            Sla | isShiftable vL && isInt vR -> Just (shiftLeftArithmetic vL vR)
            Sra | isShiftable vL && isInt vR -> Just (shiftRightArithmetic vL vR)
            Rol | isShiftable vL && isInt vR -> Just (rotateLeft vL vR)
            Ror | isShiftable vL && isInt vR -> Just (rotateRight vL vR)
            _ -> Nothing

-- | Pure evaluation of unary operators on static values.
evalPureUnaryOp :: UnaryOp -> Value -> Maybe Value
evalPureUnaryOp op v =
    let isNum (VInt _) = True
        isNum (VReal _) = True
        isNum (VTime _) = True
        isNum _ = False
        isBool (VBool _) = True
        isBool _ = False
        isInt (VInt _) = True
        isInt _ = False
        isShiftable (VInt _) = True
        isShiftable (VBitVector _) = True
        isShiftable (VLogicVector _) = True
        isShiftable (VArray _) = True
        isShiftable _ = False
     in case op of
            Not | isBool v -> Just (notValue v)
            UMinus | isNum v -> Just (negValue v)
            UPlus | isNum v -> Just v
            Abs | isNum v -> Just (absValue v)
            UCondition | isBool v -> Just (conditionValue v)
            _ -> Nothing

-- | Evaluate an untyped aggregate into a record or array value.
evalUntypedAggregate :: MonadElaborate m => [RElementAssociation] -> m Value
evalUntypedAggregate elems
    | Just arrTy <- inferUntypedRangeArrayType elems =
        expandAggregateR arrTy elems
    | otherwise = do
        let isNamed (RElemAssoc (Just _) _) = True
            isNamed _ = False
        if any isNamed elems
            then do
                vals <-
                    mapM
                        ( \(RElemAssoc mChoices e) -> do
                            v <- evalStaticRExpr' Nothing e
                            choices <- case mChoices of
                                Just cs -> mapM extractChoice cs
                                Nothing -> return []
                            return (choices, v)
                        )
                        elems
                return $ VMirrorVal (Map.fromList [(T.toLower c, v) | (cs, v) <- vals, c <- cs])
            else do
                vals <- mapM (\(RElemAssoc _ e) -> evalStaticRExpr' Nothing e) elems
                return (VArray vals)
    where
        extractChoice c = case extractRecordChoiceIdent c of
            Just i -> return i
            Nothing -> throwError $ "Unsupported record choice: " ++ show c

-- | Statically evaluate a conditional expression.
evalStaticCond :: MonadElaborate m => Maybe ST.VType -> [RCondExprPart] -> m Value
evalStaticCond _ [] = throwError "Static condition expression has no matching condition"
evalStaticCond mType (RCondExprPart val (Just cond) : rest) = do
    isTrue <- evalStaticRBool cond
    if isTrue
        then evalStaticRExpr' mType val
        else evalStaticCond mType rest
evalStaticCond mType (RCondExprPart val Nothing : _) = evalStaticRExpr' mType val

-- | Statically evaluate a resolved expression, optionally with an expected target type.
evalStaticRExpr'Impl :: MonadElaborate m => Maybe ST.VType -> RExpr -> m Value
evalStaticRExpr'Impl mType (RExpr rTy _ desc) = case desc of
    RLit lit -> evalStaticLit mType lit
    RName rawName -> do
        name <- expandNameAliases rawName
        let effType = case mType of
                Just t -> Just t
                Nothing -> case rTy of
                    ST.VEnum{} -> Just rTy
                    _ -> Nothing
        withExpectedType effType (evalStaticName name)
    RBinary op left right -> do
        let knownTy ST.VUndefined = Nothing
            knownTy t = Just t
            knownEnum t@(ST.VEnum{}) = Just t
            knownEnum _ = Nothing
            outerTy = case mType of
                Just _ -> mType
                Nothing -> knownTy rTy
            mPeerL =
                if op == Concat
                    then concatOperandExpectedType outerTy (knownTy (rExprType right)) left
                    else knownEnum (rExprType right)
            mPeerR =
                if op == Concat
                    then concatOperandExpectedType outerTy (knownTy (rExprType left)) right
                    else knownEnum (rExprType left)
        vL <- evalStaticRExpr' mPeerL left
        vR <- evalStaticRExpr' mPeerR right
        case evalPureBinaryOp op vL vR of
            Just val -> return val
            Nothing -> do
                let opStr = T.toLower (pretty op)
                s <- get
                if not (T.null opStr) && Map.member opStr (esSubprogDefs s)
                    then
                        evalStaticSubprog
                            (NSimple opStr)
                            [RAssocElem Nothing left, RAssocElem Nothing right]
                    else throwError $ "Cannot statically evaluate binary operator: " ++ show op
    RUnary op inner -> do
        v <- evalStaticRExpr' Nothing inner
        case evalPureUnaryOp op v of
            Just val -> return val
            Nothing -> do
                let opStr = T.toLower (pretty op)
                s <- get
                if not (T.null opStr) && Map.member opStr (esSubprogDefs s)
                    then evalStaticSubprog (NSimple opStr) [RAssocElem Nothing inner]
                    else throwError $ "Cannot statically evaluate unary operator: " ++ show op
    RFuncCall name _ actuals -> evalStaticSubprog name actuals
    RQual name expr -> do
        vtype <- resolveElabType name
        evalStaticRExpr' (Just vtype) expr
    RAggregate elems -> case mType of
        Just vt -> expandAggregateR (constrainUnconstrainedArrayR vt elems) elems
        Nothing -> evalUntypedAggregate elems
    RCond parts -> evalStaticCond mType parts
    ROpen -> return (VInt 0)
    RDefault -> return (VInt 0)
    RBox -> return (VInt 0)
    RAlloc _ -> throwError "Cannot statically evaluate allocator 'new'"
    RSubtypeAlloc _ -> throwError "Cannot statically evaluate allocator 'new'"

-- | Statically evaluate a resolved declaration, adding static variables/constants to the static environment.
evalStaticRDecl :: MonadElaborate m => Located RDecl -> m ()
evalStaticRDecl (L _ (RDecl d)) = case d of
    RVarDecl idents subtype mexpr -> do
        vtype <- elabSubtypeInd subtype
        val <- case mexpr of
            Just e -> withExpectedType (Just vtype) (evalStaticRExpr' (Just vtype) e)
            Nothing -> elabDefaultValue vtype
        mapM_ (bindStaticDecl vtype val) idents
    RConstDecl idents subtype (Just expr) -> do
        vtype <- elabSubtypeInd subtype
        val <- withExpectedType (Just vtype) (evalStaticRExpr' (Just vtype) expr)
        mapM_ (bindStaticDecl vtype val) idents
    _ -> return ()
  where
    bindStaticDecl vtype val i =
        let lowerName = T.toLower i
         in modify' $
                overNameEnv
                    ( \ne ->
                        ne
                            { neStaticEnv = Map.insert lowerName val (neStaticEnv ne)
                            , neObjTypes = Map.insert lowerName vtype (neObjTypes ne)
                            }
                    )

-- | Retrieve the static range of a type.
getStaticVRange :: MonadElaborate m => ST.VType -> Maybe Expr -> m ST.VRange
getStaticVRange (ST.VArray constrs _ _) mExpr = do
    n <- case mExpr of
        Nothing -> return 0
        Just e -> (\val -> fromIntegral val - 1) <$> (mkRExpr e >>= evalStaticRInt)
    case lookupAt n constrs of
        Just (ST.VIndexDiscrete rng) -> return rng
        Just _ -> throwError "Unconstrained array dimension"
        Nothing -> throwError "Invalid array dimension index"
getStaticVRange (ST.VInteger (Just rng) _) _ = return rng
getStaticVRange (ST.VReal (Just rng) _) _ = return rng
getStaticVRange (ST.VPhysical (Just rng) _ _ _) _ = return rng
getStaticVRange (ST.VEnum lits _) _ =
    return $
        ST.VRangeTo
            (untypedRExpr (RLit (LInt 0 Nothing)))
            (untypedRExpr (RLit (LInt (fromIntegral $ length lits - 1) Nothing)))
getStaticVRange t _ = throwError $ "Type does not have a range: " ++ show t

-- | Elaborate a discrete range to a static range.
elabDiscreteRangeImpl :: MonadElaborate m => DiscreteRange -> m ST.VRange
elabDiscreteRangeImpl (DiscreteRange rng) = elabRange rng
elabDiscreteRangeImpl (DiscreteSubtype (SubtypeInd _ name mConstr)) =
    case mConstr of
        Just (CRange rng) -> elabRange rng
        Just (CIndex [DiscreteRange rng] _) -> elabRange rng
        Just (CIndex [DiscreteSubtype (SubtypeInd _ _ (Just (CRange rng)))] _) -> elabRange rng
        _ -> case stripNameAnnot name of
            NAttr prefix attr mExpr -> elabRange (RangeAttr (NAttr prefix attr mExpr))
            _ -> do
                vtype <- resolveElabType name
                case vtype of
                    ST.VInteger (Just rng) _ -> return rng
                    ST.VInteger Nothing _ ->
                        return $
                            ST.VRangeTo
                                (untypedRExpr (RLit (LInt (-2147483648) Nothing)))
                                (untypedRExpr (RLit (LInt 2147483647 Nothing)))
                    ST.VReal (Just rng) _ -> return rng
                    ST.VPhysical (Just rng) _ _ _ -> return rng
                    ST.VArray [ST.VIndexDiscrete rng] _ _ -> return rng
                    ST.VEnum lits _ ->
                        return $
                            ST.VRangeTo
                                (untypedRExpr (RLit (LInt 0 Nothing)))
                                ( untypedRExpr
                                    (RLit (LInt (fromIntegral $ length lits - 1) Nothing))
                                )
                    ST.VRecord fields _ | isRangeRecordType fields -> elabRangeRecordAsRange name
                    _ ->
                        throwError $
                            "DiscreteSubtype without range requires discrete type, got: "
                                ++ show vtype

-- | Evaluate resolved case alternatives statically.
evalStaticCaseAltsR :: MonadElaborate m => Value -> [RCaseAlternative] -> m ()
evalStaticCaseAltsR _ [] = return ()
evalStaticCaseAltsR val (RCaseAlternative choices stmts : rest) = do
    matches <- or <$> mapM (matchChoice val) choices
    if matches
        then mapM_ evalStaticRSeqStmt stmts
        else evalStaticCaseAltsR val rest

-- | Partition record aggregate element associations into explicit
-- per-field associations (supporting positional, named, and @|@-grouped
-- choices) and optional @others => expr@ default expressions.
collectRecordAssocs
    :: MonadElaborate m
    => [(Ident, ST.VType)]
    -> [RElementAssociation]
    -> m ([([Ident], RExpr)], [RExpr])
collectRecordAssocs fields = go 0 [] []
    where
        go _ accGroups accOthers [] =
            return (reverse accGroups, reverse accOthers)
        go pos accGroups accOthers (RElemAssoc Nothing e : rest) =
            case listToMaybe (drop pos fields) of
                Just (fName, _) ->
                    go (pos + 1) (([T.toLower fName], e) : accGroups) accOthers rest
                Nothing ->
                    throwError "Too many positional associations in record aggregate"
        go pos accGroups accOthers (RElemAssoc (Just cs) e : rest) = do
            (names, hasOthers) <- splitChoices cs [] False
            let accGroups' = if null names then accGroups else (names, e) : accGroups
                accOthers' = if hasOthers then e : accOthers else accOthers
            go pos accGroups' accOthers' rest
        splitChoices [] accNames hasO = return (reverse accNames, hasO)
        splitChoices (ChoiceOthers : cs) accNames _ = splitChoices cs accNames True
        splitChoices (c : cs) accNames hasO = case extractRecordChoiceIdent c of
            Just i -> splitChoices cs (i : accNames) hasO
            Nothing -> throwError $ "Unsupported record choice: " ++ show c

-- | Expand a resolved aggregate statically into a Value.
expandAggregateR :: MonadElaborate m => ST.VType -> [RElementAssociation] -> m Value
expandAggregateR (ST.VRecord fields _) elems = do
    let fieldMap = Map.fromList [(T.toLower name, t) | (name, t) <- fields]
    (groups, othersExprs) <- collectRecordAssocs fields elems
    explicitPairs <-
        fmap concat $
            mapM
                ( \(names, e) ->
                    mapM
                        ( \c -> do
                            let mType = Map.lookup c fieldMap
                            v <- evalStaticRExpr' mType e
                            case recordFieldIndex fields c of
                                Just fOrd -> return (fOrd, v)
                                Nothing -> throwError $ "Unknown record field: " ++ T.unpack c
                        )
                        names
                )
                groups
    let baseMap = IM.fromList explicitPairs
    finalMap <-
        foldM
            ( \acc othersE -> do
                extraPairs <-
                    mapM
                        ( \(fOrd, (fName, fType)) ->
                            if IM.member fOrd acc
                                then return Nothing
                                else do
                                    v <- evalStaticRExpr' (Just fType) othersE
                                    return (Just (fOrd, v))
                        )
                        (zip [0 ..] fields)
                return $
                    foldl'
                        (\m pair -> case pair of Just (k, v) -> IM.insert k v m; Nothing -> m)
                        acc
                        extraPairs
            )
            baseMap
            othersExprs
    return (VRecordVal finalMap)
expandAggregateR vt@(ST.VArray (u : rest) elemType _) elems
    | u == ST.VIndexUnconstrained || case u of
        { ST.VIndexUnconstrainedSubtype _ -> True
        ; _ -> False
        } = do
        let subType = if null rest then elemType else ST.VArray rest elemType Nothing
        if all (\case RElemAssoc Nothing _ -> True; _ -> False) elems
            then do
                vals <- mapM (\(RElemAssoc _ e) -> evalStaticRExpr' (Just subType) e) elems
                return (packVectorValue vt vals)
            else throwError "Named choices in unconstrained array aggregate not supported yet"
expandAggregateR vt@(ST.VArray (ST.VIndexDiscrete rng : rest) elemType _) elems = do
    let subType = if null rest then elemType else ST.VArray rest elemType Nothing
    (start, end, isDownto, isNullRange) <- case rng of
        ST.VRangeTo e1 e2 ->
            (\v1 v2 -> (v1, v2, False, v1 > v2)) <$> evalStaticRInt e1 <*> evalStaticRInt e2
        ST.VRangeDownto e1 e2 ->
            (\v1 v2 -> (v2, v1, True, v1 < v2)) <$> evalStaticRInt e1 <*> evalStaticRInt e2
    let len = if isNullRange then 0 else fromIntegral $ abs (end - start) + 1
        hasOthers (RElemAssoc (Just (ChoiceOthers : _)) _) = True
        hasOthers _ = False

    mOthersExpr <- case find hasOthers elems of
        Just (RElemAssoc _ e) -> return (Just e)
        Nothing -> return Nothing

    if all (\case RElemAssoc Nothing _ -> True; _ -> False) elems
        then do
            vals <- mapM (\(RElemAssoc _ e) -> evalStaticRExpr' (Just subType) e) elems
            return (packVectorValue vt vals)
        else do
            let initialArr = replicate len (VInt 0)
            baseVals <- case mOthersExpr of
                Just e -> do
                    v <- evalStaticRExpr' (Just subType) e
                    return (replicate len v)
                Nothing -> return initialArr

            let updateAt idx val xs
                    | idx < 0 = xs
                    | otherwise = case splitAt idx xs of
                        (pre, _ : post) -> pre ++ (val : post)
                        _ -> xs
                physPos i =
                    if isDownto
                        then fromIntegral (end - i)
                        else fromIntegral (i - start)
                applyRange currArr e1 e2 valExpr slDownto = do
                    s <- evalStaticRInt e1
                    e_ <- evalStaticRInt e2
                    if if slDownto then s < e_ else s > e_
                        then return currArr
                        else do
                            let indices = if slDownto then [s, s - 1 .. e_] else [s .. e_]
                            mScalar <- speculate (evalStaticRExpr' (Just subType) valExpr)
                            case mScalar of
                                Right v ->
                                    return $
                                        foldl' (\a i -> updateAt (physPos i) v a) currArr indices
                                Left _ -> do
                                    let slRng =
                                            if slDownto
                                                then ST.VRangeDownto e1 e2
                                                else ST.VRangeTo e1 e2
                                        sliceType =
                                            ST.VArray
                                                (ST.VIndexDiscrete slRng : rest)
                                                elemType
                                                Nothing
                                    slVal <- evalStaticRExpr' (Just sliceType) valExpr
                                    let unpacked = case slVal of
                                            VLogicVector _ -> fromLogicVector slVal
                                            VBitVector _ -> fromBitVector slVal
                                            VString txt -> map (VEnum . fromEnum) (T.unpack txt)
                                            VArray xs -> xs
                                            other -> [other]
                                    return $
                                        foldl'
                                            (\a (i, v) -> updateAt (physPos i) v a)
                                            currArr
                                            (zip indices unpacked)
                applyElem (currArr, pos) (RElemAssoc Nothing e) = do
                    v <- evalStaticRExpr' (Just subType) e
                    return (updateAt pos v currArr, pos + 1)
                applyElem (currArr, pos) (RElemAssoc (Just cs) e) = do
                    newArr <-
                        foldM
                            ( \a c -> case c of
                                ChoiceExpr ce -> do
                                    idx <- mkRExpr ce >>= evalStaticRInt
                                    v <- evalStaticRExpr' (Just subType) e
                                    return $ updateAt (physPos idx) v a
                                ChoiceDiscrete (DiscreteRange (RangeTo e1 e2)) -> do
                                    re1 <- mkRExpr e1
                                    re2 <- mkRExpr e2
                                    applyRange a re1 re2 e False
                                ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2)) -> do
                                    re1 <- mkRExpr e1
                                    re2 <- mkRExpr e2
                                    applyRange a re1 re2 e True
                                ChoiceOthers -> return a
                                _ -> throwError "Unsupported aggregate choice"
                            )
                            currArr
                            cs
                    return (newArr, pos)

            (finalVals, _) <- foldM applyElem (baseVals, 0) elems
            return (packVectorValue vt finalVals)
expandAggregateR vt _ = throwError $ "Unsupported aggregate for type: " ++ show vt

-- | Serialize a VType into a runtime representation Value.
serializeVType :: ST.VType -> Value
serializeVType (ST.VInteger _ _) = VMirrorVal (Map.fromList [("kind", VString "integer")])
serializeVType (ST.VReal _ _) = VMirrorVal (Map.fromList [("kind", VString "real")])
serializeVType (ST.VPhysical _ units _ _) =
    VMirrorVal (Map.fromList [("kind", VString "physical"), ("units", VString units)])
serializeVType (ST.VEnum lits _) =
    let formatLit (ELChar c) = VString (T.singleton c)
        formatLit (ELId i) = VString i
     in VMirrorVal
            (Map.fromList [("kind", VString "enum"), ("literals", VArray (map formatLit lits))])
serializeVType (ST.VArray _ et _) =
    VMirrorVal (Map.fromList [("kind", VString "array"), ("element_type", serializeVType et)])
serializeVType (ST.VRecord fields _) =
    let serializeField (k, v) =
            VMirrorVal (Map.fromList [("name", VString k), ("type", serializeVType v)])
     in VMirrorVal
            ( Map.fromList
                [("kind", VString "record"), ("fields", VArray (map serializeField fields))]
            )
serializeVType (ST.VString _ _) = VMirrorVal (Map.fromList [("kind", VString "string")])
serializeVType _ = VMirrorVal (Map.fromList [("kind", VString "unknown")])

-- | Elaborate a record aggregate directly over RExpr, resolving field associations and generating initialization/store instructions.
elabRecordAggregateR
    :: MonadElaborate m => [(Ident, ST.VType)] -> [RElementAssociation] -> m MemIndex
elabRecordAggregateR fields elems = do
    let fieldMap = Map.fromList [(T.toLower name, t) | (name, t) <- fields]
        totalSlots = typeSlotCount (ST.VRecord fields Nothing)
    destIdx <- allocMemN totalSlots
    initRecordFields destIdx fields

    let assignField name valIdx fType =
            case recordFieldOffset fields name of
                Just (fOff, _) -> do
                    let fSlots = typeSlotCount fType
                        tgt = slotOffset destIdx fOff
                    if fSlots == 1
                        then emit (Move valIdx tgt)
                        else forM_ [0 .. fSlots - 1] $ \i ->
                            emit (Move (slotOffset valIdx i) (slotOffset tgt i))
                Nothing -> throwError $ "Unknown record field: " ++ T.unpack name

    (groups, othersExprs) <- collectRecordAssocs fields elems
    covered <-
        foldM
            ( \acc (names, e) -> do
                case names of
                    (firstName : _) -> do
                        let fType =
                                fromMaybe
                                    (ST.VInteger Nothing Nothing)
                                    (Map.lookup firstName fieldMap)
                        valIdx <- withExpectedType (Just fType) (elabRExpr e)
                        mapM_ (\name -> assignField name valIdx fType) names
                        return (foldl' (\m k -> Map.insert (T.toLower k) () m) acc names)
                    [] -> return acc
            )
            Map.empty
            groups
    forM_ othersExprs $ \othersE ->
        forM_ fields $ \(fName, fType) ->
            unless (Map.member (T.toLower fName) covered) $ do
                valIdx <- withExpectedType (Just fType) (elabRExpr othersE)
                assignField fName valIdx fType

    return destIdx
    where
        initRecordFields base fs =
            forM_ fs $ \(fName, fType) ->
                case recordFieldOffset fs fName of
                    Just (fOff, _) -> do
                        actualFType <- derefTypeM fType
                        let fBase = slotOffset base fOff
                        case actualFType of
                            ST.VRecord subFs _ -> initRecordFields fBase subFs
                            _
                                | Just _ <- soaRecordArrayInfo actualFType ->
                                    forM_ (zip [0 ..] (typeSlotTypes actualFType)) $ \(k, lt) -> do
                                        res <- speculate (elabDefaultValue lt)
                                        let dv = either (const (VInt 0)) id res
                                        emit (LoadConst dv (slotOffset fBase k))
                            _ -> do
                                res <- speculate (elabDefaultValue actualFType)
                                case res of
                                    Right defVal -> emit (LoadConst defVal fBase)
                                    Left _ -> emit (LoadConst (VInt 0) fBase)
                    Nothing -> return ()

-- | Resolve a discrete range for an attribute reference.
elabAttrDiscreteRange :: MonadElaborate m => ST.VType -> Text -> Name -> Maybe Expr -> m ST.VRange
elabAttrDiscreteRange vtype lowerAttr prefix mIdx = do
    n <- case mIdx of
        Nothing -> return 0
        Just e -> (\val -> fromIntegral val - 1) <$> (mkRExpr e >>= evalStaticRInt)
    go vtype n
    where
        go (ST.VArray constrs _ _) idx =
            case lookupAt idx constrs of
                Just (ST.VIndexDiscrete rng) -> return rng
                Just ST.VIndexUnconstrained ->
                    throwError $
                        "Attribute '"
                            ++ T.unpack lowerAttr
                            ++ " on unconstrained array. vtype was: "
                            ++ show vtype
                Just (ST.VIndexUnconstrainedSubtype _) ->
                    throwError $
                        "Attribute '"
                            ++ T.unpack lowerAttr
                            ++ " on unconstrained array. vtype was: "
                            ++ show vtype
                Nothing -> throwError $ "Array dimension out of bounds: " ++ show (idx + 1)
        go (ST.VInteger (Just rng) _) 0 = return rng
        go (ST.VInteger Nothing _) 0 =
            return $
                ST.VRangeTo
                    (untypedRExpr (RLit (LInt (-2147483648) Nothing)))
                    (untypedRExpr (RLit (LInt 2147483647 Nothing)))
        go (ST.VReal (Just rng) _) 0 = return rng
        go (ST.VReal Nothing _) 0 =
            return $
                ST.VRangeTo
                    (untypedRExpr (RLit (LFloat (-1.7976931348623157e308) Nothing)))
                    (untypedRExpr (RLit (LFloat 1.7976931348623157e308 Nothing)))
        go (ST.VPhysical (Just rng) _ _ _) 0 = return rng
        go (ST.VEnum lits _) 0 =
            return $
                ST.VRangeTo
                    (untypedRExpr (RLit (LInt 0 Nothing)))
                    (untypedRExpr (RLit (LInt (fromIntegral $ length lits - 1) Nothing)))
        go (ST.VString (Just rng) _) 0 = return rng
        go (ST.VString Nothing _) 0 = do
            val <- evalStaticRExpr (untypedRExpr (RName prefix))
            case val of
                VString text ->
                    return $
                        ST.VRangeTo
                            (untypedRExpr (RLit (LInt 1 Nothing)))
                            (untypedRExpr (RLit (LInt (fromIntegral (T.length text)) Nothing)))
                VArray items ->
                    return $
                        ST.VRangeTo
                            (untypedRExpr (RLit (LInt 1 Nothing)))
                            (untypedRExpr (RLit (LInt (fromIntegral (length items)) Nothing)))
                _ ->
                    throwError $
                        "Could not statically evaluate string value for attribute '"
                            ++ T.unpack lowerAttr
                            ++ "'"
        go (ST.VAccess t _) idx = do
            t' <- derefTypeM t
            go t' idx
        go _ _ =
            throwError $
                "Attribute '"
                    ++ T.unpack lowerAttr
                    ++ " requires array or discrete type, got: "
                    ++ show vtype

-- | Load an array attribute dynamically for an unconstrained array.
elabUnconstrainedAttr :: MonadElaborate m => Name -> Text -> m MemIndex
elabUnconstrainedAttr prefix attr = do
    (arrIdx, vtype) <- case stripNameAnnotRec prefix of
        NSelected ptr field
            | T.toLower field == "all" -> do
                pIdx <- elabRExpr (untypedRExpr (RName ptr))
                pType <- resolvePrefixType ptr >>= derefTypeM
                return (pIdx, pType)
        _ -> do
            aIdx <- elabRExpr (untypedRExpr (RName prefix))
            t <- resolvePrefixType prefix >>= derefTypeM
            return (aIdx, t)
    destIdx <- allocMem
    actualVType <- case vtype of
        ST.VAccess t _ -> derefTypeM t
        _ -> return vtype
    let isDownto = is1DVectorType actualVType
    attrKind <- case IR.parseArrayAttrKind attr of
        Just k -> return k
        Nothing -> throwError $ "Unsupported array attribute: " ++ T.unpack attr
    emit (IR.LoadArrayAttr arrIdx attrKind isDownto destIdx)
    return destIdx

-- | Helper to check if choices consist purely of an 'others' choice over RElementAssociation.
isPureOthersR :: [RElementAssociation] -> Bool
isPureOthersR [RElemAssoc (Just [ChoiceOthers]) _] = True
isPureOthersR _ = False

-- | Elaborate an array aggregate that consists only of an 'others' choice directly over RExpr.
elabPureOthersAggregateR :: MonadElaborate m => ST.VRange -> ST.VType -> RExpr -> m MemIndex
elabPureOthersAggregateR rng elemType rexpr = do
    mDefVal <- speculate (evalStaticRExpr' (Just elemType) rexpr)
    mValIdx <- case mDefVal of
        Right _ -> return Nothing
        Left _ -> Just <$> withExpectedType (Just elemType) (elabRExpr rexpr)
    destIdx <- allocMem
    let emitInit lenIdx = case (mDefVal, mValIdx) of
            (Right defVal, _) -> emit (IR.InitArray destIdx lenIdx defVal)
            (_, Just valIdx) -> emit (IR.InitArrayDynamic destIdx lenIdx valIdx)
            _ -> return ()
    let (isDownto, e1, e2) = case rng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
    idx1 <- withExpectedType Nothing (elabRExpr e1)
    idx2 <- withExpectedType Nothing (elabRExpr e2)
    diffIdx <- allocMem
    emit
        ( if isDownto
            then IR.BinOp IR.OpSubInt idx1 idx2 diffIdx
            else IR.BinOp IR.OpSubInt idx2 idx1 diffIdx
        )
    oneIdx <- emitConst (VInt 1)
    lenIdx <- allocMem
    emit (IR.BinOp IR.OpAddInt diffIdx oneIdx lenIdx)
    emitInit lenIdx
    return destIdx
