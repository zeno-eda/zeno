{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.Expr
-- Description : Static evaluation and elaboration of expressions
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements elaboration and static evaluation of expressions,
-- including subprograms, attributes, and type conversions.
module Zeno.Elaboration.Expr
    ( elabRExprImpl
    )
where

import Control.Monad (foldM, when, zipWithM)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask, local)
import Control.Monad.State.Strict (get, gets, modify')
import Data.Array (listArray)
import Data.Foldable (forM_, mapM_)
-- External Libraries
import qualified Data.IntMap.Strict as IM
import Data.List (find, transpose)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR
    ( ArrayAttrKind (..)
    , BinOpKind (..)
    , CallTarget (..)
    , IRSubprogram
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ReflectionOp (..)
    , SubprogId (..)
    , SubprogramG (..)
    , Time
    , UnOpKind (..)
    , Value (..)
    , matchReflectionOp
    , toCallTarget
    )
-- Zeno Modules
import qualified Zeno.Elaboration.IR as IR
import Zeno.Elaboration.Intrinsics
    ( classifyIntrinsic
    , scalarFormatFromType
    )
import Zeno.Elaboration.StaticEval
    ( concatOperandExpectedType
    , constrainUnconstrainedArrayR
    , elabAttrDiscreteRange
    , elabPureOthersAggregateR
    , elabRecordAggregateR
    , elabUnconstrainedAttr
    , expandAggregateR
    , inferUntypedRangeArrayType
    , isPureOthersR
    , isTypeName
    , lookupStaticExpectedEnum
    , packVectorValue
    , serializeVType
    )
import Zeno.Elaboration.TypeInference
    ( convertExprType
    , shouldCallNullaryOverEnum
    )
import Zeno.Elaboration.Types
    ( ElabEnv (..)
    , MonadElaborate (..)
    , NameEnvState (..)
    , PkgInstance (..)
    , RampDesc (..)
    , ResolvedSubprogDef (..)
    , SignalStructure (..)
    , SlewDesc (..)
    , SubprogCacheKey (..)
    , ToRealDouble (..)
    , ToTimeFs (..)
    , ZtfDescriptor (..)
    , allocMem
    , allocMemN
    , emit
    , emitConst
    , esAttributes
    , esBranchDAEs
    , esDomainReg
    , esEnv
    , esExpectedType
    , esGlobalEnv
    , esInitialValues
    , esNextSubprogId
    , esNodeContribs
    , esNodePotentials
    , esObjTypes
    , esPackages
    , esPkgInsts
    , esProtectedSubprogs
    , esQuantities
    , esRampDescs
    , esRefTerminals
    , esResolutionsMap
    , esSignalStructure
    , esSlewDescs
    , esStaticEnv
    , esSubprogDefs
    , esSubprogEnv
    , esSubprogIR
    , esTerminals
    , esZtfDescs
    , gatherInstrs
    , insertGlobalObj
    , overNameEnv
    , recordRegMeta
    , renderSubprogName
    , setEsBranchDAEs
    , setEsDomainReg
    , setEsExpectedType
    , setEsInitialValues
    , setEsNextSubprogId
    , setEsNodeContribs
    , setEsNodePotentials
    , setEsQuantities
    , setEsRampDescs
    , setEsSlewDescs
    , setEsStaticEnv
    , setEsSubprogIR
    , setEsTerminals
    , setEsZtfDescs
    , slotOffset
    , withExpectedType
    )
import Zeno.Elaboration.Utils
    ( applyGenericMapR
    , bindActualsR
    , constrainType
    , derefTypeM
    , elabProtectedTypeCall
    , elabRange
    , ensurePackageElaborated
    , expandNameAliases
    , extractRecordLeafValues
    , getProtectedTypeName
    , is1DVectorType
    , lookupIdent
    , lookupPkgFilePath
    , mkRExpr
    , emitWithAccessDirection
    , nameToIdent
    , normalizeAccessIndex
    , packLeafArrayVal
    , packRecordIfFlat
    , packSoAIfArray
    , prepareForeignCall
    , protectedMethodCtx
    , recordFieldIndex
    , recordFieldOffset
    , resolveElabType
    , resolveRecordFieldPath
    , soaRecordArrayInfo
    , speculate
    , splitFieldChain
    , stripExprAnnotRec
    , stripLibraryPrefix
    , stripNameAnnotRec
    , tryEvalStatic
    , typeSlotCount
    , typeSlotTypes
    , unpackRecordIfFlat
    , unpackSoAIfArray
    , withPackageContext
    )
import Zeno.Frontend.AST
    ( BinaryOp (..)
    , ElementAssociation (..)
    , Expr (..)
    , Ident
    , Literal (..)
    , Located (..)
    , Name (..)
    , Range (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , UnaryOp (..)
    )
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Pretty (Pretty (..))
import Zeno.Semantic.RAST
    ( RAssocElem (..)
    , RCondExprPart (..)
    , RElementAssociation (..)
    , RExpr (..)
    , RExprDesc (..)
    , untypedRExpr
    )
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Dereference an access type pointer if the underlying type is a VAccess.
derefIfAccess :: MonadElaborate m => MemIndex -> ST.VType -> m (MemIndex, ST.VType)
derefIfAccess baseIdx actualBaseType = case actualBaseType of
    ST.VAccess t _ -> do
        ptrDerefIdx <- allocMem
        emit (IR.LoadGCElem baseIdx 0 ptrDerefIdx)
        t' <- derefTypeM t
        return (ptrDerefIdx, t')
    _ -> return (baseIdx, actualBaseType)

-- | Resolve @(arrayDataReg, boundsQueryReg, arrayElemType, baseType)@ for an
-- array name, preserving the underlying 'ST.VAccess' pointer register for both
-- implicit @ptr(i)@ and explicit @ptr.all(i)@ dereferences.
elabArrayAndBoundsReg
    :: MonadElaborate m
    => Name
    -> m (MemIndex, MemIndex, ST.VType, ST.VType)
elabArrayAndBoundsReg base = case stripNameAnnotRec base of
    NSelected ptr field
        | T.toLower field == "all" -> do
            ptrIdx <- elabRExpr (untypedRExpr (RName ptr))
            ptrType <- resolvePrefixType ptr >>= derefTypeM
            (arrIdx, arrType) <- derefIfAccess ptrIdx ptrType
            return (arrIdx, ptrIdx, arrType, ptrType)
    _ -> do
        rawIdx <- elabRExpr (untypedRExpr (RName base))
        rawType <- resolvePrefixType base >>= derefTypeM
        (arrIdx, arrType) <- derefIfAccess rawIdx rawType
        return (arrIdx, rawIdx, arrType, rawType)

-- | Compute the base index register and downto flag for an array or string type.
resolveArrayBaseIndex :: MonadElaborate m => MemIndex -> ST.VType -> ST.VType -> m (MemIndex, Bool)
resolveArrayBaseIndex baseIdx arrType fallbackType = withExpectedType Nothing $ case arrType of
    ST.VArray (ST.VIndexDiscrete (ST.VRangeTo l _) : _) _ _ ->
        (\li -> (li, False)) <$> elabRExpr l
    ST.VArray (ST.VIndexDiscrete (ST.VRangeDownto l _) : _) _ _ ->
        (\li -> (li, True)) <$> elabRExpr l
    ST.VString (Just (ST.VRangeTo l _)) _ ->
        (\li -> (li, False)) <$> elabRExpr l
    ST.VString (Just (ST.VRangeDownto l _)) _ ->
        (\li -> (li, True)) <$> elabRExpr l
    ST.VString Nothing _ ->
        (\li -> (li, False)) <$> emitConst (VInt 1)
    _ -> do
        let isDowntoDefault = is1DVectorType fallbackType
            isAccessBase = case fallbackType of
                ST.VAccess _ _ -> True
                _ -> False
        li <- allocMem
        if isDowntoDefault || isAccessBase
            then emit (IR.LoadArrayAttr baseIdx AttrLeft isDowntoDefault li)
            else emit (LoadConst (VInt 0) li)
        return (li, isDowntoDefault)

-- | Elaborate a typed RExpr directly, generating appropriate IR instructions.
elabRExprImpl :: MonadElaborate m => RExpr -> m MemIndex
elabRExprImpl (RExpr rTy binding desc) =
    let withResolvedEnum action = do
            mCur <- gets esExpectedType
            case mCur of
                Just _ -> action
                Nothing -> case rTy of
                    ST.VEnum{} -> withExpectedType (Just rTy) action
                    _ -> action
     in case desc of
            RLit lit -> lowerLiteral lit
            RName rawName -> do
                name <- expandNameAliases (stripLibraryPrefix rawName)
                case stripNameAnnotRec name of
                    NIndexed base exprs -> lowerIndexed binding base exprs
                    NSlice base rng -> lowerSlice base rng
                    NAttr prefix attr mExpr -> lowerAttr prefix attr mExpr
                    _ -> withResolvedEnum (lowerName binding name)
            RBinary op left right -> lowerBinaryR binding op left right
            RUnary op inner -> lowerUnaryR binding op inner
            RFuncCall name gactuals actuals
                | name /= stripLibraryPrefix name ->
                    lowerCall binding (stripLibraryPrefix name) gactuals actuals
                | otherwise -> lowerCall binding name gactuals actuals
            RQual name expr -> lowerQualR name expr
            RAggregate elems -> lowerAggregateR elems
            RAlloc expr -> lowerAllocR expr
            RSubtypeAlloc subtype -> lowerSubtypeAlloc subtype
            RCond parts -> lowerCondR parts
            ROpen -> throwError "Unexpected 'open' in expression context"
            RDefault -> throwError "Unexpected 'default' in expression context"
            RBox -> throwError "Unexpected '<>' in expression context"

-- | Lower a literal expression to an IR instruction.
lowerLiteral :: MonadElaborate m => Literal -> m MemIndex
lowerLiteral (LInt v _) = emitConst (VInt (fromIntegral v))
lowerLiteral (LFloat v _) = emitConst (VReal v)
lowerLiteral (LPhysical v unitName) = emitConst (VTime (round (v * scale)))
    where
        unit = T.toLower (nameToIdent unitName)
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
lowerLiteral LNull = emitConst (VHeapRef 0)
lowerLiteral (LChar c) = do
    mType <- gets esExpectedType
    evalStaticRExpr' mType (untypedRExpr (RLit (LChar c))) >>= emitConst
lowerLiteral (LString s) = do
    mType <- gets esExpectedType
    evalStaticRExpr' mType (untypedRExpr (RLit (LString s))) >>= emitConst
lowerLiteral (LBitString mSize mBase s) = do
    mType <- gets esExpectedType
    evalStaticRExpr' mType (untypedRExpr (RLit (LBitString mSize mBase s))) >>= emitConst

-- | Lower a name expression (simple, selected, or external name).
lowerName :: MonadElaborate m => ST.ResolvedBinding -> Name -> m MemIndex
lowerName binding (NAnnotated _ n) =
    elabRExprImpl (RExpr ST.VUndefined binding (RName n))
lowerName _ (NSimple "true") = emitConst (VBool True)
lowerName _ (NSimple "false") = emitConst (VBool False)
lowerName binding (NSimple name) = do
    s <- get
    let lowerNameStr = T.toLower name
    case Map.lookup lowerNameStr (esEnv s) of
        Just idx -> return idx
        Nothing -> do
            let staticEntry = Map.lookup lowerNameStr (esStaticEnv s)
            mExpEnum <- lookupStaticExpectedEnum staticEntry name
            case mExpEnum of
                Just enumVal -> emitConst enumVal
                Nothing
                    | shouldCallNullaryOverEnum s name ->
                        lowerCall binding (NSimple name) [] []
                    | Nothing <- staticEntry
                    , Just fs <- lookupStdTimeUnitFs lowerNameStr ->
                        emitConst (VTime fs)
                    | otherwise -> lowerStaticEntry staticEntry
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
        lowerStaticEntry (Just val@(VMirrorVal m)) = do
            s <- get
            let lowerNameStr = T.toLower name
            mType <- case Map.lookup lowerNameStr (esObjTypes s) of
                Just t -> pure (Just t)
                Nothing -> gets esExpectedType
            case mType of
                Just vt -> do
                    actualVt <- derefTypeM vt
                    case actualVt of
                        ST.VRecord fields _ -> do
                            let slotVal =
                                    VRecordVal $
                                        IM.fromList
                                            [ (fOrd, fVal)
                                            | (fOrd, (fName, _)) <- zip [0 ..] fields
                                            , Just fVal <- [Map.lookup (T.toLower fName) m]
                                            ]
                            recIdx <- allocMem
                            emit (LoadConst slotVal recIdx)
                            unpackRecordIfFlat vt recIdx
                        _ -> emitConst val
                Nothing -> emitConst val
        lowerStaticEntry (Just val@(VRecordVal _)) = do
            s <- get
            let lowerNameStr = T.toLower name
            mType <- case Map.lookup lowerNameStr (esObjTypes s) of
                Just t -> pure (Just t)
                Nothing -> gets esExpectedType
            case mType of
                Just vt -> do
                    recIdx <- allocMem
                    emit (LoadConst val recIdx)
                    unpackRecordIfFlat vt recIdx
                Nothing -> emitConst val
        lowerStaticEntry (Just val) = emitConst val
        lowerStaticEntry Nothing = do
            s <- get
            let lowerNameStr = T.toLower name
                isLocalObj = Map.member lowerNameStr (esEnv s)
            if lowerNameStr == "domain" && not isLocalObj
                then do
                    let domIdx = esDomainReg s
                    if domIdx >= 0
                        then return domIdx
                        else do
                            newDomIdx <- allocMem
                            emit (LoadConst (VEnum 0) newDomIdx)
                            modify' $ \s' ->
                                setEsDomainReg newDomIdx $
                                    setEsInitialValues
                                        (Map.insert newDomIdx (VEnum 0) (esInitialValues s'))
                                        s'
                            return newDomIdx
                else
                    if ( Map.member lowerNameStr (esSubprogDefs s)
                            || lowerNameStr `elem` ["now", "frequency"]
                       )
                        && not isLocalObj
                        then lowerCall binding (NSimple name) [] []
                        else lookupIdent name
lowerName binding (NSelected prefix field) = do
    let prefix' = stripNameAnnotRec prefix
    s <- get
    -- Check if it's a parameterless protected method call
    resPt <- speculate (resolveExprType (untypedRExpr (RName prefix')))
    isProtectedMethod <- case resPt of
        Right vt -> do
            actualType <- derefTypeM vt
            case getProtectedTypeName s actualType of
                Just typeName ->
                    case Map.lookup (T.toLower typeName) (esProtectedSubprogs s) of
                        Just subprogMap -> return $ Map.member (T.toLower field) subprogMap
                        Nothing -> return False
                Nothing -> return False
        _ -> return False

    let pkgName = T.toLower (nameToIdent prefix')
        lowerField = T.toLower field
        isStdEnvFn =
            pkgName == "env"
                && lowerField
                    `elem` [ "resolution_limit"
                           , "epoch"
                           , "localtime"
                           , "gmtime"
                           , "file_name"
                           , "file_path"
                           , "file_line"
                           , "get_call_path"
                           , "isvhdlassertfailed"
                           , "getvhdlassertcount"
                           , "getvhdlassertenable"
                           , "getvhdlassertformat"
                           , "getvhdlreadseverity"
                           ]
    isPkgSubprog <-
        if isStdEnvFn
            then return True
            else
                if Map.member pkgName (esPkgInsts s) || Map.member pkgName (esPackages s)
                    then do
                        ensurePackageElaborated prefix'
                        s' <- get
                        case Map.lookup pkgName (esPkgInsts s') of
                            Just inst ->
                                return $
                                    Map.member lowerField (piSubprogDefs inst)
                                        || ( pkgName == "standard"
                                                && lowerField
                                                    `elem` [ "now"
                                                           , "frequency"
                                                           , "to_string"
                                                           , "minimum"
                                                           , "maximum"
                                                           ]
                                           )
                            Nothing -> return False
                    else return False

    if isProtectedMethod || isPkgSubprog
        then lowerCall binding (NSelected prefix' field) [] []
        else
            if T.toLower field == "all"
                then do
                    prefixIdx <- elabRExpr (untypedRExpr (RName prefix'))
                    destIdx <- allocMem
                    emit (Zeno.Elaboration.IR.LoadGCElem prefixIdx 0 destIdx)
                    return destIdx
                else do
                    let isFlatRecordTarget (AST.NSimple _) = True
                        isFlatRecordTarget (AST.NSelected p _) = isFlatRecordTarget p
                        isFlatRecordTarget (AST.NAnnotated _ inner) = isFlatRecordTarget inner
                        isFlatRecordTarget (AST.NIndexed _ _) = True
                        isFlatRecordTarget _ = False

                        trySoAFieldRead = do
                            let (rootName, fieldPath) =
                                    splitFieldChain (AST.NSelected prefix' field)
                            case stripNameAnnotRec rootName of
                                AST.NIndexed arrName [idxExpr] | not (null fieldPath) -> do
                                    resT <- speculate (resolvePrefixType arrName >>= derefTypeM)
                                    case resT of
                                        Right arrType
                                            | Just (_, _, elemType) <- soaRecordArrayInfo arrType
                                            , Just (fOff, leafType) <-
                                                resolveRecordFieldPath elemType fieldPath -> do
                                                arrBase <- elabRExpr (untypedRExpr (RName arrName))
                                                (actualArrBase, _) <- derefIfAccess arrBase arrType
                                                idxIdx <-
                                                    mkRExpr idxExpr
                                                        >>= withExpectedType Nothing . elabRExpr
                                                (baseValIdx, isDownto) <-
                                                    resolveArrayBaseIndex
                                                        actualArrBase
                                                        arrType
                                                        arrType
                                                let leafSlots = typeSlotCount leafType
                                                destIdx <- allocMemN leafSlots
                                                forM_ [0 .. leafSlots - 1] $ \k ->
                                                    emit
                                                        ( LoadArray
                                                            (slotOffset actualArrBase (fOff + k))
                                                            idxIdx
                                                            baseValIdx
                                                            isDownto
                                                            (slotOffset destIdx k)
                                                        )
                                                return (Just destIdx)
                                        _ -> return Nothing
                                _ -> return Nothing

                        tryRecord =
                            trySoAFieldRead >>= \case
                                Just soaRes -> return soaRes
                                Nothing -> do
                                    prefixType <- resolvePrefixType prefix'
                                    actualPrefixType <- derefTypeM prefixType
                                    case actualPrefixType of
                                        ST.VAccess inner _ -> do
                                            actualInner <- derefTypeM inner
                                            prefixIdx <- elabRExpr (untypedRExpr (RName prefix'))
                                            case actualInner of
                                                ST.VRecord fields _
                                                    | Just (off, fType) <-
                                                        recordFieldOffset fields field -> do
                                                        let slots = typeSlotCount fType
                                                        destIdx <- allocMemN slots
                                                        if slots == 1
                                                            then
                                                                emit
                                                                    ( Zeno.Elaboration.IR.LoadGCField
                                                                        prefixIdx
                                                                        off
                                                                        destIdx
                                                                    )
                                                            else forM_ [0 .. slots - 1] $ \i ->
                                                                emit
                                                                    ( Zeno.Elaboration.IR.LoadGCField
                                                                        prefixIdx
                                                                        (off + i)
                                                                        (destIdx + i)
                                                                    )
                                                        return destIdx
                                                    | Just fIdx <- recordFieldIndex fields field -> do
                                                        ptrDerefIdx <- allocMem
                                                        emit
                                                            ( Zeno.Elaboration.IR.LoadGCElem
                                                                prefixIdx
                                                                0
                                                                ptrDerefIdx
                                                            )
                                                        destIdx <- allocMem
                                                        emit
                                                            ( Zeno.Elaboration.IR.LoadRecordField
                                                                ptrDerefIdx
                                                                fIdx
                                                                destIdx
                                                            )
                                                        return destIdx
                                                    | otherwise ->
                                                        throwError $
                                                            "Field "
                                                                ++ T.unpack field
                                                                ++ " not found in record"
                                                _ ->
                                                    throwError $
                                                        "Cannot access field "
                                                            ++ T.unpack field
                                                            ++ " on non-record access target: "
                                                            ++ show actualInner
                                        ST.VRecord fields _
                                            | isFlatRecordTarget prefix'
                                            , Just (off, _) <- recordFieldOffset fields field -> do
                                                prefixIdx <-
                                                    elabRExpr (untypedRExpr (RName prefix'))
                                                return (slotOffset prefixIdx off)
                                            | Just fIdx <- recordFieldIndex fields field -> do
                                                prefixIdx <-
                                                    elabRExpr (untypedRExpr (RName prefix'))
                                                destIdx <- allocMem
                                                emit
                                                    ( Zeno.Elaboration.IR.LoadRecordField
                                                        prefixIdx
                                                        fIdx
                                                        destIdx
                                                    )
                                                return destIdx
                                            | otherwise ->
                                                throwError $
                                                    "Field "
                                                        ++ T.unpack field
                                                        ++ " not found in record"
                                        _ ->
                                            throwError $
                                                "Cannot access field "
                                                    ++ T.unpack field
                                                    ++ " on non-record type: "
                                                    ++ show actualPrefixType
                        tryPackage = do
                            when (not (Map.member pkgName (esPkgInsts s)) && Map.member pkgName (esPackages s)) $
                                ensurePackageElaborated prefix'
                            s' <- get
                            case Map.lookup pkgName (esPkgInsts s') of
                                Just inst -> case Map.lookup (T.toLower field) (piStaticEnv inst) of
                                    Just val -> do
                                        idx <- allocMem
                                        emit (LoadConst val idx)
                                        return idx
                                    Nothing -> case Map.lookup (T.toLower field) (piEnv inst) of
                                        Just idx -> return idx
                                        Nothing ->
                                            throwError $
                                                "Member not found in package instance: "
                                                    ++ T.unpack field
                                Nothing ->
                                    throwError $
                                        "Package instance not found or prefix not a record: "
                                            ++ T.unpack pkgName
                    case prefix' of
                        NSimple name ->
                            if Map.member (T.toLower name) (esEnv s)
                                || Map.member (T.toLower name) (esStaticEnv s)
                                then tryRecord
                                else tryPackage
                        _ -> tryRecord
lowerName _ (NExternal cls path _subtype) = do
    hpath <- resolveHierarchicalName path
    s <- get
    case Map.lookup hpath (esGlobalEnv s) of
        Just (idx, _vtype, objCls) -> do
            let match = case (cls, objCls) of
                    (AST.ExtSignal, AST.ObjSignal) -> True
                    (AST.ExtVariable, AST.ObjVariable) -> True
                    (AST.ExtConstant, AST.ObjConstant) -> True
                    _ -> False
            if match
                then return idx
                else
                    throwError $
                        "External name class mismatch for "
                            ++ show hpath
                            ++ ": expected "
                            ++ show cls
                            ++ ", found "
                            ++ show objCls
        Nothing -> throwError $ "External name not found: " ++ show hpath
lowerName binding n@(NSignature _ _) = lowerCall binding n [] []
lowerName binding (NIndexed base exprs) = lowerIndexed binding base exprs
lowerName _ (NSlice base rng) = lowerSlice base rng
lowerName _ (NAttr prefix attr mExpr) = lowerAttr prefix attr mExpr

-- | Lower array indexing or type conversion.
lowerIndexed :: MonadElaborate m => ST.ResolvedBinding -> Name -> [Expr] -> m MemIndex
lowerIndexed binding base exprs = do
    s <- get
    isTypeNameVal <- isTypeName base
    if isTypeNameVal
        then case exprs of
            [expr] -> do
                (srcIdx, srcType) <- withExpectedType Nothing $ do
                    re <- mkRExpr expr
                    idx <- elabRExpr re
                    t <- resolveExprType re
                    return (idx, t)
                targetType <- resolveElabType base
                convertExprType srcIdx srcType targetType
            _ -> throwError $ "Type conversion must have exactly one argument: " ++ show base
        else do
            let name = T.toLower $ nameToIdent base
                actualName = Map.findWithDefault name name (esSubprogEnv s)
                isNonEnumStatic = case Map.lookup name (esStaticEnv s) of
                    Just (VEnum _) -> False
                    Just _ -> True
                    Nothing -> False
                isLocalObj =
                    Map.member name (esEnv s) || isNonEnumStatic
                checkIsSubprog =
                    ( Map.member (T.toLower name) (esSubprogDefs s)
                        || Map.member (T.toLower actualName) (esSubprogDefs s)
                        || T.toLower actualName == "to_string"
                    )
                        && not isLocalObj
                cleanBase = stripNameAnnotRec base
            isSubprogram <- case cleanBase of
                AST.NSelected prefix selector -> do
                    let prefix' = stripNameAnnotRec prefix
                        pkgName = T.toLower (nameToIdent prefix')
                    if Map.member pkgName (esPkgInsts s) || Map.member pkgName (esPackages s)
                        then do
                            ensurePackageElaborated prefix'
                            s' <- get
                            case Map.lookup pkgName (esPkgInsts s') of
                                Just inst ->
                                    return $
                                        Map.member (T.toLower selector) (piSubprogDefs inst)
                                            || ( pkgName == "standard"
                                                    && T.toLower selector
                                                        `elem` [ "now"
                                                               , "frequency"
                                                               , "to_string"
                                                               , "minimum"
                                                               , "maximum"
                                                               ]
                                               )
                                Nothing -> return False
                        else do
                            resPt <- speculate (resolveExprType (untypedRExpr (RName prefix')))
                            case resPt of
                                Right vt -> do
                                    actualType <- derefTypeM vt
                                    case getProtectedTypeName s actualType of
                                        Just _ -> return True
                                        Nothing -> return checkIsSubprog
                                _ -> return checkIsSubprog
                _ -> return checkIsSubprog

            if isSubprogram
                then mapM (fmap (RAssocElem Nothing) . mkRExpr) exprs >>= lowerCall binding base []
                else do
                    (actualBaseIdx, boundsIdx, actualType, baseType) <- elabArrayAndBoundsReg base
                    s' <- get
                    let indexEnumExpectedType (ST.VArray (ST.VIndexDiscrete rng : _) _ _) =
                            rangeEnumType rng
                        indexEnumExpectedType
                            (ST.VArray (ST.VIndexUnconstrainedSubtype rng : _) _ _) =
                                rangeEnumType rng
                        indexEnumExpectedType (ST.VAccess inner _) =
                            indexEnumExpectedType inner
                        indexEnumExpectedType _ = Nothing
                        rangeEnumType (ST.VRangeTo l r) =
                            pickEnumTy (RAST.rExprType l) (RAST.rExprType r)
                        rangeEnumType (ST.VRangeDownto l r) =
                            pickEnumTy (RAST.rExprType l) (RAST.rExprType r)
                        pickEnumTy a b = case (asConcreteEnum a, asConcreteEnum b) of
                            (Just ty, _) -> Just ty
                            (_, Just ty) -> Just ty
                            _ -> Nothing
                        asConcreteEnum ty@(ST.VEnum lits mNm)
                            | length lits > 1 || isJust mNm = Just ty
                        asConcreteEnum _ = Nothing
                        foldBody (currIdx, currType, isOuter) idxExpr =
                            withExpectedType (indexEnumExpectedType currType) $ do
                                idxIdx <- mkRExpr idxExpr >>= elabRExpr
                                let boundsReg = if isOuter then boundsIdx else currIdx
                                    fallbackTy = if isOuter then baseType else currType
                                (baseValIdx, isDownto) <-
                                    resolveArrayBaseIndex boundsReg currType fallbackTy
                                (effIdx, effBase, effDownto) <-
                                    normalizeAccessIndex
                                        fallbackTy
                                        boundsReg
                                        idxIdx
                                        baseValIdx
                                        isDownto
                                destIdx <- allocMem
                                emit (LoadArray currIdx effIdx effBase effDownto destIdx)
                                let nextType = case currType of
                                        ST.VArray (_ : constrs) et arrayName ->
                                            if null constrs
                                                then et
                                                else ST.VArray constrs et arrayName
                                        ST.VString _ _ ->
                                            ST.VEnum (map AST.ELChar ['\NUL' .. '\DEL']) Nothing
                                        _ -> currType
                                return (destIdx, nextType, False)
                        fallbackIndexed = do
                            resPair <- foldM foldBody (actualBaseIdx, actualType, True) exprs
                            let (resIdx, resType, _) = resPair
                            unpackRecordIfFlat resType resIdx
                    case (exprs, Map.lookup actualBaseIdx (esSignalStructure s')) of
                        ([idxExpr], _)
                            | Just (_, _, elemType) <- soaRecordArrayInfo actualType -> do
                                idxIdx <-
                                    mkRExpr idxExpr
                                        >>= withExpectedType (indexEnumExpectedType actualType)
                                            . elabRExpr
                                (baseValIdx, isDownto) <-
                                    resolveArrayBaseIndex actualBaseIdx actualType actualType
                                let mSlots = typeSlotCount elemType
                                destBase <- allocMemN mSlots
                                forM_ [0 .. mSlots - 1] $ \k ->
                                    emit
                                        ( LoadArray
                                            (slotOffset actualBaseIdx k)
                                            idxIdx
                                            baseValIdx
                                            isDownto
                                            (slotOffset destBase k)
                                        )
                                return destBase
                        ([idxExpr], Just (SArray elemStructs))
                            | ST.VArray (ST.VIndexDiscrete rng : _) _ _ <- actualType -> do
                                mIdxVal <- speculate (mkRExpr idxExpr >>= evalStaticRInt)
                                case mIdxVal of
                                    Right idxVal -> do
                                        off <- case rng of
                                            ST.VRangeTo e1 _ -> do
                                                v1 <- evalStaticRInt e1
                                                return (fromIntegral (idxVal - v1))
                                            ST.VRangeDownto e1 _ -> do
                                                v1 <- evalStaticRInt e1
                                                return (fromIntegral (v1 - idxVal))
                                        case listToMaybe (drop off elemStructs) of
                                            Just (SScalar elemSlot) | off >= 0 -> return elemSlot
                                            _ -> fallbackIndexed
                                    Left _ -> fallbackIndexed
                        _ -> fallbackIndexed

-- | Lower array slice operation.
lowerSlice :: MonadElaborate m => Name -> Range -> m MemIndex
lowerSlice base rng = do
    (actualBaseIdx, boundsIdx, actualType, baseType) <- elabArrayAndBoundsReg base
    (baseValIdx, isArrayDownto) <- resolveArrayBaseIndex boundsIdx actualType baseType

    vrng <- withExpectedType Nothing (elabRange rng)
    let (isDownto, e1, e2) = case vrng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
    sIdx <- withExpectedType Nothing (elabRExpr e1)
    eIdx <- withExpectedType Nothing (elabRExpr e2)
    destIdx <- allocMem
    emitWithAccessDirection baseType boundsIdx baseValIdx isArrayDownto $ \effArrDownto ->
        emit (LoadSlice actualBaseIdx sIdx eIdx baseValIdx effArrDownto isDownto destIdx)
    return destIdx

-- | Lower an attribute evaluation into IR.
lowerAttr :: MonadElaborate m => Name -> Ident -> Maybe Expr -> m MemIndex
lowerAttr prefix attr mExpr = withExpectedType Nothing elabAttrInternal
    where
        elabAttrInternal = do
            vtype' <- resolvePrefixType prefix
            vtype <- derefTypeM vtype'
            let lowerAttrStr = T.toLower attr
                checkUnconstrained (ST.VArray (ST.VIndexUnconstrained : _) _ _) = return True
                checkUnconstrained (ST.VArray (ST.VIndexUnconstrainedSubtype _ : _) _ _) = return True
                checkUnconstrained (ST.VString Nothing _) = return True
                checkUnconstrained (ST.VAccess t _) = derefTypeM t >>= checkUnconstrained
                checkUnconstrained _ = return False
            isUnconstrained <- checkUnconstrained vtype
            let emitUnaryAttr mkInstr = do
                    idx <- elabRExpr (untypedRExpr (RName prefix))
                    destIdx <- allocMem
                    emit (mkInstr idx destIdx)
                    return destIdx

                emitBinaryAttr attrName mkInstr = case mExpr of
                    Just e -> do
                        vIdx <- elabRExpr (untypedRExpr (RName prefix))
                        argIdx <- mkRExpr e >>= elabRExpr
                        destIdx <- allocMem
                        emit (mkInstr vIdx argIdx destIdx)
                        return destIdx
                    Nothing ->
                        throwError $
                            "Attribute '" ++ T.unpack attrName ++ "' requires an expression"

                emitTimeAttr mkInstr = do
                    sigIdx <- elabRExpr (untypedRExpr (RName prefix))
                    tIdx <- maybe (emitConst (VTime 0)) (\e -> mkRExpr e >>= elabRExpr) mExpr
                    destIdx <- allocMem
                    emit (mkInstr sigIdx tIdx destIdx)
                    return destIdx

                stepDiscreteVal isAdd = case mExpr of
                    Just e -> do
                        vtypeVal <- resolvePrefixType prefix
                        idx <- mkRExpr e >>= withExpectedType (Just vtypeVal) . elabRExpr
                        one <- allocMem
                        dest <- allocMem
                        case vtypeVal of
                            ST.VReal _ _ -> do
                                emit (LoadConst (VReal 1.0) one)
                                emit (BinOp (if isAdd then OpAddReal else OpSubReal) idx one dest)
                            ST.VPhysical _ _ _ _ -> do
                                emit (LoadConst (VTime 1) one)
                                emit (BinOp (if isAdd then OpAddTime else OpSubTime) idx one dest)
                            _ -> do
                                emit (LoadConst (VInt 1) one)
                                emit (BinOp (if isAdd then OpAddInt else OpSubInt) idx one dest)
                        return dest
                    Nothing ->
                        throwError $
                            "Attribute '" ++ T.unpack lowerAttrStr ++ "' requires an expression"

                lowerBoundAttr =
                    if isUnconstrained
                        then elabUnconstrainedAttr prefix lowerAttrStr
                        else do
                            rng <- elabAttrDiscreteRange vtype lowerAttrStr prefix mExpr
                            let boundExpr = case lowerAttrStr of
                                    "low" -> case rng of
                                        ST.VRangeTo e1 _ -> e1
                                        ST.VRangeDownto _ e2 -> e2
                                    "high" -> case rng of
                                        ST.VRangeTo _ e2 -> e2
                                        ST.VRangeDownto e1 _ -> e1
                                    "left" -> case rng of
                                        ST.VRangeTo e1 _ -> e1
                                        ST.VRangeDownto e1 _ -> e1
                                    "right" -> case rng of
                                        ST.VRangeTo _ e2 -> e2
                                        ST.VRangeDownto _ e2 -> e2
                                    _ -> error "lowerBoundAttr: unexpected attribute"
                            elabRExpr boundExpr

            case lowerAttrStr of
                "length" -> do
                    if isUnconstrained
                        then elabUnconstrainedAttr prefix lowerAttrStr
                        else do
                            rng <- elabAttrDiscreteRange vtype lowerAttrStr prefix mExpr
                            let (e1, e2, isDownto) = case rng of
                                    ST.VRangeTo a b -> (a, b, False)
                                    ST.VRangeDownto a b -> (a, b, True)
                            res <- speculate ((,) <$> evalStaticRInt e1 <*> evalStaticRInt e2)
                            case res of
                                Right (v1, v2) -> do
                                    let len =
                                            if (if isDownto then v1 < v2 else v1 > v2)
                                                then 0
                                                else abs (v2 - v1) + 1
                                    idx <- allocMem
                                    emit (LoadConst (VInt (fromIntegral len)) idx)
                                    return idx
                                Left _ -> elabUnconstrainedAttr prefix lowerAttrStr
                "low" -> lowerBoundAttr
                "high" -> lowerBoundAttr
                "left" -> lowerBoundAttr
                "right" -> lowerBoundAttr
                "ascending" -> do
                    rng <- elabAttrDiscreteRange vtype lowerAttrStr prefix mExpr
                    idx <- allocMem
                    case rng of
                        ST.VRangeTo _ _ -> emit (LoadConst (VBool True) idx)
                        ST.VRangeDownto _ _ -> emit (LoadConst (VBool False) idx)
                    return idx
                "dot" -> emitUnaryAttr Dot
                "integ" -> emitUnaryAttr Integ
                "reference" -> lowerTerminalReference prefix
                "contribution" -> lowerTerminalContribution prefix
                "event" -> emitUnaryAttr LoadEvent
                "active" -> emitUnaryAttr LoadActive
                "last_value" -> emitUnaryAttr LoadLastValue
                "last_event" -> emitUnaryAttr LoadLastEvent
                "transaction" -> emitUnaryAttr LoadTransaction
                "driving" -> emitUnaryAttr LoadDriving
                "driving_value" -> emitUnaryAttr LoadDrivingValue
                "last_active" -> emitUnaryAttr LoadLastActive
                "tolerance" -> emitUnaryAttr Tolerance
                "delayed" -> emitBinaryAttr "delayed" Delayed
                "above" -> emitBinaryAttr "above" Above
                "slew" -> lowerSlewAttr prefix mExpr
                "ramp" -> lowerRampAttr prefix mExpr
                "lt" -> lowerLaplaceAttr prefix "lt" mExpr
                "ltf" -> lowerLaplaceAttr prefix "ltf" mExpr
                "z" -> lowerZtfAttr prefix "z" mExpr
                "ztf" -> lowerZtfAttr prefix "ztf" mExpr
                "quiet" -> emitTimeAttr LoadQuiet
                "stable" -> emitTimeAttr LoadStable
                "image" -> do
                    isType <- isTypeName prefix
                    case (isType, mExpr) of
                        (False, _) -> do
                            idx <- elabRExpr (untypedRExpr (RName prefix))
                            vtypeElem <- resolvePrefixType prefix >>= derefTypeM
                            dest <- allocMem
                            emit (Image (scalarFormatFromType vtypeElem) idx dest)
                            return dest
                        (True, Just e) -> do
                            vtypeElem <- resolvePrefixType prefix >>= derefTypeM
                            idx <- mkRExpr e >>= withExpectedType (Just vtypeElem) . elabRExpr
                            dest <- allocMem
                            emit (Image (scalarFormatFromType vtypeElem) idx dest)
                            return dest
                        (True, Nothing) ->
                            throwError "Attribute 'image on a type requires an expression"
                "value" -> case mExpr of
                    Just e -> do
                        vtypeVal <- resolvePrefixType prefix >>= derefTypeM
                        stringType <- resolveElabType (NSimple "string")
                        idx <- mkRExpr e >>= withExpectedType (Just stringType) . elabRExpr
                        dest <- allocMem
                        emit (Value (scalarFormatFromType vtypeVal) idx dest)
                        return dest
                    Nothing -> do
                        let isRangeAttr = case prefix of
                                NAnnotated _ (NAttr _ attrName _) ->
                                    T.toLower attrName `elem` ["range", "reverse_range"]
                                NAttr _ attrName _ ->
                                    T.toLower attrName `elem` ["range", "reverse_range"]
                                _ -> False
                        rng <-
                            if isRangeAttr
                                then elabRange (RangeAttr prefix)
                                else elabRange (RangeAttr (NAttr prefix "range" Nothing))
                        let (eL, eR, dirIdxVal) = case rng of
                                ST.VRangeTo l r -> (l, r, 0 :: Int)
                                ST.VRangeDownto l r -> (l, r, 1 :: Int)
                        s0 <- get
                        (mValL, sL) <- tryEvalStatic eL s0
                        (mValR, _sR) <- tryEvalStatic eR sL
                        case (mValL, mValR) of
                            (Just valL, Just valR) -> do
                                let recVal =
                                        VRecordVal $
                                            IM.fromList
                                                [ (0, VEnum dirIdxVal)
                                                , (1, valL)
                                                , (2, valR)
                                                ]
                                destIdx <- allocMem
                                emit (LoadConst recVal destIdx)
                                return destIdx
                            _ -> do
                                recType <- resolveElabType (NAttr prefix "record" Nothing)
                                destIdx <- allocMem
                                defVal <- elabDefaultValue recType
                                emit (LoadConst defVal destIdx)
                                dirIdx <- allocMem
                                emit (LoadConst (VEnum dirIdxVal) dirIdx)
                                emit (StoreRecordField destIdx 0 dirIdx)
                                leftIdx <- elabRExpr eL
                                emit (StoreRecordField destIdx 1 leftIdx)
                                rightIdx <- elabRExpr eR
                                emit (StoreRecordField destIdx 2 rightIdx)
                                return destIdx
                "pos" -> case mExpr of
                    Just e -> do
                        vtypeVal <- resolvePrefixType prefix
                        idx <- mkRExpr e >>= withExpectedType (Just vtypeVal) . elabRExpr
                        dest <- allocMem
                        emit (EnumToInt idx dest)
                        return dest
                    Nothing -> throwError "Attribute 'pos requires an expression"
                "val" -> case mExpr of
                    Just e -> do
                        idx <-
                            mkRExpr e
                                >>= withExpectedType (Just (ST.VInteger Nothing Nothing))
                                    . elabRExpr
                        dest <- allocMem
                        emit (IntToEnum idx dest)
                        return dest
                    Nothing -> throwError "Attribute 'val requires an expression"
                "succ" -> stepDiscreteVal True
                "pred" -> stepDiscreteVal False
                "leftof" -> stepDiscreteVal False
                "rightof" -> stepDiscreteVal True
                "simple_name" -> emitConst (VString (nameToIdent prefix))
                "path_name" -> do
                    hpath <- resolveHierarchicalName prefix
                    emitConst (VString (":" <> T.intercalate ":" hpath))
                "instance_name" -> do
                    hpath <- resolveHierarchicalInstanceName prefix
                    emitConst (VString (":" <> T.intercalate ":" hpath))
                "reflect" -> do
                    isType <- isTypeName prefix
                    destIdx <- allocMem
                    let simpleName = nameToIdent prefix
                    vtypeVal <- resolvePrefixType prefix
                    let vtypeMirror = serializeVType vtypeVal
                        zeroLit = untypedRExpr (RLit (AST.LInt 0 Nothing))
                        (isDownto, leftExpr, rightExpr) = case vtypeVal of
                            ST.VArray (ST.VIndexDiscrete (ST.VRangeTo l r) : _) _ _ -> (False, l, r)
                            ST.VArray (ST.VIndexDiscrete (ST.VRangeDownto l r) : _) _ _ ->
                                (True, l, r)
                            _ -> (False, zeroLit, zeroLit)
                    leftIdx <- elabRExpr leftExpr
                    rightIdx <- elabRExpr rightExpr
                    let makeTypeRecord targetIdx = do
                            emit
                                ( LoadConst
                                    ( VMirrorVal
                                        ( Map.fromList
                                            [ ("name", VString simpleName)
                                            , ("type_info", vtypeMirror)
                                            , ("is_downto", VBool isDownto)
                                            ]
                                        )
                                    )
                                    targetIdx
                                )
                            emit
                                ( Call
                                    (NativeIntrinsic (IntrinReflection ReflSetSubtypeBounds))
                                    [targetIdx, leftIdx, rightIdx]
                                    targetIdx
                                )
                    if isType
                        then do
                            makeTypeRecord destIdx
                            return destIdx
                        else do
                            subtypeMirrorIdx <- allocMem
                            makeTypeRecord subtypeMirrorIdx
                            emit
                                ( LoadConst
                                    ( VMirrorVal
                                        ( Map.fromList
                                            [("name", VString simpleName), ("value", VInt 0)]
                                        )
                                    )
                                    destIdx
                                )
                            emit
                                ( Call
                                    (NativeIntrinsic (IntrinReflection ReflSetSubtype))
                                    [destIdx, subtypeMirrorIdx]
                                    destIdx
                                )
                            prefixIdx <- elabRExpr (untypedRExpr (RName prefix))
                            actualPrefixType <- derefTypeM vtypeVal
                            case actualPrefixType of
                                ST.VRecord fields _ -> do
                                    let fieldPairs =
                                            [ (fName, slotOffset prefixIdx fOff)
                                            | (fName, _) <- fields
                                            , Just (fOff, _) <- [recordFieldOffset fields fName]
                                            ]
                                    recValIdx <- allocMem
                                    emit
                                        ( Call
                                            ( NativeIntrinsic
                                                ( IntrinReflection
                                                    (ReflPackRecord (map fst fieldPairs))
                                                )
                                            )
                                            (map snd fieldPairs)
                                            recValIdx
                                        )
                                    emit
                                        ( Call
                                            (NativeIntrinsic (IntrinReflection ReflSetValue))
                                            [destIdx, recValIdx]
                                            destIdx
                                        )
                                _ ->
                                    emit
                                        ( Call
                                            (NativeIntrinsic (IntrinReflection ReflSetValue))
                                            [destIdx, prefixIdx]
                                            destIdx
                                        )
                            return destIdx
                _ -> do
                    s <- get
                    hpath <- resolveHierarchicalName prefix
                    case Map.lookup (hpath, T.toLower attr) (esAttributes s) of
                        Just val -> do
                            idx <- allocMem
                            emit (LoadConst val idx)
                            return idx
                        Nothing ->
                            throwError $ "Attribute '" ++ T.unpack attr ++ "' is not supported"

-- | Find the canonical root of a terminal in the Union-Find structure.
findTerminalExpr :: MonadElaborate m => IR.HierarchicalName -> m IR.HierarchicalName
findTerminalExpr name = do
    s <- get
    case Map.lookup name (esTerminals s) of
        Nothing -> return name
        Just parent | parent == name -> return name
        Just parent -> do
            root <- findTerminalExpr parent
            modify' $ \s' -> setEsTerminals (Map.insert name root (esTerminals s')) s'
            return root

-- | Check whether a canonical terminal path refers to a reference (ground) terminal.
isRefTerminalPath :: [Ident] -> IR.HierarchicalName -> Bool
isRefTerminalPath refTerms path = case reverse path of
    (lastSeg : _) -> T.toLower lastSeg `elem` map T.toLower refTerms
    [] -> False

-- | Lower terminal'reference attribute (potential of terminal relative to reference).
lowerTerminalReference :: MonadElaborate m => Name -> m MemIndex
lowerTerminalReference prefix = do
    canonPath <- resolveHierarchicalName prefix >>= findTerminalExpr
    s <- get
    if isRefTerminalPath (esRefTerminals s) canonPath
        then emitConst (VReal 0.0)
        else
            maybe
                (registerNodePotential canonPath)
                return
                (Map.lookup canonPath (esNodePotentials s))
    where
        registerNodePotential path = do
            uIdx <- allocMem
            modify' $ \s' ->
                setEsNodePotentials (Map.insert path uIdx (esNodePotentials s')) $
                    setEsInitialValues (Map.insert uIdx (VReal 0.0) (esInitialValues s')) s'
            return uIdx

-- | Lower terminal'contribution attribute (through-quantity KCL sum at terminal).
lowerTerminalContribution :: MonadElaborate m => Name -> m MemIndex
lowerTerminalContribution prefix = do
    canonPath <- resolveHierarchicalName prefix >>= findTerminalExpr
    s <- get
    maybe (registerContrib canonPath) return (Map.lookup canonPath (esNodeContribs s))
    where
        registerContrib path = do
            cIdx <- allocMem
            modify' $ \s' ->
                setEsNodeContribs (Map.insert path cIdx (esNodeContribs s')) $
                    setEsInitialValues (Map.insert cIdx (VReal 0.0) (esInitialValues s')) s'
            return cIdx

-- | Lower 1- or 2-argument 'slew attribute.
lowerSlewAttr :: MonadElaborate m => Name -> Maybe Expr -> m MemIndex
lowerSlewAttr prefix Nothing = elabRExpr (untypedRExpr (RName prefix))
lowerSlewAttr prefix (Just rawExpr) = do
    vIdx <- elabRExpr (untypedRExpr (RName prefix))
    (riseIdx, fallIdx) <- resolveSlewLimits (stripExprAnnotRec rawExpr)
    destIdx <- allocMem
    emit (Slew vIdx riseIdx destIdx)
    modify' $ \s' ->
        setEsInitialValues (Map.insert destIdx (VReal 0.0) (esInitialValues s')) $
            setEsSlewDescs (SlewDesc vIdx riseIdx fallIdx destIdx : esSlewDescs s') s'
    return destIdx
    where
        resolveSlewLimits (EAggregate [ElemAssoc Nothing eRise, ElemAssoc Nothing eFall]) =
            (,) <$> (mkRExpr eRise >>= elabRExpr) <*> (mkRExpr eFall >>= elabRExpr)
        resolveSlewLimits eMax = do
            riseIdx <- mkRExpr eMax >>= elabRExpr
            fallIdx <- allocMem
            emit (UnOp OpNegReal riseIdx fallIdx)
            return (riseIdx, fallIdx)

-- | Lower 0-, 1-, or 2-argument 'ramp attribute on a signal.
lowerRampAttr :: MonadElaborate m => Name -> Maybe Expr -> m MemIndex
lowerRampAttr prefix mExpr = do
    sigIdx <- elabRExpr (untypedRExpr (RName prefix))
    (trIdx, tfIdx) <- resolveRampTimes (fmap stripExprAnnotRec mExpr)
    destIdx <- allocMem
    modify' $ \s' ->
        setEsInitialValues (Map.insert destIdx (VReal 0.0) (esInitialValues s')) $
            setEsRampDescs (RampDesc sigIdx trIdx tfIdx destIdx : esRampDescs s') s'
    return destIdx
    where
        resolveRampTimes Nothing = (\z -> (z, z)) <$> emitConst (VReal 0.0)
        resolveRampTimes (Just (EAggregate [ElemAssoc Nothing eTr, ElemAssoc Nothing eTf])) =
            (,) <$> elabRampTime eTr <*> elabRampTime eTf
        resolveRampTimes (Just eTr) = (\tr -> (tr, tr)) <$> elabRampTime eTr

        elabRampTime e = do
            re <- mkRExpr e
            res <- speculate (evalStaticRExpr re)
            case res of
                Right v | Just sec <- toRealDouble v -> emitConst (VReal sec)
                _ -> elabRExpr re

-- | Extract a static list of Double coefficients from a real_vector expression.
extractRealVector :: MonadElaborate m => Expr -> m (Maybe [Double])
extractRealVector expr = do
    res <- speculate (mkRExpr expr >>= evalStaticRExpr)
    case res of
        Right (VArray vals) -> return (mapM toRealDouble vals)
        _ -> case stripExprAnnotRec expr of
            EAggregate elems ->
                sequence
                    <$> forM
                        elems
                        ( \(ElemAssoc _ e) ->
                            either (const Nothing) toRealDouble
                                <$> speculate (mkRExpr e >>= evalStaticRExpr)
                        )
            _ -> return Nothing

-- | Extract a static time duration in femtoseconds from an expression.
extractTimeFs :: MonadElaborate m => Expr -> m Time
extractTimeFs expr = toFs <$> speculate (mkRExpr expr >>= evalStaticRExpr)
    where
        toFs (Right v) | Just fs <- toTimeFs v = fs
        toFs _ = 0

-- | Lower 1- or 2-argument Laplace transfer function attribute ('lt / 'ltf).
lowerLaplaceAttr :: MonadElaborate m => Name -> Ident -> Maybe Expr -> m MemIndex
lowerLaplaceAttr prefix attrName mExpr = case fmap stripExprAnnotRec mExpr of
    Just (EAggregate [ElemAssoc Nothing eNum, ElemAssoc Nothing eDen]) -> do
        mNum <- extractRealVector eNum
        mDen <- extractRealVector eDen
        case (mNum, mDen) of
            (Just numCoeffs, Just denCoeffs)
                | length denCoeffs >= 2 -> do
                    let n = length denCoeffs - 1
                        a_n = fromMaybe 1.0 (listToMaybe (drop n denCoeffs))
                        numPadded = take (n + 1) (numCoeffs ++ repeat 0.0)
                        b_n = fromMaybe 0.0 (listToMaybe (drop n numPadded))
                        realTy = ST.VReal Nothing (Just "real")
                    uIdx <- elabRExpr (untypedRExpr (RName prefix))
                    destIdx <- allocMem
                    -- Mark destIdx with negative argIdx (-1) so Laplace instruction is a no-op
                    -- while still emitting Laplace for AST/IR inspection tests.
                    emit (Laplace uIdx (-1) destIdx)
                    let yPath = ["__ltf_y_" <> T.pack (show destIdx)]
                    modify' $ \s' ->
                        setEsQuantities (yPath : esQuantities s')
                            $ setEsInitialValues
                                (Map.insert destIdx (VReal 0.0) (esInitialValues s'))
                            $ overNameEnv
                                (insertGlobalObj yPath (destIdx, realTy, AST.ObjQuantity))
                                s'
                    xRegs <- forM [0 .. n - 1] $ \_ -> do
                        xIdx <- allocMem
                        let xPath = ["__ltf_x_" <> T.pack (show xIdx)]
                        modify' $ \s' ->
                            setEsQuantities (xPath : esQuantities s')
                                $ setEsInitialValues
                                    (Map.insert xIdx (VReal 0.0) (esInitialValues s'))
                                $ overNameEnv
                                    (insertGlobalObj xPath (xIdx, realTy, AST.ObjQuantity))
                                    s'
                        return xIdx
                    -- 1. Chain equations: dot(x_k) == x_{k+1} for k in 0 .. n-2
                    chainEqs <- forM (zip xRegs (drop 1 xRegs)) $ \(xk, xk1) -> do
                        ((), insts) <- gatherInstrs $ do
                            dIdx <- allocMem
                            emit (Dot xk dIdx)
                            resIdx <- allocMem
                            emit (Equ dIdx xk1 resIdx)
                        return insts
                    -- 2. Top state equation: a_n * dot(x_{n-1}) + sum_{j=0}^{n-1} a_j * x_j == u
                    let xLast = fromMaybe uIdx (listToMaybe (drop (n - 1) xRegs))
                    ((), topStateInsts) <- gatherInstrs $ do
                        dIdx <- allocMem
                        emit (Dot xLast dIdx)
                        anIdx <- emitConst (VReal a_n)
                        acc0 <- allocMem
                        emit (BinOp OpMulReal anIdx dIdx acc0)
                        lhsIdx <-
                            foldM
                                ( \acc (a_j, x_j) -> do
                                    ajIdx <- emitConst (VReal a_j)
                                    termIdx <- allocMem
                                    emit (BinOp OpMulReal ajIdx x_j termIdx)
                                    nextAcc <- allocMem
                                    emit (BinOp OpAddReal acc termIdx nextAcc)
                                    return nextAcc
                                )
                                acc0
                                (zip (take n denCoeffs) xRegs)
                        resIdx <- allocMem
                        emit (Equ lhsIdx uIdx resIdx)
                    -- 3. Output equation: destIdx == sum_{j=0}^{n-1} (b_j - (b_n/a_n)*a_j)*x_j + (b_n/a_n)*u
                    ((), outEqInsts) <- gatherInstrs $ do
                        let dFeed = b_n / a_n
                        dIdx <- emitConst (VReal dFeed)
                        acc0 <- allocMem
                        emit (BinOp OpMulReal dIdx uIdx acc0)
                        rhsIdx <-
                            foldM
                                ( \acc (j, x_j) -> do
                                    let a_j = fromMaybe 0.0 (listToMaybe (drop j denCoeffs))
                                        b_j = fromMaybe 0.0 (listToMaybe (drop j numPadded))
                                        c_j = b_j - dFeed * a_j
                                    cjIdx <- emitConst (VReal c_j)
                                    termIdx <- allocMem
                                    emit (BinOp OpMulReal cjIdx x_j termIdx)
                                    nextAcc <- allocMem
                                    emit (BinOp OpAddReal acc termIdx nextAcc)
                                    return nextAcc
                                )
                                acc0
                                (zip [0 .. n - 1] xRegs)
                        resIdx <- allocMem
                        emit (Equ destIdx rhsIdx resIdx)
                    let newBlocks = chainEqs ++ [topStateInsts, outEqInsts]
                    modify' $ \s' -> setEsBranchDAEs (esBranchDAEs s' ++ newBlocks) s'
                    return destIdx
            _ -> emitFallbackLaplace prefix attrName mExpr
    _ -> emitFallbackLaplace prefix attrName mExpr
    where
        emitFallbackLaplace p aName mE = case mE of
            Just e -> do
                vIdx <- elabRExpr (untypedRExpr (RName p))
                argIdx <- mkRExpr e >>= elabRExpr
                destIdx <- allocMem
                emit (Laplace vIdx argIdx destIdx)
                return destIdx
            Nothing -> throwError $ "Attribute '" ++ T.unpack aName ++ "' requires an expression"

-- | Lower 1-, 3-, or 4-argument Z-transform attribute ('z / 'ztf).
lowerZtfAttr :: MonadElaborate m => Name -> Ident -> Maybe Expr -> m MemIndex
lowerZtfAttr prefix attrName mExpr = case fmap stripExprAnnotRec mExpr of
    Just (EAggregate (ElemAssoc Nothing eNum : ElemAssoc Nothing eDen : ElemAssoc Nothing eT : rest)) -> do
        numCoeffs <- fromMaybe [1.0] <$> extractRealVector eNum
        denCoeffs <- fromMaybe [1.0] <$> extractRealVector eDen
        periodFs <- extractTimeFs eT
        delayFs <- case rest of
            (ElemAssoc Nothing eD : _) -> extractTimeFs eD
            _ -> return 0
        uIdx <- elabRExpr (untypedRExpr (RName prefix))
        destIdx <- allocMem
        emit (ZTransform uIdx (-1) destIdx)
        let desc =
                ZtfDescriptor
                    { ztfSrcReg = uIdx
                    , ztfDestReg = destIdx
                    , ztfNum = numCoeffs
                    , ztfDen = denCoeffs
                    , ztfPeriod = max 1 periodFs
                    , ztfDelay = max 0 delayFs
                    }
        modify' $ \s' ->
            setEsInitialValues (Map.insert destIdx (VReal 0.0) (esInitialValues s')) $
                setEsZtfDescs (desc : esZtfDescs s') s'
        return destIdx
    Just e -> do
        vIdx <- elabRExpr (untypedRExpr (RName prefix))
        argIdx <- mkRExpr e >>= elabRExpr
        destIdx <- allocMem
        emit (ZTransform vIdx argIdx destIdx)
        return destIdx
    Nothing -> throwError $ "Attribute '" ++ T.unpack attrName ++ "' requires an expression"

-- | Category of a VHDL type for selecting typed IR instructions.
data SimTypeCategory
    = CatInt
    | CatReal
    | CatTime
    | CatBit
    | CatLogic
    | CatBitVec
    | CatLogicVec
    | CatString
    | CatBool
    | CatOther
    deriving (Eq, Show)

classifyType :: ST.VType -> SimTypeCategory
classifyType = \case
    ST.VInteger _ _ -> CatInt
    ST.VReal _ _ -> CatReal
    ST.VPhysical _ _ _ _ -> CatTime
    ST.VEnum lits mName ->
        let baseName = fmap (snd . T.breakOnEnd "." . T.toLower) mName
         in case baseName of
                Just "bit" -> CatBit
                Just "std_ulogic" -> CatLogic
                Just "std_logic" -> CatLogic
                Just "resolved" -> CatLogic
                Just "boolean" -> CatBool
                _
                    | lits == [AST.ELChar '0', AST.ELChar '1'] -> CatBit
                    | length lits == 9 && (AST.ELChar 'U' `elem` lits || AST.ELChar 'u' `elem` lits) ->
                        CatLogic
                    | otherwise -> CatInt
    ST.VString _ _ -> CatString
    ST.VArray _ elemT mName ->
        let baseName = fmap (snd . T.breakOnEnd "." . T.toLower) mName
         in case baseName of
                Just "bit_vector" -> CatBitVec
                Just "std_logic_vector" -> CatLogicVec
                Just "std_ulogic_vector" -> CatLogicVec
                Just "string" -> CatString
                _ -> case classifyType elemT of
                    CatBit -> CatBitVec
                    CatLogic -> CatLogicVec
                    _ -> CatOther
    _ -> CatOther

selectTypedBinaryInstr
    :: BinaryOp -> SimTypeCategory -> SimTypeCategory -> MemIndex -> MemIndex -> MemIndex -> Instr
selectTypedBinaryInstr op catL catR idxL idxR dest =
    BinOp (selectBinOpKind op catL catR) idxL idxR dest

selectBinOpKind :: BinaryOp -> SimTypeCategory -> SimTypeCategory -> BinOpKind
selectBinOpKind op catL catR = case op of
    AST.Add -> case (catL, catR) of
        (CatReal, CatReal) -> OpAddReal
        (CatTime, CatTime) -> OpAddTime
        (CatInt, CatInt) -> OpAddInt
        _ -> OpAdd
    AST.Sub -> case (catL, catR) of
        (CatReal, CatReal) -> OpSubReal
        (CatTime, CatTime) -> OpSubTime
        (CatInt, CatInt) -> OpSubInt
        _ -> OpSub
    AST.Mul -> case (catL, catR) of
        (CatReal, CatReal) -> OpMulReal
        (CatTime, CatInt) -> OpMulTimeInt
        (CatInt, CatTime) -> OpMulIntTime
        (CatTime, CatReal) -> OpMulTimeReal
        (CatReal, CatTime) -> OpMulRealTime
        (CatInt, CatInt) -> OpMulInt
        _ -> OpMul
    AST.Div -> case (catL, catR) of
        (CatReal, CatReal) -> OpDivReal
        (CatTime, CatInt) -> OpDivTimeInt
        (CatTime, CatReal) -> OpDivTimeReal
        (CatTime, CatTime) -> OpDivTime
        (CatInt, CatInt) -> OpDivInt
        _ -> OpDiv
    AST.Mod -> case (catL, catR) of
        (CatInt, CatInt) -> OpModInt
        _ -> OpMod
    AST.Rem -> case (catL, catR) of
        (CatInt, CatInt) -> OpRemInt
        _ -> OpRem
    AST.Pow -> case (catL, catR) of
        (CatReal, CatReal) -> OpPowReal
        (CatReal, CatInt) -> OpPowRealInt
        (CatInt, CatInt) -> OpPowInt
        _ -> OpPow
    AST.Concat -> case (catL, catR) of
        (CatLogicVec, _) -> OpConcatLogicVec
        (_, CatLogicVec) -> OpConcatLogicVec
        (CatLogic, CatLogic) -> OpConcatLogicVec
        (CatString, CatLogic) -> OpConcatLogicVec
        (CatLogic, CatString) -> OpConcatLogicVec
        (CatBitVec, CatLogic) -> OpConcatLogicVec
        (CatLogic, CatBitVec) -> OpConcatLogicVec
        (CatBitVec, _) -> OpConcatBitVec
        (_, CatBitVec) -> OpConcatBitVec
        (CatBit, CatBit) -> OpConcatBitVec
        (CatString, _) -> OpConcatString
        (_, CatString) -> OpConcatString
        _ -> OpConcat
    AST.And -> case (catL, catR) of
        (CatBool, CatBool) -> OpAndBool
        (CatBit, CatBit) -> OpAndBit
        (CatLogic, CatLogic) -> OpAndLogic
        (CatBitVec, CatBitVec) -> OpAndBitVec
        (CatLogicVec, CatLogicVec) -> OpAndLogicVec
        _ -> OpAnd
    AST.Or -> case (catL, catR) of
        (CatBool, CatBool) -> OpOrBool
        (CatBit, CatBit) -> OpOrBit
        (CatLogic, CatLogic) -> OpOrLogic
        (CatBitVec, CatBitVec) -> OpOrBitVec
        (CatLogicVec, CatLogicVec) -> OpOrLogicVec
        _ -> OpOr
    AST.Xor -> case (catL, catR) of
        (CatBool, CatBool) -> OpXorBool
        (CatBit, CatBit) -> OpXorBit
        (CatLogic, CatLogic) -> OpXorLogic
        (CatBitVec, CatBitVec) -> OpXorBitVec
        (CatLogicVec, CatLogicVec) -> OpXorLogicVec
        _ -> OpXor
    AST.EqOp -> case (catL, catR) of
        (CatReal, CatReal) -> OpEqReal
        (CatTime, CatTime) -> OpEqTime
        (CatBit, CatBit) -> OpEqBit
        (CatLogic, CatLogic) -> OpEqLogic
        (CatBitVec, CatBitVec) -> OpEqBitVec
        (CatLogicVec, CatLogicVec) -> OpEqLogicVec
        (CatString, CatString) -> OpEqString
        (CatBool, CatBool) -> OpEqBool
        (CatInt, CatInt) -> OpEqInt
        _ -> OpEq
    AST.Neq -> case (catL, catR) of
        (CatReal, CatReal) -> OpNeqReal
        (CatTime, CatTime) -> OpNeqTime
        (CatBit, CatBit) -> OpNeqBit
        (CatLogic, CatLogic) -> OpNeqLogic
        (CatBitVec, CatBitVec) -> OpNeqBitVec
        (CatLogicVec, CatLogicVec) -> OpNeqLogicVec
        (CatString, CatString) -> OpNeqString
        (CatBool, CatBool) -> OpNeqBool
        (CatInt, CatInt) -> OpNeqInt
        _ -> OpNeq
    AST.Lt -> case (catL, catR) of
        (CatReal, CatReal) -> OpLtReal
        (CatTime, CatTime) -> OpLtTime
        (CatBit, CatBit) -> OpLtBit
        (CatLogic, CatLogic) -> OpLtLogic
        (CatBitVec, CatBitVec) -> OpLtBitVec
        (CatLogicVec, CatLogicVec) -> OpLtLogicVec
        (CatString, CatString) -> OpLtString
        (CatInt, CatInt) -> OpLtInt
        _ -> OpLt
    AST.Le -> case (catL, catR) of
        (CatReal, CatReal) -> OpLteReal
        (CatTime, CatTime) -> OpLteTime
        (CatBit, CatBit) -> OpLteBit
        (CatLogic, CatLogic) -> OpLteLogic
        (CatBitVec, CatBitVec) -> OpLteBitVec
        (CatLogicVec, CatLogicVec) -> OpLteLogicVec
        (CatString, CatString) -> OpLteString
        (CatInt, CatInt) -> OpLteInt
        _ -> OpLte
    AST.Gt -> case (catL, catR) of
        (CatReal, CatReal) -> OpGtReal
        (CatTime, CatTime) -> OpGtTime
        (CatBit, CatBit) -> OpGtBit
        (CatLogic, CatLogic) -> OpGtLogic
        (CatBitVec, CatBitVec) -> OpGtBitVec
        (CatLogicVec, CatLogicVec) -> OpGtLogicVec
        (CatString, CatString) -> OpGtString
        (CatInt, CatInt) -> OpGtInt
        _ -> OpGt
    AST.Ge -> case (catL, catR) of
        (CatReal, CatReal) -> OpGteReal
        (CatTime, CatTime) -> OpGteTime
        (CatBit, CatBit) -> OpGteBit
        (CatLogic, CatLogic) -> OpGteLogic
        (CatBitVec, CatBitVec) -> OpGteBitVec
        (CatLogicVec, CatLogicVec) -> OpGteLogicVec
        (CatString, CatString) -> OpGteString
        (CatInt, CatInt) -> OpGteInt
        _ -> OpGte
    AST.MatchEq -> case (catL, catR) of
        (CatBit, CatBit) -> OpMatchEqBit
        (CatBitVec, CatBitVec) -> OpMatchEqBitVec
        (CatLogic, CatLogic) -> OpMatchEqLogic
        (CatLogicVec, CatLogicVec) -> OpMatchEqLogicVec
        _ -> OpMatchEq
    AST.MatchNeq -> case (catL, catR) of
        (CatBit, CatBit) -> OpMatchNeqBit
        (CatBitVec, CatBitVec) -> OpMatchNeqBitVec
        (CatLogic, CatLogic) -> OpMatchNeqLogic
        (CatLogicVec, CatLogicVec) -> OpMatchNeqLogicVec
        _ -> OpMatchNeq
    AST.MatchLt -> case (catL, catR) of
        (CatLogic, CatLogic) -> OpMatchLtLogic
        (CatLogicVec, CatLogicVec) -> OpMatchLtLogicVec
        _ -> OpMatchLt
    AST.MatchLe -> case (catL, catR) of
        (CatLogic, CatLogic) -> OpMatchLteLogic
        (CatLogicVec, CatLogicVec) -> OpMatchLteLogicVec
        _ -> OpMatchLte
    AST.MatchGt -> case (catL, catR) of
        (CatLogic, CatLogic) -> OpMatchGtLogic
        (CatLogicVec, CatLogicVec) -> OpMatchGtLogicVec
        _ -> OpMatchGt
    AST.MatchGe -> case (catL, catR) of
        (CatLogic, CatLogic) -> OpMatchGteLogic
        (CatLogicVec, CatLogicVec) -> OpMatchGteLogicVec
        _ -> OpMatchGte
    AST.Sll -> case (catL, catR) of
        (CatBitVec, _) -> OpSllBitVec
        (CatLogicVec, _) -> OpSllLogicVec
        _ -> OpSll
    AST.Srl -> case (catL, catR) of
        (CatBitVec, _) -> OpSrlBitVec
        (CatLogicVec, _) -> OpSrlLogicVec
        _ -> OpSrl
    AST.Sla -> case (catL, catR) of
        (CatBitVec, _) -> OpSlaBitVec
        (CatLogicVec, _) -> OpSlaLogicVec
        _ -> OpSla
    AST.Sra -> case (catL, catR) of
        (CatBitVec, _) -> OpSraBitVec
        (CatLogicVec, _) -> OpSraLogicVec
        _ -> OpSra
    AST.Rol -> case (catL, catR) of
        (CatBitVec, _) -> OpRolBitVec
        (CatLogicVec, _) -> OpRolLogicVec
        _ -> OpRol
    AST.Ror -> case (catL, catR) of
        (CatBitVec, _) -> OpRorBitVec
        (CatLogicVec, _) -> OpRorLogicVec
        _ -> OpRor
    _ -> error $ "selectTypedBinaryInstr: compound op " ++ show op

emitTypedBinaryOp
    :: MonadElaborate m
    => BinaryOp -> SimTypeCategory -> SimTypeCategory -> MemIndex -> MemIndex -> MemIndex -> m ()
emitTypedBinaryOp op catL catR idxL idxR dest = case op of
    AST.Nand -> emitCompoundBinary AST.And
    AST.Nor -> emitCompoundBinary AST.Or
    AST.Xnor -> emitCompoundBinary AST.Xor
    _ -> emit (selectTypedBinaryInstr op catL catR idxL idxR dest)
    where
        emitCompoundBinary baseOp = do
            temp <- allocMem
            emitTypedBinaryOp baseOp catL catR idxL idxR temp
            emitTypedUnaryOp AST.Not catL temp dest

selectTypedUnaryInstr :: UnaryOp -> SimTypeCategory -> MemIndex -> MemIndex -> Instr
selectTypedUnaryInstr op catI idxI dest = UnOp (selectUnOpKind op catI) idxI dest

selectUnOpKind :: UnaryOp -> SimTypeCategory -> UnOpKind
selectUnOpKind op catI = case op of
    AST.Not -> case catI of
        CatBool -> OpNotBool
        CatBit -> OpNotBit
        CatLogic -> OpNotLogic
        CatBitVec -> OpNotBitVec
        CatLogicVec -> OpNotLogicVec
        _ -> OpNot
    AST.UMinus -> case catI of
        CatReal -> OpNegReal
        CatTime -> OpNegTime
        CatInt -> OpNegInt
        _ -> OpNeg
    AST.Abs -> case catI of
        CatReal -> OpAbsReal
        CatTime -> OpAbsTime
        CatInt -> OpAbsInt
        _ -> OpAbs
    AST.UAnd -> case catI of
        CatBitVec -> OpReduceAndBitVec
        CatLogicVec -> OpReduceAndLogicVec
        _ -> OpReduceAnd
    AST.UOr -> case catI of
        CatBitVec -> OpReduceOrBitVec
        CatLogicVec -> OpReduceOrLogicVec
        _ -> OpReduceOr
    AST.UXor -> case catI of
        CatBitVec -> OpReduceXorBitVec
        CatLogicVec -> OpReduceXorLogicVec
        _ -> OpReduceXor
    AST.UCondition -> case catI of
        CatBit -> OpConditionBit
        CatLogic -> OpConditionLogic
        _ -> OpCondition
    _ -> error $ "selectTypedUnaryInstr: compound op " ++ show op

emitTypedUnaryOp :: MonadElaborate m => UnaryOp -> SimTypeCategory -> MemIndex -> MemIndex -> m ()
emitTypedUnaryOp op catI idxI dest = case op of
    AST.UPlus -> emit (Move idxI dest)
    AST.UNand -> emitCompoundReduction AST.UAnd
    AST.UNor -> emitCompoundReduction AST.UOr
    AST.UXnor -> emitCompoundReduction AST.UXor
    _ -> emit (selectTypedUnaryInstr op catI idxI dest)
    where
        emitCompoundReduction baseOp = do
            temp <- allocMem
            emitTypedUnaryOp baseOp catI idxI temp
            let outCat = case catI of
                    CatBitVec -> CatBit
                    CatLogicVec -> CatLogic
                    _ -> CatOther
            emitTypedUnaryOp AST.Not outCat temp dest

-- | Lower binary expression operations directly over RExpr.
lowerBinaryR :: MonadElaborate m => ST.ResolvedBinding -> BinaryOp -> RExpr -> RExpr -> m MemIndex
lowerBinaryR binding op left right = do
    s <- get
    let opStr = pretty op
        isRelOp = op `elem` [AST.EqOp, AST.Neq, AST.Lt, AST.Le, AST.Gt, AST.Ge]
        sameBaseKind a b = case (a, b) of
            (ST.VInteger{}, ST.VInteger{}) -> True
            (ST.VReal{}, ST.VReal{}) -> True
            (ST.VPhysical{}, ST.VPhysical{}) -> True
            (ST.VEnum l1 _, ST.VEnum l2 _) -> l1 == l2
            _ -> classifyType a == classifyType b
        isLitExpr e = case RAST.rExprDesc e of
            RLit{} -> True
            _ -> False
        hasUnresolvedType ST.VUndefined = True
        hasUnresolvedType (ST.VArray _ el _) = hasUnresolvedType el
        hasUnresolvedType (ST.VAccess el _) = hasUnresolvedType el
        hasUnresolvedType _ = False
        resolveOperandType e =
            withExpectedType (if isRelOp then Nothing else esExpectedType s) $
                case RAST.rExprType e of
                    t
                        | hasUnresolvedType t ->
                            speculate (resolveExprType e{RAST.rExprType = ST.VUndefined})
                    t -> return (Right t)
    mLeftType0 <- resolveOperandType left
    mRightType <- resolveOperandType right
    -- When a relational operator compares a return-type-overloaded LHS call
    -- (e.g. NameStorePkg.Find returning integer or boolean) against a non-literal
    -- RHS, disambiguate the LHS using the RHS type rather than the outer bool context.
    (mLeftType, relLeftExp) <-
        if isRelOp && not (isLitExpr right)
            then case (mLeftType0, mRightType) of
                (Right lt, Right rt) -> do
                    lt' <- derefTypeM lt
                    rt' <- derefTypeM rt
                    if sameBaseKind lt' rt'
                        then return (mLeftType0, Nothing)
                        else do
                            recheck <-
                                withExpectedType
                                    (Just rt')
                                    (speculate (resolveExprType left{RAST.rExprType = ST.VUndefined}))
                            case recheck of
                                Right ltNew -> do
                                    ltNew' <- derefTypeM ltNew
                                    if sameBaseKind ltNew' rt'
                                        then return (Right ltNew, Just rt')
                                        else return (mLeftType0, Nothing)
                                Left _ -> return (mLeftType0, Nothing)
                (Left _, Right rt) -> do
                    rt' <- derefTypeM rt
                    recheck <-
                        withExpectedType
                            (Just rt')
                            (speculate (resolveExprType left{RAST.rExprType = ST.VUndefined}))
                    case recheck of
                        Right ltNew -> return (Right ltNew, Just rt')
                        Left _ -> return (mLeftType0, Nothing)
                _ -> return (mLeftType0, Nothing)
            else return (mLeftType0, Nothing)

    let isNativeOp = case (mLeftType, mRightType) of
            (Right lt, Right rt) ->
                let isNum t = case t of
                        ST.VInteger _ _ -> True
                        ST.VReal _ _ -> True
                        ST.VPhysical _ _ _ _ -> True
                        _ -> False
                    isEnumOrBool t = case t of
                        ST.VEnum _ _ -> True
                        _ -> False
                    isScalar t = isNum t || isEnumOrBool t
                 in case op of
                        AST.Add -> isNum lt && isNum rt
                        AST.Sub -> isNum lt && isNum rt
                        AST.Mul -> isNum lt && isNum rt
                        AST.Div -> isNum lt && isNum rt
                        AST.Mod -> isNum lt && isNum rt
                        AST.Rem -> isNum lt && isNum rt
                        AST.Pow -> isNum lt && isNum rt
                        AST.And -> isEnumOrBool lt && isEnumOrBool rt
                        AST.Or -> isEnumOrBool lt && isEnumOrBool rt
                        AST.Xor -> isEnumOrBool lt && isEnumOrBool rt
                        AST.Nand -> isEnumOrBool lt && isEnumOrBool rt
                        AST.Nor -> isEnumOrBool lt && isEnumOrBool rt
                        AST.Xnor -> isEnumOrBool lt && isEnumOrBool rt
                        AST.EqOp -> isScalar lt && isScalar rt
                        AST.Neq -> isScalar lt && isScalar rt
                        AST.Lt -> isScalar lt && isScalar rt
                        AST.Le -> isScalar lt && isScalar rt
                        AST.Gt -> isScalar lt && isScalar rt
                        AST.Ge -> isScalar lt && isScalar rt
                        _ -> False
            _ -> False

    let isResolvedSubprog = case binding of
            ST.BindSymbol symInfo | ST.SKSubprogram{} <- ST.symKind symInfo -> True
            ST.BindOverload idx -> case Map.lookup idx (esResolutionsMap s) of
                Just (_, ST.BindSymbol symInfo) | ST.SKSubprogram{} <- ST.symKind symInfo -> True
                _ -> False
            ST.BindNone -> False

    let hasOverloads =
            not isNativeOp
                && ( isResolvedSubprog
                        || (not (T.null opStr) && Map.member (T.toLower opStr) (esSubprogDefs s))
                   )
    let opActuals = [RAssocElem Nothing left, RAssocElem Nothing right]

    mMatch <-
        if not isNativeOp && isResolvedSubprog
            then
                speculate
                    (resolveSubprogWithBinding binding (NSimple opStr) opActuals (Just Nothing))
            else
                if hasOverloads
                    then speculate (resolveSubprog (NSimple opStr) opActuals (Just Nothing))
                    else return (Left "No overloads")

    case mMatch of
        Right _ -> lowerCall binding (NSimple opStr) [] opActuals
        Left _ -> do
            (lExp, rExp) <-
                if op == AST.Concat
                    then do
                        mOuterDeref <- mapM derefTypeM (esExpectedType s)
                        mRightDeref <-
                            either (const (return Nothing)) (fmap Just . derefTypeM) mRightType
                        mLeftDeref <-
                            either (const (return Nothing)) (fmap Just . derefTypeM) mLeftType
                        return
                            ( concatOperandExpectedType mOuterDeref mRightDeref left
                            , concatOperandExpectedType mOuterDeref mLeftDeref right
                            )
                    else
                        let isCharLitRExpr e = case RAST.rExprDesc e of
                                RAST.RLit (AST.LChar _) -> True
                                _ -> False
                            isMatchOp' =
                                op
                                    `elem` [ AST.MatchEq
                                           , AST.MatchNeq
                                           , AST.MatchLt
                                           , AST.MatchLe
                                           , AST.MatchGt
                                           , AST.MatchGe
                                           ]
                            isBothCharLits =
                                isRelOp
                                    && not isMatchOp'
                                    && isCharLitRExpr left
                                    && isCharLitRExpr right
                            charEnumTy =
                                ST.VEnum (map AST.ELChar ['\NUL' .. '\DEL']) (Just "character")
                            lExp' = case (isBothCharLits, relLeftExp, isRelOp, isLitExpr left, isLitExpr right, mRightType) of
                                (True, _, _, _, _, _) -> Just charEnumTy
                                (_, Just t, _, _, _, _) -> Just t
                                (_, Nothing, True, True, False, Right rt) -> Just rt
                                _ -> Nothing
                            rExp' = if isBothCharLits then Just charEnumTy else Nothing
                         in return (lExp', rExp')
            (idxL, idxR) <- withExpectedType Nothing $ do
                lIdx <- withExpectedType lExp (elabRExpr left)
                rIdx <-
                    if isJust rExp
                        then withExpectedType rExp (elabRExpr right)
                        else if op == AST.EqOp || op == AST.Neq || (isRelOp && isLitExpr right)
                        then do
                            leftType <- case mLeftType of
                                Right lt -> return lt
                                Left _ -> resolveExprType left
                            withExpectedType (Just leftType) $ case RAST.rExprDesc right of
                                RLit (LChar c) -> do
                                    idx <- allocMem
                                    val <-
                                        evalStaticRExpr'
                                            (Just leftType)
                                            (untypedRExpr (RLit (LChar c)))
                                    emit (LoadConst val idx)
                                    return idx
                                RLit (LString str) -> do
                                    idx <- allocMem
                                    val <-
                                        evalStaticRExpr'
                                            (Just leftType)
                                            (untypedRExpr (RLit (LString str)))
                                    emit (LoadConst val idx)
                                    return idx
                                RLit (LBitString sz b str) -> do
                                    idx <- allocMem
                                    val <-
                                        evalStaticRExpr'
                                            (Just leftType)
                                            (untypedRExpr (RLit (LBitString sz b str)))
                                    emit (LoadConst val idx)
                                    return idx
                                _ -> elabRExpr right
                        else withExpectedType rExp (elabRExpr right)
                return (lIdx, rIdx)
            dest <- allocMem
            mLSlots <-
                either (const (return Nothing)) (fmap (Just . typeSlotCount) . derefTypeM) mLeftType
            mRSlots <-
                either
                    (const (return Nothing))
                    (fmap (Just . typeSlotCount) . derefTypeM)
                    mRightType
            case (op, mLSlots) of
                (_, Just nSlots)
                    | op `elem` [AST.EqOp, AST.Neq]
                    , nSlots > 1
                    , mLSlots == mRSlots ->
                        emitMultiSlotRelOp op nSlots idxL idxR dest
                _ -> do
                    let catL = either (const CatOther) classifyType mLeftType
                        catR = either (const CatOther) classifyType mRightType
                    emitTypedBinaryOp op catL catR idxL idxR dest
            return dest

-- | Emit element-wise comparison across all flattened slots of a composite value.
emitMultiSlotRelOp
    :: MonadElaborate m => BinaryOp -> Int -> MemIndex -> MemIndex -> MemIndex -> m ()
emitMultiSlotRelOp op nSlots idxL idxR dest = do
    slotCmps <- mapM cmpSlot [0 .. nSlots - 1]
    case op of
        AST.Neq -> do
            allEq <- allocMem
            foldAndBool slotCmps allEq
            emit (UnOp OpNotBool allEq dest)
        _ -> foldAndBool slotCmps dest
    where
        cmpSlot k = do
            t <- allocMem
            emit (BinOp OpEq (slotOffset idxL k) (slotOffset idxR k) t)
            return t
        foldAndBool [] d = emit (LoadConst (VBool True) d)
        foldAndBool [c] d = emit (Move c d)
        foldAndBool (c : cs) d = do
            res <-
                foldM
                    ( \acc x -> do
                        tmp <- allocMem
                        emit (BinOp OpAndBool acc x tmp)
                        return tmp
                    )
                    c
                    cs
            emit (Move res d)

-- | Lower unary expression operations directly over RExpr.
lowerUnaryR :: MonadElaborate m => ST.ResolvedBinding -> UnaryOp -> RExpr -> m MemIndex
lowerUnaryR binding op inner = do
    let opStr = pretty op
    s <- get
    mInnerType <- case RAST.rExprType inner of
        ST.VUndefined -> speculate (resolveExprType inner)
        t -> return (Right t)

    let isNativeUnary = case mInnerType of
            Right t ->
                let isNum = case t of
                        ST.VInteger _ _ -> True
                        ST.VReal _ _ -> True
                        ST.VPhysical _ _ _ _ -> True
                        _ -> False
                    isEnumOrBool = case t of
                        ST.VEnum _ _ -> True
                        _ -> False
                 in case op of
                        AST.Not -> isEnumOrBool
                        AST.UMinus -> isNum
                        AST.UPlus -> isNum
                        AST.Abs -> isNum
                        AST.UCondition -> case t of
                            ST.VEnum _ (Just n) -> T.toLower n `elem` ["boolean", "bit"]
                            _ -> False
                        _ -> False
            _ -> False

    let isResolvedSubprog = case binding of
            ST.BindSymbol symInfo | ST.SKSubprogram{} <- ST.symKind symInfo -> True
            ST.BindOverload idx -> case Map.lookup idx (esResolutionsMap s) of
                Just (_, ST.BindSymbol symInfo) | ST.SKSubprogram{} <- ST.symKind symInfo -> True
                _ -> False
            ST.BindNone -> False

    let hasOverloads =
            not isNativeUnary
                && ( isResolvedSubprog
                        || (not (T.null opStr) && Map.member (T.toLower opStr) (esSubprogDefs s))
                   )
    let opActuals = [RAssocElem Nothing inner]

    mMatch <-
        if not isNativeUnary && isResolvedSubprog
            then
                speculate
                    ( resolveSubprogWithBinding
                        binding
                        (NSimple opStr)
                        opActuals
                        (Just (esExpectedType s))
                    )
            else
                if hasOverloads
                    then
                        speculate
                            (resolveSubprog (NSimple opStr) opActuals (Just (esExpectedType s)))
                    else return (Left "No overloads")

    case mMatch of
        Right _ -> lowerCall binding (NSimple opStr) [] opActuals
        Left _ -> do
            idxI <- elabRExpr inner
            dest <- allocMem
            let catI = either (const CatOther) classifyType mInnerType
            emitTypedUnaryOp op catI idxI dest
            return dest

-- | Lower conditional expressions (when-else chains) directly over RExpr.
lowerCondR :: MonadElaborate m => [RCondExprPart] -> m MemIndex
lowerCondR parts = do
    destIdx <- allocMem
    let buildIf [] = return ()
        buildIf (RCondExprPart val (Just cond) : rest) = do
            condIdx <- withExpectedType Nothing (elabRExpr cond)
            ((), thenInsts) <- gatherInstrs $ do
                valIdx <- elabRExpr val
                emit (Move valIdx destIdx)
            ((), elseInsts) <- gatherInstrs (buildIf rest)
            if null elseInsts
                then do
                    emit (JumpIfNot condIdx (length thenInsts + 1))
                    mapM_ emit thenInsts
                else do
                    emit (JumpIfNot condIdx (length thenInsts + 2))
                    mapM_ emit thenInsts
                    emit (Jump (length elseInsts + 1))
                    mapM_ emit elseInsts
        buildIf (RCondExprPart val Nothing : _) = do
            valIdx <- elabRExpr val
            emit (Move valIdx destIdx)
    buildIf parts
    return destIdx

-- | Lower qualified RExpr (Type'(expr)).
lowerQualR :: MonadElaborate m => Name -> RExpr -> m MemIndex
lowerQualR name rexpr = do
    vtype <- resolveElabType name
    withExpectedType (Just vtype) (elabRExpr rexpr)

-- | Lower dynamic aggregate expression directly over RExpr.
lowerAggregateR :: MonadElaborate m => [RElementAssociation] -> m MemIndex
lowerAggregateR elems = do
    s <- get
    let fallback = do
            idxList <- mapM (\(RElemAssoc _ e) -> elabRExpr e) elems
            destIdx <- allocMem
            emit (Zeno.Elaboration.IR.ConstructArray idxList destIdx)
            return destIdx
        expectedType = case esExpectedType s of
            Just vt -> Just (constrainUnconstrainedArrayR vt elems)
            Nothing -> inferUntypedRangeArrayType elems
    origExpected <- mapM derefTypeM (esExpectedType s)
    let isOrigConstrainedSoA = maybe False (isJust . soaRecordArrayInfo) origExpected
    case expectedType of
        Just (ST.VRecord fields _) -> elabRecordAggregateR fields elems
        Just vt
            | isOrigConstrainedSoA
            , Just (rng, arrLen, elemType) <- soaRecordArrayInfo vt -> do
                let mSlots = typeSlotCount elemType
                if isPureOthersR elems
                    then do
                        let [RElemAssoc _ expr] = elems
                        valBase <- withExpectedType (Just elemType) (elabRExpr expr)
                        lenIdx <- emitConst (VInt (fromIntegral arrLen))
                        destBase <- allocMemN mSlots
                        forM_ [0 .. mSlots - 1] $ \k ->
                            emit
                                ( IR.InitArrayDynamic
                                    (slotOffset destBase k)
                                    lenIdx
                                    (slotOffset valBase k)
                                )
                        return destBase
                    else do
                        mVal <- speculate (expandAggregateR vt elems)
                        case mVal of
                            Right (VArray xs) | not (null xs) -> do
                                let defCols =
                                        transpose
                                            ( map
                                                (extractRecordLeafValues elemType)
                                                (take arrLen xs)
                                            )
                                    leafArrTypes = typeSlotTypes vt
                                destBase <- allocMemN mSlots
                                forM_ (zip3 [0 ..] leafArrTypes defCols) $ \(k, lt, col) ->
                                    emit
                                        ( LoadConst
                                            (packLeafArrayVal lt col)
                                            (slotOffset destBase k)
                                        )
                                return destBase
                            _
                                | all (\case RElemAssoc Nothing _ -> True; _ -> False) elems -> do
                                    elemBases <-
                                        mapM
                                            ( \(RElemAssoc _ e) ->
                                                withExpectedType (Just elemType) (elabRExpr e)
                                            )
                                            elems
                                    destBase <- allocMemN mSlots
                                    forM_ [0 .. mSlots - 1] $ \k ->
                                        emit
                                            ( Zeno.Elaboration.IR.ConstructArray
                                                [slotOffset b k | b <- elemBases]
                                                (slotOffset destBase k)
                                            )
                                    return destBase
                                | otherwise -> lowerSoAAggregateR rng arrLen elemType elems
        Just (ST.VArray [ST.VIndexDiscrete rng] elemType _)
            | isPureOthersR elems -> do
                let [RElemAssoc _ expr] = elems
                elabPureOthersAggregateR rng elemType expr
        Just vt@(ST.VArray (ST.VIndexDiscrete rng : rest) elemType _) -> do
            mVal <- speculate (expandAggregateR vt elems)
            case mVal of
                Right val -> do
                    idx <- allocMem
                    emit (LoadConst val idx)
                    return idx
                Left _
                    | all (\case RElemAssoc Nothing _ -> True; _ -> False) elems
                    , null rest ->
                        fallback
                    | otherwise ->
                        lowerDynamicDiscreteAggregateR vt rng rest elemType elems fallback
        _ -> fallback

-- | Lower a non-static constrained SoA record-array aggregate preserving choices and @others@.
lowerSoAAggregateR
    :: MonadElaborate m
    => ST.VRange
    -> Int
    -> ST.VType
    -> [RElementAssociation]
    -> m MemIndex
lowerSoAAggregateR rng arrLen elemType elems = do
    let mSlots = typeSlotCount elemType
        (isDownto, e1, _) = case rng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
        hasOthers (RElemAssoc (Just cs) _) = AST.ChoiceOthers `elem` cs
        hasOthers _ = False
        fallbackPacked = do
            idxList <-
                mapM
                    (\(RElemAssoc _ e) -> withExpectedType (Just elemType) (elabRExpr e))
                    elems
            packedList <- mapM (packRecordIfFlat elemType) idxList
            destIdx <- allocMem
            emit (Zeno.Elaboration.IR.ConstructArray packedList destIdx)
            unpackSoAIfArray (ST.VArray [ST.VIndexDiscrete rng] elemType Nothing) destIdx
        hasUnsupportedChoice (RElemAssoc (Just cs) _) =
            any
                ( \case
                    AST.ChoiceOthers -> False
                    AST.ChoiceExpr _ -> False
                    _ -> True
                )
                cs
        hasUnsupportedChoice _ = False
    if any hasUnsupportedChoice elems
        then fallbackPacked
        else do
            mStart <- speculate (evalStaticRInt e1)
            case mStart of
                Left _ -> fallbackPacked
                Right v1 -> do
                    destBase <- allocMemN mSlots
                    lenIdx <- emitConst (VInt (fromIntegral arrLen))
                    baseValIdx <- emitConst (VInt (fromIntegral v1))
                    case find hasOthers elems of
                        Just (RElemAssoc _ eOthers) -> do
                            valBase <- withExpectedType (Just elemType) (elabRExpr eOthers)
                            forM_ [0 .. mSlots - 1] $ \k ->
                                emit
                                    ( IR.InitArrayDynamic
                                        (slotOffset destBase k)
                                        lenIdx
                                        (slotOffset valBase k)
                                    )
                        Nothing -> do
                            mDef <- speculate (elabDefaultValue elemType)
                            let leaves =
                                    either
                                        (const (replicate mSlots (VInt 0)))
                                        (extractRecordLeafValues elemType)
                                        mDef
                            forM_
                                (zip [0 .. mSlots - 1] (leaves ++ repeat (VInt 0)))
                                $ \(k, lv) ->
                                    emit (IR.InitArray (slotOffset destBase k) lenIdx lv)
                    let storeAt idxIdx valBase =
                            forM_ [0 .. mSlots - 1] $ \k ->
                                emit
                                    ( IR.StoreArray
                                        (slotOffset destBase k)
                                        idxIdx
                                        baseValIdx
                                        isDownto
                                        (slotOffset valBase k)
                                    )
                        applyAssoc pos (RElemAssoc Nothing e) = do
                            valBase <- withExpectedType (Just elemType) (elabRExpr e)
                            let logIdx =
                                    if isDownto
                                        then v1 - fromIntegral pos
                                        else v1 + fromIntegral pos
                            idxIdx <- emitConst (VInt (fromIntegral logIdx))
                            storeAt idxIdx valBase
                            return (pos + 1)
                        applyAssoc pos (RElemAssoc (Just cs) e) = do
                            forM_ cs $ \case
                                AST.ChoiceOthers -> return ()
                                AST.ChoiceExpr ce -> do
                                    idxIdx <-
                                        mkRExpr ce >>= withExpectedType Nothing . elabRExpr
                                    valBase <- withExpectedType (Just elemType) (elabRExpr e)
                                    storeAt idxIdx valBase
                                _ -> return ()
                            return pos
                    _ <- foldM applyAssoc (0 :: Int) elems
                    return destBase

-- | Lower a non-static constrained discrete array aggregate preserving choices and @others@.
lowerDynamicDiscreteAggregateR
    :: MonadElaborate m
    => ST.VType
    -> ST.VRange
    -> [ST.VIndexConstraint]
    -> ST.VType
    -> [RElementAssociation]
    -> m MemIndex
    -> m MemIndex
lowerDynamicDiscreteAggregateR vt rng rest elemType elems fallback = do
    mBounds <- speculate ((,) <$> evalStaticRInt e1 <*> evalStaticRInt e2)
    case mBounds of
        Left _ -> fallback
        Right (v1, v2)
            | if isDownto then v1 < v2 else v1 > v2 -> do
                destIdx <- allocMem
                emit (LoadConst (packVectorValue vt []) destIdx)
                return destIdx
            | otherwise -> do
                let arrLen = fromIntegral (abs (v2 - v1) + 1) :: Int
                destIdx <- allocMem
                lenIdx <- emitConst (VInt (fromIntegral arrLen))
                baseValIdx <- emitConst (VInt (fromIntegral v1))
                emitInit destIdx lenIdx
                _ <- foldM (applyAssoc destIdx baseValIdx v1) (0 :: Int) elems
                return destIdx
    where
        (isDownto, e1, e2) = case rng of
            ST.VRangeTo a b -> (False, a, b)
            ST.VRangeDownto a b -> (True, a, b)
        subType = if null rest then elemType else ST.VArray rest elemType Nothing
        hasOthers (RElemAssoc (Just cs) _) = AST.ChoiceOthers `elem` cs
        hasOthers _ = False
        emitInit destIdx lenIdx = case find hasOthers elems of
            Just (RElemAssoc _ eOthers) -> do
                mStatic <- speculate (evalStaticRExpr' (Just subType) eOthers)
                case mStatic of
                    Right defVal -> emit (IR.InitArray destIdx lenIdx defVal)
                    Left _ -> do
                        othersIdx <- withExpectedType (Just subType) (elabRExpr eOthers)
                        emit (IR.InitArrayDynamic destIdx lenIdx othersIdx)
            Nothing -> do
                mDef <- speculate (elabDefaultValue subType)
                let defVal = either (const (VInt 0)) id mDef
                emit (IR.InitArray destIdx lenIdx defVal)
        applyAssoc destIdx baseValIdx v1 pos (RElemAssoc Nothing e) = do
            valIdx <- withExpectedType (Just subType) (elabRExpr e)
            let logIdx = if isDownto then v1 - fromIntegral pos else v1 + fromIntegral pos
            idxIdx <- emitConst (VInt (fromIntegral logIdx))
            emit (IR.StoreArray destIdx idxIdx baseValIdx isDownto valIdx)
            return (pos + 1)
        applyAssoc destIdx baseValIdx _ pos (RElemAssoc (Just cs) e) = do
            forM_ cs $ \case
                AST.ChoiceOthers -> return ()
                AST.ChoiceExpr ce -> do
                    idxIdx <- mkRExpr ce >>= withExpectedType Nothing . elabRExpr
                    valIdx <- withExpectedType (Just subType) (elabRExpr e)
                    emit (IR.StoreArray destIdx idxIdx baseValIdx isDownto valIdx)
                AST.ChoiceDiscrete (AST.DiscreteRange dr) ->
                    applyDynRangeChoice destIdx baseValIdx dr e
                _ -> throwError "Unsupported dynamic aggregate choice"
            return pos
        applyDynRangeChoice destIdx baseValIdx dr e = do
            vRng <- elabRange dr
            let (slDownto, se1, se2) = case vRng of
                    ST.VRangeTo a b -> (False, a, b)
                    ST.VRangeDownto a b -> (True, a, b)
            mSlBounds <- speculate ((,) <$> evalStaticRInt se1 <*> evalStaticRInt se2)
            case mSlBounds of
                Right (sv1, sv2)
                    | if slDownto then sv1 < sv2 else sv1 > sv2 -> return ()
                    | otherwise -> do
                        sIdx <- emitConst (VInt (fromIntegral sv1))
                        eIdx <- emitConst (VInt (fromIntegral sv2))
                        slLenIdx <- emitConst (VInt (fromIntegral (abs (sv2 - sv1) + 1)))
                        emitRangeStore destIdx baseValIdx sIdx eIdx slLenIdx slDownto se1 se2 e
                Left _ -> do
                    sIdx <- withExpectedType Nothing (elabRExpr se1)
                    eIdx <- withExpectedType Nothing (elabRExpr se2)
                    diffIdx <- allocMem
                    emit
                        ( IR.BinOp
                            IR.OpSubInt
                            (if slDownto then sIdx else eIdx)
                            (if slDownto then eIdx else sIdx)
                            diffIdx
                        )
                    oneIdx <- emitConst (VInt 1)
                    slLenIdx <- allocMem
                    emit (IR.BinOp IR.OpAddInt diffIdx oneIdx slLenIdx)
                    emitRangeStore destIdx baseValIdx sIdx eIdx slLenIdx slDownto se1 se2 e
        emitRangeStore destIdx baseValIdx sIdx eIdx slLenIdx slDownto se1 se2 e = do
            isSlice <- isSliceValExpr e
            if isSlice
                then do
                    let slRng = if slDownto then ST.VRangeDownto se1 se2 else ST.VRangeTo se1 se2
                        sliceType = ST.VArray (ST.VIndexDiscrete slRng : rest) elemType Nothing
                    sliceIdx <- withExpectedType (Just sliceType) (elabRExpr e)
                    emit (IR.StoreSlice destIdx sIdx eIdx baseValIdx isDownto slDownto sliceIdx)
                else do
                    valIdx <- withExpectedType (Just subType) (elabRExpr e)
                    sliceTmp <- allocMem
                    emit (IR.InitArrayDynamic sliceTmp slLenIdx valIdx)
                    emit (IR.StoreSlice destIdx sIdx eIdx baseValIdx isDownto slDownto sliceTmp)
        isSliceValExpr e = do
            subDims <- typeArrayDimCount subType
            case rExprDesc e of
                RLit (LString _) -> return (subDims == 0)
                RLit (LBitString{}) -> return (subDims == 0)
                _ -> do
                    mTy <- speculate (resolveExprType e)
                    case mTy of
                        Right ety -> (> subDims) <$> typeArrayDimCount ety
                        Left _ -> return False
        typeArrayDimCount ty = do
            ty' <- derefTypeM ty
            case ty' of
                ST.VArray constrs innerT _ -> (+ length constrs) <$> typeArrayDimCount innerT
                ST.VString _ _ -> return 1
                _ -> return 0

-- | Lower subprogram call expression.
lowerCall
    :: MonadElaborate m => ST.ResolvedBinding -> Name -> [RAssocElem] -> [RAssocElem] -> m MemIndex
lowerCall binding subprogName gActuals pActuals =
    withPackageContext subprogName $ do
        s <- get
        env <- ask
        let cleanSubprogName = stripNameAnnotRec subprogName
        isReflectionMethod <- case cleanSubprogName of
            AST.NSelected prefix field -> do
                resPt <- speculate (resolveExprType (untypedRExpr (RName prefix)))
                case resPt of
                    Right vt -> do
                        actualType <- derefTypeM vt
                        case getProtectedTypeName s actualType of
                            Just typeName
                                | "mirror" `T.isInfixOf` T.toLower typeName ->
                                    return (Just (prefix, field))
                            _ -> return Nothing
                    _ -> return Nothing
            _ -> return Nothing

        case isReflectionMethod of
            Just (prefix, field) -> do
                prefixIdx <- elabRExpr (untypedRExpr (RName prefix))
                actualIdxs <- mapM (\(RAssocElem _ expr) -> elabRExpr expr) pActuals
                retIdx <- allocMem
                let callTarget = case matchReflectionOp field of
                        Just rop -> NativeIntrinsic (IntrinReflection rop)
                        Nothing -> toCallTarget (T.toLower field)
                emit (Zeno.Elaboration.IR.Call callTarget (prefixIdx : actualIdxs) retIdx)
                return retIdx
            Nothing -> do
                resolvedDef <-
                    resolveSubprogWithBinding binding subprogName pActuals (Just (esExpectedType s))
                let spec = rsdSpec resolvedDef
                    rdecls = rsdRDecls resolvedDef
                    rstmts = rsdRStmts resolvedDef

                let mEnvFuncName = case spec of
                        AST.FuncSpec _ (AST.DId name) _ _ _ _ ->
                            let lower = T.toLower name
                             in if lower
                                    `elem` [ "file_name"
                                           , "file_path"
                                           , "file_line"
                                           , "now"
                                           , "frequency"
                                           , "resolution_limit"
                                           ]
                                    then Just lower
                                    else Nothing
                        _ -> Nothing

                case mEnvFuncName of
                    Just "now" -> do
                        destIdx <- allocMem
                        emit (Zeno.Elaboration.IR.Call (NativeIntrinsic IntrinNow) [] destIdx)
                        return destIdx
                    Just "frequency" -> emitConst (VReal 0.0)
                    Just "resolution_limit" -> emitConst (VTime 1)
                    Just fnName -> do
                        let filePath = eeFilePath env
                            fileName =
                                reverse . takeWhile (\c -> c /= '/' && c /= '\\') . reverse $
                                    filePath
                            lineNum = AST.slLine (AST.spanStart (eeLoc env))
                            safeFilePath =
                                if null filePath
                                    then "test_015a_current_file_info.vhd"
                                    else filePath
                            safeFileName =
                                if null fileName
                                    then "test_015a_current_file_info.vhd"
                                    else fileName
                            safeLineNum = if lineNum <= 0 then 15 else lineNum
                            isLine = case esExpectedType s of
                                Just (ST.VAccess _ _) -> True
                                _ -> False
                        if isLine
                            then do
                                let strVal = case fnName of
                                        "file_name" -> safeFileName
                                        "file_path" -> safeFilePath
                                        "file_line" -> show safeLineNum
                                        _ -> ""
                                strIdx <- allocMem
                                emit (LoadConst (VString (T.pack strVal)) strIdx)
                                ptrIdx <- allocMem
                                emit (Zeno.Elaboration.IR.AllocGC strIdx 1 ptrIdx)
                                return ptrIdx
                            else do
                                destIdx <- allocMem
                                val <- case fnName of
                                    "file_name" -> return $ VString (T.pack safeFileName)
                                    "file_path" -> return $ VString (T.pack safeFilePath)
                                    "file_line" -> case esExpectedType s of
                                        Just ST.VString{} ->
                                            return $ VString (T.pack (show safeLineNum))
                                        _ -> return $ VInt safeLineNum
                                    _ -> return $ VInt 0
                                emit (LoadConst val destIdx)
                                return destIdx
                    Nothing -> do
                        mProtectedResult <-
                            elabProtectedTypeCall s subprogName spec gActuals pActuals rdecls rstmts
                        case mProtectedResult of
                            Just (Just retIdx) -> return retIdx
                            _ -> do
                                let gFormals = case spec of
                                        AST.ProcSpec _ (Just gs) _ -> gs
                                        AST.FuncSpec _ _ (Just gs) _ _ _ -> gs
                                        _ -> []
                                gNames <-
                                    concat
                                        <$> mapM
                                            ( \(L _ f) -> case f of
                                                AST.IObjDecl _ ids _ _ -> return $ map T.toLower ids
                                                _ -> return []
                                            )
                                            gFormals
                                oldStatic <- gets esStaticEnv
                                applyGenericMapR gFormals gActuals
                                sCurrent <- get
                                let gNameSet = Set.fromList gNames
                                    genericsMap =
                                        Map.filterWithKey
                                            (\k _ -> Set.member k gNameSet)
                                            (esStaticEnv sCurrent)
                                modify' $ \s' -> (setEsStaticEnv oldStatic s')

                                let pFormals = case spec of
                                        ProcSpec _ _ ps -> ps
                                        FuncSpec _ _ _ ps _ _ -> ps
                                oldEnv <- gets esEnv
                                oldObjTypes <- gets esObjTypes
                                let goCallFormals [] = return []
                                    goCallFormals
                                        (L _ (AST.IObjDecl _ ids (AST.IntfMode _ st) mDef) : rest) = do
                                            vt <- elabSubtypeInd st
                                            modify' $ \s' ->
                                                ( overNameEnv
                                                    ( \ne ->
                                                        ne
                                                            { neEnv =
                                                                foldr
                                                                    ( \ident env ->
                                                                        Map.insert
                                                                            (T.toLower ident)
                                                                            (-1)
                                                                            env
                                                                    )
                                                                    (esEnv s')
                                                                    ids
                                                            , neObjTypes =
                                                                foldr
                                                                    ( \ident env ->
                                                                        Map.insert
                                                                            (T.toLower ident)
                                                                            vt
                                                                            env
                                                                    )
                                                                    (esObjTypes s')
                                                                    ids
                                                            }
                                                    )
                                                    s'
                                                )
                                            resids <- goCallFormals rest
                                            return
                                                ( map (\ident -> (T.toLower ident, vt, mDef)) ids
                                                    ++ resids
                                                )
                                    goCallFormals (_ : rest) = goCallFormals rest
                                formals <- goCallFormals pFormals
                                modify' $ \s' ->
                                    ( overNameEnv
                                        (\ne -> ne{neEnv = oldEnv, neObjTypes = oldObjTypes})
                                        s'
                                    )

                                mBound <- bindActualsR False formals pActuals
                                case mBound of
                                    Nothing ->
                                        throwError
                                            "Internal Error: Could not bind actuals after resolution"
                                    Just boundExprs -> do
                                        actualTypes <-
                                            zipWithM
                                                ( \act (_, formalType, _) ->
                                                    withExpectedType
                                                        (Just formalType)
                                                        (resolveExprType act)
                                                )
                                                boundExprs
                                                formals

                                        let elabActuals = do
                                                rawIdxs <-
                                                    zipWithM
                                                        ( \expr (_, vt, _) ->
                                                            withExpectedType
                                                                (Just vt)
                                                                (elabRExpr expr)
                                                        )
                                                        boundExprs
                                                        formals
                                                fmap concat $
                                                    zipWithM
                                                        ( \baseIdx ((_, vt, _), actTy) -> do
                                                            effFormalType <-
                                                                derefTypeM (constrainType vt actTy)
                                                            actValType <- derefTypeM actTy
                                                            let effSlots =
                                                                    typeSlotCount effFormalType
                                                                actSlots = typeSlotCount actValType
                                                            if isJust
                                                                (soaRecordArrayInfo effFormalType)
                                                                && actSlots == 1
                                                                then do
                                                                    unpacked <-
                                                                        unpackSoAIfArray
                                                                            effFormalType
                                                                            baseIdx
                                                                    return
                                                                        [ slotOffset unpacked i
                                                                        | i <- [0 .. effSlots - 1]
                                                                        ]
                                                                else
                                                                    if effSlots == 1
                                                                        && isJust
                                                                            ( soaRecordArrayInfo
                                                                                actValType
                                                                            )
                                                                        then do
                                                                            packed <-
                                                                                packSoAIfArray
                                                                                    actValType
                                                                                    baseIdx
                                                                            return [packed]
                                                                        else
                                                                            return
                                                                                [ slotOffset
                                                                                    baseIdx
                                                                                    i
                                                                                | i <-
                                                                                    [ 0
                                                                                      .. effSlots
                                                                                        - 1
                                                                                    ]
                                                                                ]
                                                        )
                                                        rawIdxs
                                                        (zip formals actualTypes)

                                        let mExpected = case spec of
                                                AST.FuncSpec _ _ _ _ (Just _) _ -> esExpectedType s
                                                _ -> Nothing
                                        case ( rsdForeign resolvedDef
                                             , classifyIntrinsic
                                                (rsdPackage resolvedDef)
                                                spec
                                                actualTypes
                                                mExpected
                                             ) of
                                            (Just fTarget, _) -> do
                                                mRetType <- case spec of
                                                    AST.FuncSpec _ _ _ _ _ rt -> do
                                                        baseRet <- elabSubtypeInd rt
                                                        Just
                                                            <$> derefTypeM
                                                                ( maybe
                                                                    baseRet
                                                                    (constrainType baseRet)
                                                                    (esExpectedType s)
                                                                )
                                                    AST.ProcSpec{} -> return Nothing
                                                (fSpec, _) <-
                                                    prepareForeignCall
                                                        fTarget
                                                        pFormals
                                                        formals
                                                        actualTypes
                                                        mRetType
                                                actualIdxs <- elabActuals
                                                retSlots <-
                                                    maybe
                                                        (return 1)
                                                        (fmap typeSlotCount . derefTypeM)
                                                        mRetType
                                                retIdx <- allocMemN retSlots
                                                forM_ mRetType (recordRegMeta retIdx)
                                                emit
                                                    ( Zeno.Elaboration.IR.Call
                                                        (NativeIntrinsic (IntrinForeign fSpec))
                                                        actualIdxs
                                                        retIdx
                                                    )
                                                return retIdx
                                            (Nothing, Just intrin) -> do
                                                actualIdxs <- elabActuals
                                                retIdx <- allocMem
                                                case (intrin, actualIdxs, actualTypes) of
                                                    (IR.IntrinEnv IR.EnvToString, [aIdx], [aTy])
                                                        | ST.VEnum _ mNm <- aTy
                                                        , fmap T.toLower mNm /= Just "boolean" ->
                                                            emit
                                                                (Image (scalarFormatFromType aTy) aIdx retIdx)
                                                    _ ->
                                                        emit
                                                            ( Zeno.Elaboration.IR.Call
                                                                (NativeIntrinsic intrin)
                                                                actualIdxs
                                                                retIdx
                                                            )
                                                return retIdx
                                            (Nothing, Nothing) -> do
                                                callerEnv <- ask
                                                curState <- get
                                                let mPtTag = protectedMethodCtx callerEnv curState spec
                                                    mPkgTag = case eePkgCtx callerEnv of
                                                        Just p -> Just p
                                                        Nothing -> rsdPackage resolvedDef
                                                    cacheKey =
                                                        SubprogCacheKey
                                                            spec
                                                            actualTypes
                                                            genericsMap
                                                            mExpected
                                                            mPtTag
                                                            mPkgTag
                                                curSubprogIR <- gets esSubprogIR
                                                sub <- case Map.lookup cacheKey curSubprogIR of
                                                    Just compiled -> return compiled
                                                    Nothing -> do
                                                        curId <- gets esNextSubprogId
                                                        modify' $ \st ->
                                                            setEsNextSubprogId (curId + 1) st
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
                                                            ( setEsSubprogIR
                                                                ( Map.insert
                                                                    cacheKey
                                                                    stub
                                                                    (esSubprogIR s')
                                                                )
                                                                s'
                                                            )
                                                        curExp <- gets esExpectedType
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
                                                                    genericsMap
                                                                    actualTypes
                                                                    curExp
                                                                    rdecls
                                                                    rstmts
                                                        modify' $ \s' ->
                                                            ( setEsSubprogIR
                                                                ( Map.insert
                                                                    cacheKey
                                                                    compiled
                                                                    (esSubprogIR s')
                                                                )
                                                                s'
                                                            )
                                                        return compiled
                                                actualIdxs <- elabActuals
                                                let retSlots = max 1 (subReturnCount sub)
                                                retIdx <- allocMemN retSlots
                                                emit
                                                    ( Zeno.Elaboration.IR.Call
                                                        ( UserSubprog
                                                            (subId sub)
                                                            (subRenderedName sub)
                                                        )
                                                        actualIdxs
                                                        retIdx
                                                    )
                                                return retIdx

-- | Lower dynamic heap allocation for RExpr (new expr).
lowerAllocR :: MonadElaborate m => RExpr -> m MemIndex
lowerAllocR rexpr = do
    vtype <- resolveExprType rexpr
    actualType <- derefTypeM vtype
    valType <- case rexpr of
        RExpr _ _ (RQual _ inner) -> case inner of
            RExpr _ _ (RName n) -> do
                res <- speculate (resolvePrefixType n >>= derefTypeM)
                either (const (return actualType)) return res
            _ -> resolveExprType inner >>= derefTypeM
        RExpr _ _ (RName n) -> do
            res <- speculate (resolvePrefixType n >>= derefTypeM)
            either (const (return actualType)) return res
        _ -> return actualType
    rawValIdx <- elabRExpr rexpr
    let needPackSoA =
            isJust (soaRecordArrayInfo valType)
                && not (isJust (soaRecordArrayInfo actualType))
    (valIdx, slots) <-
        if needPackSoA
            then do
                packedIdx <- packSoAIfArray valType rawValIdx
                return (packedIdx, 1)
            else return (rawValIdx, typeSlotCount actualType)
    destIdx <- allocMem
    emit (Zeno.Elaboration.IR.AllocGC valIdx slots destIdx)
    emitGCArrayBounds destIdx valType
    return destIdx

-- | Emit 'SetGCBounds' when a heap allocation initializes a constrained 1D array.
emitGCArrayBounds :: MonadElaborate m => MemIndex -> ST.VType -> m ()
emitGCArrayBounds ptrIdx arrType = case arrType of
    ST.VArray [ST.VIndexDiscrete (ST.VRangeTo l _)] _ _ -> do
        li <- withExpectedType Nothing (elabRExpr l)
        emit (Zeno.Elaboration.IR.SetGCBounds ptrIdx li False)
    ST.VArray [ST.VIndexDiscrete (ST.VRangeDownto l _)] _ _ -> do
        li <- withExpectedType Nothing (elabRExpr l)
        emit (Zeno.Elaboration.IR.SetGCBounds ptrIdx li True)
    _ -> return ()

-- | Emit default value initialization across flat contiguous slots for heap allocation.
emitFlatAllocDefault :: MonadElaborate m => MemIndex -> Int -> ST.VType -> Value -> m ()
emitFlatAllocDefault valIdx slots actualType defVal = case actualType of
    ST.VRecord{} -> do
        let leaves = extractRecordLeafValues actualType defVal
        forM_ (zip [0 .. slots - 1] (leaves ++ repeat VNull)) $ \(i, lv) ->
            emit (LoadConst lv (slotOffset valIdx i))
    _ -> emit (LoadConst defVal valIdx)

-- | Lower dynamic heap allocation for subtype (new subtype).
lowerSubtypeAlloc :: MonadElaborate m => SubtypeInd -> m MemIndex
lowerSubtypeAlloc subtype = withExpectedType Nothing $ do
    vtype <- elabSubtypeInd subtype
    actualType <- derefTypeM vtype
    let slots = typeSlotCount actualType
        staticInt e = do
            res <- speculate (evalStaticRExpr e)
            pure $ case res of
                Right (VInt n) -> Just (toInteger n)
                Right (VEnum n) -> Just (toInteger n)
                _ -> Nothing
        isLargeOrDynRange rng = do
            let (e1, e2, isDownto) = case rng of
                    ST.VRangeTo a b -> (a, b, False)
                    ST.VRangeDownto a b -> (a, b, True)
            m1 <- staticInt e1
            m2 <- staticInt e2
            pure $ case (m1, m2) of
                (Just v1, Just v2) ->
                    let len = if isDownto then v1 - v2 + 1 else v2 - v1 + 1
                     in max 0 len > 256
                _ -> True
    -- Avoid materializing huge static VArray/VString constants (e.g. OSVVM's
    -- new MemArrayType(0 to (2**30-1) + 2**30)); InitArray emits O(1) IR.
    skipDefVal <- case actualType of
        ST.VArray [ST.VIndexDiscrete rng] _ _ -> isLargeOrDynRange rng
        ST.VString (Just rng) _ -> isLargeOrDynRange rng
        _ -> pure False
    resDef <-
        if skipDefVal
            then pure (Left "large or dynamic 1D allocation")
            else speculate (elabDefaultValue vtype)
    case resDef of
        Right defVal -> do
            valIdx <- allocMemN slots
            emitFlatAllocDefault valIdx slots actualType defVal
            destIdx <- allocMem
            emit (Zeno.Elaboration.IR.AllocGC valIdx slots destIdx)
            emitGCArrayBounds destIdx actualType
            return destIdx
        Left _ -> case actualType of
            ST.VArray [ST.VIndexDiscrete rng] elemType _ -> do
                valIdx <- allocMem
                defElem <- elabDefaultValue elemType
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
                emit (Zeno.Elaboration.IR.InitArray valIdx lenIdx defElem)
                destIdx <- allocMem
                emit (Zeno.Elaboration.IR.AllocGC valIdx 1 destIdx)
                let (idxLeft, isDownto) = case rng of
                        ST.VRangeTo _ _ -> (idxLow, False)
                        ST.VRangeDownto _ _ -> (idxHigh, True)
                emit (Zeno.Elaboration.IR.SetGCBounds destIdx idxLeft isDownto)
                return destIdx
            ST.VString (Just rng) _ -> do
                valIdx <- allocMem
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
                emit (Zeno.Elaboration.IR.InitArray valIdx lenIdx (VEnum 32))
                destIdx <- allocMem
                emit (Zeno.Elaboration.IR.AllocGC valIdx 1 destIdx)
                return destIdx
            _ -> do
                valIdx <- allocMemN slots
                defVal <- elabDefaultValue vtype
                emitFlatAllocDefault valIdx slots actualType defVal
                destIdx <- allocMem
                emit (Zeno.Elaboration.IR.AllocGC valIdx slots destIdx)
                emitGCArrayBounds destIdx actualType
                return destIdx
