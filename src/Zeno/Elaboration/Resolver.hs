{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.Resolver
-- Description : Name resolution implementation for VHDL-AMS elaboration.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements name resolution logic, resolving identifiers,
-- selected names, indexed names, slices, and attributes to their memory
-- index, value type, and object class.
module Zeno.Elaboration.Resolver
    ( resolveNameInfoImpl
    )
where

import Control.Applicative (asum, (<|>))
import Control.Monad (zipWithM)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask)
import Control.Monad.State (get)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.List (inits)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import Data.Traversable (mapM)
-- Zeno Modules
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR (Value (..))
import Zeno.Elaboration.Types
    ( ElabEnv (..)
    , GlobalObjInfo
    , MonadElaborate (..)
    , PkgInstance (..)
    , esEnv
    , esExpectedType
    , esGlobalEnv
    , esGlobalIndex
    , esObjTypes
    , esPackages
    , esPkgInsts
    , esStaticEnv
    , esTypeEnv
    )
import Zeno.Elaboration.Utils
    ( derefTypeM
    , elabRange
    , ensurePackageElaborated
    , nameToIdent
    , simplifyRange
    , speculate
    , stripLibraryPrefix
    , stripNameAnnotRec
    )
import Zeno.Frontend.AST
    ( EnumLiteral (..)
    , Expr (..)
    , Name (..)
    , ObjectClass (..)
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Standard character and control character enumeration literals for VHDL
-- standard character type.
standardEnumLits :: [EnumLiteral]
standardEnumLits =
    map
        ELId
        [ "nul"
        , "soh"
        , "stx"
        , "etx"
        , "eot"
        , "enq"
        , "ack"
        , "bel"
        , "bs"
        , "ht"
        , "lf"
        , "vt"
        , "ff"
        , "cr"
        , "so"
        , "si"
        , "dle"
        , "dc1"
        , "dc2"
        , "dc3"
        , "dc4"
        , "nak"
        , "syn"
        , "etb"
        , "can"
        , "em"
        , "sub"
        , "esc"
        , "fs"
        , "gs"
        , "rs"
        , "us"
        ]
        ++ map ELChar [' ' .. '~']
        ++ [ELId "del"]

-- | Resolves a Name to its memory index, type, and object class.
resolveNameInfoImpl :: MonadElaborate m => Name -> m GlobalObjInfo
resolveNameInfoImpl = go . stripLibraryPrefix
    where
        go :: MonadElaborate m => Name -> m GlobalObjInfo
        go (NAnnotated _ inner) = go inner
        go (NSimple i) = do
            s <- get
            env <- ask
            let lowerName = T.toLower i
            case Map.lookup lowerName (esEnv s) of
                Just idx ->
                    let vtype =
                            Map.findWithDefault
                                (ST.VInteger Nothing Nothing)
                                lowerName
                                (esObjTypes s)
                        cls
                            | idx < 0 = AST.ObjVariable
                            | Just (gPath, gCls) <- IM.lookup idx (esGlobalIndex s)
                            , matchesHierPath gPath (eePath env) lowerName =
                                gCls
                            | otherwise =
                                maybe
                                    AST.ObjVariable
                                    (\(_, _, c) -> c)
                                    ( Map.lookup
                                        (map T.toLower (eePath env ++ [lowerName]))
                                        (esGlobalEnv s)
                                    )
                     in return (idx, vtype, cls)
                Nothing
                    | lowerName `elem` ["true", "false"] ->
                        return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                    | lowerName `elem` ["ascending", "descending"] ->
                        return
                            ( -1
                            , ST.VEnum [ELId "ascending", ELId "descending"] (Just "direction_t")
                            , AST.ObjConstant
                            )
                    | Just info <- lookupGlobalParent s env lowerName -> return info
                    | Just val <- Map.lookup lowerName (esStaticEnv s) -> do
                        vtype <-
                            maybe
                                (resolveStaticValueType val)
                                return
                                (Map.lookup lowerName (esObjTypes s))
                        return (-1, vtype, AST.ObjConstant)
                    | Map.member lowerName (esPackages s) || Map.member lowerName (esPkgInsts s) ->
                        return (-1, ST.VUndefined, AST.ObjPackage)
                    | lowerName `elem` ["fs", "ps", "ns", "us", "ms", "sec", "min", "hr"] ->
                        return
                            ( -1
                            , ST.VPhysical Nothing "fs" [] (Just "time")
                            , AST.ObjConstant
                            )
                    | otherwise -> do
                        mType <- resolveTypeName (NSimple i)
                        case mType of
                            Just t -> return (-1, t, AST.ObjType)
                            Nothing ->
                                throwError $
                                    "Identifier not found during name resolution: "
                                        ++ T.unpack i
                                        ++ ", env keys: "
                                        ++ show (Map.keys $ esEnv s)
                                        ++ ", path: "
                                        ++ show (eePath env)
            where
                lookupGlobalParent st e lName =
                    asum
                        [ Map.lookup (p ++ [lName]) (esGlobalEnv st)
                        | p <- reverse (inits (map T.toLower (eePath e)))
                        ]
                matchesHierPath [g] [] leaf = g == leaf
                matchesHierPath (g : gs) (p : ps) leaf =
                    g == T.toLower p && matchesHierPath gs ps leaf
                matchesHierPath _ _ _ = False
        go n@(NSelected prefix field) = do
            mType <- resolveTypeName n
            case mType of
                Just t -> return (-1, t, AST.ObjType)
                Nothing -> do
                    s <- get
                    let pkgName = T.toLower (nameToIdent prefix)
                        isPkg =
                            Map.member pkgName (esPackages s) || Map.member pkgName (esPkgInsts s)
                    if isPkg
                        then do
                            ensurePackageElaborated prefix
                            s' <- get
                            case Map.lookup pkgName (esPkgInsts s') of
                                Just inst -> resolveFromPkgInst pkgName (T.toLower field) inst
                                Nothing ->
                                    throwError $ "Package not instantiated: " ++ T.unpack pkgName
                        else do
                            mHPath <- speculate (resolveHierarchicalName n)
                            case mHPath of
                                Right hpath
                                    | Just info <- Map.lookup hpath (esGlobalEnv s) ->
                                        return info
                                _ -> resolveSelectedMember prefix field
        go n@(NIndexed prefix exprs) = do
            resPrefix <- speculate (go prefix)
            case resPrefix of
                Left origErr -> do
                    resCall <- speculate (resolveExprType (RAST.untypedRExpr (RAST.RName n)))
                    case resCall of
                        Right vt | vt /= ST.VUndefined -> return (-1, vt, AST.ObjConstant)
                        _ -> throwError origErr
                Right (idx, vtype, cls) -> do
                    actualType <- derefTypeM vtype
                    arrType <- case actualType of
                        ST.VAccess designated _ -> derefTypeM designated
                        _ -> return actualType
                    case arrType of
                        ST.VArray items et n'
                            | cls /= AST.ObjType -> do
                                let remainingConstrs = drop (length exprs) items
                                if null remainingConstrs
                                    then return (-1, et, cls)
                                    else return (-1, ST.VArray remainingConstrs et n', cls)
                            | otherwise -> do
                                newConstrs <- zipWithM elabAsIndex items exprs
                                return (-1, ST.VArray newConstrs et n', cls)
                            where
                                elabAsIndex
                                    ST.VIndexUnconstrained
                                    (AST.EName (AST.NAttr p attr mIdx))
                                        | T.toLower attr == "range" =
                                            ST.VIndexDiscrete
                                                <$> elabRange
                                                    (AST.RangeAttr (AST.NAttr p attr mIdx))
                                elabAsIndex
                                    (ST.VIndexUnconstrainedSubtype _)
                                    (AST.EName (AST.NAttr p attr mIdx))
                                        | T.toLower attr == "range" =
                                            ST.VIndexDiscrete
                                                <$> elabRange
                                                    (AST.RangeAttr (AST.NAttr p attr mIdx))
                                elabAsIndex idx_val _ = return idx_val
                        ST.VString _ _ -> return (-1, ST.VEnum standardEnumLits Nothing, cls)
                        _ -> return (idx, vtype, cls)
        go (NSlice prefix rng) = do
            (idx, vtype, cls) <- go prefix
            case vtype of
                ST.VArray (_ : constrs) et n -> do
                    vrng <- elabRange rng >>= simplifyRange
                    return (-1, ST.VArray (ST.VIndexDiscrete vrng : constrs) et n, cls)
                ST.VString _ sName -> do
                    vrng <- elabRange rng >>= simplifyRange
                    return (-1, ST.VString (Just vrng) sName, cls)
                _ -> return (idx, vtype, cls)
        go (NAttr prefix attr mExpr) = do
            let lowerAttr = T.toLower attr
            case lowerAttr of
                "event" ->
                    return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                "active" ->
                    return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                "driving" ->
                    return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                "ascending" ->
                    return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                "above" ->
                    return (-1, ST.VEnum [ELId "false", ELId "true"] Nothing, AST.ObjConstant)
                "length" -> return (-1, ST.VInteger Nothing Nothing, AST.ObjConstant)
                attrName
                    | attrName
                        `elem` [ "dot"
                               , "integ"
                               , "delayed"
                               , "slew"
                               , "ramp"
                               , "lt"
                               , "ltf"
                               , "z"
                               , "ztf"
                               , "reference"
                               , "contribution"
                               , "tolerance"
                               ] ->
                        return (-1, ST.VReal Nothing (Just "real"), AST.ObjQuantity)
                "reflect" -> do
                    isType <- isJust <$> resolveTypeName prefix
                    return
                        ( -1
                        , ST.VProtected
                            (if isType then "subtype_mirror" else "value_mirror")
                            Nothing
                        , AST.ObjConstant
                        )
                "record" -> do
                    mType <- resolveTypeName (NAttr prefix "record" mExpr)
                    maybe
                        (throwError "Could not resolve record type for attribute 'record")
                        (\t -> return (-1, t, AST.ObjType))
                        mType
                "value" | isNothing mExpr -> do
                    mType <- resolveTypeName (NAttr prefix "record" Nothing)
                    maybe
                        (throwError "Could not resolve record type for attribute 'value")
                        (\t -> return (-1, t, AST.ObjConstant))
                        mType
                "value" -> do
                    (_, vt, _) <- go prefix
                    return (-1, vt, AST.ObjConstant)
                attrName
                    | attrName `elem` ["val", "succ", "pred", "leftof", "rightof"] -> do
                        (_, vt, _) <- go prefix
                        return (-1, vt, AST.ObjConstant)
                    | attrName `elem` ["image", "path_name", "instance_name", "simple_name"] ->
                        return (-1, ST.VString Nothing (Just "string"), AST.ObjConstant)
                    | otherwise ->
                        return (-1, ST.VInteger Nothing Nothing, AST.ObjConstant)
        go (NSignature baseName _) = go baseName
        go other = throwError $ "Unsupported name for resolution: " ++ show other

        resolveFromPkgInst pkgName lowerField inst
            | Just vtype <- Map.lookup lowerField (piObjTypes inst) = do
                let cls
                        | Map.member lowerField (piStaticEnv inst) = AST.ObjConstant
                        | Map.member lowerField (piEnv inst) = AST.ObjSignal
                        | otherwise = AST.ObjVariable
                return (-1, vtype, cls)
            | Map.member lowerField (piStaticEnv inst) =
                return (-1, ST.VInteger Nothing Nothing, AST.ObjConstant)
            | Just t <- Map.lookup lowerField (piTypeEnv inst) =
                return (-1, t, AST.ObjType)
            | otherwise =
                throwError $
                    "Identifier not found in package "
                        ++ T.unpack pkgName
                        ++ ": "
                        ++ T.unpack lowerField

        resolveSelectedMember prefix field = do
            (idx, vtype, cls) <- go prefix
            actualType <- derefTypeM vtype
            if T.toLower field == "all"
                then case actualType of
                    ST.VAccess designated _ -> do
                        dType <- derefTypeM designated
                        return (idx, dType, cls)
                    _ -> return (idx, actualType, cls)
                else do
                    recType <- case actualType of
                        ST.VAccess designated _ -> derefTypeM designated
                        _ -> return actualType
                    case recType of
                        ST.VRecord fields _ ->
                            case lookup (T.toLower field) fields of
                                Just t -> return (-1, t, cls)
                                Nothing ->
                                    throwError $
                                        "Field not found in record type: " ++ T.unpack field
                        _ -> throwError $ "Prefix is not a record type: " ++ show vtype

        resolveStaticValueType :: MonadElaborate m => Value -> m ST.VType
        resolveStaticValueType (VInt _) = return (ST.VInteger Nothing Nothing)
        resolveStaticValueType (VReal _) = return (ST.VReal Nothing Nothing)
        resolveStaticValueType (VBool _) = return (ST.VEnum [ELId "false", ELId "true"] Nothing)
        resolveStaticValueType (VEnum _) = do
            s <- get
            case esExpectedType s of
                Just t@(ST.VEnum _ _) -> return t
                _ -> return (ST.VEnum standardEnumLits Nothing)
        resolveStaticValueType (VTime _) = return (ST.VPhysical Nothing "" [] Nothing)
        resolveStaticValueType (VString s) = do
            let len = T.length s
                rng =
                    ST.VRangeTo
                        (RAST.untypedRExpr (RAST.RLit (AST.LInt 1 Nothing)))
                        (RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral len) Nothing)))
            return (ST.VString (Just rng) Nothing)
        resolveStaticValueType (VLogicVector bs) = do
            let len = BS.length bs
            let rng =
                    ST.VRangeDownto
                        (RAST.untypedRExpr (RAST.RLit (AST.LInt (fromIntegral len - 1) Nothing)))
                        (RAST.untypedRExpr (RAST.RLit (AST.LInt 0 Nothing)))
            return
                ( ST.VArray
                    [ST.VIndexDiscrete rng]
                    (ST.VEnum [] (Just "std_ulogic"))
                    (Just "std_ulogic_vector")
                )
        resolveStaticValueType (VMirrorVal m) = do
            fields <-
                mapM
                    ( \(k, v) -> do
                        vt <- resolveStaticValueType v
                        return (k, vt)
                    )
                    (Map.toList m)
            return (ST.VRecord fields Nothing)
        resolveStaticValueType (VRecordVal m) = do
            fields <-
                mapM
                    ( \(k, v) -> do
                        vt <- resolveStaticValueType v
                        return (T.pack ("field_" ++ show k), vt)
                    )
                    (IM.toAscList m)
            return (ST.VRecord fields Nothing)
        resolveStaticValueType (VArray vals) = do
            let len = length vals
            res_v <- case vals of
                (v : _) -> speculate (resolveStaticValueType v)
                [] -> return (Right (ST.VEnum standardEnumLits Nothing))
            let vt = case res_v of
                    Right t -> t
                    Left _ -> ST.VInteger Nothing Nothing
                isLogic = case vt of
                    ST.VEnum _ (Just name) ->
                        T.toLower name `elem` ["std_ulogic", "std_logic", "bit", "ux01", "ux01z"]
                    ST.VEnum lits Nothing -> length lits == 9 || length lits == 2
                    _ -> False
                rng =
                    if isLogic
                        then
                            ST.VRangeDownto
                                ( RAST.untypedRExpr
                                    (RAST.RLit (AST.LInt (fromIntegral len - 1) Nothing))
                                )
                                (RAST.untypedRExpr (RAST.RLit (AST.LInt 0 Nothing)))
                        else
                            ST.VRangeTo
                                (RAST.untypedRExpr (RAST.RLit (AST.LInt 0 Nothing)))
                                ( RAST.untypedRExpr
                                    (RAST.RLit (AST.LInt (fromIntegral len - 1) Nothing))
                                )
            return (ST.VArray [ST.VIndexDiscrete rng] vt Nothing)
        resolveStaticValueType _ = return (ST.VInteger Nothing Nothing)

        getBoundsType :: MonadElaborate m => Name -> m ST.VType
        getBoundsType prefixName = do
            let stripped = stripNameAnnotRec prefixName
            case stripped of
                NAttr subPrefix "range" _ -> do
                    (_, subType, _) <- go subPrefix
                    case subType of
                        ST.VArray (ST.VIndexDiscrete _ : _) _ _ ->
                            return (ST.VInteger Nothing Nothing)
                        ST.VArray (ST.VIndexUnconstrained : _) _ _ ->
                            return (ST.VInteger Nothing Nothing)
                        ST.VArray (ST.VIndexUnconstrainedSubtype _ : _) _ _ ->
                            return (ST.VInteger Nothing Nothing)
                        ST.VInteger _ _ -> return (ST.VInteger Nothing Nothing)
                        ST.VReal _ _ -> return (ST.VReal Nothing Nothing)
                        ST.VPhysical _ unitName units name ->
                            return (ST.VPhysical Nothing unitName units name)
                        ST.VEnum lits name -> return (ST.VEnum lits name)
                        _ -> return (ST.VInteger Nothing Nothing)
                _ -> do
                    mType <- resolveTypeName prefixName
                    case mType of
                        Just (ST.VInteger _ _) -> return (ST.VInteger Nothing Nothing)
                        Just (ST.VReal _ _) -> return (ST.VReal Nothing Nothing)
                        Just (ST.VPhysical _ unitName units name) ->
                            return (ST.VPhysical Nothing unitName units name)
                        Just (ST.VEnum lits name) -> return (ST.VEnum lits name)
                        Just (ST.VArray (ST.VIndexDiscrete _ : _) _ _) ->
                            return (ST.VInteger Nothing Nothing)
                        _ -> do
                            (_, t, _) <- go prefixName
                            case t of
                                ST.VArray _ _ _ -> return (ST.VInteger Nothing Nothing)
                                _ -> return (ST.VInteger Nothing Nothing)

        resolveTypeName :: MonadElaborate m => Name -> m (Maybe ST.VType)
        resolveTypeName name_raw = do
            let name = stripNameAnnotRec (stripLibraryPrefix name_raw)
            case name of
                NSelected prefix field -> do
                    s <- get
                    let pkgName = T.toLower (nameToIdent prefix)
                    if Map.member pkgName (esPackages s) || Map.member pkgName (esPkgInsts s)
                        then do
                            ensurePackageElaborated prefix
                            s' <- get
                            case Map.lookup pkgName (esPkgInsts s') of
                                Just inst -> return $ Map.lookup (T.toLower field) (piTypeEnv inst)
                                Nothing -> return Nothing
                        else resolveTypeName (NSimple (nameToIdent name))
                NAttr prefix attr _ | T.toLower attr == "record" -> do
                    elemType <- getBoundsType prefix
                    s <- get
                    let directionType = case Map.lookup "direction_t" (esTypeEnv s) of
                            Just t -> t
                            Nothing ->
                                ST.VEnum [ELId "ascending", ELId "descending"] (Just "direction_t")
                    return
                        $ Just
                        $ ST.VRecord
                            [("direction", directionType), ("left", elemType), ("right", elemType)]
                            Nothing
                _ -> resolveTypeNameSimple name

        resolveTypeNameSimple name = do
            let simpleName = nameToIdent name
                lowerName = T.toLower simpleName
            s <- get
            case Map.lookup lowerName (esTypeEnv s) of
                Just t -> return $ Just t
                Nothing -> case lowerName of
                    "integer" -> return $ Just (ST.VInteger Nothing Nothing)
                    "natural" -> return $ Just (ST.VInteger Nothing Nothing)
                    "positive" -> return $ Just (ST.VInteger Nothing Nothing)
                    "direction_t" ->
                        return $
                            Just
                                ( ST.VEnum
                                    [ELId "ascending", ELId "descending"]
                                    (Just "direction_t")
                                )
                    "time" -> return $ Just (ST.VInteger Nothing Nothing)
                    "real" -> return $ Just (ST.VReal Nothing Nothing)
                    "boolean" ->
                        return $ Just (ST.VEnum [ELId "false", ELId "true"] (Just "boolean"))
                    "character" -> return $ Just (ST.VEnum standardEnumLits (Just "character"))
                    "string" ->
                        return $
                            Just
                                ( ST.VArray
                                    [ST.VIndexUnconstrained]
                                    (ST.VEnum standardEnumLits (Just "character"))
                                    (Just "string")
                                )
                    "text" ->
                        return $
                            Just
                                ( ST.VFile
                                    ( ST.VArray
                                        [ST.VIndexUnconstrained]
                                        (ST.VEnum standardEnumLits (Just "character"))
                                        (Just "string")
                                    )
                                    Nothing
                                )
                    "line" ->
                        return $
                            Just
                                ( ST.VAccess
                                    ( ST.VArray
                                        [ST.VIndexUnconstrained]
                                        (ST.VEnum standardEnumLits (Just "character"))
                                        (Just "string")
                                    )
                                    Nothing
                                )
                    "bit" -> return $ Just (ST.VEnum [ELChar '0', ELChar '1'] (Just "bit"))
                    "std_logic" ->
                        return $
                            Just
                                ( ST.VEnum
                                    [ ELChar 'U'
                                    , ELChar 'X'
                                    , ELChar '0'
                                    , ELChar '1'
                                    , ELChar 'Z'
                                    , ELChar 'W'
                                    , ELChar 'L'
                                    , ELChar 'H'
                                    , ELChar '-'
                                    ]
                                    (Just "std_logic")
                                )
                    "std_ulogic" ->
                        return $
                            Just
                                ( ST.VEnum
                                    [ ELChar 'U'
                                    , ELChar 'X'
                                    , ELChar '0'
                                    , ELChar '1'
                                    , ELChar 'Z'
                                    , ELChar 'W'
                                    , ELChar 'L'
                                    , ELChar 'H'
                                    , ELChar '-'
                                    ]
                                    (Just "std_ulogic")
                                )
                    "std_logic_vector" ->
                        return $
                            Just
                                ( ST.VArray
                                    [ST.VIndexUnconstrained]
                                    ( ST.VEnum
                                        [ ELChar 'U'
                                        , ELChar 'X'
                                        , ELChar '0'
                                        , ELChar '1'
                                        , ELChar 'Z'
                                        , ELChar 'W'
                                        , ELChar 'L'
                                        , ELChar 'H'
                                        , ELChar '-'
                                        ]
                                        (Just "std_logic")
                                    )
                                    (Just "std_logic_vector")
                                )
                    "std_ulogic_vector" ->
                        return $
                            Just
                                ( ST.VArray
                                    [ST.VIndexUnconstrained]
                                    ( ST.VEnum
                                        [ ELChar 'U'
                                        , ELChar 'X'
                                        , ELChar '0'
                                        , ELChar '1'
                                        , ELChar 'Z'
                                        , ELChar 'W'
                                        , ELChar 'L'
                                        , ELChar 'H'
                                        , ELChar '-'
                                        ]
                                        (Just "std_ulogic")
                                    )
                                    (Just "std_ulogic_vector")
                                )
                    "bit_vector" ->
                        return $
                            Just
                                ( ST.VArray
                                    [ST.VIndexUnconstrained]
                                    (ST.VEnum [ELChar '0', ELChar '1'] (Just "bit"))
                                    (Just "bit_vector")
                                )
                    "integer_vector" ->
                        return $
                            Just
                                ( ST.VArray
                                    [ST.VIndexUnconstrained]
                                    (ST.VInteger Nothing Nothing)
                                    (Just "integer_vector")
                                )
                    _ | "type is" `T.isPrefixOf` lowerName -> return $ Just ST.VUndefined
                    _ -> return Nothing
