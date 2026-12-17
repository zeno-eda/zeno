{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.Reflection
-- Description : VHDL standard reflection package (std.reflection) execution engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements runtime support for the VHDL-2019 standard reflection package
-- (std.reflection), providing mirrors for values, subtypes, record fields, array elements,
-- enum literals, and dynamic inspection utilities.
module Zeno.Execution.Reflection
    ( derefMirror
    , execReflectionCall
    )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.List (find, findIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Text.Read (readMaybe)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Elaboration.IR (MemIndex, ReflectionOp (..), Value (..))
import Zeno.Execution.Format (formatValue, valToString)
import Zeno.Execution.Monad
    ( SimM
    , readReg
    , writeReg
    )
import Zeno.Execution.Types
    ( MemoryPool (..)
    , allocGCHeap
    , readGCHeap
    )

-- | Dereference a Value if it is a GC heap reference.
derefMirror :: MemoryPool -> Value -> IO Value
derefMirror mem (VHeapRef href) = readGCHeap (mpHeap mem) href 0
derefMirror _ val = return val

-- | Read a reflection subtype mirror referenced via 'VHeapRef'.
readSubtypeField :: MemoryPool -> Map.Map T.Text Value -> String -> IO Value
readSubtypeField mem fields errCtx = case Map.lookup "subtype" fields of
    Just (VHeapRef href) -> readGCHeap (mpHeap mem) href 0
    _ -> error $ errCtx ++ ": invalid subtype pointer"

-- | Allocate a mirror record on the GC heap and return its 'VHeapRef'.
allocMirrorRef :: MemoryPool -> Value -> IO Value
allocMirrorRef mem val = VHeapRef <$> allocGCHeap (mpHeap mem) [val]

-- | Execute a reflection package intrinsic subprogram call
execReflectionCall :: ReflectionOp -> [MemIndex] -> MemIndex -> SimM ()
execReflectionCall rop actuals retDest = do
    mem <- ask
    let deref = liftIO . derefMirror mem
        lookupAt n
            | n < 0 = const Nothing
            | otherwise = listToMaybe . drop n
        argAt n =
            fromMaybe
                (error $ "execReflectionCall: missing argument at index " ++ show n)
                (lookupAt n actuals)
        toCharArray = VArray . map (VEnum . fromEnum)
    case rop of
        ReflValueMirror -> do
            argVal <- readReg (argAt 0)
            let nameStr = valToString argVal
            writeReg
                retDest
                (VMirrorVal (Map.fromList [("name", VString (T.pack nameStr)), ("value", VInt 0)]))
        ReflGetSimpleName -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just (VString nameStr) <- Map.lookup "name" fields ->
                        writeReg retDest (toCharArray (T.unpack nameStr))
                    | otherwise -> error "get_simple_name: invalid name field"
                _ -> error "get_simple_name: expected record value"
        ReflGetValueString -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just val <- Map.lookup "value" fields ->
                        writeReg retDest (toCharArray (formatValue val))
                    | otherwise -> error "get_value_string: value field not found"
                _ -> error "get_value_string: expected record value"
        ReflGetSubtype -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just v <- Map.lookup "subtype" fields -> writeReg retDest v
                    | otherwise -> error "get_subtype: subtype field not found"
                _ -> error "get_subtype: expected record value"
        ReflGetSubtypeMirror -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just v <- Map.lookup "subtype" fields -> writeReg retDest v
                    | otherwise -> error "get_subtype_mirror: subtype field not found"
                _ -> error "get_subtype_mirror: expected record value"
        ReflToInteger -> readReg (argAt 0) >>= writeReg retDest
        ReflToEnumeration -> readReg (argAt 0) >>= writeReg retDest
        ReflToFloating -> readReg (argAt 0) >>= writeReg retDest
        ReflToPhysical -> readReg (argAt 0) >>= writeReg retDest
        ReflToArray -> readReg (argAt 0) >>= writeReg retDest
        ReflToRecord -> readReg (argAt 0) >>= writeReg retDest
        ReflToAccess -> readReg (argAt 0) >>= writeReg retDest
        ReflGetValueClass -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields -> do
                    subtypeVal <- liftIO $ readSubtypeField mem fields "get_value_class"
                    let typeInfo = case subtypeVal of
                            VMirrorVal sf | Just ti <- Map.lookup "type_info" sf -> ti
                            _ -> error "get_value_class: invalid subtype record or type_info"
                        kind = case typeInfo of
                            VMirrorVal tiFields
                                | Just (VString k) <- Map.lookup "kind" tiFields -> k
                            _ -> error "get_value_class: kind not found in type_info"
                        classIdx = case kind of
                            "enum" -> 0
                            "integer" -> 1
                            "real" -> 2
                            "physical" -> 3
                            "array" -> 4
                            "string" -> 4
                            "record" -> 5
                            "access" -> 6
                            "file" -> 7
                            "protected" -> 8
                            _ -> error $ "get_value_class: unknown kind " ++ T.unpack kind
                    writeReg retDest (VEnum classIdx)
                _ -> error "get_value_class: expected record value"
        ReflGetImage -> do
            valMirror <- readReg (argAt 1) >>= deref
            case valMirror of
                VMirrorVal fields
                    | Just val <- Map.lookup "value" fields ->
                        writeReg retDest (toCharArray (formatValue val))
                    | otherwise -> error "get_image: value field not found"
                _ -> error "get_image: expected record value"
        ReflValueOf -> do
            subtypeMirror <- readReg (argAt 0) >>= deref
            imgVal <- readReg (argAt 1)
            let imgStr = valToString imgVal
            case subtypeMirror of
                VMirrorVal fields -> do
                    let typeInfo = case Map.lookup "type_info" fields of
                            Just (VMirrorVal tf) -> tf
                            _ -> error "value_of: type_info not found"
                        kind = case Map.lookup "kind" typeInfo of
                            Just (VString k) -> k
                            _ -> error "value_of: kind not found"
                    parsedValue <- case kind of
                        "integer" -> return $ VInt (fromMaybe 0 (readMaybe imgStr))
                        "real" -> return $ VReal (fromMaybe 0.0 (readMaybe imgStr))
                        "enum" -> do
                            let lits = case Map.lookup "literals" typeInfo of
                                    Just (VArray arr) -> arr
                                    _ -> error "value_of: literals not found"
                            case findIndex
                                ( \case
                                    VString s -> T.toLower s == T.toLower (T.pack imgStr)
                                    _ -> False
                                )
                                lits of
                                Just idx -> return $ VEnum idx
                                Nothing -> error $ "value_of: enum literal not found: " ++ imgStr
                        _ -> error $ "value_of: unsupported type kind: " ++ T.unpack kind
                    let subtypeField = fromMaybe (VHeapRef 0) (Map.lookup "subtype" fields)
                    mirrorRef <-
                        liftIO $
                            allocMirrorRef
                                mem
                                ( VMirrorVal
                                    ( Map.fromList
                                        [ ("name", VString "")
                                        , ("value", parsedValue)
                                        , ("subtype", subtypeField)
                                        ]
                                    )
                                )
                    writeReg retDest mirrorRef
                _ -> error "value_of: expected subtype record"
        ReflValue -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields -> case Map.lookup "value" fields of
                    Just (VInt i) -> writeReg retDest (VInt i)
                    Just (VReal r) -> writeReg retDest (VReal r)
                    Just other -> error $ "value: expected VInt or VReal, got: " ++ show other
                    Nothing -> error "value: value field not found"
                _ -> error "value: expected record value"
        ReflPos -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields -> case Map.lookup "value" fields of
                    Just (VEnum i) -> writeReg retDest (VInt i)
                    Just (VInt i) -> writeReg retDest (VInt i)
                    Just other -> error $ "pos: expected VEnum/VInt, got: " ++ show other
                    Nothing -> error "pos: value field not found"
                _ -> error "pos: expected record value"
        ReflImage -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields -> do
                    subtypeVal <- liftIO $ readSubtypeField mem fields "image"
                    let typeInfo = case subtypeVal of
                            VMirrorVal sf | Just ti <- Map.lookup "type_info" sf -> ti
                            _ -> error "image: invalid subtype record or type_info"
                        kind = case typeInfo of
                            VMirrorVal tiFields
                                | Just (VString k) <- Map.lookup "kind" tiFields -> k
                            _ -> ""
                    case kind of
                        "physical" -> do
                            let val = case Map.lookup "value" fields of
                                    Just (VInt i) -> i
                                    _ -> error "image: invalid physical value"
                                units = case typeInfo of
                                    VMirrorVal tiFields
                                        | Just (VString u) <- Map.lookup "units" tiFields -> u
                                    _ -> ""
                                resStr = show val ++ " " ++ T.unpack units
                            writeReg retDest (toCharArray resStr)
                        _ -> do
                            let lits = case typeInfo of
                                    VMirrorVal tiFields
                                        | Just (VArray arr) <- Map.lookup "literals" tiFields -> arr
                                    _ -> error "image: literals not found or not an array"
                                valIndex = case Map.lookup "value" fields of
                                    Just (VEnum i) -> i
                                    Just (VInt i) -> i
                                    _ -> error "image: invalid value field"
                            case lookupAt valIndex lits of
                                Just (VString litStr) ->
                                    writeReg retDest (toCharArray (T.unpack litStr))
                                _ -> error $ "image: enum index out of bounds: " ++ show valIndex
                _ -> error "image: expected record value"
        ReflLength -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields ->
                    case Map.lookup "value" fields of
                        Just (VArray items) -> writeReg retDest (VInt (length items))
                        Just (VString text) -> writeReg retDest (VInt (T.length text))
                        _ -> do
                            let typeInfo =
                                    fromMaybe
                                        (error "length: type_info not found")
                                        (Map.lookup "type_info" fields)
                                kind = case typeInfo of
                                    VMirrorVal tiFields
                                        | Just (VString k) <- Map.lookup "kind" tiFields -> k
                                    _ -> ""
                            if kind == "record"
                                then case typeInfo of
                                    VMirrorVal tiFieldsMap
                                        | Just (VArray tiFields) <- Map.lookup "fields" tiFieldsMap ->
                                            writeReg retDest (VInt (length tiFields))
                                    _ -> error "length: fields list not found in record type_info"
                                else do
                                    let l = case Map.findWithDefault (VInt 0) "left" fields of
                                            VInt x -> x
                                            _ -> 0
                                        r = case Map.findWithDefault (VInt 0) "right" fields of
                                            VInt x -> x
                                            _ -> 0
                                    writeReg retDest (VInt (abs (r - l) + 1))
                _ -> error "length: expected record value"
        ReflElement -> do
            objVal <- readReg (argAt 0) >>= deref
            idxVal <- readReg (argAt 1)
            case objVal of
                VMirrorVal fields -> do
                    subtypeVal <- liftIO $ readSubtypeField mem fields "element"
                    let (leftVal, isDownto) = case subtypeVal of
                            VMirrorVal sf ->
                                let l = case Map.findWithDefault (VInt 0) "left" sf of
                                        VInt x -> x
                                        _ -> 0
                                    d = case Map.findWithDefault (VBool False) "is_downto" sf of
                                        VBool x -> x
                                        _ -> False
                                 in (l, d)
                            _ -> error "element: invalid subtype record"
                        items = case Map.lookup "value" fields of
                            Just (VArray arr) -> arr
                            _ -> error "element: value field is not an array"
                        indexVal = case idxVal of
                            VInt i -> i
                            VEnum i -> i
                            _ -> error "element: invalid index"
                        actualIdx = if isDownto then leftVal - indexVal else indexVal - leftVal
                    case lookupAt actualIdx items of
                        Just elemVal -> do
                            let typeInfo = case subtypeVal of
                                    VMirrorVal sf
                                        | Just (VMirrorVal ti) <- Map.lookup "type_info" sf -> ti
                                    _ -> error "element: type_info not found"
                                elemTypeInfo =
                                    fromMaybe
                                        (error "element: element_type not found")
                                        (Map.lookup "element_type" typeInfo)
                                elemSubtype =
                                    VMirrorVal
                                        ( Map.fromList
                                            [ ("name", VString "element")
                                            , ("type_info", elemTypeInfo)
                                            ]
                                        )
                            subtypeRef <- liftIO $ allocMirrorRef mem elemSubtype
                            elemRef <-
                                liftIO $
                                    allocMirrorRef
                                        mem
                                        ( VMirrorVal
                                            ( Map.fromList
                                                [ ("name", VString "element")
                                                , ("value", elemVal)
                                                , ("subtype", subtypeRef)
                                                ]
                                            )
                                        )
                            writeReg retDest elemRef
                        Nothing -> error $ "element: index out of bounds: " ++ show indexVal
                _ -> error "element: expected record value"
        ReflGet -> do
            objVal <- readReg (argAt 0) >>= deref
            idxVal <- readReg (argAt 1)
            case objVal of
                VMirrorVal fields -> do
                    let val =
                            fromMaybe
                                (error "get: value field not found")
                                (Map.lookup "value" fields)
                    case val of
                        VArray items -> do
                            subtypeVal <- liftIO $ readSubtypeField mem fields "get (array)"
                            let (leftVal, isDownto) = case subtypeVal of
                                    VMirrorVal sf ->
                                        let l = case Map.findWithDefault (VInt 0) "left" sf of
                                                VInt x -> x
                                                _ -> 0
                                            d = case Map.findWithDefault
                                                (VBool False)
                                                "is_downto"
                                                sf of
                                                VBool x -> x
                                                _ -> False
                                         in (l, d)
                                    _ -> error "get (array): invalid subtype record"
                                indexVal = case idxVal of
                                    VInt i -> i
                                    VEnum i -> i
                                    _ -> error "get (array): invalid index"
                                actualIdx =
                                    if isDownto then leftVal - indexVal else indexVal - leftVal
                            case lookupAt actualIdx items of
                                Just elemVal -> do
                                    let typeInfo = case subtypeVal of
                                            VMirrorVal sf
                                                | Just (VMirrorVal ti) <- Map.lookup "type_info" sf ->
                                                    ti
                                            _ -> error "get (array): type_info not found"
                                        elemTypeInfo =
                                            fromMaybe
                                                (error "get (array): element_type not found")
                                                (Map.lookup "element_type" typeInfo)
                                        elemSubtype =
                                            VMirrorVal
                                                ( Map.fromList
                                                    [ ("name", VString "element")
                                                    , ("type_info", elemTypeInfo)
                                                    ]
                                                )
                                    subtypeRef <- liftIO $ allocMirrorRef mem elemSubtype
                                    elemRef <-
                                        liftIO $
                                            allocMirrorRef
                                                mem
                                                ( VMirrorVal
                                                    ( Map.fromList
                                                        [ ("name", VString "element")
                                                        , ("value", elemVal)
                                                        , ("subtype", subtypeRef)
                                                        ]
                                                    )
                                                )
                                    writeReg retDest elemRef
                                Nothing ->
                                    error $ "get (array): index out of bounds: " ++ show indexVal
                        VMirrorVal recFields -> do
                            let indexVal = case idxVal of
                                    VInt i -> i
                                    VEnum i -> i
                                    _ -> error "get (record): invalid index"
                                keys = Map.keys recFields
                            case lookupAt indexVal keys of
                                Just k
                                    | Just v <- Map.lookup k recFields -> do
                                        subtypeVal <-
                                            liftIO $ readSubtypeField mem fields "get (record)"
                                        let typeInfo = case subtypeVal of
                                                VMirrorVal sf
                                                    | Just (VMirrorVal ti) <-
                                                        Map.lookup "type_info" sf ->
                                                        ti
                                                _ -> error "get (record): type_info not found"
                                            tiFields = case Map.lookup "fields" typeInfo of
                                                Just (VArray f) -> f
                                                _ ->
                                                    error
                                                        "get (record): fields list not found in record type_info"
                                            matchingFieldInfo = case find
                                                ( \case
                                                    VMirrorVal f ->
                                                        Map.lookup "name" f == Just (VString k)
                                                    _ -> False
                                                )
                                                tiFields of
                                                Just (VMirrorVal f)
                                                    | Just t <- Map.lookup "type" f -> t
                                                _ ->
                                                    error $
                                                        "get (record): field type_info not found for key: "
                                                            ++ T.unpack k
                                            elemSubtype =
                                                VMirrorVal
                                                    ( Map.fromList
                                                        [ ("name", VString k)
                                                        , ("type_info", matchingFieldInfo)
                                                        ]
                                                    )
                                        subtypeRef <- liftIO $ allocMirrorRef mem elemSubtype
                                        elemRef <-
                                            liftIO $
                                                allocMirrorRef
                                                    mem
                                                    ( VMirrorVal
                                                        ( Map.fromList
                                                            [ ("name", VString k)
                                                            , ("value", v)
                                                            , ("subtype", subtypeRef)
                                                            ]
                                                        )
                                                    )
                                        writeReg retDest elemRef
                                _ -> error $ "get (record): index out of bounds: " ++ show indexVal
                        _ -> error "get: value is not an array or record"
                _ -> error "get: expected record value"
        ReflFieldCount -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields -> case Map.lookup "value" fields of
                    Just (VMirrorVal recFields) -> writeReg retDest (VInt (Map.size recFields))
                    _ -> error "field_count: value is not a record"
                _ -> error "field_count: expected record value"
        ReflFieldName -> do
            objVal <- readReg (argAt 0) >>= deref
            idxVal <- readReg (argAt 1)
            let indexVal = case idxVal of
                    VInt i -> i
                    VEnum i -> i
                    _ -> error "field_name: invalid index"
            case objVal of
                VMirrorVal fields -> case Map.lookup "value" fields of
                    Just (VMirrorVal recFields) ->
                        case lookupAt (indexVal - 1) (Map.keys recFields) of
                            Just k -> writeReg retDest (toCharArray (T.unpack k))
                            Nothing -> error $ "field_name: index out of bounds: " ++ show indexVal
                    _ -> error "field_name: value is not a record"
                _ -> error "field_name: expected record value"
        ReflFieldValue -> do
            objVal <- readReg (argAt 0) >>= deref
            idxVal <- readReg (argAt 1)
            let indexVal = case idxVal of
                    VInt i -> i
                    VEnum i -> i
                    _ -> error "field_value: invalid index"
            case objVal of
                VMirrorVal fields -> do
                    let recFields = case Map.lookup "value" fields of
                            Just (VMirrorVal rf) -> rf
                            _ -> error "field_value: value is not a record"
                        keys = Map.keys recFields
                    case lookupAt (indexVal - 1) keys of
                        Just k
                            | Just v <- Map.lookup k recFields -> do
                                subtypeVal <- liftIO $ readSubtypeField mem fields "field_value"
                                let typeInfo = case subtypeVal of
                                        VMirrorVal sf
                                            | Just (VMirrorVal ti) <- Map.lookup "type_info" sf ->
                                                ti
                                        _ -> error "field_value: type_info not found"
                                    tiFields = case Map.lookup "fields" typeInfo of
                                        Just (VArray f) -> f
                                        _ ->
                                            error
                                                "field_value: fields list not found in record type_info"
                                    matchingFieldInfo = case find
                                        ( \case
                                            VMirrorVal f -> Map.lookup "name" f == Just (VString k)
                                            _ -> False
                                        )
                                        tiFields of
                                        Just (VMirrorVal f) | Just t <- Map.lookup "type" f -> t
                                        _ ->
                                            error $
                                                "field_value: field type_info not found for key: "
                                                    ++ T.unpack k
                                    elemSubtype =
                                        VMirrorVal
                                            ( Map.fromList
                                                [ ("name", VString k)
                                                , ("type_info", matchingFieldInfo)
                                                ]
                                            )
                                subtypeRef <- liftIO $ allocMirrorRef mem elemSubtype
                                elemRef <-
                                    liftIO $
                                        allocMirrorRef
                                            mem
                                            ( VMirrorVal
                                                ( Map.fromList
                                                    [ ("name", VString k)
                                                    , ("value", v)
                                                    , ("subtype", subtypeRef)
                                                    ]
                                                )
                                            )
                                writeReg retDest elemRef
                        _ -> error $ "field_value: index out of bounds: " ++ show indexVal
                _ -> error "field_value: expected record value"
        ReflLeft -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just v <- Map.lookup "left" fields -> writeReg retDest v
                    | otherwise -> error "left: left field not found"
                _ -> error "left: expected subtype record"
        ReflAscending -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just (VBool d) <- Map.lookup "is_downto" fields ->
                        writeReg retDest (VBool (not d))
                    | otherwise -> error "ascending: is_downto field not found or not boolean"
                _ -> error "ascending: expected subtype record"
        ReflDimensions -> writeReg retDest (VInt 1)
        ReflElementName -> do
            objVal <- readReg (argAt 0) >>= deref
            idxVal <- readReg (argAt 1)
            let indexVal = case idxVal of
                    VInt i -> i
                    VEnum i -> i
                    _ -> error "element_name: invalid index"
            case objVal of
                VMirrorVal fields -> do
                    let typeInfo =
                            fromMaybe
                                (error "element_name: type_info not found")
                                (Map.lookup "type_info" fields)
                        tiFields = case typeInfo of
                            VMirrorVal tiFieldsMap
                                | Just (VArray f) <- Map.lookup "fields" tiFieldsMap -> f
                            _ -> error "element_name: fields list not found in record type_info"
                    case lookupAt indexVal tiFields of
                        Just (VMirrorVal fm)
                            | Just (VString k) <- Map.lookup "name" fm ->
                                writeReg retDest (toCharArray (T.unpack k))
                            | otherwise ->
                                error "element_name: field name not found or not a string"
                        Just _ -> error "element_name: invalid field record"
                        Nothing -> error $ "element_name: index out of bounds: " ++ show indexVal
                _ -> error "element_name: expected record subtype mirror"
        ReflSimpleName -> do
            objVal <- readReg (argAt 0) >>= deref
            case objVal of
                VMirrorVal fields
                    | Just (VString nameStr) <- Map.lookup "name" fields ->
                        writeReg retDest (toCharArray (T.unpack nameStr))
                    | otherwise -> error "simple_name: invalid name field"
                _ -> error "simple_name: expected record value"
        ReflSetSubtypeBounds -> do
            baseVal <- readReg (argAt 0)
            leftVal <- readReg (argAt 1)
            rightVal <- readReg (argAt 2)
            case baseVal of
                VMirrorVal fields ->
                    writeReg
                        retDest
                        ( VMirrorVal
                            (Map.insert "right" rightVal (Map.insert "left" leftVal fields))
                        )
                _ -> writeReg retDest baseVal
        ReflSetSubtype -> do
            baseVal <- readReg (argAt 0)
            subVal <- readReg (argAt 1)
            subRef <- liftIO $ allocMirrorRef mem subVal
            case baseVal of
                VMirrorVal fields ->
                    writeReg retDest (VMirrorVal (Map.insert "subtype" subRef fields))
                _ -> writeReg retDest baseVal
        ReflPackRecord fieldNames -> do
            fieldVals <- mapM readReg actuals
            writeReg retDest (VMirrorVal (Map.fromList (zip (map T.toLower fieldNames) fieldVals)))
        ReflSetValue -> do
            baseVal <- readReg (argAt 0)
            newVal <- readReg (argAt 1)
            case baseVal of
                VMirrorVal fields ->
                    writeReg retDest (VMirrorVal (Map.insert "value" newVal fields))
                _ -> writeReg retDest baseVal
