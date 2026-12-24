{-# LANGUAGE OverloadedStrings #-}

module Zeno.Execution.Disasm
    ( disassembleTarget
    , printDirectory
    )
where

import Data.Array (Array, bounds, listArray, (!))
import qualified Data.ByteString as BS
import Data.Char (chr, toLower)
import Data.Foldable (forM_)
import qualified Data.IntMap.Strict as IM
import Data.List (intercalate, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , Instr (..)
    , Logic9 (..)
    , MemIndex
    , ProcessG (..)
    , SubprogramG (..)
    , UnOpKind (..)
    , Value (..)
    , logic9ToChar
    , word8ToLogic9
    )
import Zeno.Execution.Types (Process, Subprogram)
import Zeno.Execution.VM (translateProcess, translateSubprogram)

formatMemIndex :: MemIndex -> String
formatMemIndex i
    | i < 0 = "r" ++ show (abs i)
    | otherwise = "sig" ++ show i

prettyValue :: Value -> String
prettyValue = prettyValueIndent 10

prettyValueIndent :: Int -> Value -> String
prettyValueIndent indent val = case val of
    VInt i -> "VInt " ++ show i
    VBool b -> "VBool " ++ show b
    VReal r -> "VReal " ++ show r
    VEnum i -> "VEnum " ++ show i
    VBit b -> "VBit " ++ show b
    VLogic l -> "VLogic '" ++ [logic9ToChar l] ++ "'"
    VTime t -> "VTime " ++ show t
    VString t -> "VString " ++ show t
    VBitVector bs ->
        "BitVector\"" ++ map (\b -> if b == 1 then '1' else '0') (BS.unpack bs) ++ "\""
    VLogicVector bs ->
        "LogicVector\"" ++ map toLogicChar (BS.unpack bs) ++ "\""
        where
            toLogicChar b
                | b <= 8 = logic9ToChar (word8ToLogic9 b)
                | otherwise = '?'
    VArray vals
        | not (null vals) && all isEnumVal vals ->
            if all (\i -> i >= 32 && i <= 126) enumInts
                then "String\"" ++ map (chr . fromIntegral) enumInts ++ "\""
                else "LogicVector\"" ++ map toEnumLogicChar enumInts ++ "\""
        | any isNested vals ->
            "[\n" ++ spaces ++ nestedStr ++ "\n" ++ replicate indent ' ' ++ "]"
        | otherwise ->
            "[" ++ intercalate ", " (map (prettyValueIndent indent) vals) ++ "]"
        where
            isEnumVal (VEnum _) = True
            isEnumVal _ = False
            getEnumVal (VEnum i) = i
            getEnumVal _ = 0
            enumInts = map getEnumVal vals
            toEnumLogicChar i
                | i >= 0 && i <= 8 = logic9ToChar (word8ToLogic9 (fromIntegral i))
                | otherwise = '?'
            isNested (VArray _) = True
            isNested (VLogicVector _) = True
            isNested (VRecordVal _) = True
            isNested _ = False
            spaces = replicate (indent + 4) ' '
            elemStrs = map (prettyValueIndent (indent + 4)) vals
            nestedStr = intercalate (",\n" ++ spaces) elemStrs
    VRecordVal m -> "VRecordVal " ++ show (IM.map (prettyValueIndent indent) m)
    VMirrorVal m -> "VMirrorVal " ++ show (Map.map (prettyValueIndent indent) m)
    VHeapRef h -> "VHeapRef " ++ show h
    VFile f -> "VFile " ++ show f
    VProtectedVal m -> "VProtectedVal " ++ show m
    VNull -> "VNull"

prettyInstr :: Map.Map T.Text (SubprogramG step) -> Int -> Instr -> String
prettyInstr subprogs pc instr = case instr of
    BinOp op s1 s2 d -> drop 2 (show op) ++ " " ++ reg s1 ++ " " ++ reg s2 ++ " " ++ reg d
    UnOp op s d -> drop 2 (show op) ++ " " ++ reg s ++ " " ++ reg d
    LoadConst v d -> "LoadConst " ++ prettyValue v ++ " " ++ reg d
    Move s d -> "Move " ++ reg s ++ " " ++ reg d
    ScheduleAssign s d t -> "ScheduleAssign " ++ reg s ++ " " ++ reg d ++ " " ++ show t
    ScheduleArrayAssign s idx d t ->
        "ScheduleArrayAssign " ++ reg s ++ " " ++ reg idx ++ " " ++ reg d ++ " " ++ show t
    ScheduleSliceAssign s start end base downto sliceDownto d t ->
        "ScheduleSliceAssign "
            ++ reg s
            ++ " "
            ++ reg start
            ++ " "
            ++ reg end
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ show sliceDownto
            ++ " "
            ++ reg d
            ++ " "
            ++ show t
    ScheduleArraySliceAssign s idx start end base downto sliceDownto d t ->
        "ScheduleArraySliceAssign "
            ++ reg s
            ++ " "
            ++ reg idx
            ++ " "
            ++ reg start
            ++ " "
            ++ reg end
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ show sliceDownto
            ++ " "
            ++ reg d
            ++ " "
            ++ show t
    Resolve name srcs d ->
        "Resolve " ++ show name ++ " [" ++ unwords (map reg srcs) ++ "] " ++ reg d
    LoadArray arr idx base downto d ->
        "LoadArray "
            ++ reg arr
            ++ " "
            ++ reg idx
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ reg d
    StoreArray arr idx base downto src ->
        "StoreArray "
            ++ reg arr
            ++ " "
            ++ reg idx
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ reg src
    LoadSlice arr start end base downto sliceDownto d ->
        "LoadSlice "
            ++ reg arr
            ++ " "
            ++ reg start
            ++ " "
            ++ reg end
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ show sliceDownto
            ++ " "
            ++ reg d
    StoreSlice arr start end base downto sliceDownto src ->
        "StoreSlice "
            ++ reg arr
            ++ " "
            ++ reg start
            ++ " "
            ++ reg end
            ++ " "
            ++ reg base
            ++ " "
            ++ show downto
            ++ " "
            ++ show sliceDownto
            ++ " "
            ++ reg src
    ConstructArray srcs d -> "ConstructArray [" ++ unwords (map reg srcs) ++ "] " ++ reg d
    InitArray arr size defVal ->
        "InitArray " ++ reg arr ++ " " ++ reg size ++ " " ++ prettyValue defVal
    InitArrayDynamic arr size val ->
        "InitArrayDynamic " ++ reg arr ++ " " ++ reg size ++ " " ++ reg val
    LoadRecordField r field d -> "LoadRecordField " ++ reg r ++ " " ++ show field ++ " " ++ reg d
    LoadGCField h off d -> "LoadGCField " ++ reg h ++ " " ++ show off ++ " " ++ reg d
    LoadArrayAttr arr attr downto d ->
        "LoadArrayAttr " ++ reg arr ++ " " ++ show attr ++ " " ++ show downto ++ " " ++ reg d
    StoreRecordField r field src ->
        "StoreRecordField " ++ reg r ++ " " ++ show field ++ " " ++ reg src
    StoreGCField h off src -> "StoreGCField " ++ reg h ++ " " ++ show off ++ " " ++ reg src
    CopyMem s d count -> "CopyMem " ++ reg s ++ " " ++ reg d ++ " " ++ show count
    AllocGC s count d -> "AllocGC " ++ reg s ++ " " ++ show count ++ " " ++ reg d
    LoadGCElem h off d -> "LoadGCElem " ++ reg h ++ " " ++ show off ++ " " ++ reg d
    StoreGCElem h off src -> "StoreGCElem " ++ reg h ++ " " ++ show off ++ " " ++ reg src
    FreeGC h -> "FreeGC " ++ reg h
    SetGCBounds h l bd -> "SetGCBounds " ++ reg h ++ " " ++ reg l ++ " " ++ show bd
    Image t s d -> "Image " ++ show t ++ " " ++ reg s ++ " " ++ reg d
    Value t s d -> "Value " ++ show t ++ " " ++ reg s ++ " " ++ reg d
    Cast t s d -> "Cast " ++ show t ++ " " ++ reg s ++ " " ++ reg d
    Equ lhs rhs d -> "Equ " ++ reg lhs ++ " " ++ reg rhs ++ " " ++ reg d
    Above q thresh d -> "Above " ++ reg q ++ " " ++ reg thresh ++ " " ++ reg d
    Dot q d -> "Dot " ++ reg q ++ " " ++ reg d
    Integ q d -> "Integ " ++ reg q ++ " " ++ reg d
    Delayed q time d -> "Delayed " ++ reg q ++ " " ++ reg time ++ " " ++ reg d
    Tolerance q d -> "Tolerance " ++ reg q ++ " " ++ reg d
    Slew q maxSlew d -> "Slew " ++ reg q ++ " " ++ reg maxSlew ++ " " ++ reg d
    Laplace q params d -> "Laplace " ++ reg q ++ " " ++ reg params ++ " " ++ reg d
    ZTransform q params d -> "ZTransform " ++ reg q ++ " " ++ reg params ++ " " ++ reg d
    LoadEvent sig d -> "LoadEvent " ++ reg sig ++ " " ++ reg d
    LoadLastValue sig d -> "LoadLastValue " ++ reg sig ++ " " ++ reg d
    LoadLastEvent sig d -> "LoadLastEvent " ++ reg sig ++ " " ++ reg d
    LoadLastActive sig d -> "LoadLastActive " ++ reg sig ++ " " ++ reg d
    LoadActive sig d -> "LoadActive " ++ reg sig ++ " " ++ reg d
    LoadTransaction sig d -> "LoadTransaction " ++ reg sig ++ " " ++ reg d
    LoadQuiet sig time d -> "LoadQuiet " ++ reg sig ++ " " ++ reg time ++ " " ++ reg d
    LoadStable sig time d -> "LoadStable " ++ reg sig ++ " " ++ reg time ++ " " ++ reg d
    LoadDriving sig d -> "LoadDriving " ++ reg sig ++ " " ++ reg d
    LoadDrivingValue sig d -> "LoadDrivingValue " ++ reg sig ++ " " ++ reg d
    Jump offset -> "Jump " ++ show offset ++ " (target: " ++ show (pc + offset) ++ ")"
    JumpIf cond offset ->
        "JumpIf " ++ reg cond ++ " " ++ show offset ++ " (target: " ++ show (pc + offset) ++ ")"
    JumpIfNot cond offset ->
        "JumpIfNot " ++ reg cond ++ " " ++ show offset ++ " (target: " ++ show (pc + offset) ++ ")"
    Phi d incoming ->
        "Phi "
            ++ reg d
            ++ " ["
            ++ unwords (map (\(b, s) -> "(" ++ show b ++ ", " ++ reg s ++ ")") incoming)
            ++ "]"
    JumpBlock b -> "JumpBlock " ++ show b
    JumpIfBlock cond t b -> "JumpIfBlock " ++ reg cond ++ " " ++ show t ++ " " ++ show b
    JumpIfBlockOnly cond t -> "JumpIfBlockOnly " ++ reg cond ++ " " ++ show t
    JumpIfNotBlock cond f -> "JumpIfNotBlock " ++ reg cond ++ " " ++ show f
    Wait sigs timeout -> "Wait [" ++ unwords (map reg sigs) ++ "] " ++ show timeout
    Assert cond msg sev -> "Assert " ++ reg cond ++ " " ++ show msg ++ " " ++ show sev
    Report msg sev -> "Report " ++ show msg ++ " " ++ show sev
    EnumToInt s d -> "EnumToInt " ++ reg s ++ " " ++ reg d
    IntToEnum s d -> "IntToEnum " ++ reg s ++ " " ++ reg d
    Halt -> "Halt"
    Stop -> "Stop"
    Call target actuals d ->
        let cleanName = case target of
                UserSubprog _ n -> case Map.lookup n subprogs of
                    Just sub -> if T.null (subSpecText sub) then subName sub else subSpecText sub
                    Nothing -> n
                NativeIntrinsic intrin -> T.pack (show intrin)
         in "Call " ++ T.unpack cleanName ++ " [" ++ unwords (map reg actuals) ++ "] " ++ reg d
    Return -> "Return"
    Break sigs elements cond ->
        "Break ["
            ++ unwords (map reg sigs)
            ++ "] ["
            ++ unwords (map (\(s, b) -> "(" ++ reg s ++ ", " ++ reg b ++ ")") elements)
            ++ "] "
            ++ show cond
    LoopNext lbl -> "LoopNext " ++ show lbl
    LoopExit lbl -> "LoopExit " ++ show lbl
    LoadConstVec k w ws d ->
        "LoadConstVec " ++ show k ++ "[" ++ show w ++ "] " ++ show ws ++ " -> " ++ reg d
    MoveVec k w s d -> "MoveVec " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    ScheduleAssignVec k w s t dly ->
        "ScheduleAssignVec "
            ++ show k
            ++ "["
            ++ show w
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    ScheduleSliceAssignVec k tw sw s b t dly ->
        "ScheduleSliceAssignVec "
            ++ show k
            ++ "["
            ++ show tw
            ++ ":"
            ++ show sw
            ++ "] "
            ++ reg s
            ++ " "
            ++ show b
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    VecBinOp op k w1 w2 s1 s2 d ->
        "VecBinOp "
            ++ show op
            ++ " "
            ++ show k
            ++ "["
            ++ show w1
            ++ ","
            ++ show w2
            ++ "] "
            ++ reg s1
            ++ " "
            ++ reg s2
            ++ " -> "
            ++ reg d
    VecUnOp op k w s d ->
        "VecUnOp " ++ show op ++ " " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    VecLoadElem k w v ei d ->
        "VecLoadElem "
            ++ show k
            ++ "["
            ++ show w
            ++ "] "
            ++ reg v
            ++ " "
            ++ show ei
            ++ " -> "
            ++ reg d
    VecStoreElem k w v ei s ->
        "VecStoreElem "
            ++ show k
            ++ "["
            ++ show w
            ++ "] "
            ++ reg v
            ++ " "
            ++ show ei
            ++ " <- "
            ++ reg s
    VecLoadSlice k sw dw v b d ->
        "VecLoadSlice "
            ++ show k
            ++ "["
            ++ show sw
            ++ "->"
            ++ show dw
            ++ "] "
            ++ reg v
            ++ " "
            ++ show b
            ++ " -> "
            ++ reg d
    VecReduceSlice op k sw v b d ->
        "VecReduceSlice "
            ++ show op
            ++ " "
            ++ show k
            ++ "["
            ++ show sw
            ++ "] "
            ++ reg v
            ++ " "
            ++ show b
            ++ " -> "
            ++ reg d
    VecStoreSlice k dw sw v b s ->
        "VecStoreSlice "
            ++ show k
            ++ "["
            ++ show dw
            ++ "<-"
            ++ show sw
            ++ "] "
            ++ reg v
            ++ " "
            ++ show b
            ++ " <- "
            ++ reg s
    VecArith vop k w1 w2 dw acts d ->
        "VecArith "
            ++ show vop
            ++ " "
            ++ show k
            ++ "["
            ++ show w1
            ++ ","
            ++ show w2
            ++ "->"
            ++ show dw
            ++ "] ["
            ++ unwords (map reg acts)
            ++ "] -> "
            ++ reg d
    ResolveVec k w drvs d ->
        "ResolveVec "
            ++ show k
            ++ "["
            ++ show w
            ++ "] ["
            ++ unwords (map reg drvs)
            ++ "] -> "
            ++ reg d
    LoadLastValueVec k w s d ->
        "LoadLastValueVec " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    LoadDrivingValueVec k w s d ->
        "LoadDrivingValueVec " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    BoxVec k w s d -> "BoxVec " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    UnboxVec k w s d -> "UnboxVec " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    VecSplatElem k w s d ->
        "VecSplatElem " ++ show k ++ "[" ++ show w ++ "] " ++ reg s ++ " -> " ++ reg d
    LoadConstVecArray k ew n _ d ->
        "LoadConstVecArray " ++ show k ++ "[" ++ show n ++ "x" ++ show ew ++ "] -> " ++ reg d
    InitVecArrayConst k ew n _ d ->
        "InitVecArrayConst " ++ show k ++ "[" ++ show n ++ "x" ++ show ew ++ "] -> " ++ reg d
    InitVecArraySplat k ew n s d ->
        "InitVecArraySplat "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg d
    ConstructVecArray k ew xs d ->
        "ConstructVecArray "
            ++ show k
            ++ "["
            ++ show (length xs)
            ++ "x"
            ++ show ew
            ++ "] ["
            ++ unwords (map reg xs)
            ++ "] -> "
            ++ reg d
    MoveVecArray k ew n s d ->
        "MoveVecArray "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg d
    ScheduleAssignVecArray k ew n s t dly ->
        "ScheduleAssignVecArray "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    ScheduleVecElem k w s idx t dly ->
        "ScheduleVecElem "
            ++ show k
            ++ "["
            ++ show w
            ++ "] "
            ++ reg s
            ++ " idx "
            ++ reg idx
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    ScheduleVecArrayElem k ew n s idx t dly ->
        "ScheduleVecArrayElem "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " idx "
            ++ reg idx
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    ScheduleVecArraySlice k ew sw n s idx b t dly ->
        "ScheduleVecArraySlice "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ ":"
            ++ show sw
            ++ "] "
            ++ reg s
            ++ " idx "
            ++ reg idx
            ++ " "
            ++ show b
            ++ " -> "
            ++ reg t
            ++ " after "
            ++ show dly
    LoadVecArrayElem k ew n a ei d ->
        "LoadVecArrayElem "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg a
            ++ " "
            ++ show ei
            ++ " -> "
            ++ reg d
    StoreVecArrayElem k ew n a ei s ->
        "StoreVecArrayElem "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg a
            ++ " "
            ++ show ei
            ++ " <- "
            ++ reg s
    LoadLastValueVecArray k ew n s d ->
        "LoadLastValueVecArray "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg d
    LoadDrivingValueVecArray k ew n s d ->
        "LoadDrivingValueVecArray "
            ++ show k
            ++ "["
            ++ show n
            ++ "x"
            ++ show ew
            ++ "] "
            ++ reg s
            ++ " -> "
            ++ reg d
    where
        reg = formatMemIndex

justifyRight :: Int -> String -> String
justifyRight n s = replicate (n - length s) ' ' ++ s

matchProcess :: String -> ProcessG step frame -> Bool
matchProcess target p =
    target == pidStr || lowerTarget == lowerPath || ("." ++ lowerTarget) `isSuffixOf` lowerPath
    where
        pidStr = show (procID p)
        pathStr = T.unpack (T.intercalate "." (procPath p))
        lowerTarget = map toLower target
        lowerPath = map toLower pathStr

matchSubprogram :: String -> T.Text -> Bool
matchSubprogram target subNameText =
    map toLower target == map toLower (T.unpack subNameText)

toDisasmVMProc :: ProcessG step frame -> Process
toDisasmVMProc p =
    p
        { procSteps = listArray (0, -1) []
        , procBlockSteps = listArray (0, -1) []
        , procCallStack = []
        }

toDisasmVMSub :: SubprogramG step -> Subprogram
toDisasmVMSub s = s{subSteps = listArray (0, -1) []}

disassembleProcess :: Map.Map T.Text (SubprogramG step2) -> ProcessG step frame -> IO ()
disassembleProcess subprogs p = do
    let pathStr = T.unpack (T.intercalate "." (procPath p))
    putStrLn "-----------------------------------------"
    putStrLn $ "Process " ++ show (procID p) ++ ": " ++ pathStr
    putStrLn "-----------------------------------------"
    let optP = translateProcess (toDisasmVMProc p)
        insts = procInsts optP
        (low, high) = bounds insts
    forM_ [low .. high] $ \pc -> do
        let inst = insts ! pc
            origStr = prettyInstr subprogs pc inst
        putStrLn $ "    " ++ justifyRight 4 (show pc) ++ ": " ++ origStr
    putStrLn ""

disassembleSubprogram :: Map.Map T.Text (SubprogramG step2) -> SubprogramG step -> IO ()
disassembleSubprogram subprogs sub = do
    let sig = if T.null (subSpecText sub) then subName sub else subSpecText sub
    putStrLn "-----------------------------------------"
    putStrLn $ T.unpack sig
    putStrLn $ "Locals: " ++ show (subLocalCount sub)
    putStrLn "-----------------------------------------"
    let optSub = translateSubprogram (toDisasmVMSub sub)
        insts = subInsts optSub
        (low, high) = bounds insts
    forM_ [low .. high] $ \pc -> do
        let inst = insts ! pc
            origStr = prettyInstr subprogs pc inst
        putStrLn $ "    " ++ justifyRight 4 (show pc) ++ ": " ++ origStr
    putStrLn ""

printDirectory :: [ProcessG step frame] -> Map.Map T.Text (SubprogramG step2) -> IO ()
printDirectory procs subprogs = do
    putStrLn "========================================="
    putStrLn "PROCESS AND SUBPROGRAM DIRECTORY"
    putStrLn "========================================="
    putStrLn "Processes:"
    forM_ procs $ \p -> do
        let pathStr = T.unpack (T.intercalate "." (procPath p))
        putStrLn $ "  ID: " ++ show (procID p) ++ "  Path: " ++ pathStr
    putStrLn "Subprograms:"
    if Map.null subprogs
        then putStrLn "  (none)"
        else forM_ (Map.toList subprogs) $ \(name, sub) -> do
            let sig = if T.null (subSpecText sub) then name else subSpecText sub
            putStrLn $ "  " ++ T.unpack sig ++ " (Locals: " ++ show (subLocalCount sub) ++ ")"
    putStrLn ""

disassembleTarget
    :: String -> [ProcessG step frame] -> Map.Map T.Text (SubprogramG step2) -> IO Bool
disassembleTarget target procs subprogs
    | map toLower target == "all" = do
        forM_ procs (disassembleProcess subprogs)
        forM_ (Map.elems subprogs) (disassembleSubprogram subprogs)
        return True
    | otherwise = do
        let matchingProcs = filter (matchProcess target) procs
            matchingSubs =
                filter (\(_, sub) -> matchSubprogram target (subName sub)) (Map.toList subprogs)
        case (matchingProcs, matchingSubs) of
            ([], []) -> do
                putStrLn $ "Error: Target '" ++ target ++ "' matches no processes or subprograms."
                return False
            (ps, subs) -> do
                forM_ ps (disassembleProcess subprogs)
                forM_ subs (\(_, sub) -> disassembleSubprogram subprogs sub)
                return True
