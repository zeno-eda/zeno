{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.SymbolTable
-- Description : Symbol table implementation and management
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module manages the symbol table, tracking scope stacks, loaded libraries,
-- and resolved bindings during the semantic analysis of VHDL code.
module Zeno.Semantic.SymbolTable
    ( PendingSubprog
    , SymbolTable (..)
    , initialSymbolTable
    , emptySymbolTable
    , emptyScope
    , currentScope
    , rootScope
    , pushScope
    , pushCondAnalyzeScope
    , popScope
    , useScope
    , setRootUsed
    , appendRootUsed
    , insertSymbol
    , lookupSymbol
    , defineLibrary
    , getLibrary
    , checkIncompleteTypes
    )
where

-- Standard Libraries
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T

-- Zeno Modules
import Zeno.Compat.IO (fastPtrEq)
import Zeno.Frontend.AST
    ( ContextItem (..)
    , Designator (..)
    , EnumLiteral (..)
    , Ident
    , Mode (..)
    , Name (..)
    , ObjectClass (..)
    )
import Zeno.Semantic.Types
    ( FormalSpec
    , ResolutionMap
    , Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VType (..)
    , isOverloadableSymbol
    )

-- | Forward subprogram declaration awaiting a body: @(name, paramTypes, returnType, scopeDepth)@.
type PendingSubprog = (Ident, [VType], Maybe VType, Int)

-- | Represents a full symbol table for a design
data SymbolTable = SymbolTable
    { stStack :: ![Scope]
      -- ^ Current scope stack (head is innermost)
    , stLibraries :: !(Map Ident Scope)
      -- ^ Map from library name to its top-level scope
    , stDedicatedLibs :: !(Set Ident)
      -- ^ Lowercased library names backed by dedicated scopes (not aliased to @work@)
    , stStandard :: !Scope
      -- ^ The scope for the package std.standard
    , stResolutions :: !ResolutionMap
      -- ^ Mapping from AST IDs to their resolved type and binding
    , stSubtypes :: !(Map Ident Ident)
      -- ^ Mapping from subtype name to its parent base type name (both lowercased)
    , stPendingSubprogs :: ![PendingSubprog]
      -- ^ Forward subprogram declarations awaiting bodies (name, param types, return type, scope depth)
    , stArchs :: !(Set (Ident, Ident))
      -- ^ Declared (entityName, archName) pairs in work library (lowercased)
    , stContexts :: !(Map Ident [ContextItem])
      -- ^ Declared context declarations by lowercased identifier
    , stVisibleLibs :: !(Set Ident)
      -- ^ Libraries currently visible via library clauses (default: std, work)
    , stUnitLibs :: !(Map Ident (Set Ident))
      -- ^ Libraries made visible in each entity/package declaration (inherited by arch/body)
    , stUnitUsed :: !(Map Ident [Scope])
      -- ^ Used scopes made visible in each entity/package declaration (inherited by arch/body)
    , stProtectedBodies :: !(Set Ident)
      -- ^ Protected type names whose bodies have already been analyzed (lowercased)
    , stArchScopes :: !(Map (Ident, Ident) Scope)
      -- ^ Saved scopes for architecture bodies keyed by (entityName, archName) (lowercased)
    , stProtMethodModes :: !(Map Ident [(Ident, [Maybe Mode])])
      -- ^ Saved parameter modes for protected type methods keyed by protected type name (lowercased)
    , stSubprogGenerics :: !(Map Ident [FormalSpec])
      -- ^ Generic formal specs for generic subprograms keyed by subprogram name (lowercased)
    , stGuardedSignals :: !(Set Ident)
      -- ^ Lowercased names of guarded signals (register or bus) in scope
    , stSignalAssignProcs :: !(Set Ident)
      -- ^ Lowercased names of procedures whose bodies contain signal assignments
    , stSubprogSignalParams :: !(Map Ident [[Int]])
      -- ^ Formal signal-class parameter indices (0-based) keyed by lowercased subprogram name
    , stArchInsts :: !(Map (Ident, Ident) (Map Ident Ident))
      -- ^ Component\/instance labels per (entity, arch) (lowercased -> component name or empty)
    , stArchBlocks :: !(Map (Ident, Ident) (Set Ident))
      -- ^ Block and generate labels per (entity, arch) (lowercased)
    }
    deriving (Show, Eq)

-- | Create an initial symbol table with built-in types and operators in the
--   base scope.
initialSymbolTable :: SymbolTable
initialSymbolTable =
    SymbolTable
        { stStack = [baseScope]
        , stLibraries = Map.empty
        , stDedicatedLibs = Set.fromList ["std", "ieee"]
        , stStandard = emptyScope
        , stResolutions = Map.empty
        , stSubtypes = Map.empty
        , stPendingSubprogs = []
        , stArchs = Set.empty
        , stContexts =
            Map.fromList
                [ ( "ieee_std_context"
                  , [ LibraryClause ["ieee"]
                    , UseClause
                        [ NSelected (NSelected (NSimple "ieee") "std_logic_1164") "all"
                        , NSelected (NSelected (NSimple "ieee") "numeric_std") "all"
                        ]
                    ]
                  )
                ]
        , stVisibleLibs = Set.fromList ["std", "work"]
        , stUnitLibs = Map.empty
        , stUnitUsed = Map.empty
        , stProtectedBodies = Set.empty
        , stArchScopes = Map.empty
        , stProtMethodModes = Map.empty
        , stSubprogGenerics = Map.empty
        , stGuardedSignals = Set.empty
        , stSignalAssignProcs = Set.empty
        , stSubprogSignalParams = Map.empty
        , stArchInsts = Map.empty
        , stArchBlocks = Map.empty
        }
    where
        vInt = VInteger Nothing Nothing
        vReal = VReal Nothing Nothing
        vStr = VString Nothing (Just "string")
        vPhys = VPhysical Nothing "" [] Nothing
        vBit = VEnum [ELChar '0', ELChar '1'] (Just "bit")
        vBool = VEnum [ELId "false", ELId "true"] (Just "boolean")
        vAnyFile = VFile VUndefined Nothing
        mkSym :: Ident -> VType -> SymbolKind -> SymbolInfo
        mkSym ident ty kind = SymbolInfo ident ty kind Nothing Nothing
        mkFunc :: Ident -> [(Ident, VType, Bool)] -> VType -> SymbolInfo
        mkFunc fn params ret = mkSym fn sig kind
            where
                sig = VSubprogram [t | (_, t, _) <- params] (Just ret) Nothing
                kind = SKSubprogram (DId fn) params (Just ret)
        mkProc :: Ident -> [(Ident, VType, Bool)] -> SymbolInfo
        mkProc fn params = mkSym fn sig kind
            where
                sig = VSubprogram [t | (_, t, _) <- params] Nothing Nothing
                kind = SKSubprogram (DId fn) params Nothing
        mkBinOp :: Ident -> VType -> VType -> VType -> SymbolInfo
        mkBinOp op t1 t2 ret = mkSym op sig kind
            where
                sig = VSubprogram [t1, t2] (Just ret) Nothing
                kind = SKSubprogram (DString op) [("l", t1, False), ("r", t2, False)] (Just ret)
        mkUnOp :: Ident -> VType -> VType -> SymbolInfo
        mkUnOp op arg ret = mkSym op sig kind
            where
                sig = VSubprogram [arg] (Just ret) Nothing
                kind = SKSubprogram (DString op) [("v", arg, False)] (Just ret)
        sevTy =
            VEnum
                [ELId "note", ELId "warning", ELId "error", ELId "failure"]
                (Just "severity_level")
        baseScope =
            Scope
                ( Map.fromListWith
                    (++)
                    [ ( "boolean"
                      , [ mkSym
                            "boolean"
                            (VEnum [ELId "false", ELId "true"] (Just "boolean"))
                            SKType
                        ]
                      )
                    , ( "severity_level"
                      , [ mkSym
                            "severity_level"
                            sevTy
                            SKType
                        ]
                      )
                    , ("note", [mkSym "note" sevTy SKEnumLiteral])
                    , ("warning", [mkSym "warning" sevTy SKEnumLiteral])
                    , ("error", [mkSym "error" sevTy SKEnumLiteral])
                    , ("failure", [mkSym "failure" sevTy SKEnumLiteral])
                    , ("foreign", [mkSym "foreign" (VString Nothing (Just "string")) SKType])
                    , ( "bit"
                      , [ mkSym
                            "bit"
                            (VEnum [ELChar '0', ELChar '1'] (Just "bit"))
                            SKType
                        ]
                      )
                    , ( "integer"
                      , [ mkSym
                            "integer"
                            (VInteger Nothing (Just "integer"))
                            SKType
                        ]
                      )
                    , ( "real"
                      , [ mkSym
                            "real"
                            (VReal Nothing (Just "real"))
                            SKType
                        ]
                      )
                    , ( "time"
                      , [ mkSym
                            "time"
                            (VPhysical Nothing "fs" [] (Just "time"))
                            SKType
                        ]
                      )
                    , ("fs", [mkSym "fs" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("ps", [mkSym "ps" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("ns", [mkSym "ns" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("us", [mkSym "us" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("ms", [mkSym "ms" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("sec", [mkSym "sec" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("min", [mkSym "min" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ("hr", [mkSym "hr" (VPhysical Nothing "fs" [] (Just "time")) (SKObject ObjConstant)])
                    , ( "character"
                      , [ mkSym
                            "character"
                            (VEnum [] (Just "character"))
                            SKType
                        ]
                      )
                    , ( "string"
                      , [ mkSym
                            "string"
                            ( VArray
                                [VIndexUnconstrained]
                                (VEnum [] (Just "character"))
                                (Just "string")
                            )
                            SKType
                        ]
                      )
                    , ( "bit_vector"
                      , [ mkSym
                            "bit_vector"
                            ( VArray
                                [VIndexUnconstrained]
                                (VEnum [ELChar '0', ELChar '1'] Nothing)
                                Nothing
                            )
                            SKType
                        ]
                      )
                    , ( "integer_vector"
                      , [ mkSym
                            "integer_vector"
                            ( VArray
                                [VIndexUnconstrained]
                                (VInteger Nothing Nothing)
                                Nothing
                            )
                            SKType
                        ]
                      )
                    , ( "real_vector"
                      , [ mkSym
                            "real_vector"
                            ( VArray
                                [VIndexUnconstrained]
                                (VReal Nothing Nothing)
                                Nothing
                            )
                            SKType
                        ]
                      )
                    , ( "time_vector"
                      , [ mkSym
                            "time_vector"
                            ( VArray
                                [VIndexUnconstrained]
                                (VPhysical Nothing "fs" [] Nothing)
                                Nothing
                            )
                            SKType
                        ]
                      )
                    , ( "boolean_vector"
                      , [ mkSym
                            "boolean_vector"
                            ( VArray
                                [VIndexUnconstrained]
                                (VEnum [ELId "false", ELId "true"] Nothing)
                                Nothing
                            )
                            SKType
                        ]
                      )
                      -- Binary and Unary Operators
                    , ( "\"+\""
                      , [ mkBinOp "+" vInt vInt vInt
                        , mkBinOp "+" vReal vReal vReal
                        , mkBinOp "+" vPhys vPhys vPhys
                        , mkUnOp "+" vInt vInt
                        , mkUnOp "+" vReal vReal
                        , mkUnOp "+" vPhys vPhys
                        ]
                      )
                    , ( "\"-\""
                      , [ mkBinOp "-" vInt vInt vInt
                        , mkBinOp "-" vReal vReal vReal
                        , mkBinOp "-" vPhys vPhys vPhys
                        , mkUnOp "-" vInt vInt
                        , mkUnOp "-" vReal vReal
                        , mkUnOp "-" vPhys vPhys
                        ]
                      )
                    , ( "\"*\""
                      , [ mkBinOp "*" vInt vInt vInt
                        , mkBinOp "*" vReal vReal vReal
                        , mkBinOp "*" vPhys vInt vPhys
                        , mkBinOp "*" vInt vPhys vPhys
                        , mkBinOp "*" vPhys vReal vPhys
                        , mkBinOp "*" vReal vPhys vPhys
                        ]
                      )
                    , ( "\"/\""
                      , [ mkBinOp "/" vInt vInt vInt
                        , mkBinOp "/" vReal vReal vReal
                        , mkBinOp "/" vPhys vInt vPhys
                        , mkBinOp "/" vPhys vReal vPhys
                        , mkBinOp "/" vPhys vPhys vInt
                        ]
                      )
                    , ( "\"abs\""
                      , [ mkUnOp "abs" vInt vInt
                        , mkUnOp "abs" vReal vReal
                        , mkUnOp "abs" vPhys vPhys
                        ]
                      )
                    , ( "\"not\""
                      , [ mkUnOp "not" vBit vBit
                        , mkUnOp "not" vBool vBool
                        ]
                      )
                    , ( "rising_edge"
                      , [mkFunc "rising_edge" [("s", vBit, False)] vBool]
                      )
                    , ( "falling_edge"
                      , [mkFunc "falling_edge" [("s", vBit, False)] vBool]
                      )
                    , ( "to_string"
                      , [ mkFunc "to_string" [("value", VUndefined, False)] vStr
                        , mkFunc "to_string" [("value", VUndefined, False), ("format", VUndefined, False)] vStr
                        ]
                      )
                    , ( "to_bstring"
                      , [mkFunc "to_bstring" [("value", VUndefined, False)] vStr]
                      )
                    , ( "to_binary_string"
                      , [mkFunc "to_binary_string" [("value", VUndefined, False)] vStr]
                      )
                    , ( "to_ostring"
                      , [mkFunc "to_ostring" [("value", VUndefined, False)] vStr]
                      )
                    , ( "to_octal_string"
                      , [mkFunc "to_octal_string" [("value", VUndefined, False)] vStr]
                      )
                    , ( "to_hstring"
                      , [mkFunc "to_hstring" [("value", VUndefined, False)] vStr]
                      )
                    , ( "to_hex_string"
                      , [mkFunc "to_hex_string" [("value", VUndefined, False)] vStr]
                      )
                    , ( "minimum"
                      , [ mkFunc "minimum" [("l", VUndefined, False), ("r", VUndefined, False)] VUndefined
                        , mkFunc "minimum" [("v", VUndefined, False)] VUndefined
                        ]
                      )
                    , ( "maximum"
                      , [ mkFunc "maximum" [("l", VUndefined, False), ("r", VUndefined, False)] VUndefined
                        , mkFunc "maximum" [("v", VUndefined, False)] VUndefined
                        ]
                      )
                    , ( "endfile"
                      , [mkFunc "endfile" [("f", vAnyFile, False)] vBool]
                      )
                    , ( "read"
                      , [ mkProc "read" [("f", vAnyFile, False), ("value", VUndefined, False)]
                        , mkProc "read" [("f", vAnyFile, False), ("value", VUndefined, False), ("length", vInt, False)]
                        ]
                      )
                    , ( "write"
                      , [mkProc "write" [("f", vAnyFile, False), ("value", VUndefined, False)]]
                      )
                    , ( "flush"
                      , [mkProc "flush" [("f", vAnyFile, False)]]
                      )
                    ]
                )
                []

-- | Global symbol table context
emptySymbolTable :: SymbolTable
emptySymbolTable = initialSymbolTable

-- | Create an empty scope
emptyScope :: Scope
emptyScope = Scope Map.empty []

-- | Return the innermost scope on the stack, or 'emptyScope' if empty.
currentScope :: SymbolTable -> Scope
currentScope st = case stStack st of
    (curr : _) -> curr
    [] -> emptyScope

-- | Return the outermost (root) scope on the stack, or 'emptyScope' if empty.
rootScope :: SymbolTable -> Scope
rootScope st = case reverse (stStack st) of
    (root : _) -> root
    [] -> emptyScope

-- | Push a new scope onto the stack
pushScope :: SymbolTable -> SymbolTable
pushScope st = st{stStack = emptyScope : stStack st}

-- | Push a temporary scope containing VHDL-2019 predefined conditional analysis
-- string constants (@vhdl_version@, @tool_type@, @tool_vendor@, @tool_name@,
-- @tool_edition@, @tool_version@).
pushCondAnalyzeScope :: SymbolTable -> SymbolTable
pushCondAnalyzeScope st = st{stStack = condScope : stStack st}
    where
        strTy = VString Nothing (Just "string")
        condNames =
            [ "vhdl_version"
            , "tool_type"
            , "tool_vendor"
            , "tool_name"
            , "tool_edition"
            , "tool_version"
            ]
        condScope =
            Scope
                ( Map.fromList
                    [ (n, [SymbolInfo n strTy (SKObject ObjConstant) Nothing Nothing])
                    | n <- condNames
                    ]
                )
                []

-- | Pop the current scope from the stack
popScope :: SymbolTable -> SymbolTable
popScope st = st{stStack = drop 1 (stStack st)}

-- | Add a scope to the used scopes of the current scope, skipping
-- exact duplicate scope references already attached to this scope.
useScope :: Scope -> SymbolTable -> SymbolTable
useScope sc st@SymbolTable{stStack = curr : rest}
    | any (fastPtrEq sc) (scUsed curr) = st
    | otherwise = st{stStack = curr{scUsed = sc : scUsed curr} : rest}
useScope _ st = st

-- | Replace the used scopes attached to the root (bottom) scope.
setRootUsed :: [Scope] -> SymbolTable -> SymbolTable
setRootUsed newUsed st@SymbolTable{stStack = stk}
    | null stk = st
    | otherwise = st{stStack = go stk}
    where
        go [r] = [r{scUsed = newUsed}]
        go (x : xs) = x : go xs
        go [] = []

-- | Append scopes behind the existing used scopes on the root scope, skipping
-- exact duplicate scope references.
appendRootUsed :: [Scope] -> SymbolTable -> SymbolTable
appendRootUsed extra st@SymbolTable{stStack = stk}
    | null stk || null extra = st
    | otherwise = st{stStack = go stk}
    where
        go [r] =
            let cur = scUsed r
                filtered = filter (\sc -> not (any (fastPtrEq sc) cur)) extra
             in [r{scUsed = cur ++ filtered}]
        go (x : xs) = x : go xs
        go [] = []

-- | Insert a symbol into the current scope
insertSymbol :: SymbolInfo -> SymbolTable -> SymbolTable
insertSymbol info st@SymbolTable{stStack = curr : rest} =
    st{stStack = curr' : rest}
    where
        lowerName = T.toLower (symIdent info)
        symbols = scSymbols curr
        existing = Map.findWithDefault [] lowerName symbols
        curr' = curr{scSymbols = Map.insert lowerName (info : existing) symbols}
insertSymbol _ st = st

-- | Lookup a symbol by name in the current scope stack and used scopes.
--   Stops at the first scope in the stack that contains the name.
lookupSymbol :: Ident -> SymbolTable -> [SymbolInfo]
lookupSymbol name st = nubSymbols (go (stStack st))
    where
        lowerName = T.toLower name
        cleanName = T.dropAround (== '"') lowerName
        quotedName = "\"" <> cleanName <> "\""
        keys
            | cleanName == lowerName = [cleanName, quotedName]
            | otherwise = [lowerName, cleanName]
        lookupKeys sc = concatMap (\k -> Map.findWithDefault [] k (scSymbols sc)) keys
        go [] = lookupInScope (stStandard st)
        go (sc : rest)
            | null found = go rest
            | all isOverloadableSymbol found = found ++ go rest
            | otherwise = found
            where
                found = lookupInScope sc
        lookupInScope sc = lookupKeys sc ++ concatMap lookupInScope (scUsed sc)
        nubSymbols = goNub []
            where
                goNub acc [] = reverse acc
                goNub acc (x : xs)
                    | any (sameSym x) acc = goNub acc xs
                    | otherwise = goNub (x : acc) xs
                sameSym a b = normId (symIdent a) == normId (symIdent b) && sameSymDef a b
                normId = T.dropAround (== '"') . T.toLower
                sameSymDef a b = case (symKind a, symKind b) of
                    (SKSubprogram _ p1 r1, SKSubprogram _ p2 r2) ->
                        sameRetIgnoreAnon r1 r2
                            && length p1 == length p2
                            && and
                                ( zipWith
                                    sameTypeIgnoreAnon
                                    (map (\(_, t, _) -> t) p1)
                                    (map (\(_, t, _) -> t) p2)
                                )
                    (SKEnumLiteral, SKEnumLiteral) -> symType a == symType b
                    (SKType, SKType) -> symType a == symType b
                    (k1, k2) -> k1 == k2
                sameRetIgnoreAnon Nothing Nothing = True
                sameRetIgnoreAnon (Just t1) (Just t2) = sameTypeIgnoreAnon t1 t2
                sameRetIgnoreAnon _ _ = False
                sameTypeIgnoreAnon t1 t2
                    | t1 == t2 = True
                    | otherwise = case (t1, t2) of
                        (VEnum l1 mn1, VEnum l2 mn2) ->
                            sameMaybeName mn1 mn2 || ((isNothing mn1 || isNothing mn2) && l1 == l2)
                        (VInteger _ mn1, VInteger _ mn2) ->
                            sameMaybeName mn1 mn2
                                || ( isStdName ["integer", "natural", "positive"] mn1
                                        && isStdName ["integer", "natural", "positive"] mn2
                                   )
                        (VReal _ mn1, VReal _ mn2) ->
                            sameMaybeName mn1 mn2
                                || (isStdName ["real"] mn1 && isStdName ["real"] mn2)
                        (VPhysical _ _ _ mn1, VPhysical _ _ _ mn2) ->
                            sameMaybeName mn1 mn2
                                || (isStdName ["time"] mn1 && isStdName ["time"] mn2)
                        (VString _ mn1, VString _ mn2) ->
                            sameMaybeName mn1 mn2
                                || (isStdName ["string"] mn1 && isStdName ["string"] mn2)
                        _ -> False
                sameMaybeName (Just n1) (Just n2) = T.toLower n1 == T.toLower n2
                sameMaybeName _ _ = False
                isStdName _ Nothing = True
                isStdName allowed (Just n) = T.toLower n `elem` allowed
                isNothing Nothing = True
                isNothing _ = False

-- | Register a library with a dedicated top-level scope.
defineLibrary :: Ident -> Scope -> SymbolTable -> SymbolTable
defineLibrary name scope st =
    st
        { stLibraries = Map.insert lowerName scope (stLibraries st)
        , stDedicatedLibs = Set.insert lowerName (stDedicatedLibs st)
        }
    where
        lowerName = T.toLower name

-- | Get a library by name
getLibrary :: Ident -> SymbolTable -> Maybe Scope
getLibrary name st = Map.lookup name (stLibraries st)

-- | Check if any incomplete types in the scope were never completed.
checkIncompleteTypes :: Scope -> Either String ()
checkIncompleteTypes (Scope symMap _) = case incompleteSyms of
    (name : _) ->
        Left $
            "Incomplete type '" ++ T.unpack name ++ "' was not completed by a full type definition"
    [] -> Right ()
    where
        incompleteSyms =
            [ name
            | (_, s : _) <- Map.toList symMap
            , VIncomplete name <- [symType s]
            ]
