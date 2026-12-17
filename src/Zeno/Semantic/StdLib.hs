{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.StdLib
-- Description : Pre-compiled VHDL standard libraries
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module contains the raw VHDL source for all standard and IEEE packages,
-- and functions to load/elaborate them into a 'SymbolTable'.
module Zeno.Semantic.StdLib
    ( defaultSymbolTable
    , allBuiltinUnits
    , getBuiltinDesignFile
    )
where

-- Standard libraries
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- Zeno modules
import Zeno.Frontend.AST (DesignFile (..))
import Zeno.Frontend.Lexer (tokenize)
import Zeno.Frontend.Parser (parseDesignFile)
import Zeno.Semantic.Analyzer (analyzeDesignFile)
import Zeno.Semantic.StdLib.Sources
    ( allBuiltinUnits
    , envSrc
    , getBuiltinDesignFile
    , ieeeSources
    , reflectionSrc
    , standardSrc
    , textioSrc
    )
import Zeno.Semantic.SymbolTable
    ( SymbolTable (..)
    , defineLibrary
    , emptyScope
    , emptySymbolTable
    )
import Zeno.Semantic.Types
    ( Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VType (..)
    )

-- | Helper function to tokenize, parse, and analyze a VHDL standard library.
loadLibraryHelper :: String -> T.Text -> SymbolTable -> Scope
loadLibraryHelper name src baseSt =
    either (lexError name) parseAndAnalyze (tokenize src)
    where
        parseAndAnalyze tokens =
            either (parseError name) analyzeDesign (parseDesignFile tokens)

        analyzeDesign ast =
            either (analyzeError name) getScope (analyzeDesignFile ast stParam)

        getScope st = extractScope (stStack st)

        extractScope [] = emptyScope
        extractScope (sc : _) = sc

        stParam = baseSt{stStack = emptyScope : stStack baseSt}

        lexError n err = error $ "Failed to lex " ++ n ++ ": " ++ show err
        parseError n err = error $ "Failed to parse " ++ n ++ ": " ++ show err
        analyzeError n err = error $ "Failed to analyze " ++ n ++ ": " ++ show err

lazyPackageSymbol :: String -> T.Text -> SymbolTable -> SymbolInfo
lazyPackageSymbol name src baseSt =
    SymbolInfo
        (T.pack name)
        (VInterface Nothing)
        (SKPackage [])
        (Just lazyPkgScope)
        Nothing
    where
        lazyPkgScope = extractPackage name (loadLibraryHelper name src baseSt)

        extractPackage n sc =
            case Map.lookup (T.pack n) (scSymbols sc) of
                Just (SymbolInfo _ _ (SKPackage _) (Just psc) _ : _) -> psc
                _ -> emptyScope

-- | SymbolTable populated with all pre-compiled standard libraries.
defaultSymbolTable :: SymbolTable
defaultSymbolTable =
    let -- Parse std.standard STRICTLY (we need its implicit operators in base scope)
        parsedStdScope =
            loadLibraryHelper
                "standard"
                standardSrc
                (emptySymbolTable{stStack = [emptyScope]})

        -- Extract the inner scope of the "standard" package
        stdPkgSymbols =
            maybe
                emptyScope
                extractPackage
                (Map.lookup "standard" (scSymbols parsedStdScope))

        extractPackage (SymbolInfo _ _ (SKPackage _) (Just sc) _ : _) = sc
        extractPackage _ = emptyScope

        -- Filter standardScope to only keep subprograms (implicit operators)
        implicitOps = Map.filter (any isSubprog) (scSymbols parsedStdScope)
        isSubprog (SymbolInfo _ _ (SKSubprogram _ _ _) _ _) = True
        isSubprog _ = False
        filteredStandardScope = Scope implicitOps []

        -- Combine the inner standard types with the implicit operators and built-in operators
        builtInScope = case stStack emptySymbolTable of
            (bs : _) -> bs
            [] -> emptyScope
        builtInOps = Scope (Map.filter (any isSubprog) (scSymbols builtInScope)) []
        combinedStdScope = mergeScopes (mergeScopes stdPkgSymbols filteredStandardScope) builtInOps

        -- Keep std.standard symbols in stStandard so rootScope only holds current library units
        stWithStd =
            emptySymbolTable
                { stStack = [emptyScope]
                , stStandard = combinedStdScope
                }

        -- Combine STD library scope lazily
        lazyStdScope =
            Scope
                { scSymbols =
                    Map.fromList
                        [ ("standard", [lazyPackageSymbol "standard" standardSrc (emptySymbolTable{stStack = [emptyScope]})])
                        , ("textio", [lazyPackageSymbol "textio" textioSrc stFinal])
                        , ("env", [lazyPackageSymbol "env" envSrc stFinal])
                        , ("reflection", [lazyPackageSymbol "reflection" reflectionSrc stFinal])
                        ]
                , scUsed = []
                }

        stWithStdFull = defineLibrary "std" lazyStdScope stWithStd

        -- IEEE Libraries lazily
        lazyIeeeScope =
            Scope
                { scSymbols =
                    Map.fromList
                        [ (T.pack name, [lazyPackageSymbol name src stFinal])
                        | (name, src) <- ieeeSources
                        ]
                , scUsed = []
                }

        stFinal = defineLibrary "ieee" lazyIeeeScope stWithStdFull
     in stFinal

-- | Merge two scopes by taking union of symbols and appending imports.
mergeScopes :: Scope -> Scope -> Scope
mergeScopes (Scope syms1 used1) (Scope syms2 used2) =
    Scope (Map.unionWith (++) syms1 syms2) (used1 ++ used2)
