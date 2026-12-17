{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.StdLib.Sources
-- Description : Built-in VHDL standard library sources and lazy AST lookup
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Pure VHDL standard library source mappings and lazy parser lookup, decoupled
-- from "Zeno.Semantic.Analyzer" so "Zeno.Elaboration" can load built-in
-- package ASTs without depending on semantic analysis passes.
module Zeno.Semantic.StdLib.Sources
    ( standardSrc
    , textioSrc
    , envSrc
    , reflectionSrc
    , ieeeSources
    , allBuiltinUnits
    , getBuiltinDesignFile
    )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Zeno.Frontend.AST (DesignFile (..), DesignUnit, Ident, Located)
import Zeno.Frontend.Lexer (tokenize)
import Zeno.Frontend.Parser (parseDesignFile)
import Zeno.Semantic.StdLib.Embedded (embeddedLibraries)

std_logic_1164Src :: T.Text
std_logic_1164Src = Map.findWithDefault "" ("ieee", "std_logic_1164") embeddedLibraries

numeric_stdSrc :: T.Text
numeric_stdSrc = Map.findWithDefault "" ("ieee", "numeric_std") embeddedLibraries

numeric_bitSrc :: T.Text
numeric_bitSrc = Map.findWithDefault "" ("ieee", "numeric_bit") embeddedLibraries

fixed_float_typesSrc :: T.Text
fixed_float_typesSrc = Map.findWithDefault "" ("ieee", "fixed_float_types") embeddedLibraries

fixed_generic_pkgSrc :: T.Text
fixed_generic_pkgSrc = Map.findWithDefault "" ("ieee", "fixed_generic_pkg") embeddedLibraries

float_generic_pkgSrc :: T.Text
float_generic_pkgSrc = Map.findWithDefault "" ("ieee", "float_generic_pkg") embeddedLibraries

fixed_pkgSrc :: T.Text
fixed_pkgSrc = Map.findWithDefault "" ("ieee", "fixed_pkg") embeddedLibraries

float_pkgSrc :: T.Text
float_pkgSrc = Map.findWithDefault "" ("ieee", "float_pkg") embeddedLibraries

math_realSrc :: T.Text
math_realSrc = Map.findWithDefault "" ("ieee", "math_real") embeddedLibraries

math_complexSrc :: T.Text
math_complexSrc = Map.findWithDefault "" ("ieee", "math_complex") embeddedLibraries

electricalSrc :: T.Text
electricalSrc = Map.findWithDefault "" ("ieee", "electrical_systems") embeddedLibraries

mechanicalSrc :: T.Text
mechanicalSrc = Map.findWithDefault "" ("ieee", "mechanical_systems") embeddedLibraries

energySrc :: T.Text
energySrc = Map.findWithDefault "" ("ieee", "energy_systems") embeddedLibraries

thermalSrc :: T.Text
thermalSrc = Map.findWithDefault "" ("ieee", "thermal_systems") embeddedLibraries

fluidicSrc :: T.Text
fluidicSrc = Map.findWithDefault "" ("ieee", "fluidic_systems") embeddedLibraries

radiantSrc :: T.Text
radiantSrc = Map.findWithDefault "" ("ieee", "radiant_systems") embeddedLibraries

fundamentalConstantsSrc :: T.Text
fundamentalConstantsSrc =
    Map.findWithDefault "" ("ieee", "fundamental_constants") embeddedLibraries

-- | VHDL @std.standard@ package source text.
standardSrc :: T.Text
standardSrc = Map.findWithDefault "" ("std", "standard") embeddedLibraries

-- | VHDL @std.textio@ package source text.
textioSrc :: T.Text
textioSrc = Map.findWithDefault "" ("std", "textio") embeddedLibraries

numeric_std_unsignedSrc :: T.Text
numeric_std_unsignedSrc = Map.findWithDefault "" ("ieee", "numeric_std_unsigned") embeddedLibraries

numeric_bit_unsignedSrc :: T.Text
numeric_bit_unsignedSrc = Map.findWithDefault "" ("ieee", "numeric_bit_unsigned") embeddedLibraries

std_logic_arithSrc :: T.Text
std_logic_arithSrc = Map.findWithDefault "" ("ieee", "std_logic_arith") embeddedLibraries

std_logic_unsignedSrc :: T.Text
std_logic_unsignedSrc = Map.findWithDefault "" ("ieee", "std_logic_unsigned") embeddedLibraries

std_logic_signedSrc :: T.Text
std_logic_signedSrc = Map.findWithDefault "" ("ieee", "std_logic_signed") embeddedLibraries

std_logic_miscSrc :: T.Text
std_logic_miscSrc = Map.findWithDefault "" ("ieee", "std_logic_misc") embeddedLibraries

std_logic_textioSrc :: T.Text
std_logic_textioSrc = Map.findWithDefault "" ("ieee", "std_logic_textio") embeddedLibraries

numeric_std_textioSrc :: T.Text
numeric_std_textioSrc = Map.findWithDefault "" ("ieee", "numeric_std_textio") embeddedLibraries

-- | VHDL @std.env@ package source text.
envSrc :: T.Text
envSrc = Map.findWithDefault "" ("std", "env") embeddedLibraries

-- | VHDL @std.reflection@ package source text.
reflectionSrc :: T.Text
reflectionSrc = Map.findWithDefault "" ("std", "reflection") embeddedLibraries

-- | Association list of built-in IEEE library package names and sources.
ieeeSources :: [(String, T.Text)]
ieeeSources =
    [ ("std_logic_1164", std_logic_1164Src)
    , ("numeric_std", numeric_stdSrc)
    , ("numeric_bit", numeric_bitSrc)
    , ("numeric_std_unsigned", numeric_std_unsignedSrc)
    , ("numeric_bit_unsigned", numeric_bit_unsignedSrc)
    , ("std_logic_arith", std_logic_arithSrc)
    , ("std_logic_unsigned", std_logic_unsignedSrc)
    , ("std_logic_signed", std_logic_signedSrc)
    , ("std_logic_misc", std_logic_miscSrc)
    , ("std_logic_textio", "use std.standard.all;\n" <> std_logic_textioSrc)
    , ("numeric_std_textio", "use std.standard.all;\n" <> numeric_std_textioSrc)
    , ("fixed_float_types", fixed_float_typesSrc)
    , ("fixed_generic_pkg", fixed_generic_pkgSrc)
    , ("float_generic_pkg", float_generic_pkgSrc)
    , ("fixed_pkg", fixed_pkgSrc)
    , ("float_pkg", float_pkgSrc)
    , ("math_real", math_realSrc)
    , ("math_complex", math_complexSrc)
    , ("electrical_systems", electricalSrc)
    , ("mechanical_systems", mechanicalSrc)
    , ("energy_systems", energySrc)
    , ("thermal_systems", thermalSrc)
    , ("fluidic_systems", fluidicSrc)
    , ("radiant_systems", radiantSrc)
    , ("fundamental_constants", fundamentalConstantsSrc)
    ]

-- | List of all built-in library design units, parsed and located.
allBuiltinUnits :: [Located DesignUnit]
allBuiltinUnits = []

parseLazy :: T.Text -> [Located DesignUnit]
parseLazy src = either (const []) parseTokens (tokenize src)
    where
        parseTokens tokens =
            either (const []) extractUnits (parseDesignFile tokens)
        extractUnits (DesignFile units) = units

allSources :: [(T.Text, T.Text)]
allSources =
    [ ("standard", standardSrc)
    , ("textio", textioSrc)
    , ("env", envSrc)
    , ("reflection", reflectionSrc)
    ]
        ++ [(T.pack name, src) | (name, src) <- ieeeSources]

-- | Look up and parse a built-in VHDL package by name.
getBuiltinDesignFile :: Ident -> [Located DesignUnit]
getBuiltinDesignFile name =
    case lookup (T.toLower name) allSources of
        Just src -> parseLazy src
        Nothing -> []
