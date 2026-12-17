-- |
-- Module      : Zeno.Frontend.Token
-- Description : Lexical tokens for VHDL
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the lexical token type and located tokens with source spans.
module Zeno.Frontend.Token
    ( Token (..)
    , LocatedToken (..)
    )
where

import Data.Text (Text)

import Zeno.Frontend.AST (SrcSpan)

-- | The distinct token categories in VHDL
data Token
    = -- | Identifiers (e.g., "clk", "\extended ident\")
      TIdent !Text
    | -- | Reserved words (normalized to lowercase, e.g., "entity")
      TKeyword !Text
    | -- | Operators and punctuation (e.g., "<=", "=>", ":=", ";", "??")
      TSymbol !Text
    | -- | String literals
      TString !Text
    | -- | Character literals
      TChar !Char
    | -- | Bit string literals (Optional Length, Optional Sign, Raw String)
      TBitString !(Maybe Integer) !(Maybe Char) !Text
    | -- | Integer literals (Value, Optional Base)
      TInt !Integer !(Maybe Int)
    | -- | Floating-point literals (Value, Optional Base)
      TFloat !Double !(Maybe Int)
    | -- | VHDL-2019 Tool/Preprocessor Directives (e.g., "`warning", "`if")
      TDirective !Text
    | -- | End of file marker
      TEOF
    deriving (Show, Eq)

-- | A Token paired with its location in the source code
data LocatedToken = LToken !SrcSpan !Token
    deriving (Show, Eq)
