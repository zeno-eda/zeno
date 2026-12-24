{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Frontend
-- Description : Stage 1 facade (lexing and parsing) for Zeno VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Public Stage 1 API turning VHDL source files into 'ParsedDesign',
-- decoupling callers from internal lexer and parser implementation modules.
module Zeno.Frontend
    ( -- * Stage 1 Data Types
      ParsedUnit (..)
    , ParsedDesign (..)
    , FrontendError (..)

      -- * Stage 1 Entry Points
    , parseSourceFile
    , parseSourceFiles
    , assembleParsedDesign
    , parseVHDLText
    , parseExprText

      -- * Re-exported AST & Error Types
    , DesignFile (..)
    , DesignUnit (..)
    , Expr
    , Ident
    , Located (..)
    , SrcLoc (..)
    , SrcSpan (..)
    , LexError (..)
    , ParseError (..)
    )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Frontend.AST
    ( DesignFile (..)
    , DesignUnit (..)
    , Expr
    , Ident
    , Located (..)
    , SrcLoc (..)
    , SrcSpan (..)
    )
import Zeno.Frontend.Combinators (ParseError (..))
import Zeno.Frontend.Lexer (LexError (..), tokenize)
import Zeno.Frontend.Parser (parseDesignFile, parseExprEOF)

-- | A single parsed VHDL source file paired with its source text and parsed units.
data ParsedUnit = ParsedUnit
    { puFilePath :: !FilePath
    , puSource :: !T.Text
    , puUnits :: ![Located DesignUnit]
    }
    deriving (Show)

-- | Combined Stage 1 design artifact ready for semantic analysis.
data ParsedDesign = ParsedDesign
    { pdDesignFile :: !DesignFile
    , pdFileUnits :: ![ParsedUnit]
    , pdUnitFilePaths :: !(Map.Map SrcSpan FilePath)
    , pdPkgFilePaths :: !(Map.Map Ident FilePath)
    }
    deriving (Show)

-- | Structured error raised during VHDL lexing or parsing.
data FrontendError
    = FrontendLexError !FilePath !T.Text !LexError
    | FrontendParseError !FilePath !T.Text !ParseError
    deriving (Show)

-- | Lex and parse a single VHDL source buffer.
parseSourceFile :: FilePath -> T.Text -> Either FrontendError ParsedUnit
parseSourceFile file content = do
    tokens <- either (Left . FrontendLexError file content) Right (tokenize content)
    DesignFile units <-
        either (Left . FrontendParseError file content) Right (parseDesignFile tokens)
    Right (ParsedUnit file content units)

-- | Lex and parse a standalone VHDL expression (e.g., for CLI @-g@ overrides).
parseExprText :: T.Text -> Either FrontendError Expr
parseExprText content = do
    tokens <- either (Left . FrontendLexError "<generic>" content) Right (tokenize content)
    either (Left . FrontendParseError "<generic>" content) Right (parseExprEOF tokens)

-- | Assemble individually parsed source files into a combined 'ParsedDesign'.
assembleParsedDesign :: [ParsedUnit] -> ParsedDesign
assembleParsedDesign parsed =
    ParsedDesign
        { pdDesignFile = DesignFile [u | pu <- parsed, u <- puUnits pu]
        , pdFileUnits = parsed
        , pdUnitFilePaths =
            Map.fromList
                [(sp, puFilePath pu) | pu <- parsed, L sp _ <- puUnits pu]
        , pdPkgFilePaths =
            Map.union
                ( Map.fromList
                    [ (T.toLower name, puFilePath pu)
                    | pu <- parsed
                    , L _ (PackageBody name _) <- puUnits pu
                    ]
                )
                ( Map.fromList
                    [ (T.toLower name, puFilePath pu)
                    | pu <- parsed
                    , L _ (PackageDecl name _ _) <- puUnits pu
                    ]
                )
        }

-- | Parse multiple VHDL source files into a 'ParsedDesign'.
parseSourceFiles :: [(FilePath, T.Text)] -> Either FrontendError ParsedDesign
parseSourceFiles = fmap assembleParsedDesign . mapM (uncurry parseSourceFile)

-- | Parse an in-memory VHDL snippet into a 'ParsedDesign'.
parseVHDLText :: T.Text -> Either FrontendError ParsedDesign
parseVHDLText src = parseSourceFiles [("<input>", src)]
