{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Frontend.Combinators
-- Description : Parser combinators for the VHDL parser
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Custom monadic parser combinators with non-backtracking alternative,
-- detailed error reporting, and source span extraction.
module Zeno.Frontend.Combinators
    ( ParseError (..)
    , Parser (..)
    , deepestError
    , try
    , spanFromTokens
    , mergeErrors
    , eof
    , peek
    , anyToken
    , matchToken
    , identifier
    , keyword
    , keywordOrIdent
    , failParser
    , symbol
    , directive
    , withSpan
    , located
    , (<?>)
    )
where

-- Standard libraries
import Control.Applicative (Alternative (..))
import Control.Monad (ap)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T

-- Zeno modules
import Zeno.Frontend.AST (Located (..), SrcLoc (..), SrcSpan (..))
import Zeno.Frontend.Token (LocatedToken (..), Token (..))
import qualified Zeno.Frontend.Token as Tok

-- | Represents a parsing failure.
data ParseError = ParseError
    { peSpan :: !SrcSpan
    , peExpected :: [Text]
    , peFound :: Text
    }
    deriving (Show, Eq)

-- | Monadic parser wrapping a list-of-tokens transition function.
newtype Parser a = Parser
    { runParser
        :: [LocatedToken]
        -> Either ParseError (a, [LocatedToken])
    }

instance Functor Parser where
    fmap f (Parser p) = Parser $ \tokens -> case p tokens of
        Left err -> Left err
        Right (a, rest) -> Right (f a, rest)

instance Applicative Parser where
    pure a = Parser $ \tokens -> Right (a, tokens)
    (<*>) = ap

instance Monad Parser where
    return = pure
    (Parser p) >>= f = Parser $ \tokens -> case p tokens of
        Left err -> Left err
        Right (a, rest) -> runParser (f a) rest

instance Alternative Parser where
    empty = Parser $ \tokens ->
        Left $
            ParseError
                (spanFromTokens tokens)
                []
                "empty"
    Parser p1 <|> Parser p2 = Parser $ \tokens ->
        case p1 tokens of
            Right res -> Right res
            Left err1 ->
                -- Non-backtracking: only try p2 if p1 consumed nothing.
                let l1 = slLine (spanStart (peSpan err1))
                    c1 = slCol (spanStart (peSpan err1))
                    spStart = spanFromTokens tokens
                    lS = slLine (spanStart spStart)
                    cS = slCol (spanStart spStart)
                 in if l1 > lS || (l1 == lS && c1 > cS)
                        then Left err1 -- p1 consumed tokens and failed
                        else case p2 tokens of
                            Right res -> Right res
                            Left err2 -> Left (deepestError err1 err2)

-- | Selects the parser error that progressed the furthest in the source file.
deepestError :: ParseError -> ParseError -> ParseError
deepestError e1@(ParseError sp1 exp1 fnd1) e2@(ParseError sp2 exp2 fnd2)
    | l1 > l2 || (l1 == l2 && c1 > c2) = e1
    | l2 > l1 || (l2 == l1 && c2 > c1) = e2
    | otherwise =
        let mergedExp = case exp1 of
                [] -> exp2
                _ -> case exp2 of
                    [] -> exp1
                    _ -> exp1 ++ exp2
         in ParseError sp1 mergedExp fnd1
    where
        l1 = slLine (spanStart sp1)
        c1 = slCol (spanStart sp1)
        l2 = slLine (spanStart sp2)
        c2 = slCol (spanStart sp2)

-- | Resets the error location if the parser fails, enabling backtracking.
try :: Parser a -> Parser a
try (Parser p) = Parser $ \tokens ->
    case p tokens of
        Right res -> Right res
        Left err -> Left (err{peSpan = spanFromTokens tokens})

-- | Extracts the starting span of the token list.
spanFromTokens :: [LocatedToken] -> SrcSpan
spanFromTokens [] = SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)
spanFromTokens (LToken sp _ : _) = sp

-- | Merges two parsing errors, combining their expected tokens list.
mergeErrors :: ParseError -> ParseError -> ParseError
mergeErrors (ParseError sp1 exp1 fnd1) (ParseError _ exp2 _) =
    ParseError sp1 (exp1 ++ exp2) fnd1

-- | Asserts that the parser has reached the end of the token stream.
eof :: Parser ()
eof = Parser $ \tokens -> case tokens of
    [] -> Right ((), [])
    (LToken _ Tok.TEOF : rest) -> Right ((), rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["EOF"] (T.pack $ show tok)

-- | Peeks at the next token without consuming it.
peek :: Parser (Maybe LocatedToken)
peek = Parser $ \tokens -> case tokens of
    [] -> Right (Nothing, [])
    (t : _) -> Right (Just t, tokens)

-- | Consumes and returns the next token.
anyToken :: Parser LocatedToken
anyToken = Parser $ \tokens -> case tokens of
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["any token"]
                "EOF"
    (t : rest) -> Right (t, rest)

-- | Matches a specific token.
matchToken :: Tok.Token -> Parser LocatedToken
matchToken expected = Parser $ \tokens -> case tokens of
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                [T.pack $ show expected]
                "EOF"
    (t@(LToken sp tok) : rest)
        | tok == expected -> Right (t, rest)
        | otherwise ->
            Left $
                ParseError
                    sp
                    [T.pack $ show expected]
                    (T.pack $ show tok)

-- | Parses an identifier.
identifier :: Parser Text
identifier = Parser $ \tokens -> case tokens of
    (LToken _ (Tok.TIdent txt) : rest) -> Right (txt, rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["identifier"] (T.pack $ show tok)
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["identifier"]
                "EOF"

-- | Matches a keyword.
keyword :: Text -> Parser ()
keyword kw = Parser $ \tokens -> case tokens of
    (LToken _ (Tok.TKeyword k) : rest)
        | k == kw -> Right ((), rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["keyword " <> kw] (T.pack $ show tok)
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["keyword " <> kw]
                "EOF"

-- | Matches a keyword or an identifier with the given name (case-insensitive).
keywordOrIdent :: Text -> Parser ()
keywordOrIdent kw = Parser $ \tokens -> case tokens of
    (LToken _ (Tok.TKeyword k) : rest)
        | k == kw -> Right ((), rest)
    (LToken _ (Tok.TIdent k) : rest)
        | T.toLower k == kw -> Right ((), rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["keyword or identifier " <> kw] (T.pack $ show tok)
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["keyword or identifier " <> kw]
                "EOF"

-- | Fails the parser with a custom error message.
failParser :: Text -> Parser a
failParser msg = Parser $ \tokens -> case tokens of
    (LToken sp _ : _) -> Left $ ParseError sp [msg] "error"
    [] -> Left $ ParseError (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) [msg] "EOF"

-- | Matches a punctuation or operator symbol.
symbol :: Text -> Parser ()
symbol sym = Parser $ \tokens -> case tokens of
    (LToken _ (Tok.TSymbol s) : rest)
        | s == sym -> Right ((), rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["symbol " <> sym] (T.pack $ show tok)
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["symbol " <> sym]
                "EOF"

-- | Matches a compiler directive.
directive :: Text -> Parser ()
directive dir = Parser $ \tokens -> case tokens of
    (LToken _ (Tok.TDirective d) : rest)
        | d == dir -> Right ((), rest)
    (LToken sp tok : _) ->
        Left $ ParseError sp ["directive " <> dir] (T.pack $ show tok)
    [] ->
        Left $
            ParseError
                (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0))
                ["directive " <> dir]
                "EOF"

-- | Runs a parser and retrieves the span consumed by it.
withSpan :: Parser a -> Parser (SrcSpan, a)
withSpan (Parser p) = Parser $ \tokens -> case p tokens of
    Left err -> Left err
    Right (a, rest) ->
        let sp = case tokens of
                [] -> SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)
                (LToken (SrcSpan start end0) _ : ts) ->
                    case rest of
                        [] ->
                            let findLastEnd prevEnd [] = prevEnd
                                findLastEnd _ (LToken (SrcSpan _ e) _ : restTs) =
                                    findLastEnd e restTs
                             in SrcSpan start (findLastEnd end0 ts)
                        (LToken (SrcSpan rStart _) _ : _)
                            | rStart == start -> SrcSpan start start
                            | otherwise ->
                                let rLine = slLine rStart
                                    rCol = slCol rStart
                                    findEnd prevEnd [] = prevEnd
                                    findEnd prevEnd (LToken (SrcSpan (SrcLoc l c) e) _ : restTs)
                                        | l > rLine || (l == rLine && c >= rCol) = prevEnd
                                        | otherwise = findEnd e restTs
                                 in SrcSpan start (findEnd end0 ts)
         in Right ((sp, a), rest)

-- | Runs a parser and wraps the result in a Located datatype.
located :: Parser a -> Parser (Located a)
located p = do
    (sp, a) <- withSpan p
    return (L sp a)

-- | Assigns a custom error message on parser failure.
(<?>) :: Parser a -> Text -> Parser a
(Parser p) <?> msg = Parser $ \tokens ->
    case p tokens of
        Right res -> Right res
        Left err@(ParseError sp _ found) ->
            let spStart = spanFromTokens tokens
                l1 = slLine (spanStart sp)
                c1 = slCol (spanStart sp)
                lS = slLine (spanStart spStart)
                cS = slCol (spanStart spStart)
             in if l1 > lS || (l1 == lS && c1 > cS)
                    then Left err
                    else Left $ ParseError sp [msg] found
