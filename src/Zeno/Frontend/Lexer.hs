{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Frontend.Lexer
-- Description : Lexical analyzer for VHDL-2019 and VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides the lexer for the Zeno VHDL-AMS compiler.
-- It converts raw source text into a stream of 'LocatedToken's,
-- handling comments, case-insensitivity for keywords, bit string literals,
-- and based numeric literals.
--
-- To support compilation via MicroHs, this module implements several
-- custom text-manipulation utilities rather than relying on advanced
-- features of the standard @text@ package.
module Zeno.Frontend.Lexer
    ( LexError (..)
    , tokenize
    )
where

-- Standard Libraries
import Control.Monad (unless, when)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toLower, toUpper)
import Data.Foldable (forM_)
-- External Libraries
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

-- Zeno Modules
import Zeno.Frontend.AST (SrcLoc (..), SrcSpan (..))
import Zeno.Frontend.Token (LocatedToken (..), Token (..))

-- | Splits a string into the longest prefix matching the predicate, and the rest.
textSpan :: (Char -> Bool) -> Text -> (Text, Text)
textSpan = T.span

-- | Splits a string at the first character matching the predicate.
textBreak :: (Char -> Bool) -> Text -> (Text, Text)
textBreak = T.break

-- | Splits a string by a predicate.
textSplit :: (Char -> Bool) -> Text -> [Text]
textSplit = T.split

-- | Splits a string by a substring separator.
textSplitOn :: Text -> Text -> [Text]
textSplitOn = T.splitOn

-- | Safe indexing into a text string.
textIndex :: Text -> Int -> Char
textIndex = T.index

-- | Filter characters in a text string.
textFilter :: (Char -> Bool) -> Text -> Text
textFilter = T.filter

-- | Represents a fatal error during lexical analysis.
data LexError = LexError
    { leLine :: !Int
      -- ^ Line number of the error.
    , leCol :: !Int
      -- ^ Column number of the error.
    , leMsg :: !Text
      -- ^ Detailed error message.
    }
    deriving (Show, Eq)

-- | State threaded through the lexer.
data LexState = LexState
    { lsInput :: !Text
      -- ^ Remaining source text.
    , lsLine :: !Int
      -- ^ Current line number.
    , lsCol :: !Int
      -- ^ Current column number.
    }
    deriving (Show)

-- | Advance the state by one character.
advanceChar :: Char -> LexState -> LexState
advanceChar '\n' st =
    st
        { lsInput = T.tail (lsInput st)
        , lsLine = lsLine st + 1
        , lsCol = 1
        }
advanceChar _ st =
    st
        { lsInput = T.tail (lsInput st)
        , lsCol = lsCol st + T.length (T.take 1 (lsInput st))
        }

-- | Advance the state by N characters (assuming no newlines in the span).
advanceText :: Text -> LexState -> LexState
advanceText txt st =
    st
        { lsInput = T.drop (T.length txt) (lsInput st)
        , lsCol = lsCol st + T.length txt
        }

-- | List of VHDL reserved keywords.
vhdlKeywords :: [Text]
vhdlKeywords =
    [ "abs"
    , "access"
    , "across"
    , "after"
    , "alias"
    , "all"
    , "and"
    , "architecture"
    , "array"
    , "assert"
    , "attribute"
    , "begin"
    , "block"
    , "body"
    , "break"
    , "buffer"
    , "bus"
    , "case"
    , "case?"
    , "component"
    , "configuration"
    , "constant"
    , "context"
    , "default"
    , "disconnect"
    , "downto"
    , "else"
    , "elsif"
    , "elsif?"
    , "end"
    , "entity"
    , "exit"
    , "file"
    , "for"
    , "force"
    , "function"
    , "generate"
    , "generic"
    , "group"
    , "guarded"
    , "if"
    , "if?"
    , "impure"
    , "in"
    , "inertial"
    , "inout"
    , "interface"
    , "is"
    , "label"
    , "library"
    , "linkage"
    , "literal"
    , "loop"
    , "map"
    , "mod"
    , "nand"
    , "nature"
    , "new"
    , "next"
    , "noise"
    , "nor"
    , "not"
    , "null"
    , "of"
    , "on"
    , "open"
    , "or"
    , "others"
    , "out"
    , "package"
    , "parameter"
    , "port"
    , "postponed"
    , "private"
    , "procedural"
    , "procedure"
    , "process"
    , "property"
    , "protected"
    , "pure"
    , "quantity"
    , "range"
    , "record"
    , "register"
    , "reject"
    , "release"
    , "rem"
    , "report"
    , "restrict"
    , "return"
    , "rol"
    , "ror"
    , "select"
    , "select?"
    , "sequence"
    , "severity"
    , "shared"
    , "signal"
    , "sla"
    , "sll"
    , "spectrum"
    , "sra"
    , "srl"
    , "subnature"
    , "subtype"
    , "terminal"
    , "then"
    , "through"
    , "to"
    , "tolerance"
    , "transport"
    , "type"
    , "unaffected"
    , "units"
    , "until"
    , "use"
    , "variable"
    , "view"
    , "vmode"
    , "vprop"
    , "vunit"
    , "wait"
    , "when"
    , "when?"
    , "while"
    , "with"
    , "xnor"
    , "xor"
    ]

-- | Fast set lookup for VHDL reserved keywords.
vhdlKeywordsSet :: Set.Set Text
vhdlKeywordsSet = Set.fromList vhdlKeywords

-- | Entry point: Tokenize a complete VHDL source file.
tokenize :: Text -> Either LexError [LocatedToken]
tokenize input = go (LexState input 1 1) Nothing
    where
        go :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        go st mLast
            | T.null (lsInput st) =
                Right [LToken (SrcSpan (loc st) (loc st)) TEOF]
            | isSpace c =
                go (advanceChar c st) mLast
            | otherwise =
                lexToken st mLast
            where
                c = T.head (lsInput st)
        loc :: LexState -> SrcLoc
        loc st = SrcLoc (lsLine st) (lsCol st)
        -- \| Central dispatch for lexing tokens.
        lexToken :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexToken st mLast
            | "--" `T.isPrefixOf` input = lexLineComment st mLast
            | "/*" `T.isPrefixOf` input = lexBlockComment st mLast
            | isDigit (T.head input) = lexDigitStart st mLast
            | isAlpha (T.head input) = lexAlphaStart st mLast
            | T.head input == '`' = lexDirective '`' st mLast
            | T.head input == '#' = lexDirective '#' st mLast
            | T.head input == '"' = lexString st mLast
            | T.head input == '\\' = lexExtendedIdent st mLast
            | T.head input == '\'' = lexCharOrTick st mLast
            | otherwise = lexPunctuation st mLast
            where
                input = lsInput st
        -- \| Skip single-line comments.
        lexLineComment :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexLineComment st mLast =
            let (comment, _) = textBreak (== '\n') (lsInput st)
                st' = advanceText comment st
             in go st' mLast
        -- \| Skip block comments (/* ... */) - Supports nesting as per VHDL-2008.
        lexBlockComment :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexBlockComment st mLast = findEnd 1 (advanceText "/*" st)
            where
                findEnd :: Int -> LexState -> Either LexError [LocatedToken]
                findEnd depth s
                    | T.null (lsInput s) =
                        Left $ LexError (lsLine st) (lsCol st) "Unclosed block comment"
                    | "*/" `T.isPrefixOf` lsInput s && depth == 1 =
                        go (advanceText "*/" s) mLast
                    | "*/" `T.isPrefixOf` lsInput s =
                        findEnd (depth - 1) (advanceText "*/" s)
                    | "/*" `T.isPrefixOf` lsInput s =
                        findEnd (depth + 1) (advanceText "/*" s)
                    | otherwise =
                        findEnd depth (advanceChar (T.head (lsInput s)) s)
        -- \| Parse identifiers or keywords or bitstrings starting with alpha.
        lexAlphaStart :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexAlphaStart st mLast
            | isSignBitString =
                let sign = Just (toUpper (T.head input))
                    base = toUpper (textIndex input 1)
                    st' = advanceText (T.take 3 input) st
                 in lexBitString Nothing sign base st' st mLast
            | isPlainBitString =
                let base = toUpper (T.head input)
                    st' = advanceText (T.take 2 input) st
                 in lexBitString Nothing Nothing base st' st mLast
            | otherwise =
                lexIdentifierOrKeyword st mLast
            where
                input = lsInput st
                isBitStringBase c = c `elem` ['B', 'O', 'X', 'D', 'b', 'o', 'x', 'd']
                isSign c = c `elem` ['U', 'S', 'u', 's']
                isSignBitString =
                    T.length input >= 3
                        && isSign (T.head input)
                        && isBitStringBase (textIndex input 1)
                        && textIndex input 2 == '"'
                isPlainBitString =
                    T.length input >= 2
                        && isBitStringBase (T.head input)
                        && textIndex input 1 == '"'
        lexIdentifierOrKeyword
            :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexIdentifierOrKeyword st mLast = do
            let (ident, _) =
                    textSpan
                        (\c -> isAlphaNum c || c == '_' || c == '?')
                        (lsInput st)
                st' = advanceText ident st
                span' = SrcSpan (loc st) (loc st')
                lowerIdent = T.toLower ident
            if T.last ident == '_'
                then
                    Left $ LexError (lsLine st) (lsCol st) "Identifier cannot end with an underline"
                else
                    if "__" `T.isInfixOf` ident
                        then
                            Left $
                                LexError
                                    (lsLine st)
                                    (lsCol st)
                                    "Identifier cannot contain consecutive underlines"
                        else do
                            let tok
                                    | Set.member lowerIdent vhdlKeywordsSet = TKeyword lowerIdent
                                    | otherwise = TIdent lowerIdent
                            restTokens <- go st' (Just tok)
                            Right (LToken span' tok : restTokens)
        -- \| Parse numbers or bitstrings starting with length.
        lexDigitStart :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexDigitStart st mLast
            | isSignBitString =
                if T.last digits == '_'
                    then
                        Left $
                            LexError
                                (lsLine st)
                                (lsCol st)
                                "Integer length prefix cannot end with an underline"
                    else
                        if "__" `T.isInfixOf` digits
                            then
                                Left $
                                    LexError
                                        (lsLine st)
                                        (lsCol st)
                                        "Integer length prefix cannot contain consecutive underlines"
                            else
                                let sign = Just (toUpper (T.head rest1))
                                    base = toUpper (textIndex rest1 1)
                                    s1' = advanceText (T.take 3 rest1) s1
                                 in lexBitString len sign base s1' st mLast
            | isPlainBitString =
                if T.last digits == '_'
                    then
                        Left $
                            LexError
                                (lsLine st)
                                (lsCol st)
                                "Integer length prefix cannot end with an underline"
                    else
                        if "__" `T.isInfixOf` digits
                            then
                                Left $
                                    LexError
                                        (lsLine st)
                                        (lsCol st)
                                        "Integer length prefix cannot contain consecutive underlines"
                            else
                                let base = toUpper (T.head rest1)
                                    s1' = advanceText (T.take 2 rest1) s1
                                 in lexBitString len Nothing base s1' st mLast
            | otherwise =
                lexNumber st mLast
            where
                (digits, rest1) = textSpan (\c -> isDigit c || c == '_') (lsInput st)
                s1 = advanceText digits st
                isBitStringBase c = c `elem` ['B', 'O', 'X', 'D', 'b', 'o', 'x', 'd']
                isSign c = c `elem` ['U', 'S', 'u', 's']
                lenStr = filter (/= '_') (T.unpack digits)
                len = readMaybe lenStr :: Maybe Integer
                isSignBitString =
                    T.length rest1 >= 3
                        && isSign (T.head rest1)
                        && isBitStringBase (textIndex rest1 1)
                        && textIndex rest1 2 == '"'
                isPlainBitString =
                    T.length rest1 >= 2
                        && isBitStringBase (T.head rest1)
                        && textIndex rest1 1 == '"'
        lexBitString
            :: Maybe Integer
            -> Maybe Char
            -> Char
            -> LexState
            -> LexState
            -> Maybe Token
            -> Either LexError [LocatedToken]
        lexBitString len sign baseChar stInside stStart mLast
            | T.null rest =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Unclosed bit string literal"
            | case len of Just l -> l <= 0; _ -> False =
                Left $
                    LexError
                        (lsLine stStart)
                        (lsCol stStart)
                        "Bit string length must be greater than zero"
            | T.any (\c -> c == '\n' || c == '\r') val =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Bit string literal cannot cross line boundary"
            | T.any isSpace val =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Bit string literal cannot contain whitespace"
            | not (T.null val) && T.head val == '_' =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Bit string literal cannot start with an underline"
            | not (T.null val) && T.last val == '_' =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Bit string literal cannot end with an underline"
            | "__" `T.isInfixOf` val =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        "Bit string literal cannot contain consecutive underlines"
            | not (isValidBaseChars baseChar cleanVal) =
                Left $
                    LexError
                        (lsLine stInside)
                        (lsCol stInside)
                        (baseErrorMessage baseChar)
            | otherwise = do
                let stEnd = advanceText (val <> "\"") stInside
                    span' = SrcSpan (loc stStart) (loc stEnd)
                    rawText = T.singleton baseChar <> "\"" <> val <> "\""
                    tok = TBitString len sign rawText
                restTokens <- go stEnd (Just tok)
                Right (LToken span' tok : restTokens)
            where
                (val, rest) = textBreak (== '"') (lsInput stInside)
                cleanVal = T.filter (/= '_') val
                isMetaLogicChar c =
                    toUpper c `elem` ['U', 'X', 'Z', 'W', 'L', 'H', '-']
                isStdLogicChar c = c == '0' || c == '1' || isMetaLogicChar c
                isOctDigitOrMeta c = (c >= '0' && c <= '7') || isMetaLogicChar c
                isHexDigitOrMeta c =
                    isDigit c || (toUpper c >= 'A' && toUpper c <= 'F') || isMetaLogicChar c
                isValidBaseChars 'B' = T.all isStdLogicChar
                isValidBaseChars 'O' = T.all isOctDigitOrMeta
                isValidBaseChars 'X' = T.all isHexDigitOrMeta
                isValidBaseChars 'D' = T.all isDigit
                isValidBaseChars _ = const False
                baseErrorMessage 'B' = "Invalid character in binary bit string literal"
                baseErrorMessage 'O' = "Invalid character in octal bit string literal"
                baseErrorMessage 'X' = "Invalid character in hexadecimal bit string literal"
                baseErrorMessage 'D' = "Invalid character in decimal bit string literal"
                baseErrorMessage _ = "Invalid base specifier in bit string literal"
        lexNumber :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexNumber st mLast =
            let (numTxt, stEnd) = consumeNumber st "" False
                span' = SrcSpan (loc st) (loc stEnd)
                parseResult (Left err) = Left $ LexError (lsLine st) (lsCol st) err
                parseResult (Right tok) = do
                    restTokens <- go stEnd (Just tok)
                    Right (LToken span' tok : restTokens)
             in parseResult (parseNumericLiteral numTxt)
        consumeNumber :: LexState -> String -> Bool -> (Text, LexState)
        consumeNumber s acc afterE
            | T.null (lsInput s) = (T.pack (reverse acc), s)
            | isDigit c || isAlpha c || c == '_' || c == '.' || c == '#' =
                consumeNumber (advanceChar c s) (c : acc) (c == 'e' || c == 'E')
            | (c == '+' || c == '-') && afterE =
                consumeNumber (advanceChar c s) (c : acc) False
            | otherwise =
                (T.pack (reverse acc), s)
            where
                c = T.head (lsInput s)
        parseNumericLiteral :: Text -> Either Text Token
        parseNumericLiteral txt
            | isBased = parseBased
            | isFloat = parseDecFloat
            | otherwise = parseDecInteger
            where
                isBased = "#" `T.isInfixOf` txt
                isFloat = "." `T.isInfixOf` txt

                parseBased
                    | T.count "#" txt /= 2 =
                        if T.count "#" txt == 1
                            then Left "Based literal missing closing '#'"
                            else Left "Invalid based literal format"
                    | otherwise =
                        let parts = textSplitOn "#" txt
                         in case parts of
                                [basePart, valPart, expPart] -> do
                                    base <- validateBase basePart
                                    (val, isReal) <- validateVal base valPart
                                    expVal <- validateExp expPart isReal
                                    if isReal
                                        then
                                            let res =
                                                    val * (fromIntegral base ** fromIntegral expVal)
                                             in if isInfinite res || isNaN res
                                                    then Left "Real literal overflow"
                                                    else
                                                        Right
                                                            (TFloat res (Just (fromIntegral base)))
                                        else
                                            let res = round val * (toInteger base ^ expVal)
                                             in Right (TInt res (Just (fromIntegral base)))
                                _ -> Left "Invalid based literal"

                validateBase basePart
                    | T.null basePart = Left "Missing base in based literal"
                    | T.head basePart == '_' = Left "Base cannot start with an underline"
                    | T.last basePart == '_' = Left "Base cannot end with an underline"
                    | "__" `T.isInfixOf` basePart =
                        Left "Base cannot contain consecutive underlines"
                    | not (T.all isDigit (T.filter (/= '_') basePart)) =
                        Left "Base must consist of digits"
                    | otherwise =
                        let cleanBase = filter (/= '_') (T.unpack basePart)
                         in case readMaybe cleanBase :: Maybe Integer of
                                Just b
                                    | b >= 2 && b <= 16 -> Right (fromIntegral b :: Int)
                                    | otherwise ->
                                        Left "Base of based literal must be between 2 and 16"
                                Nothing -> Left "Invalid base in based literal"

                validateVal base valPart
                    | T.null valPart = Left "Empty based integer in based literal"
                    | "." `T.isInfixOf` valPart = do
                        let (intPart, fracPartWithDot) = textBreak (== '.') valPart
                            fracPart = T.drop 1 fracPartWithDot
                        when ("." `T.isInfixOf` fracPart) $
                            Left "Multiple decimal points in based literal"
                        validateBasedDigits "Based integer" base intPart
                        validateBasedDigits "Based fraction" base fracPart
                        intVal <- parseBasedInt base intPart
                        fracVal <- parseBasedFrac base fracPart
                        return (fromIntegral intVal + fracVal, True)
                    | otherwise = do
                        validateBasedDigits "Based integer" base valPart
                        intVal <- parseBasedInt base valPart
                        return (fromIntegral intVal, False)

                validateBasedDigits name base part
                    | T.null part = Left (name <> " cannot be empty")
                    | T.head part == '_' = Left (name <> " cannot start with an underline")
                    | T.last part == '_' = Left (name <> " cannot end with an underline")
                    | "__" `T.isInfixOf` part =
                        Left (name <> " cannot contain consecutive underlines")
                    | otherwise = do
                        let cleanPart = filter (/= '_') (T.unpack part)
                        forM_ cleanPart $ \c -> do
                            case charToVal c of
                                Just d | d < fromIntegral base -> Right ()
                                _ ->
                                    Left
                                        ( "Invalid digit '"
                                            <> T.singleton c
                                            <> "' for base "
                                            <> T.pack (show base)
                                        )

                parseBasedInt base t = go 0 (T.unpack (T.filter (/= '_') t))
                    where
                        go acc [] = Right acc
                        go acc (c : cs) = case charToVal c of
                            Just d | d < fromIntegral base -> go (acc * fromIntegral base + d) cs
                            _ -> Left "Invalid digit in based integer"

                parseBasedFrac base t =
                    let cleanT = T.filter (/= '_') t
                        fracLen = T.length cleanT
                     in do
                            intVal <- parseBasedInt base cleanT
                            return
                                (fromIntegral intVal / (fromIntegral base ** fromIntegral fracLen))

                charToVal c
                    | isDigit c = Just (fromIntegral (fromEnum c - fromEnum '0'))
                    | isAlpha c =
                        let uc = toUpper c
                         in if uc >= 'A' && uc <= 'Z'
                                then Just (fromIntegral (fromEnum uc - fromEnum 'A' + 10))
                                else Nothing
                    | otherwise = Nothing

                validateExp expPart isReal
                    | T.null expPart = Right 0
                    | otherwise = do
                        when (not (T.head expPart `elem` ['E', 'e'])) $
                            Left "Exponent must start with 'E' or 'e'"
                        let restExp = T.drop 1 expPart
                            (mSign, expDigits) = case T.uncons restExp of
                                Just ('+', r) -> (Just '+', r)
                                Just ('-', r) -> (Just '-', r)
                                _ -> (Nothing, restExp)
                        when (T.null expDigits) $
                            Left "Missing exponent digits"
                        when (T.head expDigits == '_') $
                            Left "Exponent cannot start with an underline"
                        when (T.last expDigits == '_') $
                            Left "Exponent cannot end with an underline"
                        when ("__" `T.isInfixOf` expDigits) $
                            Left "Exponent cannot contain consecutive underlines"
                        let cleanExp = T.filter (/= '_') expDigits
                        unless (T.all isDigit cleanExp) $
                            Left "Invalid digit in exponent"
                        when (not isReal && mSign == Just '-') $
                            Left "Integer based literal cannot have negative exponent"
                        case readMaybe (T.unpack cleanExp) :: Maybe Integer of
                            Just e ->
                                let mult = if mSign == Just '-' then -1 else 1
                                 in Right (e * mult)
                            Nothing -> Left "Invalid exponent value"

                checkDecimalUnderlines lowerTxt = do
                    when (T.last txt == '_') $
                        Left "Numeric literal cannot end with an underline"
                    when ("__" `T.isInfixOf` txt) $
                        Left "Numeric literal cannot contain consecutive underlines"
                    when ("_." `T.isInfixOf` lowerTxt || "._" `T.isInfixOf` lowerTxt) $
                        Left "Underline cannot be adjacent to decimal point"
                    when ("_e" `T.isInfixOf` lowerTxt || "e_" `T.isInfixOf` lowerTxt) $
                        Left "Underline cannot be adjacent to exponent"
                    when ("+_" `T.isInfixOf` lowerTxt || "-_" `T.isInfixOf` lowerTxt) $
                        Left "Underline cannot be adjacent to exponent sign"

                parseDecFloat = do
                    let lowerTxt = T.toLower txt
                    checkDecimalUnderlines lowerTxt
                    when (T.count "." txt > 1) $
                        Left "Multiple decimal points in real literal"
                    let (intPart, fracAndExp) = textBreak (== '.') txt
                        fracPartWithExp = T.drop 1 fracAndExp
                        (fracDigits, expPart) =
                            textBreak (\c -> c == 'e' || c == 'E') fracPartWithExp
                    when (T.null intPart) $
                        Left "Real literal missing integer part"
                    when (T.null fracDigits) $
                        Left "Decimal point must be followed by digits"
                    validateExp expPart True
                    let cleanFloat = T.filter (/= '_') txt
                    case readMaybe (T.unpack cleanFloat) :: Maybe Double of
                        Just f
                            | isInfinite f || isNaN f -> Left "Real literal overflow"
                            | otherwise -> Right (TFloat f Nothing)
                        Nothing -> Left ("Invalid float: " <> txt)

                parseDecInteger = do
                    let lowerTxt = T.toLower txt
                    checkDecimalUnderlines lowerTxt
                    if "e" `T.isInfixOf` lowerTxt
                        then do
                            when (T.count "e" lowerTxt > 1) $
                                Left "Multiple exponents in integer literal"
                            let (numPart, expWithE) = textBreak (\c -> c == 'e' || c == 'E') txt
                            e <- validateExp expWithE False
                            let cleanNum = T.filter (/= '_') numPart
                            case readMaybe (T.unpack cleanNum) :: Maybe Integer of
                                Just n -> Right (TInt (n * (10 ^ e)) Nothing)
                                Nothing -> Left ("Invalid int: " <> txt)
                        else do
                            let cleanNum = T.filter (/= '_') txt
                            case readMaybe (T.unpack cleanNum) :: Maybe Integer of
                                Just i -> Right (TInt i Nothing)
                                Nothing -> Left ("Invalid int: " <> txt)
        lexString :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexString st mLast = do
            let st1 = advanceChar '"' st
            (val, stEnd) <- consumeString st1 ""
            let span' = SrcSpan (loc st) (loc stEnd)
                tok = TString val
            restTokens <- go stEnd (Just tok)
            Right (LToken span' tok : restTokens)
        consumeString :: LexState -> String -> Either LexError (Text, LexState)
        consumeString s acc
            | T.null input =
                Left $ LexError (lsLine s) (lsCol s) "Unclosed string literal"
            | c == '\n' || c == '\r' =
                Left $ LexError (lsLine s) (lsCol s) "String literal cannot cross line boundary"
            | c == '"' =
                let s1 = advanceChar '"' s
                 in handleQuote s1
            | otherwise =
                consumeString (advanceChar c s) (c : acc)
            where
                input = lsInput s
                c = T.head input
                handleQuote s1
                    | not (T.null (lsInput s1)) && T.head (lsInput s1) == '"' =
                        consumeString (advanceChar '"' s1) ('"' : acc)
                    | otherwise =
                        Right (T.pack (reverse acc), s1)
        lexExtendedIdent :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexExtendedIdent st mLast = do
            let (ident, _) = textBreak (== '\\') (T.drop 1 (lsInput st))
                stEnd' =
                    advanceText
                        (T.singleton '\\' <> ident <> T.singleton '\\')
                        st
                span' = SrcSpan (loc st) (loc stEnd')
                tok = TIdent ident
            restTokens <- go stEnd' (Just tok)
            Right (LToken span' tok : restTokens)
        lexCharOrTick :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexCharOrTick st mLast
            | isCharLiteral = do
                let char = textIndex input 1
                    st' = advanceText (T.take 3 input) st
                    span' = SrcSpan (loc st) (loc st')
                    tok = TChar char
                restTokens <- go st' (Just tok)
                Right (LToken span' tok : restTokens)
            | otherwise = do
                let st' = advanceChar '\'' st
                    span' = SrcSpan (loc st) (loc st')
                    tok = TSymbol "'"
                restTokens <- go st' (Just tok)
                Right (LToken span' tok : restTokens)
            where
                input = lsInput st
                isTickMode = case mLast of
                    Just (TIdent _) -> True
                    Just (TSymbol ")") -> True
                    Just (TKeyword "all") -> True
                    _ -> False
                isCharLiteral =
                    not isTickMode
                        && T.length input >= 3
                        && textIndex input 2 == '\''
        lexDirective :: Char -> LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexDirective c st mLast = do
            let (dir, _) =
                    textSpan
                        (\x -> isAlphaNum x || x == '_')
                        (T.drop 1 (lsInput st))
            if T.null dir || not (isAlpha (T.head dir))
                then
                    Left $
                        LexError
                            (lsLine st)
                            (lsCol st)
                            "Tool directive must begin with an alphabetic character"
                else
                    if T.last dir == '_'
                        then
                            Left $
                                LexError
                                    (lsLine st)
                                    (lsCol st)
                                    "Tool directive cannot end with an underline"
                        else
                            if "__" `T.isInfixOf` dir
                                then
                                    Left $
                                        LexError
                                            (lsLine st)
                                            (lsCol st)
                                            "Tool directive cannot contain consecutive underlines"
                                else do
                                    let st' = advanceText (T.singleton c <> dir) st
                                        span' = SrcSpan (loc st) (loc st')
                                        tok = TDirective (T.singleton c <> dir)
                                    restTokens <- go st' (Just tok)
                                    Right (LToken span' tok : restTokens)
        lexPunctuation :: LexState -> Maybe Token -> Either LexError [LocatedToken]
        lexPunctuation st mLast = do
            let tokStr = matchPrefix (lsInput st)
                st' = advanceText tokStr st
                span' = SrcSpan (loc st) (loc st')
                tok = TSymbol tokStr
            restTokens <- go st' (Just tok)
            Right (LToken span' tok : restTokens)
            where
                matchPrefix input
                    | "?/=" `T.isPrefixOf` input = "?/="
                    | "?<=" `T.isPrefixOf` input = "?<="
                    | "?>=" `T.isPrefixOf` input = "?>="
                    | "==" `T.isPrefixOf` input = "=="
                    | "=>" `T.isPrefixOf` input = "=>"
                    | ":=" `T.isPrefixOf` input = ":="
                    | "<>" `T.isPrefixOf` input = "<>"
                    | "**" `T.isPrefixOf` input = "**"
                    | "/=" `T.isPrefixOf` input = "/="
                    | ">=" `T.isPrefixOf` input = ">="
                    | "<=" `T.isPrefixOf` input = "<="
                    | "??" `T.isPrefixOf` input = "??"
                    | "?=" `T.isPrefixOf` input = "?="
                    | "?<" `T.isPrefixOf` input = "?<"
                    | "?>" `T.isPrefixOf` input = "?>"
                    | "<<" `T.isPrefixOf` input = "<<"
                    | ">>" `T.isPrefixOf` input = ">>"
                    | otherwise = T.take 1 input
