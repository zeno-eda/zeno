{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Frontend.Parser
-- Description : Parser for VHDL-2019 and VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module contains the recursive-descent parser for Zeno.
-- It relies heavily on the parser combinators defined in
-- "Zeno.Frontend.Combinators".
-- Due to the highly ambiguous and mutually recursive nature of the VHDL
-- grammar, this module makes extensive use of the 'try' combinator for
-- backtracking, particularly in expression parsing and sequential statement
-- disambiguation.
module Zeno.Frontend.Parser
    ( parseDesignFile
    , parseExprEOF
    )
where

-- Standard libraries
import Control.Applicative (empty, many, optional, (<|>))
import Control.Monad (join, when)
import Data.List (nub, sort)
import Data.Maybe (isJust, isNothing)
-- External libraries
import Data.Text (Text)
import qualified Data.Text as T

-- Zeno modules
import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp (..)
    , BlockHeader (..)
    , BranchList (..)
    , BreakElement (..)
    , CaseAlternative (..)
    , Choice (..)
    , ConcurrentStmt (..)
    , CondExprPart (..)
    , CondWaveform (..)
    , ConfigItem (..)
    , Constraint (..)
    , ContextItem (..)
    , Decl (..)
    , DelayMechanism (..)
    , DesignFile (..)
    , DesignUnit (..)
    , Designator (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , EntityClass (..)
    , EntityNameList (..)
    , EnumLiteral (..)
    , Expr (..)
    , ExternalClass (..)
    , ForceMode (..)
    , GenerateAlternative (..)
    , GenerateBody (..)
    , Ident
    , IndexConstraint (..)
    , InstList (..)
    , InstUnit (..)
    , InterfaceDecl (..)
    , InterfaceMode (..)
    , IterationScheme (..)
    , Literal (..)
    , Located (..)
    , Mode (..)
    , ModeViewElement (..)
    , Name (..)
    , NatureDef (..)
    , ObjectClass (..)
    , Purity (..)
    , QuantitySource (..)
    , Range (..)
    , RecordElement (..)
    , RecordGenerateAlt (..)
    , ResolutionIndication (..)
    , SelectVarExpr (..)
    , SelectWaveform (..)
    , SensitivityList (..)
    , SeqStmt (..)
    , SignalKind (..)
    , SignalList (..)
    , Signature (..)
    , SimCaseAlternative (..)
    , SimultaneousStmt (..)
    , SrcLoc (..)
    , SrcSpan (..)
    , SubnatureInd (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , ToleranceGroupElem (..)
    , TypeDef (..)
    , TypeMark (..)
    , UnaryOp (..)
    , ViewMode (..)
    , WaveformElement (..)
    )
import Zeno.Frontend.Combinators
    ( ParseError (..)
    , Parser (..)
    , anyToken
    , deepestError
    , directive
    , eof
    , failParser
    , identifier
    , keyword
    , keywordOrIdent
    , located
    , peek
    , spanFromTokens
    , symbol
    , try
    , (<?>)
    )
import Zeno.Frontend.Token (LocatedToken (LToken))
import qualified Zeno.Frontend.Token as Tok

-- | Entry point for parsing a complete Design File.
-- Takes a list of 'LocatedToken's produced by the Lexer and attempts to
-- parse them into a complete 'DesignFile' AST.
parseDesignFile :: [LocatedToken] -> Either ParseError DesignFile
parseDesignFile tokens = go (runParser parseManyUnits tokens)
    where
        finalizeError (ParseError sp exp fnd) = ParseError sp (nub (sort exp)) fnd
        go (Left err) = Left (finalizeError err)
        go (Right (units, rest)) = checkEOF (runParser eof rest) units rest
        checkEOF (Left eofErr) _ rest =
            Left
                $ finalizeError
                $ deepestError
                    eofErr
                    ( ParseError
                        (spanFromTokens rest)
                        []
                        "Unexpected trailing tokens"
                    )
        checkEOF (Right _) units _ = case reverse units of
            (L sp (CtxItem _) : _) ->
                Left $
                    ParseError
                        sp
                        ["entity, architecture, package, configuration, or context declaration"]
                        "end of file"
            _ -> Right (DesignFile units)

-- | Greedily consumes top-level design units until EOF or a fatal parse error.
parseManyUnits :: Parser [Located DesignUnit]
parseManyUnits = Parser $ \tokens -> go [] tokens
    where
        go acc toks = handleResult acc toks (runParser parseDesignUnit toks)
        handleResult acc _ (Right (u, rest)) = go (u : acc) rest
        handleResult acc toks (Left err) = handleErr err acc toks
        handleErr _ acc [] = Right (reverse acc, [])
        handleErr _ acc (LToken _ Tok.TEOF : _) = Right (reverse acc, [])
        handleErr err _ _ = Left err

-- | Parses a single top-level Design Unit (Entity, Architecture, Package, etc.)
parseDesignUnit :: Parser (Located DesignUnit)
parseDesignUnit =
    located
        ( parseEntityDecl
            <|> parseArchBody
            <|> try parsePkgInstUnit
            <|> try parsePackageBody
            <|> try parsePackageDecl
            <|> try parseContextDecl
            <|> parseConfigurationDecl
            <|> try (CtxItem <$> parseContextItem)
            <|> ( LDecl
                    <$> located (parsePSLDecl <|> parseToolDirectiveDecl <|> parseCondAnalyzeDecl)
                )
        )
        <?> "design unit (entity, architecture, package, etc.)"

-- | Parses a package instantiation design unit.
parsePkgInstUnit :: Parser DesignUnit
parsePkgInstUnit = do
    keyword "package"
    name <- identifier
    keyword "is"
    keyword "new"
    templName <- parseName
    maps <- optional (try parseGenericMap <|> parsePortMap)
    symbol ";"
    pure $ PackageInst name templName (maybe [] id maps)

-- | Parses the end name block (e.g. "end entity my_entity;").
parseEndName :: Text -> Text -> Parser ()
parseEndName kind name = do
    _ <- optional (keyword kind)
    checkEndIdent name

-- | Parse an optional closing identifier and fail on case-insensitive mismatch.
checkEndIdent :: Ident -> Parser ()
checkEndIdent openName = do
    mEnd <- optional identifier
    case mEnd of
        Just endName
            | T.toLower endName /= T.toLower openName ->
                failParser $
                    "Closing identifier '"
                        <> endName
                        <> "' does not match '"
                        <> openName
                        <> "'"
        _ -> pure ()

-- | Parses an entity declaration.
parseEntityDecl :: Parser DesignUnit
parseEntityDecl = do
    keyword "entity"
    name <- identifier
    keyword "is"
    generics <- optional (try parseGenericClause)
    ports <- optional (try parsePortClause)
    decls <- many parseDecl
    stmts <- optional (try (keyword "begin" >> many parseConcurrent))
    keyword "end"
    parseEndName "entity" name
    symbol ";"
    pure $
        EntityDecl
            name
            (maybe [] id generics)
            (maybe [] id ports)
            decls
            (maybe [] id stmts)

-- | Parses an architecture body.
parseArchBody :: Parser DesignUnit
parseArchBody = do
    keyword "architecture"
    archName <- identifier
    keyword "of"
    entName <- identifier
    keyword "is"
    decls <- many parseDecl
    keyword "begin"
    stmts <- many parseConcurrent
    keyword "end"
    parseEndName "architecture" archName
    symbol ";"
    pure $ ArchBody archName entName decls stmts

-- | Parses a package declaration.
parsePackageDecl :: Parser DesignUnit
parsePackageDecl = do
    keyword "package"
    name <- identifier
    keyword "is"
    generics <- optional (try parseGenericClause)
    decls <- many parseDecl
    keyword "end"
    parseEndName "package" name
    symbol ";"
    pure $ PackageDecl name generics decls

-- | Parses a package body.
parsePackageBody :: Parser DesignUnit
parsePackageBody = do
    keyword "package"
    keyword "body"
    name <- identifier
    keyword "is"
    decls <- many parseDecl
    keyword "end"
    _ <- optional (keyword "package" >> keyword "body")
    checkEndIdent name
    symbol ";"
    pure $ PackageBody name decls

-- | Parses a context declaration.
parseContextDecl :: Parser DesignUnit
parseContextDecl = do
    keyword "context"
    name <- identifier
    keyword "is"
    items <- many parseContextItem
    keyword "end"
    parseEndName "context" name
    symbol ";"
    pure $ ContextDecl name items

-- | Parses a context item (library, use, context clause).
parseContextItem :: Parser (Located ContextItem)
parseContextItem =
    located $
        (keyword "library" >> LibraryClause <$> parseIdentList <* symbol ";")
            <|> (keyword "use" >> UseClause <$> parseNameList <* symbol ";")
            <|> (keyword "context" >> ContextRef <$> parseNameList <* symbol ";")

-- | Parses a configuration declaration.
parseConfigurationDecl :: Parser DesignUnit
parseConfigurationDecl = do
    keyword "configuration"
    name <- identifier
    keyword "of"
    entName <- parseName
    keyword "is"
    decls <- many parseDecl
    items <- many parseConfigItem
    keyword "end"
    parseEndName "configuration" name
    symbol ";"
    pure $ ConfigurationDecl name entName decls items

-- | Parses a configuration item.
parseConfigItem :: Parser (Located ConfigItem)
parseConfigItem =
    located $
        try
            ( do
                keyword "for"
                instList <-
                    (keyword "others" >> pure InstOthers)
                        <|> (keyword "all" >> pure InstAll)
                        <|> (InstList <$> parseIdentList)
                symbol ":"
                compName <- parseName
                mBinding <-
                    optional $ try $ do
                        b <- optional (keyword "use" >> parseInstUnit)
                        gm <-
                            optional
                                ( keyword "generic"
                                    >> keyword "map"
                                    >> symbol "("
                                    >> parseAssocList <* symbol ")"
                                )
                        pm <-
                            optional
                                ( keyword "port"
                                    >> keyword "map"
                                    >> symbol "("
                                    >> parseAssocList <* symbol ")"
                                )
                        case (b, gm, pm) of
                            (Nothing, Nothing, Nothing) -> empty
                            _ -> do
                                symbol ";"
                                pure (b, maybe [] id gm, maybe [] id pm)
                let (binding, gMap, pMap) = case mBinding of
                        Just (b, gm, pm) -> (b, gm, pm)
                        Nothing -> (Nothing, [], [])
                vunits <-
                    many
                        ( try
                            ( keyword "use"
                                >> ( keyword "vunit"
                                        <|> ( optional (keyword "default")
                                                >> keywordOrIdent "verification"
                                                >> keywordOrIdent "unit"
                                            )
                                   )
                                >> parseNameList <* symbol ";"
                            )
                        )
                checkDuplicateVUnits vunits
                items <- many (located (try parseBlockConfigBody))
                _ <- optional $ try $ do
                    keyword "end"
                    keyword "for"
                    _ <- optional (parseName >> pure ())
                    symbol ";"
                    mAfter <-
                        optional $
                            try $
                                Parser $ \toks -> case runParser
                                    ( keyword "end"
                                        >> ( keyword "configuration"
                                                <|> symbol ";"
                                                <|> (identifier >> symbol ";")
                                           )
                                    )
                                    toks of
                                    Left err -> Left err
                                    Right (a, _) -> Right (a, toks)
                    when (isJust mAfter) empty
                pure $
                    CompConfig
                        instList
                        compName
                        binding
                        gMap
                        pMap
                        items
            )
            <|> parseBlockConfigBody
    where
        parseBlockConfigBody = do
            keyword "for"
            bname <- parseName
            mTok <- peek
            case mTok of
                Just (LToken _ (Tok.TSymbol ":")) -> empty
                _ -> pure ()
            useDecls <- many (located parseUseDecl)
            items <- many parseConfigItem
            keyword "end"
            keyword "for"
            _ <- optional (parseName >> pure ())
            symbol ";"
            pure $ BlockConfig bname useDecls items

-- | Parses a generic clause.
parseGenericClause :: Parser [Located InterfaceDecl]
parseGenericClause = do
    keyword "generic"
    symbol "("
    decls <- parseInterfaceList
    symbol ")"
    symbol ";"
    pure decls

-- | Parses a port clause.
parsePortClause :: Parser [Located InterfaceDecl]
parsePortClause = do
    keyword "port"
    symbol "("
    decls <- parseInterfaceList
    symbol ")"
    symbol ";"
    pure decls

-- | Parses a list of interface declarations.
parseInterfaceList :: Parser [Located InterfaceDecl]
parseInterfaceList = do
    d <- parseInterfaceDecl
    rest <- many (try (symbol ";" >> parseInterfaceDecl))
    _ <- optional (symbol ";")
    pure (d : rest)

-- | Parses an interface declaration.
parseInterfaceDecl :: Parser (Located InterfaceDecl)
parseInterfaceDecl =
    located $
        try parseITypeDecl
            <|> try parseISubprogDecl
            <|> try parseIPkgDecl
            <|> parseIObjDecl

-- | Parses an interface type declaration.
parseITypeDecl :: Parser InterfaceDecl
parseITypeDecl = do
    keyword "type"
    name <- identifier
    mDef <-
        optional
            ( do
                keyword "is"
                (keyword "private" >> pure Nothing)
                    <|> ( (symbol "<>" <|> try (symbol "(" >> symbol "<>" >> symbol ")"))
                            >> pure Nothing
                        )
                    <|> try (keyword "range" >> symbol "<>" >> pure Nothing)
                    <|> try
                        ( do
                            keyword "array"
                            symbol "("
                            idx <-
                                (symbol "<>" >> pure (IndexUnconstrained (NSimple "<>")))
                                    <|> try
                                        ( do
                                            n <- parseName
                                            keyword "range"
                                            symbol "<>"
                                            pure (IndexUnconstrained n)
                                        )
                                    <|> ( parseAnonymousSubtypeInd
                                            >> pure (IndexUnconstrained (NSimple "<>"))
                                        )
                            symbol ")"
                            keyword "of"
                            elemSub <- parseSubtypeInd
                            pure (Just (TArray [idx] elemSub))
                        )
                    <|> ( do
                            kind <-
                                (keyword "access" >> pure "access")
                                    <|> (keyword "file" >> pure "file")
                            when (kind == "file") (keyword "of" >> pure ())
                            sub <- parseSubtypeInd
                            pure $
                                if kind == "access"
                                    then Just (TAccess sub)
                                    else Nothing
                        )
            )
    pure $ ITypeDecl name (join mDef)

-- | Parses an interface subprogram declaration.
parseISubprogDecl :: Parser InterfaceDecl
parseISubprogDecl = do
    spec <- parseSubprogSpec
    defaultVal <-
        optional
            ( keyword "is"
                >> ( (symbol "<>" >> pure (NSimple "<>"))
                        <|> (keyword "open" >> pure (NSimple "open"))
                        <|> parseName
                   )
            )
    pure $ ISubprogDecl spec defaultVal

-- | Parses an interface package declaration.
parseIPkgDecl :: Parser InterfaceDecl
parseIPkgDecl = do
    keyword "package"
    name <- identifier
    keyword "is"
    keyword "new"
    pkgName <- parseName
    keyword "generic"
    keyword "map"
    symbol "("
    actuals <-
        (symbol "<>" >> pure [AssocElem Nothing EBox])
            <|> parseAssocList
    symbol ")"
    pure $ IPkgDecl name pkgName actuals

-- | Parses an interface object declaration.
parseIObjDecl :: Parser InterfaceDecl
parseIObjDecl = do
    objClass <- optional parseObjectClass
    ids <- parseIdentList
    symbol ":"
    mode <- case objClass of
        Just ObjTerminal -> IntfNature <$> parseSubnatureInd
        _ -> parseInterfaceMode
    _ <- optional (keyword "bus")
    initVal <- optional (symbol ":=" >> parseExpr)
    pure $ IObjDecl objClass ids mode initVal

-- | Parses a subprogram specification.
parseSubprogSpec :: Parser SubprogSpec
parseSubprogSpec = do
    pureFlag <-
        optional
            ((keyword "pure" >> pure Pure) <|> (keyword "impure" >> pure Impure))
    let purity = maybe Pure id pureFlag
    isProc <-
        (keyword "procedure" >> pure True)
            <|> (keyword "function" >> pure False)
    name <- parseDesignator
    gens <-
        optional
            (keyword "generic" >> symbol "(" >> parseInterfaceList <* symbol ")")
    _ <-
        optional
            ( keyword "generic"
                >> keyword "map"
                >> symbol "("
                >> parseAssocList <* symbol ")"
            )
    mParamKw <- optional (keyword "parameter")
    params <-
        case mParamKw of
            Just _ -> Just <$> (symbol "(" >> parseInterfaceList <* symbol ")")
            Nothing -> optional (symbol "(" >> parseInterfaceList <* symbol ")")
    let getReturnInfo
            | isProc = pure (Nothing, SubtypeInd Nothing (NSimple "") Nothing)
            | otherwise = do
                keyword "return"
                mIdent <- optional (try (identifier <* keyword "of"))
                sub <- parseSubtypeInd
                pure (mIdent, sub)
    (mRv, ret) <- getReturnInfo
    let spec
            | isProc = ProcSpec name gens (maybe [] id params)
            | otherwise =
                FuncSpec
                    purity
                    name
                    gens
                    (maybe [] id params)
                    mRv
                    ret
    pure spec

-- | Parses a subprogram designator.
parseDesignator :: Parser Designator
parseDesignator = (DId <$> identifier) <|> (DString <$> stringLiteral)

-- | Parses an enumeration literal.
parseEnumLiteral :: Parser EnumLiteral
parseEnumLiteral = (ELId <$> identifier) <|> (ELChar <$> character)

-- | Parses a list of enumeration literals.
parseEnumLiteralList :: Parser [EnumLiteral]
parseEnumLiteralList = do
    e <- parseEnumLiteral
    rest <- many (symbol "," >> parseEnumLiteral)
    pure (e : rest)

-- | Parses a single character token.
character :: Parser Char
character = Parser go
    where
        go (LToken _ (Tok.TChar c) : rest) = Right (c, rest)
        go (LToken sp tok : _) =
            Left $ ParseError sp ["character"] (T.pack $ show tok)
        go [] =
            Left $ ParseError (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) ["character"] "EOF"

-- | Parses a string literal token.
stringLiteral :: Parser Text
stringLiteral = Parser go
    where
        go (LToken _ (Tok.TString s) : rest) = Right (s, rest)
        go (LToken sp tok : _) =
            Left $ ParseError sp ["stringLiteral"] (T.pack $ show tok)
        go [] =
            Left $ ParseError (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) ["stringLiteral"] "EOF"

-- | Parses an object class keyword.
parseObjectClass :: Parser ObjectClass
parseObjectClass =
    (keyword "constant" >> pure ObjConstant)
        <|> (keyword "variable" >> pure ObjVariable)
        <|> (keyword "signal" >> pure ObjSignal)
        <|> (keyword "file" >> pure ObjFile)
        <|> (keyword "type" >> pure ObjType)
        <|> (keyword "procedure" >> pure ObjSubprogram)
        <|> (keyword "function" >> pure ObjSubprogram)
        <|> (keyword "package" >> pure ObjPackage)
        <|> (keyword "terminal" >> pure ObjTerminal)
        <|> (keyword "quantity" >> pure ObjQuantity)

-- | Parses an interface mode.
parseInterfaceMode :: Parser InterfaceMode
parseInterfaceMode =
    try (keyword "view" >> IntfView <$> parseName)
        <|> ( do
                mode <- optional parseMode
                subtyp <- parseSubtypeInd
                pure $ IntfMode mode subtyp
            )

-- | Parses a port mode direction.
parseMode :: Parser Mode
parseMode =
    (keyword "in" >> pure ModeIn)
        <|> (keyword "out" >> pure ModeOut)
        <|> (keyword "inout" >> pure ModeInOut)
        <|> (keyword "buffer" >> pure ModeBuffer)
        <|> (keyword "linkage" >> pure ModeLinkage)

-- | Returns 'True' if the token can begin a VHDL 'Name'.
isNameStartTok :: Tok.Token -> Bool
isNameStartTok (Tok.TIdent _) = True
isNameStartTok (Tok.TSymbol "<<") = True
isNameStartTok (Tok.TSymbol ".") = True
isNameStartTok (Tok.TSymbol "@") = True
isNameStartTok (Tok.TSymbol "^") = True
isNameStartTok _ = False

-- | Returns 'True' if the name ends with a @'range@ or @'reverse_range@ attribute.
isRangeAttrName :: Name -> Bool
isRangeAttrName (NAttr _ attr _) =
    let a = T.toLower attr
     in a == "range" || a == "reverse_range"
isRangeAttrName (NAnnotated _ n) = isRangeAttrName n
isRangeAttrName _ = False

-- | Parses a name.
parseName :: Parser Name
parseName = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TIdent txt)) -> anyToken >> parseNameTail (NSimple txt)
        Just (LToken _ (Tok.TSymbol "<<")) -> parseExternalName
        Just (LToken _ (Tok.TSymbol ".")) -> do
            _ <- anyToken
            ext <- identifier
            parseNameTail (NSelected (NSimple "") ext)
        Just (LToken _ (Tok.TSymbol "@")) -> do
            _ <- anyToken
            ext <- identifier
            parseNameTail (NSelected (NSimple "@") ext)
        Just (LToken _ (Tok.TSymbol "^")) -> anyToken >> parseNameTail (NSimple "^")
        _ -> identifier >> empty

-- | Parses an external name reference (e.g. <<signal .path : type>>).
parseExternalName :: Parser Name
parseExternalName = do
    symbol "<<"
    cls <-
        (keyword "signal" >> pure ExtSignal)
            <|> (keyword "variable" >> pure ExtVariable)
            <|> (keyword "constant" >> pure ExtConstant)
    path <- parseName
    checkExtPath path
    symbol ":"
    subtyp <- parseSubtypeInd
    symbol ">>"
    pure $ NExternal cls path subtyp
    where
        reservedPathKwds :: [Text]
        reservedPathKwds =
            [ "entity"
            , "architecture"
            , "signal"
            , "variable"
            , "constant"
            , "process"
            , "begin"
            , "end"
            , "is"
            , "of"
            , "type"
            , "subtype"
            , "port"
            , "generic"
            , "component"
            , "package"
            , "configuration"
            , "function"
            , "procedure"
            , "if"
            , "then"
            , "else"
            , "for"
            , "loop"
            , "case"
            , "when"
            , "wait"
            , "return"
            , "use"
            , "library"
            , "all"
            , "others"
            , "null"
            ]
        checkExtPath (NSimple seg)
            | T.toLower seg `elem` reservedPathKwds =
                failParser $ "Reserved word '" <> seg <> "' cannot be used as pathname element"
        checkExtPath (NSelected p seg)
            | T.toLower seg `elem` reservedPathKwds =
                failParser $ "Reserved word '" <> seg <> "' cannot be used as pathname element"
            | otherwise = checkExtPath p
        checkExtPath (NIndexed p _) = checkExtPath p
        checkExtPath (NSlice p _) = checkExtPath p
        checkExtPath _ = pure ()

-- | Parses suffixes of a name.
parseNameTail :: Name -> Parser Name
parseNameTail base = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TSymbol ".")) -> do
            _ <- anyToken
            ext <-
                identifier
                    <|> parseKeywordAsText
                    <|> parseStringLiteral
                    <|> (symbol "^" >> pure "^")
                    <|> ((\c -> T.pack ['\'', c, '\'']) <$> character)
            parseNameTail (NSelected base ext)
        Just (LToken _ (Tok.TSymbol "(")) ->
            try
                ( do
                    _ <- anyToken
                    try
                        ( do
                            e1 <- parseExpr
                            mAfter <- peek
                            case mAfter of
                                Just (LToken _ (Tok.TSymbol ",")) -> do
                                    rest <- many (symbol "," >> parseExpr)
                                    symbol ")"
                                    parseNameTail (NIndexed base (e1 : rest))
                                Just (LToken _ (Tok.TSymbol ")")) -> do
                                    _ <- anyToken
                                    parseNameTail (NIndexed base [e1])
                                Just (LToken _ (Tok.TKeyword "to")) -> do
                                    _ <- anyToken
                                    e2 <- parseExpr
                                    symbol ")"
                                    parseNameTail (NSlice base (RangeTo e1 e2))
                                Just (LToken _ (Tok.TKeyword "downto")) -> do
                                    _ <- anyToken
                                    e2 <- parseExpr
                                    symbol ")"
                                    parseNameTail (NSlice base (RangeDownto e1 e2))
                                _ -> empty
                        )
                        <|> ( do
                                r <- parseDiscreteRange
                                symbol ")"
                                parseNameTail
                                    ( NSlice
                                        base
                                        ( case r of
                                            DiscreteRange dr -> dr
                                            DiscreteSubtype (SubtypeInd _ nm _) -> RangeAttr nm
                                        )
                                    )
                            )
                )
                <|> pure base
        Just (LToken _ (Tok.TSymbol "'")) ->
            try
                ( do
                    _ <- anyToken
                    attr <- identifier <|> parseKeywordAsText
                    optExpr <- parseAttrOptExpr
                    parseNameTail (NAttr base attr optExpr)
                )
                <|> pure base
        Just (LToken _ (Tok.TSymbol "[")) -> do
            sig <- parseSignature
            parseNameTail (NSignature base sig)
        _ -> pure base

-- | Parses suffixes of a name, excluding index ranges/function calls.
parseNameTailNoIndex :: Name -> Parser Name
parseNameTailNoIndex base = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TSymbol ".")) -> do
            _ <- anyToken
            ext <-
                identifier
                    <|> parseKeywordAsText
                    <|> parseStringLiteral
                    <|> (symbol "^" >> pure "^")
                    <|> ((\c -> T.pack ['\'', c, '\'']) <$> character)
            parseNameTailNoIndex (NSelected base ext)
        Just (LToken _ (Tok.TSymbol "'")) ->
            try
                ( do
                    _ <- anyToken
                    attr <- identifier <|> parseKeywordAsText
                    optExpr <- parseAttrOptExpr
                    parseNameTailNoIndex (NAttr base attr optExpr)
                )
                <|> pure base
        Just (LToken _ (Tok.TSymbol "[")) -> do
            sig <- parseSignature
            parseNameTailNoIndex (NSignature base sig)
        _ -> pure base

-- | Parses the optional @(expr)@ or @aggregate@ argument of an attribute name.
parseAttrOptExpr :: Parser (Maybe Expr)
parseAttrOptExpr = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TSymbol "(")) ->
            optional
                ( try (EAggregate <$> parseAggregate) <|> do
                    symbol "("
                    e <- parseExpr
                    symbol ")"
                    pure e
                )
        _ -> pure Nothing

-- | Parses a name without indexing or function call parenthesized suffixes.
parseNameNoIndex :: Parser Name
parseNameNoIndex = do
    base <- NSimple <$> identifier
    parseNameTailNoIndex base

-- | Parses a keyword token as plain text.
parseKeywordAsText :: Parser Text
parseKeywordAsText = Parser go
    where
        go (LToken _ (Tok.TKeyword kw) : rest) = Right (kw, rest)
        go (LToken sp tok : _) =
            Left $ ParseError sp ["keyword"] (T.pack $ show tok)
        go [] =
            Left $ ParseError (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) ["keyword"] "EOF"

-- | Parses a string literal as plain text.
parseStringLiteral :: Parser Text
parseStringLiteral = Parser go
    where
        go (LToken _ (Tok.TString val) : rest) = Right (val, rest)
        go (LToken sp tok : _) =
            Left $ ParseError sp ["stringLiteral"] (T.pack $ show tok)
        go [] =
            Left $ ParseError (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) ["stringLiteral"] "EOF"

-- | Parse a single VHDL expression consuming the entire token stream.
parseExprEOF :: [LocatedToken] -> Either ParseError Expr
parseExprEOF tokens = case runParser (parseExpr <* eof) tokens of
    Left err -> Left err
    Right (expr, _) -> Right expr

-- | Parses an expression.
parseExpr :: Parser Expr
parseExpr = do
    e1 <- parseExprPrec 0
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TKeyword "when")) ->
            try (parseCondExprTail e1) <|> pure e1
        _ -> pure e1

-- | Parses the tail of a conditional expression (@when cond else ...@) after its initial branch.
parseCondExprTail :: Expr -> Parser Expr
parseCondExprTail e1 = do
    keyword "when"
    cond <- parseExprPrec 0
    rest <-
        many
            ( try
                ( do
                    keyword "else"
                    e <- parseExprPrec 0
                    keyword "when"
                    c <- parseExprPrec 0
                    pure (e, Just c)
                )
            )
    keyword "else"
    eLast <- parseExprPrec 0
    let allParts = (e1, Just cond) : rest ++ [(eLast, Nothing)]
    pure $ ECond [CondExprPart e c | (e, c) <- allParts]

-- | Parses an expression with precedence climbing.
parseExprPrec :: Int -> Parser Expr
parseExprPrec minPrec = parseExprPrecWith minPrec True

-- | Parses an expression with precedence climbing and unary sign guard.
parseExprPrecWith :: Int -> Bool -> Parser Expr
parseExprPrecWith minPrec allowSign = do
    lhs <- parsePrefix allowSign
    parseExprTail minPrec Nothing False lhs

-- | Helper for precedence climbing expression parser, enforcing logical
-- associativity, non-associative shift chains, and sign operator restrictions.
parseExprTail :: Int -> Maybe BinaryOp -> Bool -> Expr -> Parser Expr
parseExprTail minPrec prevLogOp prevShift lhs = do
    mTok <- peek
    handleTok mTok
    where
        handleTok (Just (LToken _ tok)) = handleBinOp (binOpPrec tok)
        handleTok Nothing = pure lhs
        handleBinOp (Just (op, prec, isRightAssoc))
            | prec >= minPrec = do
                case (prec == 10, prevLogOp) of
                    (True, Just prevOp)
                        | prevOp /= op ->
                            failParser "Mixed logical operators require parentheses"
                        | op == Nand || op == Nor ->
                            failParser
                                "Logical operators nand and nor are non-associative and require parentheses"
                    _ -> pure ()
                when (prec == 30 && prevShift) $
                    failParser "Chained shift operators require parentheses"
                _ <- anyToken
                let nextPrec
                        | isRightAssoc = prec
                        | otherwise = prec + 1
                    allowRhsSign = prec < 40
                    nextLogOp = if prec == 10 then Just op else prevLogOp
                    nextShift = prec == 30
                rhs <- parseExprPrecWith nextPrec allowRhsSign
                parseExprTail minPrec nextLogOp nextShift (EBinary op lhs rhs)
        handleBinOp _ = pure lhs

-- | Parses a prefix operator expression or primary expression.
parsePrefix :: Bool -> Parser Expr
parsePrefix allowSign = parseUnary allowSign <|> parsePrimaryExpr

-- | Parses a unary operation.
parseUnary :: Bool -> Parser Expr
parseUnary allowSign = do
    mTok <- peek
    handleTok mTok
    where
        handleTok (Just (LToken _ tok)) = handleUnOp (unOpPrec tok)
        handleTok _ = empty
        handleUnOp (Just (op, prec))
            | not allowSign && (op == UPlus || op == UMinus) = empty
            | otherwise = do
                _ <- anyToken
                rhs <- parseExprPrecWith prec False
                pure (EUnary op rhs)
        handleUnOp Nothing = empty

-- | Maps binary operators to their precedence and associativity.
binOpPrec :: Tok.Token -> Maybe (BinaryOp, Int, Bool)
binOpPrec (Tok.TKeyword "and") = Just (And, 10, False)
binOpPrec (Tok.TKeyword "or") = Just (Or, 10, False)
binOpPrec (Tok.TKeyword "nand") = Just (Nand, 10, False)
binOpPrec (Tok.TKeyword "nor") = Just (Nor, 10, False)
binOpPrec (Tok.TKeyword "xor") = Just (Xor, 10, False)
binOpPrec (Tok.TKeyword "xnor") = Just (Xnor, 10, False)
binOpPrec (Tok.TSymbol "=") = Just (EqOp, 20, False)
binOpPrec (Tok.TSymbol "/=") = Just (Neq, 20, False)
binOpPrec (Tok.TSymbol "<") = Just (Lt, 20, False)
binOpPrec (Tok.TSymbol "<=") = Just (Le, 20, False)
binOpPrec (Tok.TSymbol ">") = Just (Gt, 20, False)
binOpPrec (Tok.TSymbol ">=") = Just (Ge, 20, False)
binOpPrec (Tok.TSymbol "?=") = Just (MatchEq, 20, False)
binOpPrec (Tok.TSymbol "?/=") = Just (MatchNeq, 20, False)
binOpPrec (Tok.TSymbol "?<") = Just (MatchLt, 20, False)
binOpPrec (Tok.TSymbol "?<=") = Just (MatchLe, 20, False)
binOpPrec (Tok.TSymbol "?>") = Just (MatchGt, 20, False)
binOpPrec (Tok.TSymbol "?>=") = Just (MatchGe, 20, False)
binOpPrec (Tok.TKeyword "sll") = Just (Sll, 30, False)
binOpPrec (Tok.TKeyword "srl") = Just (Srl, 30, False)
binOpPrec (Tok.TKeyword "sla") = Just (Sla, 30, False)
binOpPrec (Tok.TKeyword "sra") = Just (Sra, 30, False)
binOpPrec (Tok.TKeyword "rol") = Just (Rol, 30, False)
binOpPrec (Tok.TKeyword "ror") = Just (Ror, 30, False)
binOpPrec (Tok.TSymbol "+") = Just (Add, 40, False)
binOpPrec (Tok.TSymbol "-") = Just (Sub, 40, False)
binOpPrec (Tok.TSymbol "&") = Just (Concat, 40, False)
binOpPrec (Tok.TSymbol "*") = Just (Mul, 50, False)
binOpPrec (Tok.TSymbol "/") = Just (Div, 50, False)
binOpPrec (Tok.TKeyword "mod") = Just (Mod, 50, False)
binOpPrec (Tok.TKeyword "rem") = Just (Rem, 50, False)
binOpPrec (Tok.TSymbol "**") = Just (Pow, 60, True)
binOpPrec _ = Nothing

-- | Maps unary operators to their precedence.
unOpPrec :: Tok.Token -> Maybe (UnaryOp, Int)
unOpPrec (Tok.TSymbol "+") = Just (UPlus, 45)
unOpPrec (Tok.TSymbol "-") = Just (UMinus, 45)
unOpPrec (Tok.TKeyword "abs") = Just (Abs, 65)
unOpPrec (Tok.TKeyword "not") = Just (Not, 65)
unOpPrec (Tok.TKeyword "and") = Just (UAnd, 65)
unOpPrec (Tok.TKeyword "or") = Just (UOr, 65)
unOpPrec (Tok.TKeyword "nand") = Just (UNand, 65)
unOpPrec (Tok.TKeyword "nor") = Just (UNor, 65)
unOpPrec (Tok.TKeyword "xor") = Just (UXor, 65)
unOpPrec (Tok.TKeyword "xnor") = Just (UXnor, 65)
unOpPrec (Tok.TSymbol "??") = Just (UCondition, 65)
unOpPrec _ = Nothing

-- | Parses a qualified expression suffix after @type_mark'@.
parseQualSuffix :: Parser Expr
parseQualSuffix =
    try (EAggregate <$> parseAggregate) <|> do
        symbol "("
        expr <- parseExpr
        symbol ")"
        pure expr

-- | Parses a qualified expression (e.g. type_mark'(expr)).
parseQualifiedExpr :: Parser Expr
parseQualifiedExpr = do
    name <- parseName
    symbol "'"
    EQual name <$> parseQualSuffix

-- | Parses a primary expression.
parsePrimaryExpr :: Parser Expr
parsePrimaryExpr = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TKeyword "open")) -> anyToken >> pure EOpen
        Just (LToken _ (Tok.TKeyword "default")) -> anyToken >> pure EDefault
        Just (LToken _ (Tok.TKeyword "null")) -> anyToken >> pure (ELit LNull)
        Just (LToken _ (Tok.TSymbol "<>")) -> anyToken >> pure EBox
        Just (LToken _ (Tok.TKeyword "new")) -> do
            _ <- anyToken
            try (EAlloc <$> parseQualifiedExpr)
                <|> (ESubtypeAlloc <$> parseSubtypeInd)
        Just (LToken _ (Tok.TInt v base)) -> do
            _ <- anyToken
            parseNumOrPhysical (fromIntegral v) (LInt v base)
        Just (LToken _ (Tok.TFloat v base)) -> do
            _ <- anyToken
            parseNumOrPhysical v (LFloat v base)
        Just (LToken _ (Tok.TChar c)) -> anyToken >> pure (ELit (LChar c))
        Just (LToken _ (Tok.TBitString l s val)) -> anyToken >> pure (ELit (LBitString l s val))
        Just (LToken _ (Tok.TString s)) -> do
            _ <- anyToken
            mNext <- peek
            case mNext of
                Just (LToken _ (Tok.TSymbol "(")) ->
                    try
                        ( do
                            _ <- anyToken
                            args <- parseAssocList
                            symbol ")"
                            finalName <- parseNameTail (NSimple s)
                            pure $ EFuncCall finalName [] args
                        )
                        <|> pure (ELit (LString s))
                _ -> pure (ELit (LString s))
        Just (LToken _ (Tok.TSymbol "(")) -> parseParenPrimaryExpr
        Just (LToken _ tok)
            | isNameStartTok tok -> parsePrimaryNameExpr
        _ -> failParser "primary expression"
    where
        parseNumOrPhysical physVal lit = do
            mNext <- peek
            case mNext of
                Just (LToken _ tok)
                    | isNameStartTok tok ->
                        (ELit . LPhysical physVal <$> try parseName) <|> pure (ELit lit)
                _ -> pure (ELit lit)
        parsePrimaryNameExpr = do
            name <- parseName
            mNext <- peek
            case mNext of
                Just (LToken _ (Tok.TSymbol "'")) ->
                    try (symbol "'" >> EQual name <$> parseQualSuffix)
                        <|> parseNameCallOrRef name
                _ -> parseNameCallOrRef name
        parseNameCallOrRef name = do
            mNext <- peek
            gmap <- case mNext of
                Just (LToken _ (Tok.TKeyword "generic")) -> optional parseGenericMap
                _ -> pure Nothing
            mNext2 <- peek
            case (gmap, mNext2) of
                (Nothing, Just (LToken _ (Tok.TSymbol "("))) ->
                    ( do
                        _ <- anyToken
                        args <- parseAssocList
                        symbol ")"
                        finalName <- parseNameTail name
                        pure $ EFuncCall finalName [] args
                    )
                        <|> pure (EName name)
                (Just gs, Just (LToken _ (Tok.TSymbol "("))) ->
                    ( do
                        _ <- anyToken
                        args <- parseAssocList
                        symbol ")"
                        finalName <- parseNameTail name
                        pure $ EFuncCall finalName gs args
                    )
                        <|> ( do
                                finalName <- parseNameTail name
                                pure $ EFuncCall finalName gs []
                            )
                (Just gs, _) -> do
                    finalName <- parseNameTail name
                    pure $ EFuncCall finalName gs []
                (Nothing, _) -> pure (EName name)

-- | Parses a parenthesized expression, conditional shorthand, or aggregate in one pass.
parseParenPrimaryExpr :: Parser Expr
parseParenPrimaryExpr = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TSymbol "(")) ->
            try
                ( do
                    _ <- anyToken
                    mInner <- peek
                    case mInner of
                        Just (LToken _ (Tok.TKeyword "others")) -> empty
                        _ -> do
                            e1 <- parseExpr
                            mAfter <- peek
                            case mAfter of
                                Just (LToken _ (Tok.TSymbol ")")) -> anyToken >> pure e1
                                Just (LToken _ (Tok.TSymbol "?")) -> do
                                    _ <- anyToken
                                    eTrue <- parseExpr
                                    symbol ":"
                                    eFalse <- parseExpr
                                    symbol ")"
                                    pure $
                                        ECond
                                            [ CondExprPart eTrue (Just e1)
                                            , CondExprPart eFalse Nothing
                                            ]
                                Just (LToken _ (Tok.TSymbol ",")) -> do
                                    _ <- anyToken
                                    e2 <- parseElementAssociation
                                    rest <- many (symbol "," >> parseElementAssociation)
                                    symbol ")"
                                    pure $ EAggregate (ElemAssoc Nothing e1 : e2 : rest)
                                Just (LToken _ (Tok.TSymbol "=>")) -> do
                                    _ <- anyToken
                                    rhs <- parseExpr
                                    rest <- many (symbol "," >> parseElementAssociation)
                                    symbol ")"
                                    let c1 = case e1 of
                                            EName nm
                                                | isRangeAttrName nm ->
                                                    ChoiceDiscrete (DiscreteRange (RangeAttr nm))
                                            _ -> ChoiceExpr e1
                                    pure $ EAggregate (ElemAssoc (Just [c1]) rhs : rest)
                                _ -> empty
                )
                <|> (EAggregate <$> parseAggregate)
        _ -> empty

-- | Parses a physical literal.
parsePhysicalLiteral :: Parser Literal
parsePhysicalLiteral = do
    mTok <- peek
    handleTok mTok
    where
        handleTok (Just (LToken _ (Tok.TInt v _))) = do
            _ <- anyToken
            unitName <- parseName
            pure $ LPhysical (fromIntegral v) unitName
        handleTok (Just (LToken _ (Tok.TFloat v _))) = do
            _ <- anyToken
            unitName <- parseName
            pure $ LPhysical v unitName
        handleTok _ = empty

-- | Parses an aggregate.
parseAggregate :: Parser [ElementAssociation]
parseAggregate = do
    symbol "("
    e1 <- parseElementAssociation
    rest <- many (symbol "," >> parseElementAssociation)
    symbol ")"
    let checkNull
            | null rest && not (hasChoice e1) = empty
            | otherwise = pure (e1 : rest)
    checkNull
    where
        hasChoice (ElemAssoc (Just _) _) = True
        hasChoice _ = False

-- | Parses an element association in an aggregate.
parseElementAssociation :: Parser ElementAssociation
parseElementAssociation =
    try
        ( do
            c <- parseChoices
            symbol "=>"
            e <- parseExpr
            pure $ ElemAssoc (Just c) e
        )
        <|> ( do
                e <- parseExpr
                pure $ ElemAssoc Nothing e
            )

-- | Parses a standard literal.
parseLiteral :: Parser Literal
parseLiteral = do
    mTok <- peek
    handleTok mTok
    where
        handleTok (Just (LToken _ tok)) = handleVal tok
        handleTok Nothing = empty
        handleVal (Tok.TInt val base) = anyToken >> pure (LInt val base)
        handleVal (Tok.TFloat val base) = anyToken >> pure (LFloat val base)
        handleVal (Tok.TChar val) = anyToken >> pure (LChar val)
        handleVal (Tok.TString val) = anyToken >> pure (LString val)
        handleVal (Tok.TBitString l s val) = anyToken >> pure (LBitString l s val)
        handleVal (Tok.TKeyword "null") = anyToken >> pure LNull
        handleVal _ = empty

-- | Validates that an end label matches the start label if present.
checkEndLabel :: Text -> Maybe Ident -> Maybe Ident -> Parser ()
checkEndLabel stmtKind startLbl endLbl = case (startLbl, endLbl) of
    (Just sL, Just eL)
        | T.toLower sL /= T.toLower eL ->
            failParser (stmtKind <> " label mismatch: expected " <> sL <> " but found " <> eL)
    (Nothing, Just eL) ->
        failParser ("End label " <> eL <> " present for unlabelled " <> stmtKind)
    _ -> pure ()

-- | Parses a sequential statement.
parseSequential :: Parser (Located SeqStmt)
parseSequential =
    ( located $ do
        mFirst <- peek
        lbl <- case mFirst of
            Just (LToken _ (Tok.TIdent _)) -> optional (try (identifier <* symbol ":"))
            _ -> pure Nothing
        mTok <- peek
        stmt <- case mTok of
            Just (LToken _ (Tok.TKeyword "wait")) -> parseWaitStmt
            Just (LToken _ (Tok.TKeyword "assert")) -> parseAssertStmt
            Just (LToken _ (Tok.TKeyword "report")) -> parseReportStmt
            Just (LToken _ (Tok.TKeyword "if")) -> parseIfStmt lbl
            Just (LToken _ (Tok.TKeyword "if?")) -> parseIfStmt lbl
            Just (LToken _ (Tok.TKeyword "case")) -> parseCaseStmt lbl
            Just (LToken _ (Tok.TKeyword "case?")) -> parseCaseStmt lbl
            Just (LToken _ (Tok.TKeyword "while")) -> parseLoopStmt lbl
            Just (LToken _ (Tok.TKeyword "for")) -> parseLoopStmt lbl
            Just (LToken _ (Tok.TKeyword "loop")) -> parseLoopStmt lbl
            Just (LToken _ (Tok.TKeyword "next")) -> parseNextStmt
            Just (LToken _ (Tok.TKeyword "exit")) -> parseExitStmt
            Just (LToken _ (Tok.TKeyword "return")) -> parseReturnStmt
            Just (LToken _ (Tok.TKeyword "break")) -> parseBreakStmt
            Just (LToken _ (Tok.TKeyword "null")) -> parseNullStmt
            Just (LToken _ (Tok.TKeyword "force")) -> parseForceStmt
            Just (LToken _ (Tok.TKeyword "release")) -> parseReleaseStmt
            Just (LToken _ (Tok.TKeyword "with")) -> parseSeqWithSelect
            Just (LToken _ (Tok.TKeyword "block")) -> parseSeqBlockStmt
            Just (LToken _ (Tok.TKeyword "deallocate")) -> parseDeallocateStmt
            Just (LToken _ (Tok.TDirective _)) -> parseCondAnalyzeSeq <|> parseToolDirectiveSeq
            Just (LToken _ (Tok.TSymbol "(")) -> parseSigAssignOrCall
            Just (LToken _ tok)
                | isNameStartTok tok -> parseSigAssignOrCall
            _ -> failParser "sequential statement"
        pure $ injectLabel lbl stmt
    )
        <?> "sequential statement (if, loop, assignment, etc.)"

-- | Injects a label into a sequential statement.
injectLabel :: Maybe Ident -> SeqStmt -> SeqStmt
injectLabel l (WaitStmt _ a b c) = WaitStmt l a b c
injectLabel l (AssertStmt _ a b c) = AssertStmt l a b c
injectLabel l (ReportStmt _ a b) = ReportStmt l a b
injectLabel l (IfStmt _ m a b c d) = IfStmt l m a b c d
injectLabel l (CaseStmt _ m a b) = CaseStmt l m a b
injectLabel l (LoopStmt _ a b) = LoopStmt l a b
injectLabel l (NextStmt _ a b) = NextStmt l a b
injectLabel l (ExitStmt _ a b) = ExitStmt l a b
injectLabel l (ReturnStmt _ a) = ReturnStmt l a
injectLabel l (NullStmt _) = NullStmt l
injectLabel l (SigAssign _ a b c) = SigAssign l a b c
injectLabel l (SeqCondAssign _ a b c) = SeqCondAssign l a b c
injectLabel l (SeqSelectAssign _ m a b c d) = SeqSelectAssign l m a b c d
injectLabel l (SeqSelectVarAssign _ m a b c) = SeqSelectVarAssign l m a b c
injectLabel l (VarAssign _ a b) = VarAssign l a b
injectLabel l (CallStmt _ a g b) = CallStmt l a g b
injectLabel l (BreakStmt _ a b c) = BreakStmt l a b c
injectLabel l (SeqSimAssign _ a b c) = SeqSimAssign l a b c
injectLabel l (ForceStmt _ a b c) = ForceStmt l a b c
injectLabel l (ReleaseStmt _ a b) = ReleaseStmt l a b
injectLabel l (SeqBlockStmt _ a b) = SeqBlockStmt l a b
injectLabel l (DeallocateStmt _ a) = DeallocateStmt l a
injectLabel _ s = s

-- | Parses a sequential block statement.
parseSeqBlockStmt :: Parser SeqStmt
parseSeqBlockStmt = do
    keyword "block"
    decls <- many parseDecl
    keyword "begin"
    stmts <- many parseSequential
    keyword "end"
    keyword "block"
    _ <- optional identifier
    symbol ";"
    pure $ SeqBlockStmt Nothing decls stmts

-- | Parses a deallocate statement.
parseDeallocateStmt :: Parser SeqStmt
parseDeallocateStmt = do
    keyword "deallocate"
    symbol "("
    name <- parseName
    symbol ")"
    symbol ";"
    pure $ DeallocateStmt Nothing name

-- | Parses a sequential with-select assignment.
parseSeqWithSelect :: Parser SeqStmt
parseSeqWithSelect = do
    keyword "with"
    sel <- parseExpr
    isMatch <- parseSelectKeyword
    target <- (EName <$> parseName) <|> (EAggregate <$> parseAggregate)
    ( do
        symbol "<="
        mForce <-
            optional
                ( keyword "force"
                    >> optional
                        ((keyword "in" >> pure ForceIn) <|> (keyword "out" >> pure ForceOut))
                )
        case mForce of
            Just mode -> do
                firstAlt <- located parseSelectVarExpr
                restAlts <- many (symbol "," >> located parseSelectVarExpr)
                symbol ";"
                let caseAlts =
                        [ CaseAlternative
                            choices
                            [L sp (ForceStmt Nothing target val mode)]
                        | L sp (SelectVarExpr val choices) <- firstAlt : restAlts
                        ]
                pure $ CaseStmt Nothing isMatch sel caseAlts
            Nothing -> do
                m <- optional parseDelayMechanism
                alts <- parseSelectWaveforms
                symbol ";"
                pure $ SeqSelectAssign Nothing isMatch sel target m alts
        )
        <|> ( do
                symbol ":="
                alts <- parseSelectVarExprs
                symbol ";"
                pure $ SeqSelectVarAssign Nothing isMatch sel target alts
            )

-- | Parses select or select? keyword.
parseSelectKeyword :: Parser Bool
parseSelectKeyword =
    (keyword "select?" >> pure True)
        <|> ( do
                keyword "select"
                (symbol "?" >> pure True) <|> pure False
            )

-- | Parses select variable expressions.
parseSelectVarExprs :: Parser [SelectVarExpr]
parseSelectVarExprs = do
    e <- parseSelectVarExpr
    rest <- many (symbol "," >> parseSelectVarExpr)
    pure (e : rest)

-- | Parses a select variable expression.
parseSelectVarExpr :: Parser SelectVarExpr
parseSelectVarExpr = do
    val <- parseExpr
    _ <- keyword "when?" <|> keyword "when"
    choices <- parseChoices
    pure $ SelectVarExpr val choices

-- | Parses a delay mechanism.
parseDelayMechanism :: Parser DelayMechanism
parseDelayMechanism =
    (keyword "transport" >> pure Transport)
        <|> ( do
                keyword "reject"
                rej <- parseExpr
                keyword "inertial"
                pure $ Inertial (Just rej)
            )
        <|> (keyword "inertial" >> pure (Inertial Nothing))

-- | Parses a wait statement.
parseWaitStmt :: Parser SeqStmt
parseWaitStmt = do
    keyword "wait"
    onPart <- optional (keyword "on" >> parseSensitivityList)
    untilPart <- optional (keyword "until" >> parseExpr)
    forPart <- optional (keyword "for" >> parseExpr)
    symbol ";"
    pure $ WaitStmt Nothing onPart untilPart forPart

-- | Parses a sensitivity list.
parseSensitivityList :: Parser SensitivityList
parseSensitivityList =
    (keyword "all" >> pure SensAll)
        <|> (SensList <$> parseNameList)

-- | Parses a comma-separated list of names.
parseNameList :: Parser [Name]
parseNameList = do
    n <- parseName
    rest <- many (symbol "," >> parseName)
    pure (n : rest)

-- | Parses an assertion statement.
parseAssertStmt :: Parser SeqStmt
parseAssertStmt = do
    keyword "assert"
    cond <- parseExpr
    reportPart <- optional (keyword "report" >> parseExpr)
    severityPart <- optional (keyword "severity" >> parseExpr)
    symbol ";"
    pure $ AssertStmt Nothing cond reportPart severityPart

-- | Parses a report statement.
parseReportStmt :: Parser SeqStmt
parseReportStmt = do
    keyword "report"
    msg <- parseExpr
    severityPart <- optional (keyword "severity" >> parseExpr)
    symbol ";"
    pure $ ReportStmt Nothing msg severityPart

-- | Parses an if statement.
parseIfStmt :: Maybe Ident -> Parser SeqStmt
parseIfStmt startLbl = do
    isMatch <- (keyword "if?" >> pure True) <|> (keyword "if" >> pure False)
    cond <- parseExpr
    keyword "then"
    thenStmts <- many parseSequential
    elsifs <- many $ do
        _ <- if isMatch then keyword "elsif?" else keyword "elsif"
        elsifCond <- parseExpr
        keyword "then"
        elsifStmts <- many parseSequential
        pure (elsifCond, elsifStmts)
    elseStmts <- optional (keyword "else" >> many parseSequential)
    keyword "end"
    _ <- if isMatch then keyword "if?" else keyword "if"
    endLbl <- optional identifier
    checkEndLabel "if" startLbl endLbl
    symbol ";"
    pure $ IfStmt Nothing isMatch cond thenStmts elsifs elseStmts

-- | Parses a case statement.
parseCaseStmt :: Maybe Ident -> Parser SeqStmt
parseCaseStmt startLbl = do
    isMatch <-
        (keyword "case?" >> pure True)
            <|> (keyword "case" >> pure False)
    expr <- parseExpr
    keyword "is"
    alts <- many parseCaseAlternative
    when (null alts) $
        failParser "Case statement must contain at least one alternative"
    keyword "end"
    _ <- if isMatch then keyword "case?" else keyword "case"
    endLbl <- optional identifier
    checkEndLabel "case" startLbl endLbl
    symbol ";"
    pure $ CaseStmt Nothing isMatch expr alts

-- | Parses a case alternative.
parseCaseAlternative :: Parser CaseAlternative
parseCaseAlternative = do
    _ <- keyword "when?" <|> keyword "when"
    choices <- parseChoices
    symbol "=>"
    stmts <- many parseSequential
    pure $ CaseAlternative choices stmts

-- | Parses choices.
parseChoices :: Parser [Choice]
parseChoices = do
    c <- parseChoice
    rest <- many (symbol "|" >> parseChoice)
    pure (c : rest)

-- | Parses a single choice.
parseChoice :: Parser Choice
parseChoice = do
    mTok <- peek
    case mTok of
        Just (LToken _ (Tok.TKeyword "others")) -> anyToken >> pure ChoiceOthers
        _ ->
            try
                ( do
                    e1 <- parseExpr
                    mAfter <- peek
                    case mAfter of
                        Just (LToken _ (Tok.TKeyword "to")) -> do
                            _ <- anyToken
                            e2 <- parseExpr
                            pure $ ChoiceDiscrete (DiscreteRange (RangeTo e1 e2))
                        Just (LToken _ (Tok.TKeyword "downto")) -> do
                            _ <- anyToken
                            e2 <- parseExpr
                            pure $ ChoiceDiscrete (DiscreteRange (RangeDownto e1 e2))
                        Just (LToken _ (Tok.TKeyword "range")) -> empty
                        _ -> case e1 of
                            EName nm
                                | isRangeAttrName nm ->
                                    pure $ ChoiceDiscrete (DiscreteRange (RangeAttr nm))
                            _ -> pure $ ChoiceExpr e1
                )
                <|> (ChoiceDiscrete <$> parseDiscreteRange)

-- | Parses a discrete range.
parseDiscreteRange :: Parser DiscreteRange
parseDiscreteRange =
    try (DiscreteRange <$> parseRange)
        <|> (DiscreteSubtype <$> parseSubtypeInd)

-- | Parses a range.
parseRange :: Parser Range
parseRange = do
    e1 <- parseExpr
    mAfter <- peek
    case mAfter of
        Just (LToken _ (Tok.TKeyword "to")) -> do
            _ <- anyToken
            RangeTo e1 <$> parseExpr
        Just (LToken _ (Tok.TKeyword "downto")) -> do
            _ <- anyToken
            RangeDownto e1 <$> parseExpr
        _ -> case e1 of
            EName nm | isRangeAttrName nm -> pure (RangeAttr nm)
            _ -> keyword "to" >> empty

-- | Parses a loop statement.
parseLoopStmt :: Maybe Ident -> Parser SeqStmt
parseLoopStmt startLbl = do
    scheme <- optional parseIterationScheme
    keyword "loop"
    stmts <- many parseSequential
    keyword "end"
    keyword "loop"
    endLbl <- optional identifier
    checkEndLabel "loop" startLbl endLbl
    symbol ";"
    pure $ LoopStmt startLbl scheme stmts

-- | Parses a loop iteration scheme.
parseIterationScheme :: Parser IterationScheme
parseIterationScheme =
    (keyword "while" >> WhileLoop <$> parseExpr)
        <|> ( do
                keyword "for"
                i <- identifier
                keyword "in"
                r <- parseDiscreteRange
                pure $ ForLoop i r
            )

-- | Parses a next statement.
parseNextStmt :: Parser SeqStmt
parseNextStmt = do
    keyword "next"
    lbl <- optional identifier
    cond <- optional (keyword "when" >> parseExpr)
    symbol ";"
    pure $ NextStmt Nothing lbl cond

-- | Parses an exit statement.
parseExitStmt :: Parser SeqStmt
parseExitStmt = do
    keyword "exit"
    lbl <- optional identifier
    cond <- optional (keyword "when" >> parseExpr)
    symbol ";"
    pure $ ExitStmt Nothing lbl cond

-- | Parses a return statement.
parseReturnStmt :: Parser SeqStmt
parseReturnStmt = do
    keyword "return"
    expr <- optional parseExpr
    symbol ";"
    pure $ ReturnStmt Nothing expr

-- | Parses a break statement.
parseBreakStmt :: Parser SeqStmt
parseBreakStmt = do
    keyword "break"
    usePart <- optional parseBreakElements
    onPart <- optional (keyword "on" >> parseNameList)
    whenPart <- optional (keyword "when" >> parseExpr)
    symbol ";"
    pure $ BreakStmt Nothing onPart usePart whenPart

-- | Parses a null statement.
parseNullStmt :: Parser SeqStmt
parseNullStmt = do
    keyword "null"
    symbol ";"
    pure $ NullStmt Nothing

-- | Parses a force statement.
parseForceStmt :: Parser SeqStmt
parseForceStmt = do
    keyword "force"
    m <-
        optional
            ((keyword "in" >> pure ForceIn) <|> (keyword "out" >> pure ForceOut))
    target <- EName <$> parseName
    _ <- optional (symbol "<=" <|> symbol ":=")
    val <- parseExpr
    symbol ";"
    pure $ ForceStmt Nothing target val m

-- | Parses a release statement.
parseReleaseStmt :: Parser SeqStmt
parseReleaseStmt = do
    keyword "release"
    m <-
        optional
            ((keyword "in" >> pure ForceIn) <|> (keyword "out" >> pure ForceOut))
    target <- parseExpr
    symbol ";"
    pure $ ReleaseStmt Nothing target m

-- | Parses a signal assignment or subprogram call statement.
parseSigAssignOrCall :: Parser SeqStmt
parseSigAssignOrCall =
    ( try
        ( do
            target <- EAggregate <$> parseAggregate
            parseSigAssignExpr target
                <|> parseVarAssignExpr target
                <|> parseSeqSimAssignExpr target
        )
    )
        <|> ( do
                target <- parseName
                parseSigAssign target
                    <|> parseVarAssign target
                    <|> parseSeqSimAssign target
                    <|> parseCallStmt target
            )

-- | Parses a signal assignment with expression.
parseSigAssignExpr :: Expr -> Parser SeqStmt
parseSigAssignExpr target = do
    symbol "<="
    ( do
        keyword "release"
        m <-
            optional
                ((keyword "in" >> pure ForceIn) <|> (keyword "out" >> pure ForceOut))
        symbol ";"
        pure $ ReleaseStmt Nothing target m
        )
        <|> ( do
                keyword "force"
                m <-
                    optional
                        ((keyword "in" >> pure ForceIn) <|> (keyword "out" >> pure ForceOut))
                val <- parseConditionalExpressions
                symbol ";"
                pure $ ForceStmt Nothing target val m
            )
        <|> ( do
                m <- optional parseDelayMechanism
                cws <- parseCondWaveforms
                symbol ";"
                case cws of
                    [CondWaveform wfs Nothing] -> pure $ SigAssign Nothing target m wfs
                    _ -> pure $ SeqCondAssign Nothing target m cws
            )

-- | Parses conditional expressions where the final else is optional (used in force assignments).
parseConditionalExpressions :: Parser Expr
parseConditionalExpressions = try parseCond <|> parseExpr
    where
        parseCond = do
            e1 <- parseExprPrec 0
            keyword "when"
            cond <- parseExprPrec 0
            rest <-
                many
                    ( try
                        ( do
                            keyword "else"
                            e <- parseExprPrec 0
                            keyword "when"
                            c <- parseExprPrec 0
                            pure (e, Just c)
                        )
                    )
            mLast <- optional (keyword "else" >> parseExprPrec 0)
            let allParts = (e1, Just cond) : rest ++ maybe [] (\eLast -> [(eLast, Nothing)]) mLast
            pure $ ECond [CondExprPart e c | (e, c) <- allParts]

-- | Parses a variable assignment with expression.
parseVarAssignExpr :: Expr -> Parser SeqStmt
parseVarAssignExpr target = do
    symbol ":="
    val <- parseExpr
    symbol ";"
    pure $ VarAssign Nothing target val

-- | Parses a sequential simultaneous assignment with expression.
parseSeqSimAssignExpr :: Expr -> Parser SeqStmt
parseSeqSimAssignExpr target = do
    symbol "=="
    val <- parseExpr
    tol <- optional (keyword "tolerance" >> parseExpr)
    symbol ";"
    pure $ SeqSimAssign Nothing target val tol

-- | Parses a signal assignment statement.
parseSigAssign :: Name -> Parser SeqStmt
parseSigAssign target = parseSigAssignExpr (EName target)

-- | Parses a variable assignment statement.
parseVarAssign :: Name -> Parser SeqStmt
parseVarAssign target = parseVarAssignExpr (EName target)

-- | Parses a sequential simultaneous assignment statement.
parseSeqSimAssign :: Name -> Parser SeqStmt
parseSeqSimAssign target = parseSeqSimAssignExpr (EName target)

-- | Parses a subprogram call statement.
parseCallStmt :: Name -> Parser SeqStmt
parseCallStmt target = do
    gMap <- optional parseGenericMap
    pMap <- optional (symbol "(" >> parseAssocList <* symbol ")")
    symbol ";"
    pure $ CallStmt Nothing target (maybe [] id gMap) (maybe [] id pMap)

-- | Converts a Name to its textual representation.
nameToText :: Name -> Text
nameToText (NSimple idt) = idt
nameToText (NSelected n idt) = nameToText n <> "." <> idt
nameToText (NIndexed n _) = nameToText n
nameToText (NSlice n _) = nameToText n
nameToText (NAttr n idt _) = nameToText n <> "'" <> idt
nameToText (NAnnotated _ n) = nameToText n
nameToText (NSignature n _) = nameToText n
nameToText (NExternal _ n _) = nameToText n

-- | Parses an anonymous subtype indication.
parseAnonymousSubtypeInd :: Parser SubtypeInd
parseAnonymousSubtypeInd = do
    keyword "type"
    keyword "is"
    typeName <-
        (keyword "private" >> pure "type is private")
            <|> ( ( symbol "<>"
                        <|> try (symbol "(" >> symbol "<>" >> symbol ")")
                  )
                    >> pure "type is <>"
                )
            <|> ( try (keyword "range" >> symbol "<>")
                    >> pure "type is range <>"
                )
            <|> try
                ( do
                    keyword "array"
                    symbol "("
                    arrIndex <-
                        (symbol "<>" >> pure "<>")
                            <|> ( do
                                    idxName <- parseName
                                    keyword "range"
                                    symbol "<>"
                                    pure (nameToText idxName <> " range <>")
                                )
                    symbol ")"
                    keyword "of"
                    elemName <- parseName
                    pure
                        ( "type is array ("
                            <> arrIndex
                            <> ") of "
                            <> nameToText elemName
                        )
                )
            <|> ( do
                    kind <-
                        (keyword "access" >> pure "access")
                            <|> (keyword "file" >> pure "file")
                    elemName <- parseName
                    pure ("type is " <> kind <> " " <> nameToText elemName)
                )
    pure $ SubtypeInd Nothing (NSimple typeName) Nothing

-- | Parses a resolution indication: resolution_function_name | ( element_resolution )
parseResolutionIndication :: Parser ResolutionIndication
parseResolutionIndication =
    parseParenResolutionIndication
        <|> (ResFunc <$> parseName)

-- | Parses a parenthesized resolution indication: ( element_resolution )
parseParenResolutionIndication :: Parser ResolutionIndication
parseParenResolutionIndication = do
    symbol "("
    res <- parseElementResolution
    symbol ")"
    pure res

-- | Parses an element resolution: record_resolution | array_element_resolution
parseElementResolution :: Parser ResolutionIndication
parseElementResolution =
    try parseRecordResolution
        <|> parseArrayElementResolution

-- | Parses record resolution: record_element_resolution { , record_element_resolution }
parseRecordResolution :: Parser ResolutionIndication
parseRecordResolution = do
    firstElem <- parseRecordElementResolution
    restElems <- many (symbol "," >> parseRecordElementResolution)
    pure $ ResRecord (firstElem : restElems)

-- | Parses a single record element resolution: record_element_simple_name resolution_indication
parseRecordElementResolution :: Parser (Ident, ResolutionIndication)
parseRecordElementResolution = do
    elemName <- identifier
    resInd <- parseResolutionIndication
    pure (elemName, resInd)

-- | Parses array element resolution: resolution_indication
parseArrayElementResolution :: Parser ResolutionIndication
parseArrayElementResolution = ResArray <$> parseResolutionIndication

-- | Parses a subtype indication.
parseSubtypeInd :: Parser SubtypeInd
parseSubtypeInd =
    try parseAnonymousSubtypeInd
        <|> try
            ( do
                resInd <- parseParenResolutionIndication
                tm <- parseName
                constraint <- optional parseConstraint
                pure $ SubtypeInd (Just resInd) tm constraint
            )
        <|> try
            ( do
                resFunc <- parseName
                tm <- parseName
                constraint <- optional parseConstraint
                pure $ SubtypeInd (Just (ResFunc resFunc)) tm constraint
            )
        <|> ( do
                name <- parseName
                constraint <- optional parseConstraint
                pure $ SubtypeInd Nothing name constraint
            )

-- | Parses a subtype constraint.
parseConstraint :: Parser Constraint
parseConstraint =
    ( do
        keyword "range"
        rng <- parseRange
        pure $ CRange rng
    )
        <|> try
            ( do
                symbol "("
                keyword "open"
                symbol ")"
                mElemConst <- optional parseConstraint
                pure $ CIndex [] mElemConst
            )
        <|> try
            ( do
                symbol "("
                keyword "record"
                elems <- parseRecordConstraintList
                symbol ")"
                pure $ CRecord elems
            )
        <|> try
            ( do
                symbol "("
                keyword "element"
                sub <- parseConstraint
                symbol ")"
                pure $ CElement sub
            )
        <|> try
            ( do
                symbol "("
                ranges <- parseDiscreteRangeList
                symbol ")"
                mElemConst <- optional parseConstraint
                pure $ CIndex ranges mElemConst
            )

-- | Parses record constraints list.
parseRecordConstraintList :: Parser [(Ident, Constraint)]
parseRecordConstraintList = do
    e <- parseRecordConstraintItem
    rest <- many (symbol "," >> parseRecordConstraintItem)
    pure (e : rest)

-- | Parses a single record constraint item.
parseRecordConstraintItem :: Parser (Ident, Constraint)
parseRecordConstraintItem = do
    idt <- identifier
    sub <- parseConstraint
    pure (idt, sub)

-- | Parses a comma-separated list of discrete ranges.
parseDiscreteRangeList :: Parser [DiscreteRange]
parseDiscreteRangeList = do
    r <- parseDiscreteRange
    rest <- many (symbol "," >> parseDiscreteRange)
    pure (r : rest)

-- | Parses a concurrent statement.
parseConcurrent :: Parser (Located ConcurrentStmt)
parseConcurrent =
    ( located $ do
        lbl <- optional (try (identifier <* symbol ":"))
        mPostp <- optional (keyword "postponed")
        let isPostp = mPostp == Just ()
        stmt <-
            if isPostp
                then parsePostponedConcurrent lbl
                else parseNonPostponedConcurrent lbl
        pure $ injectConcLabel lbl stmt
    )
        <?> "concurrent statement (process, assignment, instantiation, etc.)"

-- | Parses a postponed concurrent statement.
parsePostponedConcurrent :: Maybe Ident -> Parser ConcurrentStmt
parsePostponedConcurrent lbl =
    parseProcessStmtBody True lbl
        <|> parseConcAssertStmtBody True
        <|> parseSelectSigAssignBody True
        <|> parseConcSigAssignOrCall True

-- | Parses a non-postponed concurrent statement.
parseNonPostponedConcurrent :: Maybe Ident -> Parser ConcurrentStmt
parseNonPostponedConcurrent lbl =
    parseProcessStmtBody False lbl
        <|> parseConcAssertStmtBody False
        <|> parseSelectSigAssignBody False
        <|> try (parseConcSigAssignOrInstOrCallBody False lbl)
        <|> (keyword "null" >> symbol ";" >> pure (ConcNull Nothing))
        <|> (SimultaneousStmt . (: []) <$> parseSimultaneousStmt)
        <|> parseConcBreakStmt
        <|> (ConcLDecl <$> located parsePSLDecl)
        <|> parseCondAnalyzeConc
        <|> parseToolDirectiveConc
        <|> parseGenerateStmt lbl
        <|> parseBlockStmt lbl

-- | Parses a block statement.
parseBlockStmt :: Maybe Ident -> Parser ConcurrentStmt
parseBlockStmt lbl = do
    keyword "block"
    openLbl <- case lbl of
        Just l -> pure l
        Nothing -> failParser "Block statement requires a label"
    mGuard <- optional (symbol "(" *> parseExpr <* symbol ")")
    _ <- optional (keyword "is")
    gDecl <- optional parseGenericClause
    gMap <- optional (parseGenericMap <* optional (symbol ";"))
    pDecl <- optional parsePortClause
    pMap <- optional (parsePortMap <* optional (symbol ";"))
    let header =
            BlockHeader
                (maybe [] id gDecl)
                (maybe [] id gMap)
                (maybe [] id pDecl)
                (maybe [] id pMap)
    decls <- many parseDecl
    keyword "begin"
    stmts <- many parseConcurrent
    keyword "end"
    keyword "block"
    checkEndIdent openLbl
    symbol ";"
    pure $ BlockStmt Nothing mGuard header decls stmts

-- | Parses a generate statement.
parseGenerateStmt :: Maybe Ident -> Parser ConcurrentStmt
parseGenerateStmt lbl = do
    body <- parseGenFor lbl <|> parseGenIf lbl <|> parseGenCase lbl
    pure $ GenerateStmt Nothing body

-- | Require an opening concurrent statement label and validate optional closing label.
requireGenOpenLabel :: Maybe Ident -> Parser Ident
requireGenOpenLabel (Just l) = pure l
requireGenOpenLabel Nothing = failParser "Generate statement requires a label"

-- | Parses a for-generate loop.
parseGenFor :: Maybe Ident -> Parser GenerateBody
parseGenFor lbl = do
    keyword "for"
    openLbl <- requireGenOpenLabel lbl
    i <- identifier
    keyword "in"
    rng <- parseDiscreteRange
    keyword "generate"
    decls <- many parseDecl
    mBegin <- optional (keyword "begin")
    when (not (null decls) && isNothing mBegin) $
        failParser "Generate statement body with declarations requires 'begin'"
    stmts <- many parseConcurrent
    keyword "end"
    keyword "generate"
    checkEndIdent openLbl
    symbol ";"
    pure $ GenFor i rng decls stmts

-- | Parses an if-generate statement.
parseGenIf :: Maybe Ident -> Parser GenerateBody
parseGenIf lbl = do
    isMatch <- (keyword "if?" >> pure True) <|> (keyword "if" >> pure False)
    openLbl <- requireGenOpenLabel lbl
    altLbl0 <- optional (try (identifier <* symbol ":"))
    cond <- parseExpr
    keyword "generate"
    thenDecls <- many parseDecl
    mBegin0 <- optional (keyword "begin")
    when (not (null thenDecls) && isNothing mBegin0) $
        failParser "Generate statement body with declarations requires 'begin'"
    thenStmts <- many parseConcurrent
    checkGenAltEnd altLbl0
    elsifs <- many $ do
        _ <- if isMatch then keyword "elsif?" else keyword "elsif"
        altLbl <- optional (try (identifier <* symbol ":"))
        elsifCond <- parseExpr
        keyword "generate"
        elsifDecls <- many parseDecl
        mBegin <- optional (keyword "begin")
        when (not (null elsifDecls) && isNothing mBegin) $
            failParser "Generate statement body with declarations requires 'begin'"
        elsifStmts <- many parseConcurrent
        checkGenAltEnd altLbl
        pure (altLbl, (elsifCond, elsifDecls, elsifStmts))
    elseBranch <- optional $ do
        keyword "else"
        altLbl <- optional (try (identifier <* symbol ":"))
        keyword "generate"
        elseDecls <- many parseDecl
        mBegin <- optional (keyword "begin")
        when (not (null elseDecls) && isNothing mBegin) $
            failParser "Generate statement body with declarations requires 'begin'"
        elseStmts <- many parseConcurrent
        checkGenAltEnd altLbl
        pure (altLbl, (elseDecls, elseStmts))
    let altLabels =
            [T.toLower l | Just l <- altLbl0 : map fst elsifs ++ maybe [] ((: []) . fst) elseBranch]
    when (length (nub altLabels) /= length altLabels) $
        failParser "Duplicate alternative label in if-generate statement"
    keyword "end"
    keyword "generate"
    checkEndIdent openLbl
    symbol ";"
    pure $ GenIf ((cond, thenDecls, thenStmts) : map snd elsifs) (fmap snd elseBranch)
    where
        checkGenAltEnd mOpen = do
            mEnd <- optional (try (keyword "end" *> optional identifier <* symbol ";"))
            case (mOpen, mEnd) of
                (Just openNm, Just (Just endNm))
                    | T.toLower endNm /= T.toLower openNm ->
                        failParser $
                            "Closing alternative label '"
                                <> endNm
                                <> "' does not match '"
                                <> openNm
                                <> "'"
                (Nothing, Just (Just endNm)) ->
                    failParser $
                        "Unexpected closing alternative label '" <> endNm <> "'"
                _ -> pure ()

-- | Parses a case-generate statement.
parseGenCase :: Maybe Ident -> Parser GenerateBody
parseGenCase lbl = do
    isMatch <-
        (keyword "case?" >> pure True)
            <|> (keyword "case" >> pure False)
    openLbl <- requireGenOpenLabel lbl
    expr <- parseExpr
    keyword "generate"
    alts <- many $ do
        _ <- keyword "when?" <|> keyword "when"
        _ <- optional (try (identifier <* symbol ":"))
        choices <- parseChoices
        symbol "=>"
        decls <- many parseDecl
        mBegin <- optional (keyword "begin")
        when (not (null decls) && isNothing mBegin) $
            failParser "Generate statement body with declarations requires 'begin'"
        stmts <- many parseConcurrent
        _ <- optional (try (keyword "end" >> optional identifier >> symbol ";"))
        pure $ GenerateAlternative choices decls stmts
    keyword "end"
    keyword "generate"
    checkEndIdent openLbl
    symbol ";"
    pure $ GenCase isMatch expr alts

-- | Parses a concurrent break statement.
parseConcBreakStmt :: Parser ConcurrentStmt
parseConcBreakStmt = do
    keyword "break"
    usePart <- optional parseBreakElements
    onPart <- optional (keyword "on" >> parseNameList)
    whenPart <- optional (keyword "when" >> parseExpr)
    symbol ";"
    pure $ ConcBreakStmt Nothing onPart usePart whenPart

-- | Parses break elements.
parseBreakElements :: Parser [BreakElement]
parseBreakElements = do
    e <- parseBreakElement
    rest <- many (symbol "," >> parseBreakElement)
    pure (e : rest)

-- | Parses a break element.
parseBreakElement :: Parser BreakElement
parseBreakElement = do
    n <- parseName
    symbol "=>"
    expr <- parseExpr
    pure $ BreakElement n expr

-- | Injects a label into a concurrent statement.
injectConcLabel :: Maybe Ident -> ConcurrentStmt -> ConcurrentStmt
injectConcLabel l (ProcessStmt p _ s d st) = ProcessStmt p l s d st
injectConcLabel l (ConcAssertStmt p _ c r s) = ConcAssertStmt p l c r s
injectConcLabel l (ConcCallStmt p _ n g a) = ConcCallStmt p l n g a
injectConcLabel l (ConcSigAssign p _ t d w) = ConcSigAssign p l t d w
injectConcLabel l (CondSigAssign p _ t d w) = CondSigAssign p l t d w
injectConcLabel l (SelectSigAssign p m _ e t d w) = SelectSigAssign p m l e t d w
injectConcLabel l (InstStmt _ u g p) = InstStmt l u g p
injectConcLabel l (GenerateStmt _ b) = GenerateStmt l b
injectConcLabel l (BlockStmt _ g h d st) = BlockStmt l g h d st
injectConcLabel l (SimultaneousStmt [SimEquExpr _ a b c]) = SimultaneousStmt [SimEquExpr l a b c]
injectConcLabel l (ConcBreakStmt _ a b c) = ConcBreakStmt l a b c
injectConcLabel l (ConcLDecl d) = ConcLDecl d
injectConcLabel _ s = s

-- | Parses a simultaneous statement.
parseSimultaneousStmt :: Parser SimultaneousStmt
parseSimultaneousStmt = do
    lbl <- optional (try (identifier <* symbol ":"))
    stmt <-
        try parseSimEqu
            <|> try parseSimLimit
            <|> try parseSimNull
            <|> try parseSimIf
            <|> try parseSimCase
            <|> parseSimProcedural
    pure $ injectSimLabel lbl stmt

-- | Injects a label into a simultaneous statement.
injectSimLabel :: Maybe Ident -> SimultaneousStmt -> SimultaneousStmt
injectSimLabel l (SimEquExpr _ a b c) = SimEquExpr l a b c
injectSimLabel l (SimLimit _ a b) = SimLimit l a b
injectSimLabel l (SimNull _) = SimNull l
injectSimLabel _ s = s

-- | Parses a simultaneous equality statement (==).
parseSimEqu :: Parser SimultaneousStmt
parseSimEqu = do
    lhs <- parseExpr
    symbol "=="
    rhs <- parseExpr
    tol <- optional (keyword "tolerance" >> parseExpr)
    symbol ";"
    pure $ SimEquExpr Nothing lhs rhs tol

-- | Parses a simultaneous limit statement.
parseSimLimit :: Parser SimultaneousStmt
parseSimLimit = do
    keywordOrIdent "limit"
    lhs <- parseExpr
    keyword "with"
    rhs <- parseExpr
    symbol ";"
    pure $ SimLimit Nothing lhs rhs

-- | Parses a simultaneous null statement.
parseSimNull :: Parser SimultaneousStmt
parseSimNull = do
    keyword "null"
    symbol ";"
    pure $ SimNull Nothing

-- | Parses a simultaneous if statement.
parseSimIf :: Parser SimultaneousStmt
parseSimIf = do
    isMatch <- (keyword "if?" >> pure True) <|> (keyword "if" >> pure False)
    cond <- parseExpr
    keyword "use"
    thenStmts <- many parseSimultaneousStmt
    elsifs <- many $ do
        _ <- if isMatch then keyword "elsif?" else keyword "elsif"
        elsifCond <- parseExpr
        keyword "use"
        elsifStmts <- many parseSimultaneousStmt
        pure (elsifCond, elsifStmts)
    elseStmts <- optional (keyword "else" >> optional (keyword "use") >> many parseSimultaneousStmt)
    keyword "end"
    keyword "use"
    _ <- optional identifier
    symbol ";"
    pure $ SimIf Nothing isMatch cond thenStmts elsifs elseStmts

-- | Parses a simultaneous case statement.
parseSimCase :: Parser SimultaneousStmt
parseSimCase = do
    isMatch <-
        (keyword "case?" >> pure True)
            <|> (keyword "case" >> pure False)
    expr <- parseExpr
    keyword "use"
    alts <- many parseSimCaseAlternative
    keyword "end"
    _ <- if isMatch then keyword "case?" else keyword "case"
    _ <- optional identifier
    symbol ";"
    pure $ SimCase Nothing isMatch expr alts

-- | Parses a simultaneous case alternative.
parseSimCaseAlternative :: Parser SimCaseAlternative
parseSimCaseAlternative = do
    _ <- keyword "when?" <|> keyword "when"
    choices <- parseChoices
    symbol "=>"
    stmts <- many parseSimultaneousStmt
    pure $ SimCaseAlternative choices stmts

-- | Parses a simultaneous procedural statement.
parseSimProcedural :: Parser SimultaneousStmt
parseSimProcedural = do
    keyword "procedural"
    sensList <-
        optional
            ( do
                symbol "("
                lst <-
                    (keyword "all" >> pure SensAll)
                        <|> (SensList <$> parseNameList)
                symbol ")"
                pure lst
            )
    _ <- optional (keyword "is")
    decls <- many parseDecl
    keyword "begin"
    stmts <- many parseSequential
    keyword "end"
    keyword "procedural"
    _ <- optional identifier
    symbol ";"
    pure $ SimProcedural Nothing sensList decls stmts

-- | Parses a process statement body.
parseProcessStmtBody :: Bool -> Maybe Ident -> Parser ConcurrentStmt
parseProcessStmtBody isPostp lbl = do
    keyword "process"
    sensList <-
        optional
            ( do
                symbol "("
                lst <-
                    (keyword "all" >> pure SensAll)
                        <|> (SensList <$> parseNameList)
                symbol ")"
                pure lst
            )
    _ <- optional (keyword "is")
    decls <- many parseDecl
    keyword "begin"
    stmts <- many parseSequential
    keyword "end"
    _ <- optional (keyword "postponed")
    keyword "process"
    mEndLbl <- optional identifier
    case (lbl, mEndLbl) of
        (Just openLbl, Just endLbl)
            | T.toLower endLbl /= T.toLower openLbl ->
                failParser $
                    "Closing process label '"
                        <> endLbl
                        <> "' does not match '"
                        <> openLbl
                        <> "'"
        (Nothing, Just endLbl) ->
            failParser $
                "Closing process label '" <> endLbl <> "' used on unlabeled process"
        _ -> pure ()
    symbol ";"
    pure $ ProcessStmt isPostp Nothing sensList decls stmts

-- | Parses a process statement.
parseProcessStmt :: Parser ConcurrentStmt
parseProcessStmt = do
    postp <- optional (keyword "postponed")
    parseProcessStmtBody (postp == Just ()) Nothing

-- | Parses a concurrent assertion statement body.
parseConcAssertStmtBody :: Bool -> Parser ConcurrentStmt
parseConcAssertStmtBody isPostp = do
    keyword "assert"
    mTok <- peek
    if isPSLAssertStart mTok
        then do
            skipUntilSemi
            pure $ ConcLDecl (L (SrcSpan (SrcLoc 0 0) (SrcLoc 0 0)) (PropertyDecl "psl_assert"))
        else do
            cond <- parseExpr
            reportPart <- optional (keyword "report" >> parseExpr)
            severityPart <- optional (keyword "severity" >> parseExpr)
            symbol ";"
            pure $
                ConcAssertStmt
                    isPostp
                    Nothing
                    cond
                    reportPart
                    severityPart
    where
        pslStarts :: [Text]
        pslStarts =
            [ "always"
            , "never"
            , "eventually"
            , "eventually!"
            , "before"
            , "next"
            , "next_a"
            , "next_e"
            , "next_event"
            ]
        isPSLAssertStart (Just (LToken _ (Tok.TKeyword k))) = T.toLower k `elem` pslStarts
        isPSLAssertStart (Just (LToken _ (Tok.TIdent k))) = T.toLower k `elem` pslStarts
        isPSLAssertStart _ = False
        skipUntilSemi = do
            mTok <- peek
            case mTok of
                Just (LToken _ (Tok.TSymbol ";")) -> symbol ";"
                _ -> anyToken >> skipUntilSemi

-- | Parses a concurrent assertion statement.
parseConcAssertStmt :: Parser ConcurrentStmt
parseConcAssertStmt = do
    postp <- optional (keyword "postponed")
    parseConcAssertStmtBody (postp == Just ())

-- | Parses a concurrent selected signal assignment body.
parseSelectSigAssignBody :: Bool -> Parser ConcurrentStmt
parseSelectSigAssignBody isPostp = do
    keyword "with"
    selExpr <- parseExpr
    isMatch <- parseSelectKeyword
    target <- (EName <$> parseName) <|> (EAggregate <$> parseAggregate)
    symbol "<="
    m <- optional parseDelayMechanism
    alts <- parseSelectWaveforms
    symbol ";"
    pure $
        SelectSigAssign
            isPostp
            isMatch
            Nothing
            selExpr
            target
            m
            alts

-- | Parses a concurrent selected signal assignment.
parseSelectSigAssign :: Parser ConcurrentStmt
parseSelectSigAssign = do
    postp <- optional (keyword "postponed")
    parseSelectSigAssignBody (postp == Just ())

-- | Parses a list of selected waveforms.
parseSelectWaveforms :: Parser [SelectWaveform]
parseSelectWaveforms = do
    w <- parseSelectWaveform
    rest <- many (symbol "," >> parseSelectWaveform)
    pure (w : rest)

-- | Parses a single selected waveform alternative.
parseSelectWaveform :: Parser SelectWaveform
parseSelectWaveform = do
    w <- parseWaveform
    _ <- keyword "when?" <|> keyword "when"
    choices <- parseChoices
    pure $ SelectWaveform w choices

-- | Parses conditional waveforms (e.g. waveform when cond else waveform ...).
parseCondWaveforms :: Parser [CondWaveform]
parseCondWaveforms = do
    firstWf <- parseWaveform
    mWhen <- optional ((keyword "when?" <|> keyword "when") >> parseExprPrec 0)
    case mWhen of
        Nothing -> pure [CondWaveform firstWf Nothing]
        Just c1 -> do
            rest <-
                many
                    ( try $ do
                        keyword "else"
                        wf <- parseWaveform
                        _ <- keyword "when?" <|> keyword "when"
                        c <- parseExprPrec 0
                        pure $ CondWaveform wf (Just c)
                    )
            mLast <-
                optional
                    ( do
                        keyword "else"
                        wf <- parseWaveform
                        pure $ CondWaveform wf Nothing
                    )
            pure (CondWaveform firstWf (Just c1) : rest ++ maybe [] (\cw -> [cw]) mLast)

-- | Parses a waveform.
parseWaveform :: Parser [WaveformElement]
parseWaveform = do
    e1 <- parseWFElem
    rest <- many (try (symbol "," >> parseAfterWFElem))
    pure (e1 : rest)
    where
        parseAfterWFElem =
            (keyword "unaffected" >> pure WFElemUnaffected)
                <|> ( do
                        v <- parseExprPrec 0
                        d <- keyword "after" >> parseExprPrec 0
                        pure $ WFElem v (Just d)
                    )

-- | Parses a waveform element.
parseWFElem :: Parser WaveformElement
parseWFElem =
    (keyword "unaffected" >> pure WFElemUnaffected)
        <|> ( do
                v <- parseExprPrec 0
                d <- optional (keyword "after" >> parseExprPrec 0)
                pure $ WFElem v d
            )

-- | Parses a concurrent procedure call or signal assignment (for postponed statements).
parseConcSigAssignOrCall :: Bool -> Parser ConcurrentStmt
parseConcSigAssignOrCall isPostp =
    ( try
        ( do
            agg <- EAggregate <$> parseAggregate
            parseConcSigAssign isPostp agg
        )
    )
        <|> ( do
                targetName <- parseName
                try (parseConcSigAssign isPostp (EName targetName))
                    <|> parseConcCallStmt isPostp targetName
            )

-- | Parses a concurrent signal assignment, instantiation, or call body.
parseConcSigAssignOrInstOrCallBody :: Bool -> Maybe Ident -> Parser ConcurrentStmt
parseConcSigAssignOrInstOrCallBody isPostp lbl =
    ( try
        ( do
            agg <- EAggregate <$> parseAggregate
            parseConcSigAssign isPostp agg
        )
    )
        <|> ( try
                ( do
                    targetName <- parseName
                    try (parseConcSigAssign isPostp (EName targetName))
                        <|> parseInstStmt lbl (InstComponent targetName)
                        <|> parseConcCallStmt isPostp targetName
                )
                <|> ( do
                        keyword "component"
                        targetName <- parseName
                        parseInstStmt lbl (InstComponent targetName)
                    )
                <|> ( do
                        keyword "entity"
                        targetName <- parseName
                        let (realName, mArch) = case targetName of
                                NIndexed base [EName (NSimple a)] -> (base, Just a)
                                NSlice base (RangeAttr (NSimple a)) -> (base, Just a)
                                _ -> (targetName, Nothing)
                        case mArch of
                            Just a -> parseInstStmt lbl (InstEntity realName (Just a))
                            Nothing -> do
                                arch <- optional (symbol "(" >> identifier <* symbol ")")
                                parseInstStmt lbl (InstEntity targetName arch)
                    )
                <|> ( do
                        keyword "configuration"
                        targetName <- parseName
                        parseInstStmt lbl (InstConfiguration targetName)
                    )
            )

-- | Parses a concurrent signal assignment, instantiation, or call.
parseConcSigAssignOrInstOrCall :: Parser ConcurrentStmt
parseConcSigAssignOrInstOrCall = do
    postp <- optional (keyword "postponed")
    parseConcSigAssignOrInstOrCallBody (postp == Just ()) Nothing

-- | Parses a concurrent subprogram call statement.
parseConcCallStmt :: Bool -> Name -> Parser ConcurrentStmt
parseConcCallStmt isPostp targetName = do
    gMap <- optional parseGenericMap
    pMap <- optional (symbol "(" >> parseAssocList <* symbol ")")
    symbol ";"
    pure $
        ConcCallStmt
            isPostp
            Nothing
            targetName
            (maybe [] id gMap)
            (maybe [] id pMap)

-- | Parses a concurrent signal assignment statement.
parseConcSigAssign :: Bool -> Expr -> Parser ConcurrentStmt
parseConcSigAssign isPostp target = do
    symbol "<="
    _ <- optional (keyword "guarded")
    m <- optional parseDelayMechanism
    cws <- parseCondWaveforms
    symbol ";"
    case cws of
        [CondWaveform wfs Nothing] -> pure $ ConcSigAssign isPostp Nothing target m wfs
        _ -> pure $ CondSigAssign isPostp Nothing target m cws

-- | Parses an instantiation statement.
parseInstStmt :: Maybe Ident -> InstUnit -> Parser ConcurrentStmt
parseInstStmt lbl unit = do
    when (isNothing lbl) $
        failParser "Instantiation statement requires a label"
    gMap <- optional parseGenericMap
    pMap <- optional parsePortMap
    symbol ";"
    pure $ InstStmt Nothing unit (maybe [] id gMap) (maybe [] id pMap)

-- | Parses an instantiation unit specification.
parseInstUnit :: Parser InstUnit
parseInstUnit =
    (keyword "open" >> pure InstOpen)
        <|> (keyword "configuration" >> InstConfiguration <$> parseName)
        <|> ( keyword "entity" >> do
                entName <- parseName
                let (realName, mArch) = case entName of
                        NIndexed base [EName (NSimple a)] -> (base, Just a)
                        NSlice base (RangeAttr (NSimple a)) -> (base, Just a)
                        _ -> (entName, Nothing)
                case mArch of
                    Just a -> pure $ InstEntity realName (Just a)
                    Nothing -> do
                        archName <- optional (symbol "(" >> identifier <* symbol ")")
                        pure $ InstEntity entName archName
            )

-- | Parses a declaration.
parseDecl :: Parser (Located Decl)
parseDecl =
    ( located $
        parseSigDecl
            <|> parseVarDecl
            <|> parseSharedVarDecl
            <|> parseConstDecl
            <|> parseFileDecl
            <|> parseAliasDecl
            <|> try parseAttributeDecl
            <|> parseAttributeSpec
            <|> parseTypeDecl
            <|> parseSubtypeDecl
            <|> parseUseDecl
            <|> try parseSubprogInst
            <|> try parsePkgInst
            <|> try parseLocalPackageBody
            <|> try parseLocalPackageDecl
            <|> parseSubprogDeclOrBody
            <|> parseCompDecl
            <|> try parseConfigSpec
            <|> parseDisconSpec
            <|> parseTerminalDecl
            <|> parseQuantityDecl
            <|> parseNatureDecl
            <|> parseSubnatureDecl
            <|> parseToleranceGroupDecl
            <|> parseStepLimitDecl
            <|> parseGroupDecl
            <|> parsePSLDecl
            <|> parseCondAnalyzeDecl
            <|> parseToolDirectiveDecl
            <|> parseModeViewDecl
    )
        <?> "declaration (signal, variable, constant, etc.)"

-- | Parses a configuration specification.
parseConfigSpec :: Parser Decl
parseConfigSpec = do
    keyword "for"
    instList <-
        (keyword "others" >> pure InstOthers)
            <|> (keyword "all" >> pure InstAll)
            <|> (InstList <$> parseIdentList)
    symbol ":"
    compName <- parseName
    mBinding <-
        optional $ try $ do
            keyword "use"
            mTok <- peek
            case mTok of
                Just (LToken _ (Tok.TKeyword "vunit")) -> empty
                _ -> parseInstUnit
    let unit = maybe (InstComponent compName) id mBinding
    gMap <-
        optional
            ( keyword "generic"
                >> keyword "map"
                >> symbol "("
                >> parseAssocList <* symbol ")"
            )
    pMap <-
        optional
            ( keyword "port"
                >> keyword "map"
                >> symbol "("
                >> parseAssocList <* symbol ")"
            )
    mSemi <- optional (symbol ";")
    vunits <- many (keyword "use" >> keyword "vunit" >> parseNameList <* symbol ";")
    checkDuplicateVUnits vunits
    mEndFor <- optional (keyword "end" >> keyword "for" >> optional identifier >> symbol ";")
    case (mSemi, mEndFor) of
        (Nothing, Nothing) -> empty
        _ -> pure ()
    when (isNothing mBinding && null vunits) $
        failParser "Configuration specification requires a binding indication or verification unit"
    when (isNothing mBinding && (not (null (maybe [] id gMap)) || not (null (maybe [] id pMap)))) $
        failParser "Generic or port map in configuration specification requires an entity aspect"
    when (not (null vunits) && isNothing mEndFor) $
        failParser
            "Verification unit binding in configuration specification requires compound 'end for;' form"
    pure $
        ConfigurationSpec
            instList
            compName
            unit
            (maybe [] id gMap)
            (maybe [] id pMap)

-- | Verify no duplicate verification unit names appear in vunit use clauses.
checkDuplicateVUnits :: [[Name]] -> Parser ()
checkDuplicateVUnits vunits =
    when (length (nub keys) /= length keys) $
        failParser "Duplicate verification unit name in configuration"
    where
        keys = map (T.toLower . nameStr) (concat vunits)
        nameStr (NSimple n) = n
        nameStr (NSelected p s) = nameStr p <> "." <> s
        nameStr (NAnnotated _ n) = nameStr n
        nameStr n = T.pack (show n)

-- | Parses a disconnection specification.
parseDisconSpec :: Parser Decl
parseDisconSpec = do
    keyword "disconnect"
    sigs <-
        (keyword "others" >> pure SigOthers)
            <|> (keyword "all" >> pure SigAll)
            <|> (SigList <$> parseNameList)
    symbol ":"
    tm <- parseTypeMark
    keyword "after"
    timeExpr <- parseExpr
    symbol ";"
    pure $ DisconnectSpec sigs tm timeExpr

-- | Parses a comma-separated list of identifiers.
parseIdentList :: Parser [Ident]
parseIdentList = do
    i <- identifier
    rest <- many (symbol "," >> identifier)
    pure (i : rest)

-- | Parses a signal declaration.
parseSigDecl :: Parser Decl
parseSigDecl = do
    keyword "signal"
    names <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    kind <-
        optional
            ( (keyword "register" >> pure Register)
                <|> (keyword "bus" >> pure Bus)
            )
    initVal <- optional (symbol ":=" >> parseExpr)
    symbol ";"
    pure $ SigDecl names subtyp kind initVal

-- | Parses a variable declaration.
parseVarDecl :: Parser Decl
parseVarDecl = do
    _ <- optional (keyword "private")
    keyword "variable"
    names <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    initVal <- optional (symbol ":=" >> parseExpr)
    symbol ";"
    pure $ VarDecl names subtyp initVal

-- | Parses a shared variable declaration.
parseSharedVarDecl :: Parser Decl
parseSharedVarDecl = do
    keyword "shared"
    keyword "variable"
    names <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    initVal <- optional (symbol ":=" >> parseExpr)
    symbol ";"
    pure $ SharedVarDecl names subtyp initVal

-- | Parses a constant declaration.
parseConstDecl :: Parser Decl
parseConstDecl = do
    keyword "constant"
    names <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    initVal <- optional (symbol ":=" >> parseExpr)
    symbol ";"
    pure $ ConstDecl names subtyp initVal

-- | Parses a file declaration.
parseFileDecl :: Parser Decl
parseFileDecl = do
    keyword "file"
    names <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    openMode <- optional (keyword "open" >> parseExpr)
    -- Handle file declaration with 'is' clause
    -- Standard VHDL: file f: text is "filename";
    -- Synthesis extension: file f: text is out <expr>; or is in <expr>;
    fileStr <- optional $ do
        keyword "is"
        -- Check for optional file mode keywords (out/in) used by some synthesis tools
        _ <- optional (keyword "out" <|> keyword "in")
        parseExpr
    symbol ";"
    pure $ FileDecl names subtyp openMode fileStr

-- | Parses an alias declaration.
parseAliasDecl :: Parser Decl
parseAliasDecl = do
    keyword "alias"
    name <- parseAliasDesignator
    subtyp <- optional (try (symbol ":" >> parseSubtypeInd))
    keyword "is"
    target <- parseAliasTarget
    symbol ";"
    pure $ AliasDecl name subtyp target

parseAliasDesignator :: Parser Name
parseAliasDesignator =
    ( do
        c <- character
        parseNameTail (NSimple (T.pack ['\'', c, '\'']))
    )
        <|> ( do
                s <- stringLiteral
                parseNameTail (NSimple s)
            )
        <|> parseName

parseAliasTarget :: Parser Name
parseAliasTarget =
    ( do
        s <- stringLiteral
        parseNameTail (NSimple s)
    )
        <|> parseName

-- | Parses a signature block.
parseSignature :: Parser Signature
parseSignature = do
    symbol "["
    args <- optional parseTypeMarkList
    ret <- optional (keyword "return" >> parseTypeMark)
    symbol "]"
    pure $ Signature (maybe [] id args) ret

-- | Parses a list of type marks.
parseTypeMarkList :: Parser [TypeMark]
parseTypeMarkList = do
    t <- parseTypeMark
    rest <- many (symbol "," >> parseTypeMark)
    pure (t : rest)

-- | Parses a type mark.
parseTypeMark :: Parser TypeMark
parseTypeMark = TypeMark <$> parseName

-- | Parses an attribute declaration.
parseAttributeDecl :: Parser Decl
parseAttributeDecl = do
    keyword "attribute"
    name <- identifier
    symbol ":"
    tm <- parseTypeMark
    symbol ";"
    pure $ AttributeDecl name tm

-- | Parses an attribute specification.
parseAttributeSpec :: Parser Decl
parseAttributeSpec = do
    keyword "attribute"
    attrName <- identifier
    keyword "of"
    entList <- parseEntityNameList
    symbol ":"
    entClass <- parseEntityClass
    keyword "is"
    expr <- parseExpr
    symbol ";"
    pure $ AttributeSpec attrName entList entClass expr

-- | Parses an entity name list.
parseEntityNameList :: Parser EntityNameList
parseEntityNameList =
    (keyword "others" >> pure EntityOthers)
        <|> (keyword "all" >> pure EntityAll)
        <|> (EntityNameList <$> parseNameList)

-- | Parses an entity class keyword.
parseEntityClass :: Parser EntityClass
parseEntityClass =
    (keyword "entity" >> pure ECEntity)
        <|> (keyword "architecture" >> pure ECArchitecture)
        <|> (keyword "configuration" >> pure ECConfiguration)
        <|> (keyword "procedure" >> pure ECProcedure)
        <|> (keyword "function" >> pure ECFunction)
        <|> (keyword "package" >> pure ECPackage)
        <|> (keyword "type" >> pure ECType)
        <|> (keyword "subtype" >> pure ECSubtype)
        <|> (keyword "constant" >> pure ECConstant)
        <|> (keyword "signal" >> pure ECSignal)
        <|> (keyword "variable" >> pure ECVariable)
        <|> (keyword "component" >> pure ECComponent)
        <|> (keyword "label" >> pure ECLabel)
        <|> (keyword "literal" >> pure ECLiteral)
        <|> (keyword "units" >> pure ECUnits)
        <|> (keyword "group" >> pure ECGroup)
        <|> (keyword "file" >> pure ECFile)
        <|> (keyword "property" >> pure ECProperty)
        <|> (keyword "sequence" >> pure ECSequence)

-- | Parses a type declaration.
parseTypeDecl :: Parser Decl
parseTypeDecl = do
    keyword "type"
    name <- identifier
    isPart <- optional (keyword "is" >> parseTypeDefWith name)
    symbol ";"
    pure $ handleIsPart name isPart
    where
        handleIsPart name (Just def) = TypeDecl name def
        handleIsPart name Nothing = IncompleteTypeDecl name

-- | Parses a type definition with its declared type name for closing-label validation.
parseTypeDefWith :: Ident -> Parser TypeDef
parseTypeDefWith typeName =
    (symbol "(" >> TEnum <$> parseEnumLiteralList <* symbol ")")
        <|> try
            ( do
                keyword "range"
                rng <- parseRange
                mUnits <- optional (parseUnits typeName)
                pure $ case mUnits of
                    Just (prim, secondaries) -> TPhysical rng prim secondaries
                    Nothing
                        | isFloatRange rng -> TFloat rng
                        | otherwise -> TInteger rng
            )
        <|> try
            ( do
                keyword "array"
                symbol "("
                indices <- parseIndexConstraintList
                symbol ")"
                keyword "of"
                elemSubtyp <- parseSubtypeInd
                pure $ TArray indices elemSubtyp
            )
        <|> parseRecordDef typeName
        <|> parseInterfaceDef
        <|> ( do
                keyword "view"
                name <- parseName
                maps <- optional parsePortMap
                pure $ TView name (maybe [] id maps)
            )
        <|> (keyword "access" >> TAccess <$> parseSubtypeInd)
        <|> (keyword "file" >> keyword "of" >> TFile <$> parseTypeMark)
        <|> try
            ( do
                keyword "new"
                parent <- parseName
                gMap <- optional parseGenericMap
                pure $ TInstantiated parent (maybe [] id gMap)
            )
        <|> ( keyword "protected" >> do
                mBody <- optional (keyword "body")
                handleBody mBody
            )
    where
        handleBody (Just _) = do
            decls <- many parseDecl
            keyword "end"
            keyword "protected"
            keyword "body"
            checkEndIdent typeName
            pure $ TProtectedBody decls
        handleBody Nothing = do
            generics <- optional (try parseGenericClause)
            decls <- many parseProtectedDeclItem
            keyword "end"
            keyword "protected"
            checkEndIdent typeName
            pure $ TProtected (maybe [] id generics) decls
        parseProtectedDeclItem = do
            mTok <- peek
            case mTok of
                Just (LToken _ (Tok.TKeyword "variable")) ->
                    failParser
                        "Bare 'variable' declaration is not allowed in protected type declaration"
                _ -> parseDecl

-- | Checks if a Range involves float values.
isFloatRange :: Range -> Bool
isFloatRange (RangeTo e1 e2) = isFloatExpr e1 || isFloatExpr e2
isFloatRange (RangeDownto e1 e2) = isFloatExpr e1 || isFloatExpr e2
isFloatRange _ = False

-- | Checks if an expression is a float literal or contains floats.
isFloatExpr :: Expr -> Bool
isFloatExpr (ELit (LFloat _ _)) = True
isFloatExpr (EBinary _ e1 e2) = isFloatExpr e1 || isFloatExpr e2
isFloatExpr (EUnary _ e) = isFloatExpr e
isFloatExpr _ = False

-- | Parses units block for physical types.
parseUnits :: Ident -> Parser (Ident, [(Ident, Literal)])
parseUnits typeName = do
    keyword "units"
    primary <- identifier
    symbol ";"
    secondaries <- many $ do
        name <- identifier
        symbol "="
        val <- try parsePhysicalLiteral <|> parseLiteral
        symbol ";"
        pure (name, val)
    keyword "end"
    keyword "units"
    checkEndIdent typeName
    pure (primary, secondaries)

-- | Parses a generic map.
parseGenericMap :: Parser [AssocElem]
parseGenericMap = do
    keyword "generic"
    _ <- optional (keyword "map")
    symbol "("
    elems <- parseAssocList
    symbol ")"
    pure elems

-- | Parses a port map.
parsePortMap :: Parser [AssocElem]
parsePortMap = do
    keyword "port"
    _ <- optional (keyword "map")
    symbol "("
    elems <- parseAssocList
    symbol ")"
    pure elems

-- | Parses a list of association elements.
parseAssocList :: Parser [AssocElem]
parseAssocList = do
    e <- parseAssocElem
    rest <- many (symbol "," >> parseAssocElem)
    pure (e : rest)

-- | Parses a single association element.
parseAssocElem :: Parser AssocElem
parseAssocElem =
    ( try $ do
        formal <- parseName
        symbol "=>"
        actual <- (symbol "<>" >> pure EBox) <|> parseExpr
        pure $ AssocElem (Just (EName formal)) actual
    )
        <|> ( do
                actual <- (symbol "<>" >> pure EBox) <|> parseExpr
                pure $ AssocElem Nothing actual
            )

-- | Parses an interface type definition.
parseInterfaceDef :: Parser TypeDef
parseInterfaceDef = do
    keyword "interface"
    gens <- optional (try parseGenericClause)
    ports <- optional (try parsePortClause)
    _ <-
        optional
            ( do
                keyword "end"
                keyword "interface"
                _ <- optional identifier
                pure ()
            )
    pure $ TInterface (maybe [] id gens) (maybe [] id ports)

-- | Parses a record type definition.
parseRecordDef :: Ident -> Parser TypeDef
parseRecordDef typeName = do
    keyword "record"
    elems <- many parseRecordElement
    keyword "end"
    keyword "record"
    checkEndIdent typeName
    pure $ TRecord elems

-- | Parses a record element.
parseRecordElement :: Parser RecordElement
parseRecordElement =
    (keyword "case" >> parseRecordCase)
        <|> (keyword "if" >> parseRecordIf)
        <|> parseRecordSimple

-- | Parses a case-generate block within a record.
parseRecordCase :: Parser RecordElement
parseRecordCase =
    ( do
        idt <- identifier
        symbol ":"
        _ <- parseSubtypeInd
        keyword "generate"
        alts <- many parseRecordGenAlt
        keyword "end"
        keyword "generate"
        _ <- optional identifier
        symbol ";"
        pure $ RGen (EName (NSimple idt)) alts
    )
        <|> ( do
                cond <- parseExpr
                keyword "generate"
                alts <- many parseRecordGenAlt
                keyword "end"
                keyword "generate"
                _ <- optional identifier
                symbol ";"
                pure $ RGen cond alts
            )

-- | Parses an if-generate block within a record.
parseRecordIf :: Parser RecordElement
parseRecordIf =
    ( try $ do
        idt <- identifier
        symbol ":"
        _ <- parseSubtypeInd
        keyword "generate"
        thenElems <- many parseRecordElement
        keyword "end"
        keyword "generate"
        _ <- optional identifier
        symbol ";"
        pure $ RIf [(EName (NSimple idt), thenElems)] Nothing
    )
        <|> ( do
                cond <- parseExpr
                keyword "generate"
                thenElems <- many parseRecordElement
                elsifs <- many $ do
                    keyword "elsif"
                    elsifCond <- parseExpr
                    keyword "generate"
                    elsifElems <- many parseRecordElement
                    pure (elsifCond, elsifElems)
                elseElems <-
                    optional
                        ( keyword "else"
                            >> optional (keyword "generate")
                            >> many parseRecordElement
                        )
                keyword "end"
                keyword "generate"
                _ <- optional identifier
                symbol ";"
                pure $ RIf ((cond, thenElems) : elsifs) elseElems
            )

-- | Parses a simple record element.
parseRecordSimple :: Parser RecordElement
parseRecordSimple = do
    ids <- parseIdentList
    symbol ":"
    subtyp <- parseSubtypeInd
    initVal <- optional (symbol ":=" >> parseExpr)
    symbol ";"
    pure $ RElem ids subtyp initVal

-- | Parses record generate alternative.
parseRecordGenAlt :: Parser RecordGenerateAlt
parseRecordGenAlt = do
    keyword "when"
    choices <- parseChoices
    symbol "=>"
    _ <- optional (keyword "generate")
    elems <- many parseRecordElement
    pure $ RecordGenerateAlt choices elems

-- | Parses a subtype declaration.
parseSubtypeDecl :: Parser Decl
parseSubtypeDecl = do
    keyword "subtype"
    name <- identifier
    keyword "is"
    subtyp <- parseSubtypeInd
    symbol ";"
    pure $ SubtypeDecl name subtyp

-- | Parses a use clause declaration.
parseUseDecl :: Parser Decl
parseUseDecl = do
    keyword "use"
    mVunit <-
        optional
            $ try
            $ (keyword "vunit" >> pure ())
                <|> ( optional (keyword "default")
                        >> keywordOrIdent "verification"
                        >> keywordOrIdent "unit"
                        >> pure ()
                    )
    names <- parseNameList
    symbol ";"
    pure $ case mVunit of
        Just () -> PropertyDecl "vunit_use"
        Nothing -> UseDecl names

-- | Parses a subprogram instantiation.
parseSubprogInst :: Parser Decl
parseSubprogInst = do
    _ <- keyword "procedure" <|> keyword "function"
    name <- identifier
    keyword "is"
    keyword "new"
    templName <- parseName
    maps <- optional (try parseGenericMap <|> parsePortMap)
    symbol ";"
    pure $ SubprogInst name templName (maybe [] id maps)

-- | Parses a package instantiation.
parsePkgInst :: Parser Decl
parsePkgInst = do
    keyword "package"
    name <- identifier
    keyword "is"
    keyword "new"
    templName <- parseName
    maps <- optional (try parseGenericMap <|> parsePortMap)
    symbol ";"
    pure $ PkgInst name templName (maybe [] id maps)

-- | Parses a local package declaration.
parseLocalPackageDecl :: Parser Decl
parseLocalPackageDecl = do
    keyword "package"
    name <- identifier
    keyword "is"
    generics <- optional (try parseGenericClause)
    decls <- many parseDecl
    keyword "end"
    parseEndName "package" name
    symbol ";"
    pure $ PkgDecl name generics decls

-- | Parses a local package body.
parseLocalPackageBody :: Parser Decl
parseLocalPackageBody = do
    keyword "package"
    keyword "body"
    name <- identifier
    keyword "is"
    decls <- many parseDecl
    keyword "end"
    _ <- optional (keyword "package" >> optional (keyword "body"))
    checkEndIdent name
    symbol ";"
    pure $ PkgBody name decls

-- | Parses a subprogram declaration or body.
parseSubprogDeclOrBody :: Parser Decl
parseSubprogDeclOrBody = do
    spec <- parseSubprogSpec
    isBody <- optional (keyword "is")
    let (expectedKw, expectedDesig) = case spec of
            ProcSpec d _ _ -> ("procedure", d)
            FuncSpec _ d _ _ _ _ -> ("function", d)
        normDesig = T.dropAround (== '"') . T.toLower
        openDesig = case expectedDesig of
            DId i -> normDesig i
            DString s -> normDesig s
        go (Just ()) = do
            decls <- many parseDecl
            keyword "begin"
            stmts <- many parseSequential
            keyword "end"
            _ <- optional (keyword expectedKw)
            mEndDes <- optional (identifier <|> stringLiteral)
            case mEndDes of
                Just endDes
                    | normDesig endDes /= openDesig ->
                        failParser $
                            "Closing subprogram designator '"
                                <> endDes
                                <> "' does not match '"
                                <> openDesig
                                <> "'"
                _ -> pure ()
            symbol ";"
            pure $ SubprogBody spec decls stmts
        go Nothing = do
            symbol ";"
            pure $ SubprogDecl spec
    go isBody

-- | Parses a component declaration.
parseCompDecl :: Parser Decl
parseCompDecl = do
    keyword "component"
    name <- identifier
    _ <- optional (keyword "is")
    generics <- optional (try parseGenericClause)
    ports <- optional (try parsePortClause)
    keyword "end"
    parseEndName "component" name
    symbol ";"
    pure $ CompDecl name (maybe [] id generics) (maybe [] id ports)

-- | Parses a terminal declaration (VHDL-AMS).
parseTerminalDecl :: Parser Decl
parseTerminalDecl = do
    keyword "terminal"
    names <- parseIdentList
    symbol ":"
    subnat <- parseSubnatureInd
    _ <- optional (keyword "is" >> keywordOrIdent "reference")
    symbol ";"
    pure $ TerminalDecl names subnat

-- | Parses a subnature indication.
parseSubnatureInd :: Parser SubnatureInd
parseSubnatureInd = do
    name <- parseName
    constraint <- optional parseConstraint
    pure $ SubnatureInd name constraint

-- | Parses a quantity declaration (VHDL-AMS).
parseQuantityDecl :: Parser Decl
parseQuantityDecl = do
    keyword "quantity"
    ( try
        ( do
            ac <- optional (try (parseBranchList <* keyword "across"))
            th <- optional (try (parseBranchList <* keyword "through"))
            pt <- parseName
            mt <- optional (keyword "to" >> parseName)
            symbol ";"
            pure $ BranchQuantityDecl ac th pt mt
        )
        <|> ( do
                names <- parseIdentList
                symbol ":"
                subtyp <- parseSubtypeInd
                ( do
                    src <- parseQuantitySource
                    symbol ";"
                    pure $ SourceQuantityDecl names subtyp src
                    )
                    <|> ( do
                            initVal <- optional (symbol ":=" >> parseExpr)
                            tol <- optional (keyword "tolerance" >> parseExpr)
                            lim <- optional (keywordOrIdent "limit" >> parseExpr)
                            symbol ";"
                            pure $ FreeQuantityDecl names subtyp initVal tol lim
                        )
            )
        )

-- | Parses a branch quantity terminal list.
parseBranchList :: Parser BranchList
parseBranchList = do
    ids <- parseIdentList
    tol <- optional (keyword "tolerance" >> parseExpr)
    initV <- optional (symbol ":=" >> parseExpr)
    pure $ BranchList ids tol initV

-- | Parses a quantity source specification (noise/spectrum).
parseQuantitySource :: Parser QuantitySource
parseQuantitySource =
    ( do
        keyword "spectrum"
        mag <- parseExpr
        phase <- optional (symbol "," >> parseExpr)
        pure $ QSpectrum mag phase
    )
        <|> ( do
                keyword "noise"
                mag <- parseExpr
                pure $ QNoise mag
            )

-- | Parses a nature declaration.
parseNatureDecl :: Parser Decl
parseNatureDecl = do
    keyword "nature"
    name <- identifier
    keyword "is"
    ( try
        ( do
            keyword "array"
            symbol "("
            rng <- parseRange
            symbol ")"
            keyword "of"
            subnat <- parseSubnatureInd
            symbol ";"
            pure $
                NatureDecl
                    name
                    (NArray [IndexDiscrete (DiscreteRange rng)] subnat)
        )
        )
        <|> try
            ( do
                keyword "record"
                elems <- many parseNatureElement
                keyword "end"
                keyword "record"
                _ <-
                    optional
                        ( try
                            (identifier >>= \n -> if n == name then pure () else empty)
                        )
                symbol ";"
                pure $ NatureDecl name (NRecord elems)
            )
        <|> ( do
                ac <- parseTypeMark
                keyword "across"
                th <- parseTypeMark
                mRef <-
                    optional
                        ( keyword "through"
                            >> identifier
                                <* optional (keywordOrIdent "reference")
                        )
                symbol ";"
                pure $ NatureDecl name (NBase ac th mRef)
            )

-- | Parses a nature element.
parseNatureElement :: Parser ([Ident], SubnatureInd)
parseNatureElement = do
    ids <- parseIdentList
    symbol ":"
    subnat <- parseSubnatureInd
    symbol ";"
    pure (ids, subnat)

-- | Parses a tolerance group declaration.
parseToleranceGroupDecl :: Parser Decl
parseToleranceGroupDecl = do
    keyword "tolerance"
    keyword "group"
    name <- identifier
    symbol ":"
    subtyp <- parseSubtypeInd
    _ <- optional (keyword "is" >> parseExpr)
    symbol ";"
    pure $ ToleranceGroupDecl name [TGESubtype subtyp]

-- | Parses a step limit declaration.
parseStepLimitDecl :: Parser Decl
parseStepLimitDecl = do
    keywordOrIdent "limit"
    name <- parseName
    keyword "with"
    expr <- parseExpr
    symbol ";"
    pure $ StepLimitDecl name expr

-- | Parses a group declaration or group template declaration.
parseGroupDecl :: Parser Decl
parseGroupDecl = do
    keyword "group"
    name <- identifier
    let p1 = do
            keyword "is"
            symbol "("
            (elems, hasBox) <- parseEntityClassList
            symbol ")"
            symbol ";"
            pure $ GroupTemplateDecl name elems hasBox
        p2 = do
            symbol ":"
            templ <- parseNameNoIndex
            symbol "("
            constituents <- parseGroupConstituentList
            symbol ")"
            symbol ";"
            pure $ GroupDecl name templ constituents
    try p1 <|> p2

-- | Parses a group constituent list.
parseGroupConstituentList :: Parser [Name]
parseGroupConstituentList = do
    c <- parseGroupConstituent
    rest <- many (symbol "," >> parseGroupConstituent)
    pure (c : rest)

-- | Parses a single group constituent.
parseGroupConstituent :: Parser Name
parseGroupConstituent =
    ( do
        c <- character
        pure $ NSimple (T.pack ['\'', c, '\''])
    )
        <|> parseName

-- | Parses a PSL property, sequence, or clock declaration / directive.
parsePSLDecl :: Parser Decl
parsePSLDecl =
    ( do
        isProp <-
            (keyword "property" >> pure True)
                <|> (keyword "sequence" >> pure False)
        name <- identifier
        skipUntilSemi
        let decl
                | isProp = PropertyDecl name
                | otherwise = SequenceDecl name
        pure decl
    )
        <|> try
            ( do
                keyword "default"
                clk <- (keyword "clock" >> pure "clock") <|> identifier
                if T.toLower clk == "clock"
                    then skipUntilSemi >> pure (PropertyDecl "default_clock")
                    else empty
            )
        <|> try
            ( do
                ( keyword "assume"
                    <|> keyword "assume_guarantee"
                    <|> keyword "cover"
                    <|> keyword "restrict"
                    <|> keyword "restrict_guarantee"
                    )
                skipUntilSemi
                pure (PropertyDecl "psl_directive")
            )
    where
        skipUntilSemi = do
            mTok <- peek
            case mTok of
                Just (LToken _ (Tok.TSymbol ";")) -> symbol ";"
                _ -> anyToken >> skipUntilSemi

-- | Parses a comma-separated list of entity classes, allowing @<>@ only on the final entry.
parseEntityClassList :: Parser ([EntityClass], Bool)
parseEntityClassList = go []
    where
        go acc = do
            ec <- parseEntityClass
            mBox <- optional (symbol "<>")
            mComma <- optional (symbol ",")
            case (mBox, mComma) of
                (Just (), Just ()) ->
                    failParser
                        "Box '<>' is only permitted on the last entity class in a group template"
                (Just (), Nothing) -> pure (reverse (ec : acc), True)
                (Nothing, Just ()) -> go (ec : acc)
                (Nothing, Nothing) -> pure (reverse (ec : acc), False)

-- | Parses a subnature declaration.
parseSubnatureDecl :: Parser Decl
parseSubnatureDecl = do
    keyword "subnature"
    name <- identifier
    keyword "is"
    subnat <- parseSubnatureInd
    symbol ";"
    pure $ SubnatureDecl name subnat

-- | Parses conditional analysis directive in declarations.
parseCondAnalyzeDecl :: Parser Decl
parseCondAnalyzeDecl = do
    _ <- directive "`if" <|> directive "#if"
    cond <- parseExpr
    keyword "then"
    thenDecls <- many parseDecl
    elsifs <- many $ do
        _ <- directive "`elsif" <|> directive "#elsif"
        elsifCond <- parseExpr
        keyword "then"
        elsifDecls <- many parseDecl
        pure (elsifCond, elsifDecls)
    elseDecls <-
        optional
            ((directive "`else" <|> directive "#else") >> many parseDecl)
    _ <- directive "`end" <|> directive "#end"
    _ <- optional (keyword "if")
    pure $ CondAnalyzeDecl cond thenDecls elsifs elseDecls

-- | Parses conditional analysis directive in concurrent statements.
parseCondAnalyzeConc :: Parser ConcurrentStmt
parseCondAnalyzeConc = do
    _ <- directive "`if" <|> directive "#if"
    cond <- parseExpr
    keyword "then"
    thenStmts <- many parseConcurrent
    elsifs <- many $ do
        _ <- directive "`elsif" <|> directive "#elsif"
        elsifCond <- parseExpr
        keyword "then"
        elsifStmts <- many parseConcurrent
        pure (elsifCond, elsifStmts)
    elseStmts <-
        optional
            ((directive "`else" <|> directive "#else") >> many parseConcurrent)
    _ <- directive "`end" <|> directive "#end"
    _ <- optional (keyword "if")
    _ <- optional (symbol ";")
    pure $ CondAnalyzeConc cond thenStmts elsifs elseStmts

-- | Parses conditional analysis directive in sequential statements.
parseCondAnalyzeSeq :: Parser SeqStmt
parseCondAnalyzeSeq = do
    _ <- directive "`if" <|> directive "#if"
    cond <- parseExpr
    keyword "then"
    thenStmts <- many parseSequential
    elsifs <- many $ do
        _ <- directive "`elsif" <|> directive "#elsif"
        elsifCond <- parseExpr
        keyword "then"
        elsifStmts <- many parseSequential
        pure (elsifCond, elsifStmts)
    elseStmts <-
        optional
            ((directive "`else" <|> directive "#else") >> many parseSequential)
    _ <- directive "`end" <|> directive "#end"
    _ <- optional (keyword "if")
    _ <- optional (symbol ";")
    pure $ CondAnalyzeSeq cond thenStmts elsifs elseStmts

-- | Parses a tool directive base token and consumes its line.
parseToolDirectiveBase :: Parser (Ident, Maybe Text)
parseToolDirectiveBase = do
    mTok <- peek
    handleTok mTok
    where
        handleTok (Just (LToken spStart (Tok.TDirective d)))
            | d
                `notElem` [ "`if"
                          , "#if"
                          , "`elsif"
                          , "#elsif"
                          , "`else"
                          , "#else"
                          , "`end"
                          , "#end"
                          ] = do
                _ <- anyToken
                let line = slLine (spanStart spStart)
                restToks <- many $ do
                    mNext <- peek
                    checkNext line mNext
                let lowerD = T.toLower d
                when (lowerD == "`protect" && null restToks) $
                    failParser "Directive `protect requires an argument or keyword"
                when (lowerD == "`endprotect") $
                    failParser "Unmatched `endprotect directive"
                pure (d, Nothing)
        handleTok _ = empty

        checkNext line (Just (LToken sp _))
            | slLine (spanStart sp) == line = anyToken
        checkNext _ _ = empty

-- | Parses tool directive in declarations.
parseToolDirectiveDecl :: Parser Decl
parseToolDirectiveDecl =
    uncurry ToolDirectiveDecl <$> parseToolDirectiveBase

-- | Parses tool directive in concurrent statements.
parseToolDirectiveConc :: Parser ConcurrentStmt
parseToolDirectiveConc =
    uncurry ToolDirectiveConc <$> parseToolDirectiveBase

-- | Parses tool directive in sequential statements.
parseToolDirectiveSeq :: Parser SeqStmt
parseToolDirectiveSeq =
    uncurry ToolDirectiveSeq <$> parseToolDirectiveBase

-- | Parses a mode view declaration.
parseModeViewDecl :: Parser Decl
parseModeViewDecl = do
    keyword "view"
    name <- identifier
    keyword "of"
    typ <- parseName
    keyword "is"
    elems <- many parseModeViewElement
    keyword "end"
    keyword "view"
    _ <- optional identifier
    symbol ";"
    pure $ ModeViewDecl name typ elems

-- | Parses a mode view element.
parseModeViewElement :: Parser ModeViewElement
parseModeViewElement = do
    idt <- identifier
    symbol ":"
    mode <- parseViewMode
    symbol ";"
    pure $ ModeViewElement idt mode

-- | Parses a view mode.
parseViewMode :: Parser ViewMode
parseViewMode = (VView <$> try parseName) <|> (VMode <$> parseMode)

-- | Parses a comma-separated list of index constraints.
parseIndexConstraintList :: Parser [IndexConstraint]
parseIndexConstraintList = do
    i <- parseIndexConstraint
    rest <- many (symbol "," >> parseIndexConstraint)
    pure (i : rest)

-- | Parses an index constraint.
parseIndexConstraint :: Parser IndexConstraint
parseIndexConstraint =
    try
        ( do
            tm <- parseName
            keyword "range"
            symbol "<>"
            pure $ IndexUnconstrained tm
        )
        <|> (IndexDiscrete <$> parseDiscreteRange)
