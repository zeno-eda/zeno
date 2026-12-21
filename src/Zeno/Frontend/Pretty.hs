{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- |
-- Module      : Zeno.Frontend.Pretty
-- Description : Pretty-printing utilities and typeclass for the VHDL AST
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides the 'Pretty' type class and its instances for converting
-- AST nodes into user-friendly 'Text' representations, along with console color
-- helpers.
module Zeno.Frontend.Pretty
    ( Pretty (..)
    , prettyStr
    , unLoc
    , bold
    , red
    , green
    , yellow
    , reset
    , colorize
    , errorHeader
    , warningHeader
    )
where

import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp (..)
    , Choice (..)
    , CondExprPart (..)
    , Designator (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , Expr (..)
    , Ident
    , InterfaceDecl (..)
    , InterfaceMode (..)
    , Literal (..)
    , Located (..)
    , Mode (..)
    , Name (..)
    , ObjectClass (..)
    , Purity (..)
    , Range (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , UnaryOp (..)
    )

-- | Type class for pretty-printing AST nodes to Text.
class Pretty a where
    -- | Pretty print a value to 'Text'.
    pretty :: a -> Text

-- | Pretty print a value to String.
prettyStr :: Pretty a => a -> String
prettyStr = T.unpack . pretty

-- | Unwraps a located AST node.
unLoc :: Located a -> a
unLoc (L _ x) = x

-- | ANSI Escape Codes for formatting console output.
bold, red, green, yellow, reset :: Text
bold = "\ESC[1m"
red = "\ESC[31m"
green = "\ESC[32m"
yellow = "\ESC[33m"
reset = "\ESC[0m"

-- | Colorize the text using the provided ANSI color sequence.
colorize :: Text -> Text -> Text
colorize color txt = color <> txt <> reset

-- | Create a bold red error header.
errorHeader :: Text -> Text
errorHeader msg = bold <> red <> msg <> reset

-- | Create a bold yellow warning header.
warningHeader :: Text -> Text
warningHeader msg = bold <> yellow <> msg <> reset

instance Pretty Ident where
    pretty = id

instance Pretty Literal where
    pretty (LInt v (Just b)) =
        T.pack (show b ++ "#" ++ show v ++ "#")
    pretty (LInt v Nothing) =
        T.pack (show v)
    pretty (LFloat v (Just b)) =
        T.pack (show b ++ "#" ++ show v ++ "#")
    pretty (LFloat v Nothing) =
        T.pack (show v)
    pretty (LChar c) =
        T.pack (show c)
    pretty (LString s) =
        "\"" <> s <> "\""
    pretty (LBitString mLen mSign raw) =
        let signStr (Just s) = T.singleton s
            signStr Nothing = ""
            lenStr (Just l) = T.pack (show l)
            lenStr Nothing = ""
         in lenStr mLen <> signStr mSign <> "\"" <> raw <> "\""
    pretty (LPhysical v n) =
        T.pack (show v) <> " " <> pretty n
    pretty LNull =
        "null"

instance Pretty Name where
    pretty (NSimple idt) =
        idt
    pretty (NSelected n idt) =
        pretty n <> "." <> idt
    pretty (NIndexed n exprs) =
        pretty n
            <> "("
            <> T.intercalate ", " (map pretty exprs)
            <> ")"
    pretty (NSlice n rng) =
        pretty n <> "(" <> pretty rng <> ")"
    pretty (NAttr n idt (Just e)) =
        pretty n <> "'" <> idt <> "(" <> pretty e <> ")"
    pretty (NAttr n idt Nothing) =
        pretty n <> "'" <> idt
    pretty (NSignature n _) =
        pretty n <> " [signature]"
    pretty (NExternal cls n _) =
        "<< "
            <> T.pack (show cls)
            <> " "
            <> pretty n
            <> " : ... >>"
    pretty (NAnnotated _ n) =
        pretty n

instance Pretty Expr where
    pretty (ELit l) =
        pretty l
    pretty (EName n) =
        pretty n
    pretty (EBinary op l r) =
        "(" <> pretty l <> " " <> pretty op <> " " <> pretty r <> ")"
    pretty (EUnary op e) =
        pretty op <> " " <> pretty e
    pretty (EAggregate elems) =
        "(" <> T.intercalate ", " (map pretty elems) <> ")"
    pretty (EFuncCall n gargs args) =
        pretty n <> formatGArgs gargs <> formatArgs args
        where
            formatGArgs [] = ""
            formatGArgs gs =
                " generic map(" <> T.intercalate ", " (map pretty gs) <> ")"
            formatArgs [] = ""
            formatArgs as =
                "(" <> T.intercalate ", " (map pretty as) <> ")"
    pretty (EQual n e) =
        pretty n <> "'(" <> pretty e <> ")"
    pretty (EAlloc e) =
        "new " <> pretty e
    pretty (ESubtypeAlloc _) =
        "new [subtype]"
    pretty (ECond parts) =
        T.intercalate " else " (map prettyCond parts)
        where
            prettyCond (CondExprPart e (Just c)) =
                pretty e <> " when " <> pretty c
            prettyCond (CondExprPart e Nothing) =
                pretty e
    pretty EOpen =
        "open"
    pretty EDefault =
        "default"
    pretty EBox =
        "<>"
    pretty (EAnnotated _ e) =
        pretty e

instance Pretty BinaryOp where
    pretty Add = "+"
    pretty Sub = "-"
    pretty Mul = "*"
    pretty Div = "/"
    pretty Mod = "mod"
    pretty Rem = "rem"
    pretty Pow = "**"
    pretty Concat = "&"
    pretty And = "and"
    pretty Or = "or"
    pretty Nand = "nand"
    pretty Nor = "nor"
    pretty Xor = "xor"
    pretty Xnor = "xnor"
    pretty EqOp = "="
    pretty Neq = "/="
    pretty Lt = "<"
    pretty Le = "<="
    pretty Gt = ">"
    pretty Ge = ">="
    pretty MatchEq = "?="
    pretty MatchNeq = "?/="
    pretty MatchLt = "?<"
    pretty MatchLe = "?<="
    pretty MatchGt = "?>"
    pretty MatchGe = "?>="
    pretty Sll = "sll"
    pretty Srl = "srl"
    pretty Sla = "sla"
    pretty Sra = "sra"
    pretty Rol = "rol"
    pretty Ror = "ror"

instance Pretty UnaryOp where
    pretty UPlus = "+"
    pretty UMinus = "-"
    pretty Not = "not"
    pretty Abs = "abs"
    pretty UAnd = "and"
    pretty UOr = "or"
    pretty UNand = "nand"
    pretty UNor = "nor"
    pretty UXor = "xor"
    pretty UXnor = "xnor"
    pretty UCondition = "??"

instance Pretty ElementAssociation where
    pretty (ElemAssoc (Just cs) e) =
        T.intercalate " | " (map prettyChoice cs) <> " => " <> pretty e
    pretty (ElemAssoc Nothing e) =
        pretty e

-- | Pretty print a Choice node.
prettyChoice :: Choice -> Text
prettyChoice (ChoiceExpr e) = pretty e
prettyChoice (ChoiceDiscrete d) = pretty d
prettyChoice ChoiceOthers = "others"

instance Pretty DiscreteRange where
    pretty (DiscreteSubtype ind) = T.pack (show ind) -- Simplified
    pretty (DiscreteRange r) = pretty r

instance Pretty Range where
    pretty (RangeTo left right) =
        pretty left <> " to " <> pretty right
    pretty (RangeDownto left right) =
        pretty left <> " downto " <> pretty right
    pretty (RangeAttr n) =
        pretty n <> "'range"

instance Pretty AssocElem where
    pretty (AssocElem (Just f) actual) =
        pretty f <> " => " <> pretty actual
    pretty (AssocElem Nothing actual) =
        pretty actual

instance Pretty Purity where
    pretty Pure = "pure"
    pretty Impure = "impure"

instance Pretty Designator where
    pretty (DId i) = i
    pretty (DString s) = "\"" <> s <> "\""

instance Pretty Mode where
    pretty ModeIn = "in"
    pretty ModeOut = "out"
    pretty ModeInOut = "inout"
    pretty ModeBuffer = "buffer"
    pretty ModeLinkage = "linkage"

instance Pretty ObjectClass where
    pretty ObjConstant = "constant"
    pretty ObjVariable = "variable"
    pretty ObjSignal = "signal"
    pretty ObjFile = "file"
    pretty ObjType = "type"
    pretty ObjSubprogram = "subprogram"
    pretty ObjPackage = "package"
    pretty ObjTerminal = "terminal"
    pretty ObjQuantity = "quantity"

instance Pretty InterfaceDecl where
    pretty (IObjDecl objClass idents intfMode mExpr) =
        formatPrefix objClass
            <> T.intercalate ", " idents
            <> " : "
            <> formatMode intfMode
            <> formatExpr mExpr
        where
            formatPrefix (Just c) = pretty c <> " "
            formatPrefix Nothing = ""
            formatMode (IntfMode (Just m) subtype) =
                pretty m <> " " <> prettySubtypeInd subtype
            formatMode (IntfMode Nothing subtype) =
                prettySubtypeInd subtype
            formatMode (IntfView name) =
                "view " <> pretty name
            formatMode (IntfNature nature) =
                "nature " <> T.pack (show nature)
            formatExpr (Just e) = " := " <> pretty e
            formatExpr Nothing = ""
    pretty (ITypeDecl ident _) = "type " <> ident
    pretty (ISubprogDecl spec _) = pretty spec
    pretty (IPkgDecl ident pkgName _) = "package " <> ident <> " is new " <> pretty pkgName

-- | Pretty print a SubtypeInd node.
prettySubtypeInd :: SubtypeInd -> Text
prettySubtypeInd (SubtypeInd _ name _) = pretty name

instance Pretty SubprogSpec where
    pretty (ProcSpec designator mGenerics params) =
        "procedure "
            <> pretty designator
            <> formatGenerics mGenerics
            <> formatParams params
        where
            formatGenerics (Just gs) =
                "generic(" <> T.intercalate "; " (map (pretty . unLoc) gs) <> ") "
            formatGenerics Nothing = ""
            formatParams [] = ""
            formatParams ps =
                "(" <> T.intercalate "; " (map (pretty . unLoc) ps) <> ")"
    pretty (FuncSpec purity designator mGenerics params mRv retType) =
        pretty purity
            <> " function "
            <> pretty designator
            <> formatGenerics mGenerics
            <> formatParams params
            <> " return "
            <> formatRv mRv
            <> prettySubtypeInd retType
        where
            formatGenerics (Just gs) =
                "generic(" <> T.intercalate "; " (map (pretty . unLoc) gs) <> ") "
            formatGenerics Nothing =
                ""
            formatParams [] =
                ""
            formatParams ps =
                "(" <> T.intercalate "; " (map (pretty . unLoc) ps) <> ")"
            formatRv (Just rv) =
                rv <> " of "
            formatRv Nothing =
                ""
