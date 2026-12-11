
module Lexer where

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int
           | TokTrue
           | TokFalse
           | TokSum
           | TokSub
           | TokMult
           | TokDiv
           | TokEqual
           | TokLess
           | TokGreater
           | TokAnd
           | TokOr
           | TokNot
           | TokIf
           | TokThen
           | TokElse
           | TokLet
           | TokIn
           | TokAssign
           | TokOpenPar
           | TokClosePar
           | TokComma
           | TokId Id
           | TokColon
           | TokArrow
           | TokLambda
           | TokInt
           | TokBool
           deriving (Show, Eq)

data Expr = Num Int
          | Boolean Bool
          | Sum Expr Expr
          | Sub Expr Expr
          | Mult Expr Expr
          | Div Expr Expr
          | Equal Expr Expr
          | Less Expr Expr
          | Greater Expr Expr
          | And Expr Expr
          | Or Expr Expr
          | Not Expr
          | If Expr Expr Expr
          | Var Id
          | Lam Id Ty Expr
          | App Expr Expr
          | Let Id Expr Expr
          | Tuple [Expr]
          deriving (Show, Eq)

data Ty = TInt
        | TBool
        | TFun Ty Ty
        | TTuple [Ty]
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('+':cs) = TokSum : lexer cs
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('-':cs) = TokSub : lexer cs
lexer ('*':cs) = TokMult : lexer cs
lexer ('/':cs) = TokDiv : lexer cs
lexer ('=':'=':cs) = TokEqual : lexer cs
lexer ('<':cs) = TokLess : lexer cs
lexer ('>':cs) = TokGreater : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('!':cs) = TokNot : lexer cs
lexer ('\\':cs) = TokLambda : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer (',':cs) = TokComma : lexer cs
lexer (c:cs)
    | isSpace c = lexer cs
    | isDigit c = lexNum (c:cs)
    | isAlpha c = lexWord (c:cs)
    | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs =
    case span isDigit cs of
        (numStr, rest) -> TokNum (read numStr) : lexer rest

lexWord :: String -> [Token]
lexWord cs =
    case span isAlphaNum cs of
        (word, rest) ->
            case word of
                "true"  -> TokTrue : lexer rest
                "false" -> TokFalse : lexer rest
                "if"    -> TokIf : lexer rest
                "then"  -> TokThen : lexer rest
                "else"  -> TokElse : lexer rest
                "let"   -> TokLet : lexer rest
                "in"    -> TokIn : lexer rest
                "Int"   -> TokInt : lexer rest
                "Bool"  -> TokBool : lexer rest
                _       -> TokId word : lexer rest
