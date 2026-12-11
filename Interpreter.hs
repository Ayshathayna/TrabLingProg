
module Interpreter where

import Lexer
import Parser

-- Substituição de variáveis
subst :: Expr -> Id -> Expr -> Expr
subst (Var y) x v
    | x == y = v
    | otherwise = Var y
subst (App e1 e2) x v =
    App (subst e1 x v) (subst e2 x v)
subst (Lam y t body) x v
    | x == y = Lam y t body
    | otherwise = Lam y t (subst body x v)
subst (Let y e1 e2) x v
    | x == y = Let y (subst e1 x v) e2
    | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (Tuple es) x v =   --- ********************************
    Tuple (map (\e -> subst e x v) es)
subst (Sum e1 e2) x v =
    Sum (subst e1 x v) (subst e2 x v)
subst (Sub e1 e2) x v =
    Sub (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v =
    Mult (subst e1 x v) (subst e2 x v)
subst (Div e1 e2) x v =
    Div (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v =
    Equal (subst e1 x v) (subst e2 x v)
subst (Less e1 e2) x v =
    Less (subst e1 x v) (subst e2 x v)
subst (Greater e1 e2) x v =
    Greater (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v =
    And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v =
    Or (subst e1 x v) (subst e2 x v)
subst (Not e) x v =
    Not (subst e x v)
subst (If e1 e2 e3) x v =
    If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst e _ _ = e


-- Avaliação direta de expressões aritméticas
eval :: Expr -> Int
eval (Num n) = n
eval (Sum e1 e2) =
    eval e1 + eval e2
eval (Sub e1 e2) =
    eval e1 - eval e2
eval (Mult e1 e2) =
    eval e1 * eval e2
eval (Div e1 e2) =
    let v2 = eval e2
    in if v2 == 0
       then error "Erro: divisão por zero"
       else eval e1 `div` v2
eval _ = error "Erro: expressão não é uma operação aritmética válida"


-- Redução de uma expressão em um passo
step :: Expr -> Expr
step (Sum (Num n1) (Num n2)) =
    Num (n1 + n2)
step (Sum (Num n1) e2) =
    Sum (Num n1) (step e2)
step (Sum e1 e2) =
    Sum (step e1) e2
step (Sub (Num n1) (Num n2)) =
    Num (n1 - n2)
step (Sub (Num n1) e2) =
    Sub (Num n1) (step e2)
step (Sub e1 e2) =
    Sub (step e1) e2
step (Mult (Num n1) (Num n2)) =
    Num (n1 * n2)
step (Mult (Num n1) e2) =
    Mult (Num n1) (step e2)
step (Mult e1 e2) =
    Mult (step e1) e2
step (Div (Num n1) (Num 0)) =
    error "Erro: divisão por zero"
step (Div (Num n1) (Num n2)) =
    Num (n1 `div` n2)
step (Div (Num n1) e2) =
    Div (Num n1) (step e2)
step (Div e1 e2) =
    Div (step e1) e2
step (Equal (Num n1) (Num n2)) =
    Boolean (n1 == n2)
step (Equal (Num n1) e2) =
    Equal (Num n1) (step e2)
step (Equal e1 e2) =
    Equal (step e1) e2
step (Less (Num n1) (Num n2)) =
    Boolean (n1 < n2)
step (Less (Num n1) e2) =
    Less (Num n1) (step e2)
step (Less e1 e2) =
    Less (step e1) e2
step (Greater (Num n1) (Num n2)) =
    Boolean (n1 > n2)
step (Greater (Num n1) e2) =
    Greater (Num n1) (step e2)
step (Greater e1 e2) =
    Greater (step e1) e2
step (And (Boolean False) _) =
    Boolean False
step (And (Boolean True) (Boolean b)) =
    Boolean b
step (And (Boolean True) e2) =
    And (Boolean True) (step e2)
step (And e1 e2) =
    And (step e1) e2
step (Or (Boolean True) _) =
    Boolean True
step (Or (Boolean False) (Boolean b)) =
    Boolean b
step (Or (Boolean False) e2) =
    Or (Boolean False) (step e2)
step (Or e1 e2) =
    Or (step e1) e2
step (Not (Boolean b)) =
    Boolean (not b)
step (Not e) =
    Not (step e)
step (If (Boolean True) e2 _) =
    e2
step (If (Boolean False) _ e3) =
    e3
step (If e1 e2 e3) =
    If (step e1) e2 e3
step (App (Lam x t body) arg) =
    subst body x arg
step (App e1 e2) =
    App (step e1) e2
step (Let x e1 e2) =
    subst e2 x e1
step (Tuple es) =      --- ********************************
    Tuple (stepTuple es)
step e = e


stepTuple :: [Expr] -> [Expr]
stepTuple [] = []
stepTuple (e:es)
    | step e /= e = step e : es
    | otherwise = e : stepTuple es


-- Executa todos os passos até chegar ao resultado
execute :: Expr -> [Expr]
execute e
    | step e == e = [e]
    | otherwise = e : execute (step e)
