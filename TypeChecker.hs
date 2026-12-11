module TypeChecker where

import Lexer
import Parser

type Ctx = [(Id, Ty)]


-- Procura o tipo de uma variável no contexto
lookupType :: Id -> Ctx -> Either String Ty
lookupType x ctx =
    case lookup x ctx of
        Just t  -> Right t
        Nothing -> Left $ "Variavel nao declarada: " ++ x


-- Verifica e infere o tipo de uma expressão
inferType :: Ctx -> Expr -> Either String Ty
inferType _ (Num _) = Right TInt     -- Números possuem tipo inteiro
inferType _ (Boolean _) = Right TBool  -- Valores booleanos possuem tipo booleano
inferType ctx (Tuple es) = do          -- Tuplas
    ts <- mapM (inferType ctx) es
    Right (TTuple ts)
inferType ctx (Var x) = lookupType x ctx   -- Variáveis
inferType ctx (Lam x tArg body) = do        -- Funções lambda
    let ctx' = (x, tArg) : ctx
    tBody <- inferType ctx' body
    return (TFun tArg tBody)
inferType ctx (App e1 e2) = do            -- Aplicação de funções
    tFun <- inferType ctx e1
    tArg <- inferType ctx e2
    case tFun of
        TFun tIn tOut ->
            if tIn == tArg
                then Right tOut
                else Left $ "Tipo de argumento incorreto. Esperado: "
                    ++ show tIn ++ " Recebido: " ++ show tArg
        _ -> Left "Erro: tentativa de aplicar algo que não é função."

inferType ctx (Let x e1 e2) = do       -- Declaração LET
    t1 <- inferType ctx e1
    inferType ((x, t1) : ctx) e2
inferType ctx (Sum e1 e2) = do -- Soma
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TInt
        else Left "Erro: soma exige dois inteiros."
inferType ctx (Sub e1 e2) = do -- Subtração
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TInt
        else Left "Erro: subtração exige dois inteiros."
inferType ctx (Mult e1 e2) = do   -- Multiplicação
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TInt
        else Left "Erro: multiplicação exige dois inteiros."
inferType ctx (Div e1 e2) = do    -- Divisão
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TInt
        else Left "Erro: divisão exige dois inteiros."
inferType ctx (Equal e1 e2) = do      -- Igualdade
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TBool
        else Left "Erro: igualdade exige dois inteiros."
inferType ctx (Less e1 e2) = do       -- Menor que
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TBool
        else Left "Erro: comparação exige dois inteiros."
inferType ctx (Greater e1 e2) = do    -- Maior que
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
        then Right TBool
        else Left "Erro: comparação exige dois inteiros."
inferType ctx (And e1 e2) = do   -- Operador lógico AND
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TBool && t2 == TBool
        then Right TBool
        else Left "Erro: AND exige dois valores booleanos."
inferType ctx (Or e1 e2) = do    -- Operador lógico OR
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TBool && t2 == TBool
        then Right TBool
        else Left "Erro: OR exige dois valores booleanos."
inferType ctx (Not e) = do    -- Operador lógico NOT
    t <- inferType ctx e
    if t == TBool
        then Right TBool
        else Left "Erro: NOT exige um valor booleano."
inferType ctx (If e1 e2 e3) = do   -- Condicional IF
    tCond <- inferType ctx e1
    tThen <- inferType ctx e2
    tElse <- inferType ctx e3
    if tCond /= TBool
        then Left "Erro: a condição do IF deve ser booleana."
        else if tThen /= tElse
            then Left "Erro: os dois ramos do IF devem ter o mesmo tipo."
            else Right tThen


-- Verifica se uma expressão possui um tipo válido
typecheck :: Expr -> Expr
typecheck e =
    case inferType [] e of
        Right _ -> e
        Left err -> error ("Type error: " ++ err)