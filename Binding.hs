module Binding where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda 
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

replacingMacro :: Context -> Lambda -> Either String Lambda
replacingMacro ctx expr = case expr of
    Macro name ->
        case lookup name ctx of
            Just e -> Right e
            Nothing -> Left "nu exista macrou"
    Var x -> Right (Var x)
    App e1 e2 ->
        do
            e1' <- replacingMacro ctx e1
            e2' <- replacingMacro ctx e2
            return (App e1' e2')
    Abs x e ->
        do
            e' <- replacingMacro ctx e
            return (Abs x e')

-- 3.1.
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx whichStep expr =
    do
        macroToLambda <- replacingMacro ctx expr
        Right (simplify whichStep macroToLambda)

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
