module Binding where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda 
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l


-- Helper function to perform macro substitution
substituteMacro :: Context -> Lambda -> Either String Lambda
substituteMacro _ (Var x) = Right (Var x)
substituteMacro ctx (App e1 e2) = do
    e1' <- substituteMacro ctx e1
    e2' <- substituteMacro ctx e2
    return $ App e1' e2'
substituteMacro ctx (Abs x e) = do
    e' <- substituteMacro ctx e
    return $ Abs x e'
substituteMacro ctx (Macro name) = case lookup name ctx of
    Just expr -> Right expr
    Nothing -> Left ("Undefined macro: " ++ name)

-- 3.1.
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx steps expr = do
    expr' <- substituteMacro ctx expr
    return (simplify steps expr')

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
