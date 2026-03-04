{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Move brackets to avoid $" #-}
{-# HLINT ignore "Use replicateM" #-}
module Lambda where

import Data.List (nub, (\\))

data Lambda = Var String
            | App Lambda Lambda
            | Abs String Lambda
            | Macro String

instance Show Lambda where
    show (Var x) = x
    show (App e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    show (Abs x e) = "λ" ++ x ++ "." ++ show e
    show (Macro x) = x

instance Eq Lambda where
    e1 == e2 = eq e1 e2 ([],[],[])
      where
        eq (Var x) (Var y) (env,xb,yb) = elem (x,y) env || (not $ elem x xb || elem y yb)
        eq (App e1 e2) (App f1 f2) env = eq e1 f1 env && eq e2 f2 env
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env,x:xb,y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
vars :: Lambda -> [String]
vars (Var x) = [x]
vars (App e1 e2) = nub (vars e1 ++ vars e2)
vars (Abs x e) = nub (x : vars e)

-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (App e1 e2) = nub (freeVars e1 ++ freeVars e2)
freeVars (Abs x e) = filter (/= x) (freeVars e)

-- 1.3.
newVar :: [String] -> String
newVar usedVars = head (filter (`notElem` usedVars) candidates)
  where
    candidates = concatMap generateStrings [1..]
    generateStrings :: Int -> [String]
    generateStrings n = sequence (replicate n ['a'..'z'])

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var _) = True
isNormalForm (Abs _ e) = isNormalForm e
isNormalForm (App (Abs _ _) _) = False
isNormalForm (App e1 e2) = isNormalForm e1 && isNormalForm e2


-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x (Var y) e = if x == y then e else Var y
reduce x (App e1 e2) e3 = App (reduce x e1 e3) (reduce x e2 e3)
reduce x (Abs y e) e2
  | y == x || elem y (freeVars e2) = Abs (newVar (vars e ++ vars e2)) (reduce x (rename y e) e2)
  | otherwise                      = Abs y (reduce x e e2)
  where
    rename :: String -> Lambda -> Lambda
    rename y' (Var x') = if x' == y' then Var (newVar [x']) else Var x'
    rename y' (App e1' e2') = App (rename y' e1') (rename y' e2')
    rename y' (Abs x' e') = Abs y' (rename x' e')

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (Var x) = Var x
normalStep (App (Abs x e) e2) = reduce x e e2
normalStep (App e1 e2) = if isNormalForm e1 then App e1 (normalStep e2) else App (normalStep e1) e2
normalStep (Abs x e) = Abs x (normalStep e)

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (Var x) = Var x
applicativeStep (App e1 e2)
  | not (isNormalForm e1) = App (applicativeStep e1) e2
  | not (isNormalForm e2) = App e1 (applicativeStep e2)
  | Abs x body <- e1 = reduce x body e2
  | otherwise = App e1 e2
applicativeStep (Abs x e) = Abs x (applicativeStep e) 

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify steps expr = expr : if isNormalForm expr then [] else simplify steps (steps expr) 

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
