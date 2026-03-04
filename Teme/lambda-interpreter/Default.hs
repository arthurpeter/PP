module Default where

import Lambda
import Binding

-- Variables (for convenience)
vx = Var "x"
vy = Var "y"
vz = Var "z"
vf = Var "f"
vg = Var "g"
vh = Var "h"
vm = Var "m"
vn = Var "n"
vu = Var "u"
va = Var "a"
vb = Var "b"

-- Basic combinators
m = Abs "x" $ App vx vx
i = Abs "x" $ vx
k = Abs "x" $ Abs "y" $ vx
ki = Abs "x" $ Abs "y" $ vy
c = Abs "x" $ Abs "y" $ Abs "z" $ App (App vx vz) vy
y = Abs "f" $ App fix fix
  where fix = Abs "x" $ App vf (App vx vx)

-- 4.1. Boolean encodings
bTrue = k
bFalse = ki
bAnd = Abs "x" $ Abs "y" $ App (App vx vy) vx
bOr = Abs "x" $ Abs "y" $ App (App vx vx) vy
bNot = Abs "f" $ App (App vf bFalse) bTrue
bXor = Abs "m" $ Abs "n" $ App (App vm (App bNot vn)) vn

-- 4.2. Pair encodings
pair = Abs "x" $ Abs "y" $ Abs "f" $ App (App vf vx) vy
first = Abs "n" $ App vn k
second = Abs "n" $ App vn ki

-- 4.3. Natural number encodings
n0 = ki
n1 = Abs "x" $ Abs "y" $ App vx vy
n2 = Abs "x" $ Abs "y" $ App vx (App vx vy)
nSucc = Abs "n" $ Abs "f" $ Abs "z" $ App vf (App (App vn vf) vz)
nPred = Abs "n" $ Abs "f" $ Abs "z" $
        App (App (App vn (Abs "g" $ Abs "h" $ App vh (App vg vf))) (Abs "u" vz)) (Abs "u" vu)
nAdd = Abs "n" $ Abs "m" $ Abs "f" $ Abs "z" $ App (App vn vf) (App (App vm vf) vz)
nSub = Abs "a" $ Abs "b" $ App (App vb nPred) va
nMult = Abs "m" $ Abs "n" $ Abs "f" $ Abs "z" $ App (App vm (App vn vf)) vz

-- Default Context
defaultContext :: Context
defaultContext = 
    [ ("M", m)
    , ("I", i)
    , ("K", k)
    , ("KI", ki)
    , ("C", c)
    , ("Y", y)
    , ("TRUE", bTrue)
    , ("FALSE", bFalse)
    , ("AND", bAnd)
    , ("OR", bOr)
    , ("NOT", bNot)
    , ("XOR", bXor)
    , ("PAIR", pair)
    , ("FST", first)
    , ("SND", second)
    , ("N0", n0)
    , ("N1", n1)
    , ("N2", n2)
    , ("SUCC", nSucc)
    , ("PRED", nPred)
    ,("ADD", nAdd)
    , ("SUB", nSub)
    , ("MULT", nMult)
    ]
