module Lambda where

import Data.List (nub, (\\))
import Control.Monad (replicateM)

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
vars (App e1 e2) = nub $ vars e1 ++ vars e2
vars (Abs x e) = nub $ x : vars e
vars (Macro x) = [x]

-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (App e1 e2) = nub $ freeVars e1 ++ freeVars e2
freeVars (Abs x e) = freeVars e \\ [x]
freeVars (Macro x) = []

-- 1.3.
newVar :: [String] -> String
newVar vs = head [v | n <- [1..], v <- replicateM n ['a'..'z'], not (v `elem` vs)]

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var _) = True
isNormalForm (App (Abs _ _) _) = False
isNormalForm (App e1 e2) = isNormalForm e1 && isNormalForm e2
isNormalForm (Abs _ e) = isNormalForm e
isNormalForm (Macro _) = True

-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x (Var y) e
    | x == y = e
    | otherwise = Var y
reduce x (App e1 e2) e = App (reduce x e1 e) (reduce x e2 e)
reduce x (Abs y e1) e
    | x == y = Abs y e1
    | y `elem` freeVars e =
        let y' = newVar (freeVars e1 ++ freeVars e ++ [x])
        in Abs y' (reduce x (reduce y e1 (Var y'))e)
    | otherwise = Abs y (reduce x e1 e)
reduce _ (Macro m) _ = Macro m

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (Var x) = Var x
normalStep (App (Abs x e1) e2) = reduce x e1 e2
normalStep (App e1 e2)
    | not (isNormalForm e1) = App (normalStep e1) e2
    | not (isNormalForm e2) = App e1 (normalStep e2)
    | otherwise = App e1 e2
normalStep (Abs x e) = Abs x (normalStep e)
normalStep (Macro x) = Macro x

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (Var x) = Var x
applicativeStep (Abs x e) = Abs x (applicativeStep e)
applicativeStep (App e1 e2)
    | not (isNormalForm e1) = App (applicativeStep e1) e2
    | not (isNormalForm e2) = App e1 (applicativeStep e2)
    | otherwise = case e1 of
        Abs x e -> reduce x e e2
        _ -> App e1 e2
applicativeStep (Macro x) = Macro x

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify step e
    | isNormalForm e = [e]
    | otherwise = e : simplify step (step e)

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
