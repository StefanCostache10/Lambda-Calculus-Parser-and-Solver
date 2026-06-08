module DeBruijn where

import Lambda (Lambda(..))
import Data.Char (isUpper)

type Context = [String]

data DeBruijn = DBVar Int
              | DBFree String
              | DBApp DeBruijn DeBruijn
              | DBAbs String DeBruijn

instance Show DeBruijn where
    show (DBVar n) = show n
    show (DBFree x) = x
    show (DBApp e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    show (DBAbs _ e) = "λ " ++ show e

instance Eq DeBruijn where
    (DBVar n) == (DBVar m) = n == m
    (DBFree _) == (DBFree _) = True
    (DBApp e1 e2) == (DBApp f1 f2) = e1 == f1 && e2 == f2
    (DBAbs _ e) == (DBAbs _ f) = e == f
    _ == _ = False

-- 4.1.
toDB :: Context -> Lambda -> DeBruijn
toDB ctx (Var x) = case lookupIndex x ctx of
    Just i -> DBVar i
    Nothing -> DBFree x
  where
    lookupIndex _ [] = Nothing
    lookupIndex v (y:ys) | v == y = Just 0
                         | otherwise = (+1) <$> lookupIndex v ys
toDB ctx (App e1 e2) = DBApp (toDB ctx e1) (toDB ctx e2)
toDB ctx (Abs x e) = DBAbs x (toDB (x:ctx) e)
toDB ctx (Macro x) = DBFree x

-- 4.2.
fromDB :: Context -> DeBruijn -> Lambda
fromDB ctx (DBVar i) = Var (ctx !! i)
fromDB ctx (DBFree x) | isUpper (head x) = Macro x
                      | otherwise = Var x
fromDB ctx (DBApp e1 e2) = App (fromDB ctx e1) (fromDB ctx e2)
fromDB ctx (DBAbs x e) =
    let x' = newVar (ctx ++ varsDB e)
    in Abs x' (fromDB (x':ctx) e)
  where
    varsDB (DBVar i) = if i < length ctx then [ctx !! i] else []
    varsDB (DBFree x) = [x]
    varsDB (DBApp e1 e2) = varsDB e1 ++ varsDB e2
    varsDB (DBAbs x e) = varsDB e
    newVar vs = head [v | n <- [1..], v <- sequence (replicate n ['a'..'z']), not (v `elem` vs)]

-- 4.3.
isNormalForm :: DeBruijn -> Bool
isNormalForm (DBVar _) = True
isNormalForm (DBFree _) = True
isNormalForm (DBApp (DBAbs _ _) _) = False
isNormalForm (DBApp e1 e2) = isNormalForm e1 && isNormalForm e2
isNormalForm (DBAbs _ e) = isNormalForm e

-- 4.4.
shift :: Int -> Int -> DeBruijn -> DeBruijn
shift d c (DBVar i) | i < c = DBVar i
                    | otherwise = DBVar (i + d)
shift d c (DBFree x) = DBFree x
shift d c (DBApp e1 e2) = DBApp (shift d c e1) (shift d c e2)
shift d c (DBAbs x e) = DBAbs x (shift d (c + 1) e)

subst :: Int -> DeBruijn -> DeBruijn -> DeBruijn
subst j s (DBVar i) | i == j = s
                    | otherwise = DBVar i
subst j s (DBFree x) = DBFree x
subst j s (DBApp e1 e2) = DBApp (subst j s e1) (subst j s e2)
subst j s (DBAbs x e) = DBAbs x (subst (j + 1) (shift 1 0 s) e)

reduce :: DeBruijn -> DeBruijn -> DeBruijn
reduce s e = shift (-1) 0 (subst 0 (shift 1 0 s) e)

-- 4.5.
normalStep :: DeBruijn -> DeBruijn
normalStep (DBVar i) = DBVar i
normalStep (DBFree x) = DBFree x
normalStep (DBApp (DBAbs _ e1) e2) = reduce e2 e1
normalStep (DBApp e1 e2)
    | not (isNormalForm e1) = DBApp (normalStep e1) e2
    | not (isNormalForm e2) = DBApp e1 (normalStep e2)
    | otherwise = DBApp e1 e2
normalStep (DBAbs x e) = DBAbs x (normalStep e)

-- 4.6.
applicativeStep :: DeBruijn -> DeBruijn
applicativeStep (DBVar i) = DBVar i
applicativeStep (DBFree x) = DBFree x
applicativeStep (DBAbs x e) = DBAbs x (applicativeStep e)
applicativeStep (DBApp e1 e2)
    | not (isNormalForm e1) = DBApp (applicativeStep e1) e2
    | not (isNormalForm e2) = DBApp e1 (applicativeStep e2)
    | otherwise = case e1 of
        DBAbs _ e -> reduce e2 e
        _ -> DBApp e1 e2

-- 4.7.
simplify :: (DeBruijn -> DeBruijn) -> DeBruijn -> [DeBruijn]
simplify step e
    | isNormalForm e = [e]
    | otherwise = e : simplify step (step e)

normal :: DeBruijn -> [DeBruijn]
normal = simplify normalStep

applicative :: DeBruijn -> [DeBruijn]
applicative = simplify applicativeStep
