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
vars (App e1 e2) = vars e1 ++ vars e2
vars (Abs x e) = nub (x : vars e)

-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (App e1 e2) = nub (freeVars e1 ++ freeVars e2)
freeVars (Abs x e)
    | x `elem` freeVars e = []
    | otherwise = freeVars e

-- 1.3.
newVar :: [String] -> String
newVar list = existingVar list "a"

existingVar :: [String] -> String -> String
existingVar list letter
    | letter `elem` list = existingVar list (newLetter letter)
    | otherwise = letter

newLetter :: String -> String
newLetter [] = "a"
newLetter (x:xs)
    | x == 'z' = 'a' : newLetter xs
    | otherwise = succ x : xs

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var _) = True
isNormalForm (App (Abs _ _) _) = False
isNormalForm (App e1 e2) = isNormalForm e1 && isNormalForm e2
isNormalForm (Abs _ e) = isNormalForm e

-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x e1 e2 = replacing (nameCollision e1)
  where
    renaming :: String -> String -> Lambda -> Lambda
    renaming e1 e2 (Var y)
      | y == e1 = Var e2
      | otherwise = Var y
    renaming e1 e2 (App e1' e2') = App (renaming e1 e2 e1') (renaming e1 e2 e2')
    renaming prev new (Abs y e)
      | y == prev = Abs new (renaming prev new e)
      | otherwise = Abs y (renaming prev new e)

    freeLetters = freeVars e2

    nameCollision :: Lambda -> Lambda
    nameCollision (Var e) = Var e
    nameCollision (App a b) = App (nameCollision a) (nameCollision b)
    nameCollision (Abs y e)
      | y `elem` freeLetters = Abs letterNotColliding (nameCollision (renaming y letterNotColliding e))
      | otherwise = Abs y (nameCollision e)
      where
        letterNotColliding = newVar (y : freeLetters ++ vars e1 ++ vars e2)

    replacing :: Lambda -> Lambda
    replacing (Var y)
      | y == x = e2
      | otherwise = Var y
    replacing (App a b) = App (replacing a) (replacing b)
    replacing (Abs y e)
      | y == x = Abs y e
      | otherwise = Abs y (replacing e)

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (Var x) = Var x
normalStep (App (Abs x e1) e2) = reduce x e1 e2
normalStep (App e1 e2) = App (normalStep e1) e2
normalStep (Abs x e) = Abs x (normalStep e)

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (Var x) = Var x
applicativeStep (App (Abs x e1) e2)
    | isNormalForm e2 = reduce x e1 e2
    | otherwise = App (Abs x e1) (applicativeStep e2)
applicativeStep (App e1 e2)
    | isRedex e1 = App (applicativeStep e1) e2
    | otherwise = App e1 (applicativeStep e2)
applicativeStep (Abs x e) = Abs x (applicativeStep e)

isRedex :: Lambda -> Bool
isRedex (App (Abs _ _) _) = True
isRedex _ = False

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify whichStep e
  | isNormalForm e = [e]
  | otherwise = e : simplify whichStep (whichStep e)

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
