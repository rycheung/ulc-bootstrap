{-# LANGUAGE OverloadedStrings #-}

module ScottEncoding
  ( stringToScott
  , scottToString
  , listToScott
  ) where

import Data.Char (ord, chr)
import Evaluator

-- Helper to check if an expression represents true (ignoring whether it's Lam or Closure)
isTrue :: Expr -> Bool
isTrue (Lam "t" (Lam "f" (Var "t"))) = True
isTrue (Closure "t" (Lam "f" (Var "t")) _) = True
isTrue (Closure "t" (Closure "f" (Var "t") _) _) = True
isTrue _ = False

-- Helper to check if an expression represents false
isFalse :: Expr -> Bool
isFalse (Lam "t" (Lam "f" (Var "f"))) = True
isFalse (Closure "t" (Lam "f" (Var "f")) _) = True
isFalse (Closure "t" (Closure "f" (Var "f") _) _) = True
isFalse _ = False

trueScott :: Expr
trueScott = Lam "t" (Lam "f" (Var "t"))

falseScott :: Expr
falseScott = Lam "t" (Lam "f" (Var "f"))

zeroScott :: Expr
zeroScott = Lam "s" (Lam "z" (Var "z"))

succScott :: Expr -> Expr
succScott n =
  Lam "s" (
    Lam "z" (
      App (Var "s") n))

natToScott :: Int -> Expr
natToScott 0 = zeroScott
natToScott n = succScott (natToScott (n - 1))

scottToNat :: Expr -> Maybe Int
scottToNat expr = go expr 0
  where
    go :: Expr -> Int -> Maybe Int
    go e acc =
      let isZeroResult = eval emptyEnv (App (App e (Lam "p" falseScott)) trueScott)
      in if isTrue isZeroResult
         then Just acc
         else if isFalse isZeroResult
         then let p = eval emptyEnv (App (App e (Lam "p" (Var "p"))) zeroScott)
              in go p (acc + 1)
         else Nothing -- ill-typed application, stuck

nilScott :: Expr
nilScott = Lam "c" (Lam "n" (Var "n"))

consScott :: Expr -> Expr -> Expr
consScott h t = Lam "c" (Lam "n" (App (App (Var "c") h) t))

listToScott :: [Expr] -> Expr
listToScott = foldr consScott nilScott

scottToList :: Expr -> Maybe [Expr]
scottToList expr = go expr []
  where
    go :: Expr -> [Expr] -> Maybe [Expr]
    go e acc =
      let isNilResult = eval emptyEnv (App (App e (Lam "h" (Lam "t" falseScott))) trueScott)
      in if isTrue isNilResult
         then Just $ reverse acc
         else if isFalse isNilResult
         then let h = eval emptyEnv (App (App e (Lam "h" (Lam "t" (Var "h")))) nilScott)
                  t = eval emptyEnv (App (App e (Lam "c" (Lam "t" (Var "t")))) nilScott)
              in go t (h : acc)
         else Nothing

stringToScott :: String -> Expr
stringToScott str = listToScott $ map (natToScott . ord) str

scottToString :: Expr -> Maybe String
scottToString expr = do
  charList <- scottToList expr
  chars <- mapM scottToNat charList
  return $ map chr chars