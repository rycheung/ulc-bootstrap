module Evaluator
  ( Expr(..)
  , Env
  , emptyEnv
  , extendEnv
  , unionEnv
  , lookupEnv
  , eval
  ) where

import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

data Expr
  = Var T.Text
  | Lam T.Text Expr
  | App Expr Expr
  | Closure T.Text Expr Env  -- Closure: parameter, body, captured environment
  deriving (Show, Eq)

-- Environment: mapping from variable names to their values
type Env = Map T.Text Expr

emptyEnv :: Env
emptyEnv = Map.empty

extendEnv :: T.Text -> Expr -> Env -> Env
extendEnv = Map.insert

unionEnv :: Env -> Env -> Env
unionEnv = Map.union

lookupEnv :: T.Text -> Env -> Maybe Expr
lookupEnv = Map.lookup 

eval :: Env -> Expr -> Expr
eval env expr = case expr of 
  Var x -> case Map.lookup x env of
    Just e -> eval env e
    Nothing -> Var x -- free variable, stuck
  Lam param body -> Closure param body env  -- Create closure with current environment
  Closure {} -> expr  -- Closures are values
  App f x ->
    let f' = eval env f
        x' = eval env x
    in case f' of
      Closure param body closureEnv -> eval (extendEnv param x' closureEnv) body
      _ -> App f' x' -- ill-typed application, stuck
  