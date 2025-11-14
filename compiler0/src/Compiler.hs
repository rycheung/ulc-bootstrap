{-# LANGUAGE OverloadedStrings #-}

module Compiler
  ( desugarProgram
  , programToSExpr
  ) where

import qualified Data.Text as T
import Parser

desugarProgram :: Program -> Program
desugarProgram (Program decls) = Program $ map desugarDecl decls

desugarDecl :: Decl -> Decl
desugarDecl (Decl name expr) = Decl name (desugarExpr expr)

desugarExpr :: Expr -> Expr
desugarExpr (Var name) = Var name
desugarExpr (Lam param body) = Lam param (desugarExpr body)
desugarExpr (App expr1 expr2) = App (desugarExpr expr1) (desugarExpr expr2)
desugarExpr (Let name expr1 expr2) =
  App (Lam name (desugarExpr expr2)) (desugarExpr expr1)

programToSExpr :: Program -> T.Text
programToSExpr (Program decls) = T.unlines $ map declToSExpr decls

declToSExpr :: Decl -> T.Text
declToSExpr (Decl name expr) = 
  let ind = T.replicate 2 " "
  in "(def \"" <> escapeString name <> "\"\n" <>
     ind <> exprToSExpr (desugarExpr expr) <> ")\n"

exprToSExpr :: Expr -> T.Text
exprToSExpr = go 2 -- Start with 2 spaces because the first line is the declaration
  where
    go :: Int -> Expr -> T.Text
    go _ (Var name) = "(var \"" <> escapeString name <> "\")"
    go indent (Lam param body) =
      let ind = T.replicate (indent + 2) " "
      in "(lam \"" <> escapeString param <> "\"\n" <>
         ind <> go (indent + 2) body <> ")"
    go indent (App expr1 expr2) =
      let ind = T.replicate (indent + 2) " "
      in "(app\n" <>
         ind <> go (indent + 2) expr1 <> "\n" <>
         ind <> go (indent + 2) expr2 <> ")"
    go _ _ = error "Unexpected expression"
    
escapeString :: T.Text -> T.Text
escapeString = T.concatMap escape
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c = T.singleton c