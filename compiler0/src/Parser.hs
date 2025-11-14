{-# LANGUAGE OverloadedStrings #-}

module Parser
  ( Expr(..)
  , Decl(..)
  , Program(..)
  , parseProgram
  , parseExpr
  ) where

import qualified Data.Text as T
import Lexer

data Expr
  = Var T.Text
  | Lam T.Text Expr
  | App Expr Expr
  | Let T.Text Expr Expr
  deriving (Show, Eq)

data Decl = Decl T.Text Expr
  deriving (Show, Eq)

newtype Program = Program [Decl]
  deriving (Show, Eq)

type ParseError = T.Text
type Parser a = [Token] -> Either ParseError (a, [Token])

parseProgram :: [Token] -> Either ParseError Program
parseProgram tokens = go tokens []
  where
    go :: [Token] -> [Decl] -> Either ParseError Program
    go [] decls = Right (Program $ reverse decls)
    go toks decls = do
      (decl, rest) <- parseDecl toks
      go rest (decl : decls)

parseDecl :: Parser Decl
parseDecl [] = Left "Unexpected end of input"
parseDecl (TokDef : TokIdent name : TokEquals : rest) = do
  (expr, rest') <- parseExpr rest
  Right (Decl name expr, rest')
parseDecl (tok : _) = Left $ "Unexpected token: " <> T.pack (show tok)

parseExpr :: Parser Expr
parseExpr tokens = do
  (first, rest) <- parseAtom tokens
  go first rest
  where
    go :: Expr -> [Token] -> Either ParseError (Expr, [Token])
    go acc toks =
      case parseAtom toks of
        Left _ -> Right (acc, toks) -- No more atoms, return the accumulator
        Right (next, rest') -> go (App acc next) rest'

parseAtom :: Parser Expr
parseAtom [] = Left "Unexpected end of input"
parseAtom (TokIdent name : rest) = Right (Var name, rest)
parseAtom (TokLambda : TokIdent name : TokDot : rest) = do
  (expr, rest') <- parseExpr rest
  Right (Lam name expr, rest')
parseAtom (TokLParen : rest) = do
  (expr, rest') <- parseExpr rest
  case rest' of 
    TokRParen : rest'' -> Right (expr, rest'')
    _ -> Left "Expected closing parenthesis"
parseAtom (TokLet : TokIdent name : TokEquals : rest) = do
  (expr, rest') <- parseExpr rest
  case rest' of
    TokIn : rest'' -> do
      (body, rest''') <- parseExpr rest''
      Right (Let name expr body, rest''')
    _ -> Left "Expected 'in' after let expression"
parseAtom (tok : _) = Left $ "Unexpected token: " <> T.pack (show tok)

