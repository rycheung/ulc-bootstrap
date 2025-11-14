{-# LANGUAGE OverloadedStrings #-}

module SExprParser
  ( parseSExpr
  ) where

import qualified Data.Text as T
import Data.Char (isSpace)
import Evaluator

data Token
  = TLParen
  | TRParen
  | TSymbol T.Text
  | TString T.Text
  deriving (Show, Eq)

data Decl = Decl T.Text Expr
  deriving (Show, Eq)

lexer :: T.Text -> Either T.Text [Token]
lexer s = go (T.strip s) []
  where
    go :: T.Text -> [Token] -> Either T.Text [Token]
    go txt acc
      | T.null txt = Right $ reverse acc
      | T.head txt == '(' = go (T.tail txt) (TLParen : acc)
      | T.head txt == ')' = go (T.tail txt) (TRParen : acc)
      | T.head txt == '"' = parseString (T.tail txt) acc
      | isSpace (T.head txt) = go (T.dropWhile isSpace txt) acc
      | otherwise = parseSymbol txt acc

    parseString :: T.Text -> [Token] -> Either T.Text [Token]
    parseString txt = parseStringChars txt ""
      where
        parseStringChars :: T.Text -> T.Text -> [Token] -> Either T.Text [Token]
        parseStringChars input strAcc tokAcc
          | T.null input = Left "Unclosed string"
          | T.head input == '"' = go (T.tail input) (TString strAcc : tokAcc)
          | T.head input == '\\' = 
              if T.length input < 2
              then Left "Invalid escape sequence at end of string"
              else parseStringChars (T.drop 2 input) (T.snoc strAcc (T.index input 1)) tokAcc
          | otherwise = 
              parseStringChars (T.tail input) (T.snoc strAcc (T.head input)) tokAcc

    parseSymbol :: T.Text -> [Token] -> Either T.Text [Token]
    parseSymbol txt acc =
      let (sym, rest) = T.span (\c -> not (isSpace c || c == '(' || c == ')')) txt
      in go rest (TSymbol sym : acc)

parseSExpr :: T.Text -> Either T.Text Env
parseSExpr input = do
  tokens <- lexer input
  decls <- parseDecls tokens
  return $ buildEnv decls
  where
    buildEnv :: [Decl] -> Env
    buildEnv = foldr (\(Decl name expr) env -> extendEnv name expr env) emptyEnv

parseDecls :: [Token] -> Either T.Text [Decl]
parseDecls [] = Right []
parseDecls tokens = do
  (decl, rest) <- parseDecl tokens
  decls <- parseDecls rest
  return (decl : decls)

parseDecl :: [Token] -> Either T.Text (Decl, [Token])
parseDecl (TLParen : TSymbol "def" : TString name : rest) = do
  (expr, rest') <- parseExpr rest
  case rest' of
    (TRParen : rest'') -> Right (Decl name expr, rest'')
    _ -> Left "Expected closing parenthesis after def"
parseDecl tokens = Left $ "Expected def declaration, got: " <> T.pack (show $ head tokens)

parseExpr :: [Token] -> Either T.Text (Expr, [Token])
parseExpr (TLParen : TSymbol "lam" : TString param : rest) = do
  (body, rest') <- parseExpr rest
  case rest' of
    (TRParen : rest'') -> Right (Lam param body, rest'')
    _ -> Left "Expected closing parenthesis after lam"
parseExpr (TLParen : TSymbol "app" : rest) = do
  (func, rest') <- parseExpr rest
  (arg, rest'') <- parseExpr rest'
  case rest'' of
    (TRParen : rest''') -> Right (App func arg, rest''')
    _ -> Left "Expected closing parenthesis after app"
parseExpr (TLParen : TSymbol "var" : TString name : TRParen : rest) =
  Right (Var name, rest)
parseExpr tokens = Left $ "Unexpected token in expression: " <> T.pack (show tokens)
