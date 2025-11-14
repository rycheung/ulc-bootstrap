{-# LANGUAGE OverloadedStrings #-}

module Lexer 
( Token(..)
, tokenize
) where

import qualified Data.Text as T
import Data.Char (isSpace, isAlphaNum)

data Token 
  = TokLambda        -- \
  | TokDot           -- .
  | TokLParen        -- (
  | TokRParen        -- )
  | TokLet           -- let
  | TokEquals        -- =
  | TokIn            -- in
  | TokDef           -- def
  | TokIdent T.Text  -- Identifier
  deriving (Show, Eq)

type LexError = T.Text

tokenize :: T.Text -> Either LexError [Token]
tokenize input = go (T.strip input) []
  where
    go :: T.Text -> [Token] -> Either LexError [Token]
    go text acc
      | T.null text = Right (reverse acc)
      | T.isPrefixOf "#" text =
          let rest = T.dropWhile (/= '\n') text
          in go (T.drop 1 rest) acc
      | isSpace (T.head text) = go (T.dropWhile isSpace text) acc
      | T.isPrefixOf "\\" text = go (T.tail text) (TokLambda : acc)
      | T.isPrefixOf "." text = go (T.tail text) (TokDot : acc)
      | T.isPrefixOf "(" text = go (T.tail text) (TokLParen : acc)
      | T.isPrefixOf ")" text = go (T.tail text) (TokRParen : acc)
      | T.isPrefixOf "=" text = go (T.tail text) (TokEquals : acc)
      | otherwise =
          let (word, rest) = T.span isIdentChar text
          in if T.null word
             then Left $ "Unexpected character: " <> T.take 1 text
             else
               case word of
                  "let" -> go rest (TokLet : acc)
                  "in"  -> go rest (TokIn : acc)
                  "def" -> go rest (TokDef : acc)
                  _     -> go rest (TokIdent word : acc)
    isIdentChar :: Char -> Bool
    isIdentChar c = isAlphaNum c || c == '_'