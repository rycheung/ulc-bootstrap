{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import Lexer
import Parser
import Compiler

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inputFile] -> compileAndOutput inputFile TIO.putStrLn
    [inputFile, "-o", outputFile] -> compileAndOutput inputFile (TIO.writeFile outputFile)
    _ -> do
      hPutStrLn stderr "Usage: compiler0 <input.ulc> [-o <output.sexpr>]"
      exitFailure

compileAndOutput :: FilePath -> (T.Text -> IO ()) -> IO ()
compileAndOutput inputFile outputAction = do
  source <- TIO.readFile inputFile
  case compileSource source of
    Left err -> do
      hPutStrLn stderr $ "Compilation error: " ++ T.unpack err
      exitFailure
    Right sexpr -> outputAction sexpr

type CompileError = T.Text
compileSource :: T.Text -> Either CompileError T.Text
compileSource source = do
  tokens <- tokenize source
  ast <- parseProgram tokens
  let desugared = desugarProgram ast
  return $ programToSExpr desugared
