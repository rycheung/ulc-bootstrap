{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Directory (doesFileExist)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Control.Monad (foldM)

import Evaluator
import SExprParser
import ScottEncoding

data Command
  = Compile FilePath (Maybe FilePath)
  | Exec FilePath [String]
  | Run FilePath [String]
  deriving (Show, Eq)

parseCommand :: [String] -> Either String Command
parseCommand [] = Left "No command provided"
parseCommand ("compile" : rest) = parseCompileArgs rest
parseCommand ("exec" : rest) = parseExecArgs rest
parseCommand ("run" : rest) = parseRunArgs rest
parseCommand (cmd : _) = Left $ "Unknown command: " ++ cmd

parseCompileArgs :: [String] -> Either String Command
parseCompileArgs [] = Left "Missing input file for compile command"
parseCompileArgs [inputFile] = Right $ Compile inputFile Nothing
parseCompileArgs [inputFile, "-o", outputFile] = Right $ Compile inputFile (Just outputFile)
parseCompileArgs _ = Left "Invalid arguments for compile command"

parseExecArgs :: [String] -> Either String Command
parseExecArgs [] = Left "Missing program file for exec command"
parseExecArgs (programFile : rest) = 
  let args = parseDoubleHyphen rest
  in Right $ Exec programFile args

parseRunArgs :: [String] -> Either String Command
parseRunArgs [] = Left "Missing input file for run command"
parseRunArgs (inputFile : rest) = 
  let args = parseDoubleHyphen rest
  in Right $ Run inputFile args

parseDoubleHyphen :: [String] -> [String]
parseDoubleHyphen args =
  case dropWhile (/= "--") args of
    [] -> []
    (_ : rest) -> rest

main :: IO ()
main = do
  args <- getArgs
  case parseCommand args of
    Left err -> do
      hPutStrLn stderr $ "Error: " ++ err
      hPutStrLn stderr ""
      hPutStrLn stderr "Usage:"
      hPutStrLn stderr "  ulc compile <input.ulc> [-o <output.sexpr>]"
      hPutStrLn stderr "  ulc exec <program.sexpr> [-- <param1> <param2> ...]"
      hPutStrLn stderr "  ulc run <input.ulc> [-- <param1> <param2> ...]"
    Right cmd -> dispatchCommand cmd

dispatchCommand :: Command -> IO ()
dispatchCommand (Compile inFile outFile) = handleCompile inFile outFile
dispatchCommand (Exec progFile args) = handleExec progFile args
dispatchCommand (Run inFile args) = handleRun inFile args

stdlibFiles :: [FilePath]
stdlibFiles = 
  [ "stdlib/bool.sexpr"
  , "stdlib/char.sexpr"
  , "stdlib/combinator.sexpr"
  , "stdlib/list.sexpr"
  , "stdlib/maybe.sexpr"
  , "stdlib/nat.sexpr"
  , "stdlib/pair.sexpr"
  ]

loadStdlib :: IO Env
loadStdlib = foldM loadLib emptyEnv stdlibFiles
  where
    loadLib :: Env -> FilePath -> IO Env
    loadLib env filePath = do
      exists <- doesFileExist filePath
      if not exists
      then return env
      else do
        sexpr <- TIO.readFile filePath
        case parseSExpr sexpr of
          Left err -> do
            hPutStrLn stderr $ "Failed to compile stdlib: " ++ T.unpack err
            exitFailure
          Right libEnv -> return $ unionEnv env libEnv

executeProgram :: T.Text -> [String] -> IO String
executeProgram sexpr args = do
  case parseSExpr sexpr of
    Left err -> do
      hPutStrLn stderr $ "Failed to parse program: " ++ T.unpack err
      exitFailure
    Right programEnv -> do
      stdlibEnv <- loadStdlib
      let env = unionEnv programEnv stdlibEnv
      case lookupEnv "main" env of
        Nothing -> do
          hPutStrLn stderr "main function not found in program"
          exitFailure
        Just mainFunc -> do
          let argsScott = listToScott $ map stringToScott args
              result = eval env (App mainFunc argsScott)
          case scottToString result of
            Just output -> return output
            Nothing -> do
              hPutStrLn stderr "Program returned non-string result"
              exitFailure

compileSource :: String -> IO String
compileSource source = do
  compilerSExpr <- TIO.readFile "runtime/compiler.sexpr"
  executeProgram compilerSExpr [source]

handleCompile :: FilePath -> Maybe FilePath -> IO ()
handleCompile inputFile maybeOutputFile = do
  source <- TIO.readFile inputFile
  sexpr <- compileSource $ T.unpack source
  case maybeOutputFile of
    Just outputFile -> TIO.writeFile outputFile (T.pack sexpr)
    Nothing -> putStrLn sexpr

handleExec :: FilePath -> [String] -> IO ()
handleExec programFile programArgs = do
  sexpr <- TIO.readFile programFile
  output <- executeProgram sexpr programArgs
  putStrLn output

handleRun :: FilePath -> [String] -> IO ()
handleRun inputFile programArgs = do
  source <- TIO.readFile inputFile
  sexpr <- compileSource $ T.unpack source
  output <- executeProgram (T.pack sexpr) programArgs
  putStrLn output
