module Main where

import Interpreter
import Parser
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- Read command-line arguments and start the requested source file.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> runFile file []
    (file:inputStrings) -> runFile file (map read inputStrings)
    [] -> usage

-- Show the expected command when no source file was supplied.
usage :: IO ()
usage = do
  putStrLn "Usage: funcimp FILE [natural-number-input...]"
  exitFailure

-- Read, parse, and run a source file with its numeric inputs.
runFile :: FilePath -> [Integer] -> IO ()
runFile file inputs = do
  source <- readFile file
  case parseProgram source of
    Left err -> do
      putStrLn ("Parse error: " ++ err)
      exitFailure
    Right program ->
      case runProgram program inputs of
        Left err -> do
          putStrLn ("Runtime error: " ++ show err)
          exitFailure
        Right (result, output) -> do
          -- Print program output first, followed by main's returned value.
          mapM_ print output
          print result
