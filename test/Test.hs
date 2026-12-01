module Main where

import Interpreter (runProgram)
import Parser (parseProgram)
import System.Exit (exitFailure)

-- Load an example file and check its result and printed output.
check :: String -> [Integer] -> Integer -> [Integer] -> IO ()
check file inputs expected expectedOutput = do
  source <- readFile file
  checkSource file source inputs expected expectedOutput

-- Parse and run source text, then compare both observable results.
checkSource :: String -> String -> [Integer] -> Integer -> [Integer] -> IO ()
checkSource label source inputs expected expectedOutput = do
  case parseProgram source of
    Left err -> failCheck ("parse error in " ++ label ++ ": " ++ err)
    Right program ->
      case runProgram program inputs of
        Left err -> failCheck ("runtime error in " ++ label ++ ": " ++ show err)
        Right (actual, actualOutput)
          | actual /= expected ->
              failCheck (label ++ ": expected result " ++ show expected ++ ", got " ++ show actual)
          | actualOutput /= expectedOutput ->
              failCheck (label ++ ": expected output " ++ show expectedOutput ++ ", got " ++ show actualOutput)
          | otherwise -> putStrLn ("PASS " ++ label)

-- Report a failed check and stop the test run.
failCheck :: String -> IO ()
failCheck message = do
  putStrLn ("FAIL " ++ message)
  exitFailure

-- Run the example programs and regression test for nested function calls.
main :: IO ()
main = do
  check "examples/add.fimp" [7, 5] 12 []
  check "examples/half.fimp" [9] 4 []
  check "examples/factorial.fimp" [5] 120 []
  check "examples/fibonacci.fimp" [10] 55 []
  check "examples/local_and_print.fimp" [4] 121 [121]
  checkSource "function-call output and expression contexts"
    (unlines
      [ "fun echo(x) {"
      , "  print(x);"
      , "  return x;"
      , "}"
      , "fun main() {"
      , "  var value := echo(3);"
      , "  value := echo(value + 1);"
      , "  print(echo(value + 1));"
      , "  return value;"
      , "}"
      ])
    [] 4 [3, 4, 5, 5]
