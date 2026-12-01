module Interpreter
  ( runProgram
  , RuntimeError(..)
  ) where

import AST
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

-- A variable environment stores each variable's current integer value.
type Env = Map Name Integer
-- A function environment maps function names to their definitions.
type Functions = Map Name Function
-- Expression evaluation returns a value and any output it produced.
type EvalResult = (Integer, [Integer])

-- Errors are reported instead of silently assigning a default value.
data RuntimeError
  = UnknownVariable Name
  | UnknownFunction Name
  | WrongArity Name Int Int
  | DivisionByZero
  | MissingReturn Name
  deriving (Eq, Show)

-- Find main, check its inputs, and execute it.
runProgram :: Program -> [Integer] -> Either RuntimeError (Integer, [Integer])
runProgram (Program functions) inputs =
  case Map.lookup "main" functionMap of
    Nothing -> Left (UnknownFunction "main")
    Just mainFunction ->
      let params = functionParams mainFunction
          arity = length params
      in if arity /= length inputs
           then Left (WrongArity "main" arity (length inputs))
           else
             case executeFunction functionMap mainFunction (Map.fromList (zip params inputs)) of
               Left err -> Left err
               Right (value, output) -> Right (value, output)
  where
    -- Build a name-based lookup table for all function definitions.
    functionMap = Map.fromList [(functionName f, f) | f <- functions]

-- Run one function with a fresh environment containing its parameters.
executeFunction :: Functions -> Function -> Env -> Either RuntimeError (Integer, [Integer])
executeFunction functions function initialEnv =
  case execBlock functions initialEnv (functionBody function) of
    Left err -> Left err
    Right (_, Nothing, _) -> Left (MissingReturn (functionName function))
    Right (_, Just value, output) -> Right (value, output)

-- Run statements in order, stopping as soon as one returns a value.
execBlock :: Functions -> Env -> [Stmt] -> Either RuntimeError (Env, Maybe Integer, [Integer])
execBlock _ env [] = Right (env, Nothing, [])
execBlock functions env (stmt:rest) = do
  (env', returned, output) <- execStmt functions env stmt
  case returned of
    Just value -> Right (env', Just value, output)
    Nothing -> do
      (env'', returned', restOutput) <- execBlock functions env' rest
      Right (env'', returned', output ++ restOutput)

-- Execute one statement and return its new state, return value, and output.
execStmt :: Functions -> Env -> Stmt -> Either RuntimeError (Env, Maybe Integer, [Integer])
execStmt _ env SSkip = Right (env, Nothing, [])
execStmt functions env (SVar name expr) = do
  (value, output) <- evalExpr env Map.empty functions expr
  Right (Map.insert name value env, Nothing, output)
execStmt functions env (SAssign name expr) =
  if Map.member name env
    then do
      (value, output) <- evalExpr env Map.empty functions expr
      Right (Map.insert name value env, Nothing, output)
    else Left (UnknownVariable name)
execStmt functions env (SSeq statements) = do
  (env', returned, output) <- execBlock functions env statements
  Right (env', returned, output)
execStmt functions env (SCall name args) = do
  (_, output) <- evalExpr env Map.empty functions (ECall name args)
  Right (env, Nothing, output)
execStmt functions env (SIf condition yes no) = do
  (value, conditionOutput) <- evalExpr env Map.empty functions condition
  -- Keep output from the condition before output from the selected branch.
  (env', returned, branchOutput) <-
    if value /= 0
      then execBlock functions env yes
      else execBlock functions env no
  Right (env', returned, conditionOutput ++ branchOutput)
execStmt functions env (SWhile condition body) =
  loop env
  where
    -- Recheck the condition after each loop body execution.
    loop current = do
      (value, conditionOutput) <- evalExpr current Map.empty functions condition
      if value /= 0
        then do
          (next, returned, output) <- execBlock functions current body
          case returned of
            Just result -> Right (next, Just result, conditionOutput ++ output)
            Nothing -> do
              (final, returned', restOutput) <- loop next
              Right (final, returned', conditionOutput ++ output ++ restOutput)
        else Right (current, Nothing, conditionOutput)
execStmt functions env (SPrint expr) = do
  (value, output) <- evalExpr env Map.empty functions expr
  Right (env, Nothing, output ++ [value])
execStmt functions env (SReturn expr) = do
  (value, output) <- evalExpr env Map.empty functions expr
  Right (env, Just value, output)

-- Evaluate an expression and keep any output from calls in its subexpressions.
evalExpr :: Env -> Map Name Integer -> Functions -> Expr -> Either RuntimeError EvalResult
evalExpr _ _ _ (ENumber n) = Right (n, [])
evalExpr env locals _ (EVar name) =
  case Map.lookup name locals of
    Just value -> Right (value, [])
    Nothing ->
      case Map.lookup name env of
        Just value -> Right (value, [])
        Nothing -> Left (UnknownVariable name)
evalExpr env locals functions (ECall name args) = do
  (argValues, argumentOutput) <- evalArgs env locals functions args
  case Map.lookup name functions of
    Nothing -> Left (UnknownFunction name)
    Just function ->
      let params = functionParams function
      in if length params /= length argValues
           then Left (WrongArity name (length params) (length argValues))
           else do
             -- Preserve output from arguments before output from the called function.
             (value, functionOutput) <-
               executeFunction functions function (Map.fromList (zip params argValues))
             Right (value, argumentOutput ++ functionOutput)
evalExpr env locals functions (ELet name valueExpr body) = do
  (value, valueOutput) <- evalExpr env locals functions valueExpr
  (result, bodyOutput) <- evalExpr env (Map.insert name value locals) functions body
  Right (result, valueOutput ++ bodyOutput)
evalExpr env locals functions (EUnaryMinus expr) = do
  (value, output) <- evalExpr env locals functions expr
  Right (negate value, output)
evalExpr env locals functions (EBin op left right) = do
  (l, leftOutput) <- evalExpr env locals functions left
  (r, rightOutput) <- evalExpr env locals functions right
  result <- applyOp op l r
  Right (result, leftOutput ++ rightOutput)

-- Evaluate call arguments from left to right and collect their output.
evalArgs
  :: Env
  -> Map Name Integer
  -> Functions
  -> [Expr]
  -> Either RuntimeError ([Integer], [Integer])
evalArgs _ _ _ [] = Right ([], [])
evalArgs env locals functions (expr:rest) = do
  (value, output) <- evalExpr env locals functions expr
  (values, restOutput) <- evalArgs env locals functions rest
  Right (value:values, output ++ restOutput)

-- Apply one arithmetic, comparison, or logical operator.
applyOp :: BinOp -> Integer -> Integer -> Either RuntimeError Integer
applyOp Add l r = Right (l + r)
applyOp Sub l r = Right (l - r)
applyOp Mul l r = Right (l * r)
applyOp Div _ 0 = Left DivisionByZero
applyOp Div l r = Right (l `div` r)
applyOp Mod _ 0 = Left DivisionByZero
applyOp Mod l r = Right (l `mod` r)
applyOp Equal l r = Right (boolToInt (l == r))
applyOp LessEqual l r = Right (boolToInt (l <= r))
applyOp Less l r = Right (boolToInt (l < r))
applyOp Greater l r = Right (boolToInt (l > r))
applyOp And l r = Right (boolToInt (l /= 0 && r /= 0))
applyOp Or l r = Right (boolToInt (l /= 0 || r /= 0))

-- Represent true as one and false as zero in the integer language.
boolToInt :: Bool -> Integer
boolToInt True = 1
boolToInt False = 0
