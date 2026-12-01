module Parser (parseProgram) where

import AST
import Lexer

-- Lex the source, parse its functions, and reject any leftover tokens.
parseProgram :: String -> Either String Program
parseProgram source = do
  tokens <- lexSource source
  case parseFunctions tokens of
    Right (p, [TEof]) -> Right p
    Right (p, []) -> Right p
    Right (_, token:_) -> Left ("unexpected token " ++ show token)
    Left message -> Left message

-- Parse every function definition in the token stream.
parseFunctions :: [Token] -> Either String (Program, [Token])
parseFunctions [] = Left "unexpected end of file"
parseFunctions tokens =
  case tokens of
    (TEof:rest) -> Right (Program [], rest)
    (TFun:_) -> do
      (functions, rest) <- go tokens
      pure (Program functions, rest)
    _ -> Left ("expected 'fun' at " ++ show (take 1 tokens))
  where
    -- Read one function and continue until the end of the file.
    go ts = case ts of
      [] -> Right ([], [])
      (TEof:rest) -> Right ([], rest)
      (TFun:rest) -> do
        (name, rest1) <- requireName rest
        rest2 <- require TLParen rest1
        (params, rest3) <- parseParams rest2
        rest4 <- require TLBrace rest3
        (body, rest5) <- parseStatements rest4
        rest6 <- require TRBrace rest5
        (others, rest7) <- go rest6
        Right (Function name params body : others, rest7)
      _ -> Left ("expected 'fun' at " ++ show (take 1 ts))

-- Read a name where the grammar requires one.
requireName :: [Token] -> Either String (Name, [Token])
requireName (TName n:rest) = Right (n, rest)
requireName tokens = Left ("expected name at " ++ show (take 1 tokens))

-- Check for a required token and return the remaining input.
require :: Token -> [Token] -> Either String [Token]
require expected (token:rest)
  | token == expected = Right rest
require expected tokens = Left ("expected " ++ show expected ++ " at " ++ show (take 1 tokens))

-- Parse a comma-separated list of parameter names.
parseParams :: [Token] -> Either String ([Name], [Token])
parseParams (TRParen:rest) = Right ([], rest)
parseParams tokens = do
  (name, rest1) <- requireName tokens
  case rest1 of
    (TComma:rest2) -> do
      (names, rest3) <- parseParams rest2
      Right (name:names, rest3)
    (TRParen:rest2) -> Right ([name], rest2)
    _ -> Left ("expected ',' or ')' in parameter list")

-- Parse statements up to the closing brace of the current block.
parseStatements :: [Token] -> Either String ([Stmt], [Token])
parseStatements tokens@(TRBrace:_) = Right ([], tokens)
parseStatements [] = Left "unexpected end of file in function body"
parseStatements (TEof:_) = Left "unexpected end of file in function body"
parseStatements tokens = do
  (statement, rest) <- parseStatement tokens
  (others, rest') <- parseStatements rest
  Right (statement:others, rest')

-- Parse one statement form and leave its following tokens untouched.
parseStatement :: [Token] -> Either String (Stmt, [Token])
parseStatement [] = Left "unexpected end of file"
parseStatement (TSemi:rest) = Right (SSkip, rest)
parseStatement (TVar:rest) = do
  (name, rest1) <- requireName rest
  rest2 <- require TColonEq rest1
  (expr, rest3) <- parseExpr rest2
  rest4 <- optionalSemi rest3
  Right (SVar name expr, rest4)
parseStatement (TName name:rest)
  | rest /= [] =
      case rest of
        (TColonEq:r1) -> do
          (expr, r2) <- parseExpr r1
          r3 <- optionalSemi r2
          Right (SAssign name expr, r3)
        _ -> parseCallStatement name rest
  | otherwise = Left "unexpected name"
parseStatement (TIf:rest) = do
  (condition, rest1) <- parseExpr rest
  rest2 <- require TThen rest1
  rest3 <- require TLBrace rest2
  (yes, rest4) <- parseStatements rest3
  rest5 <- require TRBrace rest4
  if take 1 rest5 == [TElse]
    then do
      rest6 <- require TElse rest5
      rest7 <- require TLBrace rest6
      (no, rest8) <- parseStatements rest7
      rest9 <- require TRBrace rest8
      rest10 <- optionalSemi rest9
      Right (SIf condition yes no, rest10)
    else Right (SIf condition yes [], rest5)
parseStatement (TWhile:rest) = do
  (condition, rest1) <- parseExpr rest
  rest2 <- require TDo rest1
  rest3 <- require TLBrace rest2
  (body, rest4) <- parseStatements rest3
  rest5 <- require TRBrace rest4
  rest6 <- optionalSemi rest5
  Right (SWhile condition body, rest6)
parseStatement (TPrint:rest) = do
  rest1 <- require TLParen rest
  (expr, rest2) <- parseExpr rest1
  rest3 <- require TRParen rest2
  rest4 <- optionalSemi rest3
  Right (SPrint expr, rest4)
parseStatement (TReturn:rest) = do
  (expr, rest1) <- parseExpr rest
  rest2 <- optionalSemi rest1
  Right (SReturn expr, rest2)
parseStatement (TLBrace:rest) = do
  (body, rest1) <- parseStatements rest
  rest2 <- require TRBrace rest1
  rest3 <- optionalSemi rest2
  Right (SSeq body, rest3)
parseStatement tokens = Left ("expected statement at " ++ show (take 1 tokens))

-- Parse a function call used as a statement.
parseCallStatement :: Name -> [Token] -> Either String (Stmt, [Token])
parseCallStatement name (TLParen:rest) = do
  (args, rest1) <- parseArgs rest
  rest2 <- optionalSemi rest1
  Right (SCall name args, rest2)
parseCallStatement name rest =
  Left ("unexpected token after " ++ name ++ ": " ++ show (take 1 rest))

-- Consume a semicolon when one is present.
optionalSemi :: [Token] -> Either String [Token]
optionalSemi (TSemi:rest) = Right rest
optionalSemi rest = Right rest

-- Parse a comma-separated list of call arguments.
parseArgs :: [Token] -> Either String ([Expr], [Token])
parseArgs (TRParen:rest) = Right ([], rest)
parseArgs tokens = do
  (expr, rest) <- parseExpr tokens
  case rest of
    (TComma:r) -> do
      (args, r') <- parseArgs r
      Right (expr:args, r')
    (TRParen:r) -> Right ([expr], r)
    _ -> Left ("expected ',' or ')' in call")

-- Start expression parsing at the lowest operator precedence.
parseExpr :: [Token] -> Either String (Expr, [Token])
parseExpr = parseOr

-- Parse logical OR, which has the lowest precedence.
parseOr :: [Token] -> Either String (Expr, [Token])
parseOr tokens = do
  (left, rest) <- parseAnd tokens
  parseOrRest left rest
  where
    -- Add each following OR operand from left to right.
    parseOrRest left (TOr:rest) = do
      (right, rest') <- parseAnd rest
      parseOrRest (EBin Or left right) rest'
    parseOrRest left rest = Right (left, rest)

-- Parse logical AND, which binds more tightly than OR.
parseAnd :: [Token] -> Either String (Expr, [Token])
parseAnd tokens = do
  (left, rest) <- parseComparison tokens
  parseAndRest left rest
  where
    -- Add each following AND operand from left to right.
    parseAndRest left (TAnd:rest) = do
      (right, rest') <- parseComparison rest
      parseAndRest (EBin And left right) rest'
    parseAndRest left rest = Right (left, rest)

-- Parse at most one comparison between arithmetic expressions.
parseComparison :: [Token] -> Either String (Expr, [Token])
parseComparison tokens = do
  (left, rest) <- parseAdd tokens
  case rest of
    (TEq:r) -> do (right,r') <- parseAdd r; Right (EBin Equal left right,r')
    (TLte:r) -> do (right,r') <- parseAdd r; Right (EBin LessEqual left right,r')
    (TLt:r) -> do (right,r') <- parseAdd r; Right (EBin Less left right,r')
    (TGt:r) -> do (right,r') <- parseAdd r; Right (EBin Greater left right,r')
    _ -> Right (left, rest)

-- Parse addition and subtraction from left to right.
parseAdd :: [Token] -> Either String (Expr, [Token])
parseAdd tokens = do
  (left, rest) <- parseMul tokens
  parseAddRest left rest
  where
    -- Keep combining terms until no additive operator remains.
    parseAddRest left (TPlus:rest) = do
      (right, rest') <- parseMul rest
      parseAddRest (EBin Add left right) rest'
    parseAddRest left (TMinus:rest) = do
      (right, rest') <- parseMul rest
      parseAddRest (EBin Sub left right) rest'
    parseAddRest left rest = Right (left, rest)

-- Parse multiplication, division, and modulo before addition.
parseMul :: [Token] -> Either String (Expr, [Token])
parseMul tokens = do
  (left, rest) <- parseUnary tokens
  parseMulRest left rest
  where
    -- Keep combining factors until no multiplicative operator remains.
    parseMulRest left (TStar:rest) = do
      (right, rest') <- parseUnary rest
      parseMulRest (EBin Mul left right) rest'
    parseMulRest left (TSlash:rest) = do
      (right, rest') <- parseUnary rest
      parseMulRest (EBin Div left right) rest'
    parseMulRest left (TPercent:rest) = do
      (right, rest') <- parseUnary rest
      parseMulRest (EBin Mod left right) rest'
    parseMulRest left rest = Right (left, rest)

-- Parse unary minus and logical not before primary expressions.
parseUnary :: [Token] -> Either String (Expr, [Token])
parseUnary (TMinus:rest) = do
  (expr, rest') <- parseUnary rest
  Right (EUnaryMinus expr, rest')
parseUnary (TBang:rest) = do
  (expr, rest') <- parseUnary rest
  Right (EBin Equal expr (ENumber 0), rest')
parseUnary tokens = parsePrimary tokens

-- Parse numbers, names, function calls, parentheses, and local bindings.
parsePrimary :: [Token] -> Either String (Expr, [Token])
parsePrimary (TInt n:rest) = Right (ENumber n, rest)
parsePrimary (TTrue:rest) = Right (ENumber 1, rest)
parsePrimary (TFalse:rest) = Right (ENumber 0, rest)
parsePrimary (TName name:rest) =
  case rest of
    (TLParen:r) -> do
      (args, r') <- parseArgs r
      Right (ECall name args, r')
    _ -> Right (EVar name, rest)
parsePrimary (TLParen:rest) = do
  (expr, rest1) <- parseExpr rest
  rest2 <- require TRParen rest1
  Right (expr, rest2)
parsePrimary (TLet:rest) = do
  (name, rest1) <- requireName rest
  rest2 <- require TAssign rest1
  (value, rest3) <- parseExpr rest2
  rest4 <- require TIn rest3
  (body, rest5) <- parseExpr rest4
  Right (ELet name value body, rest5)
parsePrimary tokens = Left ("expected expression at " ++ show (take 1 tokens))
