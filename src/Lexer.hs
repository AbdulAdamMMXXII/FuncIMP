module Lexer
  ( Token(..)
  , lexSource
  ) where

import Data.Char (isDigit, isAlpha, isAlphaNum)

-- Tokens are the words, values, and symbols used by the parser.
data Token
  = TName String | TInt Integer
  | TFun | TVar | TLet | TIn | TIf | TThen | TElse
  | TWhile | TDo | TPrint | TReturn | TTrue | TFalse
  | TLParen | TRParen | TLBrace | TRBrace
  | TComma | TSemi | TColonEq | TAssign | TEq | TPlus | TMinus
  | TStar | TSlash | TPercent | TLt | TGt | TLte
  | TAnd | TOr | TBang
  | TEof
  deriving (Eq, Show)

-- A hand-written lexer keeps the small language easy to inspect and debug.
-- It reads source text and reports invalid characters with their line number.
lexSource :: String -> Either String [Token]
lexSource = go 1
  where
    -- Scan from left to right, keeping track of the current line.
    go :: Int -> String -> Either String [Token]
    go _ [] = Right [TEof]
    go line ('/' : '/' : rest) = go line (dropWhile (/= '\n') rest)
    go line ('/' : '*' : rest) =
      case stripBlockComment rest of
        Nothing -> Left ("unterminated block comment at line " ++ show line)
        Just (rest', newLines) -> go (line + newLines) rest'
    go line (c:rest)
      | c == '\n' = go (line + 1) rest
      | c `elem` " \t\r" = go line rest
      | isDigit c =
          let (digits, rest') = span isDigit (c:rest)
          in (TInt (read digits) :) <$> go line rest'
      | isAlpha c || c == '_' =
          let (word, rest') = span (\x -> isAlphaNum x || x == '_') (c:rest)
          in (keyword word :) <$> go line rest'
      | otherwise =
          case c of
            '(' -> (TLParen :) <$> go line rest
            ')' -> (TRParen :) <$> go line rest
            '{' -> (TLBrace :) <$> go line rest
            '}' -> (TRBrace :) <$> go line rest
            ',' -> (TComma :) <$> go line rest
            ';' -> (TSemi :) <$> go line rest
            '+' -> (TPlus :) <$> go line rest
            '*' -> (TStar :) <$> go line rest
            '/' -> (TSlash :) <$> go line rest
            '%' -> (TPercent :) <$> go line rest
            '<' -> case rest of
              '=':xs -> (TLte :) <$> go line xs
              xs -> (TLt :) <$> go line xs
            '>' -> (TGt :) <$> go line rest
            '-' -> case rest of
              '>':xs -> error "unexpected arrow in lexer"
              xs -> case rest of
                _ -> (TMinus :) <$> go line xs
            ':' -> case rest of
              '=':xs -> (TColonEq :) <$> go line xs
              _ -> Left ("unexpected ':' at line " ++ show line)
            '=' -> case rest of
              '=':xs -> (TEq :) <$> go line xs
              xs -> (TAssign :) <$> go line xs
            '&' -> case rest of
              '&':xs -> (TAnd :) <$> go line xs
              _ -> Left ("expected '&&' at line " ++ show line)
            '|' -> case rest of
              '|':xs -> (TOr :) <$> go line xs
              _ -> Left ("expected '||' at line " ++ show line)
            '!' -> case rest of
              '=':xs -> (TBang :) <$> go line xs
              xs -> (TBang :) <$> go line xs
            _ -> Left ("unexpected character '" ++ [c] ++ "' at line " ++ show line)

    -- Turn reserved words into their own token types.
    keyword "fun" = TFun
    keyword "var" = TVar
    keyword "let" = TLet
    keyword "in" = TIn
    keyword "if" = TIf
    keyword "then" = TThen
    keyword "else" = TElse
    keyword "while" = TWhile
    keyword "do" = TDo
    keyword "print" = TPrint
    keyword "return" = TReturn
    keyword "true" = TTrue
    keyword "false" = TFalse
    keyword name = TName name

    -- Skip a block comment and count its new lines.
    stripBlockComment :: String -> Maybe (String, Int)
    stripBlockComment xs = findEnd xs 0
      where
        -- Find the end of the comment, or report that it was not closed.
        findEnd ('*':'/':rest) n = Just (rest, n)
        findEnd ('\n':rest) n = findEnd rest (n + 1)
        findEnd (_:rest) n = findEnd rest n
        findEnd [] _ = Nothing
