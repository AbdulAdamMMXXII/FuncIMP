module AST where

-- The names in this module are intentionally close to the language constructs.
type Name = String

-- Expressions are values, variable references, calls, and calculations.
data Expr
  = ENumber Integer
  | EVar Name
  | ECall Name [Expr]
  | ELet Name Expr Expr
  | EUnaryMinus Expr
  | EBin BinOp Expr Expr
  deriving (Eq, Show)

-- Operators supported by arithmetic, comparisons, and conditions.
data BinOp
  = Add | Sub | Mul | Div | Mod
  | Equal | LessEqual | Less | Greater
  | And | Or
  deriving (Eq, Show)

-- Statements describe the changes and actions a function can perform.
data Stmt
  = SSkip
  | SVar Name Expr
  | SAssign Name Expr
  | SCall Name [Expr]
  | SSeq [Stmt]
  | SIf Expr [Stmt] [Stmt]
  | SWhile Expr [Stmt]
  | SPrint Expr
  | SReturn Expr
  deriving (Eq, Show)

-- A function has a name, parameter names, and a body.
data Function = Function
  { functionName :: Name
  , functionParams :: [Name]
  , functionBody :: [Stmt]
  }
  deriving (Eq, Show)

-- A program is a collection of function definitions.
newtype Program = Program [Function]
  deriving (Eq, Show)
