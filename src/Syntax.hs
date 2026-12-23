module Syntax where

type Name = String

data Pos = Pos { line :: Int, column :: Int } deriving (Eq, Show)

-- | Types as written by the programmer.
data TypeExpr
  = TEVar Name
  | TECon Name [TypeExpr]
  | TEArrow TypeExpr TypeExpr
  | TETuple [TypeExpr]
  deriving (Eq, Show)

-- | Booleans, unit and lists are ordinary constructors, so pattern analysis
-- treats built-in and user-defined data in exactly the same way.
data Pattern
  = PWild
  | PVar Name
  | PInt Integer
  | PStr String
  | PTuple [Pattern]
  | PCon Name [Pattern]
  | PAnn Pattern TypeExpr
  deriving (Eq, Show)

data Expr
  = EVar Name
  | EInt Integer
  | EStr String
  | ECon Name
  | ETuple [Expr]
  | EApp Expr Expr
  | ELam Pattern Expr
  | ELet Bind Expr
  | EIf Expr Expr Expr
  | EMatch Expr [(Pattern, Expr)]
  | EAnn Expr TypeExpr
  | ELoc Pos Expr
  deriving (Eq, Show)

data Bind
  = NonRec Pattern Expr
  | Rec [(Name, Expr)]
  deriving (Eq, Show)

data TypeDef = TypeDef
  { typeName   :: Name
  , typeParams :: [Name]
  , typeCons   :: [(Name, Maybe TypeExpr)]
  } deriving (Eq, Show)

data Decl
  = DType Pos [TypeDef]
  | DLet Pos Bind
  | DExpr Pos Expr
  deriving (Eq, Show)
