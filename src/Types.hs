module Types where

import Data.List (intercalate, nub)
import qualified Data.Map as Map
import Syntax (Name)

data Type
  = TVar Int
  | TCon Name [Type]   -- functions are "->", tuples are "*"
  deriving (Eq, Show)

-- | A type with universally quantified variables.
data Scheme = Forall [Int] Type deriving (Show)

fn :: Type -> Type -> Type
fn a b = TCon "->" [a, b]

tInt, tBool, tString, tUnit :: Type
tInt    = TCon "int" []
tBool   = TCon "bool" []
tString = TCon "string" []
tUnit   = TCon "unit" []

tList :: Type -> Type
tList a = TCon "list" [a]

freeVars :: Type -> [Int]
freeVars (TVar v)    = [v]
freeVars (TCon _ ts) = nub (concatMap freeVars ts)

-- | Render several types with one consistent naming of their variables.
prettyTypes :: [Type] -> [String]
prettyTypes ts = map (go 0) ts
  where
    names = Map.fromList (zip (nub (concatMap freeVars ts)) supply)
    supply = [ '\'' : c : n | n <- "" : map show [1 :: Int ..], c <- ['a' .. 'z'] ]

    go :: Int -> Type -> String
    go _ (TVar v) = names Map.! v
    go p (TCon "->" [a, b]) = paren (p > 0) (go 1 a ++ " -> " ++ go 0 b)
    go p (TCon "*" as)      = paren (p > 1) (intercalate " * " (map (go 2) as))
    go _ (TCon n [])        = n
    go _ (TCon n [a])       = go 2 a ++ " " ++ n
    go _ (TCon n as)        = "(" ++ intercalate ", " (map (go 0) as) ++ ") " ++ n

    paren True s  = "(" ++ s ++ ")"
    paren False s = s

prettyType :: Type -> String
prettyType t = concat (prettyTypes [t])
