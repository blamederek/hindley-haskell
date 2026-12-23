module Env where

import qualified Data.Map as Map
import Syntax (Name)
import Types

data ConInfo = ConInfo
  { conVars     :: [Int]             -- the type's parameters
  , conArgs     :: [Type]            -- argument types (at most one for user types)
  , conResult   :: Type
  , conTag      :: Int               -- declaration order, used for comparison
  , conSiblings :: [(Name, Int)]     -- every constructor of the type, with arity
  }

data TypeEnv = TypeEnv
  { values :: Map.Map Name Scheme
  , cons   :: Map.Map Name ConInfo
  , types  :: Map.Map Name Int       -- type name to number of parameters
  }

initialEnv :: TypeEnv
initialEnv = TypeEnv
  { values = Map.fromList builtins
  , cons = Map.fromList
      [ ("false", ConInfo [] [] tBool 0 bools)
      , ("true",  ConInfo [] [] tBool 1 bools)
      , ("()",    ConInfo [] [] tUnit 0 [("()", 0)])
      , ("[]",    ConInfo [0] [] (tList a) 0 lists)
      , ("::",    ConInfo [0] [a, tList a] (tList a) 1 lists)
      ]
  , types = Map.fromList
      [("int", 0), ("bool", 0), ("string", 0), ("unit", 0), ("list", 1)]
  }
  where
    a = TVar 0
    bools = [("false", 0), ("true", 0)]
    lists = [("[]", 0), ("::", 2)]
    mono = Forall []
    poly = Forall [0]
    arith = mono (fn tInt (fn tInt tInt))
    comparison = poly (fn a (fn a tBool))
    builtins =
         [ (o, arith) | o <- ["+", "-", "*", "/", "mod"] ]
      ++ [ (o, comparison) | o <- ["=", "<>", "<", ">", "<=", ">="] ]
      ++ [ ("~-", mono (fn tInt tInt))
         , ("^", mono (fn tString (fn tString tString)))
         , ("print", mono (fn tString tUnit))
         , ("show", poly (fn a tString))
         , ("failwith", poly (fn tString a))
         ]
