{-# LANGUAGE LambdaCase #-}
-- | A strict, environment-based evaluator. It only ever sees well-typed code.
module Eval
  ( Value (..), RuntimeError (..), Runtime (..)
  , initialRuntime, eval, evalBind, showValue
  ) where

import Control.Exception
import Control.Monad
import Data.List (intercalate)
import qualified Data.Map as Map
import Syntax

data Value
  = VInt Integer
  | VStr String
  | VTuple [Value]
  | VCon Int Name [Value]        -- tag, name, arguments
  | VFun (Value -> IO Value)

newtype RuntimeError = RuntimeError String deriving (Show)
instance Exception RuntimeError

data Runtime = Runtime
  { bound :: Map.Map Name Value
  , tags  :: Map.Map Name (Int, Int)   -- constructor to (tag, arity)
  }

crash :: String -> IO a
crash = throwIO . RuntimeError

vBool :: Bool -> Value
vBool b = if b then VCon 1 "true" [] else VCon 0 "false" []

vUnit :: Value
vUnit = VCon 0 "()" []

apply :: Value -> Value -> IO Value
apply (VFun f) x = f x
apply _ _        = crash "applied a non-function"

initialRuntime :: Runtime
initialRuntime = Runtime (Map.fromList builtins) (Map.fromList
  [ ("false", (0, 0)), ("true", (1, 0)), ("()", (0, 0))
  , ("[]", (0, 0)), ("::", (1, 2)) ])
  where
    builtins =
      [ int2 "+" (+), int2 "-" (-), int2 "*" (*)
      , division "/" quot, division "mod" rem
      , rel "=" (== EQ), rel "<>" (/= EQ), rel "<" (== LT)
      , rel ">" (== GT), rel "<=" (/= GT), rel ">=" (/= LT)
      , ("~-", VFun $ \case VInt n -> pure (VInt (negate n)); _ -> crash "~-")
      , ("^", binary $ \a b -> case (a, b) of
                  (VStr x, VStr y) -> pure (VStr (x ++ y))
                  _                -> crash "^")
      , ("print", VFun $ \case VStr s -> putStrLn s >> pure vUnit; _ -> crash "print")
      , ("show", VFun (pure . VStr . showValue))
      , ("failwith", VFun $ \case VStr s -> crash s; _ -> crash "failwith")
      ]
    binary f = VFun $ \a -> pure (VFun (f a))
    int2 name op = (name, binary $ \a b -> case (a, b) of
      (VInt x, VInt y) -> pure (VInt (op x y))
      _                -> crash name)
    division name op = (name, binary $ \a b -> case (a, b) of
      (VInt _, VInt 0) -> crash "division by zero"
      (VInt x, VInt y) -> pure (VInt (op x y))
      _                -> crash name)
    rel name ok = (name, binary $ \a b -> vBool . ok <$> compareValues a b)

compareValues :: Value -> Value -> IO Ordering
compareValues a b = case (a, b) of
  (VInt x, VInt y)         -> pure (compare x y)
  (VStr x, VStr y)         -> pure (compare x y)
  (VTuple xs, VTuple ys)   -> lexicographic xs ys
  (VCon i _ xs, VCon j _ ys)
    | i == j               -> lexicographic xs ys
    | otherwise            -> pure (compare i j)
  _                        -> crash "cannot compare functions"
  where
    lexicographic (x : xs) (y : ys) = compareValues x y >>= \case
      EQ -> lexicographic xs ys
      o  -> pure o
    lexicographic _ _ = pure EQ

match :: Pattern -> Value -> Maybe [(Name, Value)]
match pat v = case (pat, v) of
  (PWild, _)                  -> Just []
  (PVar n, _)                 -> Just [(n, v)]
  (PAnn p _, _)               -> match p v
  (PInt n, VInt m)   | n == m -> Just []
  (PStr s, VStr t)   | s == t -> Just []
  (PTuple ps, VTuple vs)      -> matchAll ps vs
  (PCon c ps, VCon _ d vs)
    | c == d                  -> matchAll ps vs
  _                           -> Nothing
  where
    matchAll ps vs = concat <$> zipWithM match ps vs

extend :: [(Name, Value)] -> Runtime -> Runtime
extend bs rt = rt { bound = foldr (uncurry Map.insert) (bound rt) bs }

eval :: Runtime -> Expr -> IO Value
eval rt = \case
  ELoc _ e  -> eval rt e
  EAnn e _  -> eval rt e
  EInt n    -> pure (VInt n)
  EStr s    -> pure (VStr s)
  EVar n    -> maybe (crash ("unbound " ++ n)) pure (Map.lookup n (bound rt))
  ECon c    -> maybe (crash ("unknown " ++ c)) (pure . construct c) (Map.lookup c (tags rt))
  ETuple es -> VTuple <$> mapM (eval rt) es
  EApp f x  -> do
    f' <- eval rt f
    x' <- eval rt x
    apply f' x'
  ELam p body -> pure . VFun $ \v -> case match p v of
    Just bs -> eval (extend bs rt) body
    Nothing -> crash "pattern match failure in function argument"
  ELet b body -> do
    bs <- evalBind rt b
    eval (extend bs rt) body
  EIf c a b -> eval rt c >>= \case
    VCon _ "true" _ -> eval rt a
    _               -> eval rt b
  EMatch s as -> do
    v <- eval rt s
    let go ((p, body) : rest) = maybe (go rest) (\bs -> eval (extend bs rt) body) (match p v)
        go [] = crash ("pattern match failure on " ++ showValue v)
    go as
  where
    construct c (tag, arity) = collect arity []
      where
        collect 0 args = VCon tag c (reverse args)
        collect n args = VFun $ \v -> pure (collect (n - 1 :: Int) (v : args))

evalBind :: Runtime -> Bind -> IO [(Name, Value)]
evalBind rt = \case
  NonRec p e -> eval rt e >>= \v -> case match p v of
    Just bs -> pure bs
    Nothing -> crash "pattern match failure in let binding"
  Rec defs -> do
    -- Right-hand sides are lambdas, so the recursive knot can be tied lazily.
    let closures = [ (n, closure e) | (n, e) <- defs ]
        rt' = extend closures rt
        closure e = case e of
          ELoc _ x    -> closure x
          EAnn x _    -> closure x
          ELam p body -> VFun $ \v -> case match p v of
            Just bs -> eval (extend bs rt') body
            Nothing -> crash "pattern match failure in function argument"
          _ -> VFun (\_ -> crash "let rec requires a function")
    pure closures

showValue :: Value -> String
showValue = go (0 :: Int)
  where
    go p = \case
      VInt n    -> paren (p > 0 && n < 0) (show n)
      VStr s    -> show s
      VTuple vs -> "(" ++ intercalate ", " (map (go 0) vs) ++ ")"
      VFun _    -> "<fun>"
      v@(VCon _ c args)
        | c == "[]" || c == "::" -> "[" ++ intercalate "; " (map (go 0) (elements v)) ++ "]"
        | null args -> c
        | otherwise -> paren (p > 0) (unwords (c : map (go 1) args))
    elements (VCon _ "::" [h, t]) = h : elements t
    elements _                    = []
    paren b s = if b then "(" ++ s ++ ")" else s
