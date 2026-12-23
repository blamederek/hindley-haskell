-- | Pattern-match analysis after Maranget, "Warnings for pattern matching".
module Exhaustive (checkPatterns, showPattern) where

import Data.List (intercalate, nub)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Env
import Syntax

type Matrix = [[Pattern]]

-- | Head constructor of a pattern.
data Head = HCon Name | HTuple | HInt Integer | HStr String deriving (Eq)

headOf :: Pattern -> Maybe (Head, [Pattern])
headOf p = case p of
  PWild     -> Nothing
  PVar _    -> Nothing
  PAnn q _  -> headOf q
  PInt n    -> Just (HInt n, [])
  PStr s    -> Just (HStr s, [])
  PTuple ps -> Just (HTuple, ps)
  PCon c ps -> Just (HCon c, ps)

specialize :: Head -> Int -> Matrix -> Matrix
specialize h arity = mapMaybe row
  where
    row (p : rest) = case headOf p of
      Nothing                  -> Just (replicate arity PWild ++ rest)
      Just (h', ps) | h == h'  -> Just (ps ++ rest)
      _                        -> Nothing
    row [] = Nothing

defaults :: Matrix -> Matrix
defaults m = [ rest | (p : rest) <- m, Nothing <- [headOf p] ]

-- | All heads of the first column's type, if the column covers every one.
completeSignature :: TypeEnv -> [(Head, Int)] -> Maybe [(Head, Int)]
completeSignature env seen = case seen of
  ((HTuple, n) : _) -> Just [(HTuple, n)]
  ((HCon c, _) : _)
    | Just info <- Map.lookup c (cons env)
    , all (\(s, _) -> HCon s `elem` map fst seen) (conSiblings info)
    -> Just [ (HCon s, n) | (s, n) <- conSiblings info ]
  _ -> Nothing

columnHeads :: Matrix -> [(Head, Int)]
columnHeads m =
  nub [ (h, length ps) | (p : _) <- m, Just (h, ps) <- [headOf p] ]

-- | An example value vector that no row matches.
missing :: TypeEnv -> Int -> Matrix -> Maybe [Pattern]
missing _ 0 m = if null m then Just [] else Nothing
missing env n m =
  case completeSignature env seen of
    Just sig -> firstJust
      [ rebuild h a <$> missing env (a + n - 1) (specialize h a m) | (h, a) <- sig ]
    Nothing -> (unseen :) <$> missing env (n - 1) (defaults m)
  where
    seen = columnHeads m
    firstJust xs = case [ x | Just x <- xs ] of (x : _) -> Just x; [] -> Nothing
    rebuild h a w =
      let (args, rest) = splitAt a w
      in case h of
           HTuple -> PTuple args : rest
           HCon c -> PCon c args : rest
           _      -> PWild : rest
    unseen = case seen of
      ((HCon c, _) : _) | Just info <- Map.lookup c (cons env) ->
        case [ PCon s (replicate a PWild)
             | (s, a) <- conSiblings info, HCon s `notElem` map fst seen ] of
          (p : _) -> p
          []      -> PWild
      ((HInt _, _) : _) ->
        PInt (until (\k -> HInt k `notElem` map fst seen) (+ 1) 0)
      _ -> PWild

-- | Can this row match something that no earlier row does?
useful :: TypeEnv -> Matrix -> [Pattern] -> Bool
useful _ m [] = null m
useful env m (p : ps) = case headOf p of
  Just (h, args) -> useful env (specialize h (length args) m) (args ++ ps)
  Nothing -> case completeSignature env (columnHeads m) of
    Just sig -> or
      [ useful env (specialize h a m) (replicate a PWild ++ ps) | (h, a) <- sig ]
    Nothing -> useful env (defaults m) ps

checkPatterns :: TypeEnv -> [Pattern] -> [String]
checkPatterns env pats =
     [ "unused match case: " ++ showPattern p
     | (i, p) <- zip [0 ..] pats
     , not (useful env (map pure (take i pats)) [p]) ]
  ++ [ "non-exhaustive match, for example: " ++ showPattern w
     | Just [w] <- [missing env 1 (map pure pats)] ]

showPattern :: Pattern -> String
showPattern = go (0 :: Int)
  where
    go p pat = case pat of
      PWild     -> "_"
      PVar n    -> n
      PInt n    -> if n < 0 then "(" ++ show n ++ ")" else show n
      PStr s    -> show s
      PAnn q _  -> go p q
      PTuple ps -> "(" ++ intercalate ", " (map (go 0) ps) ++ ")"
      PCon "::" [h, t] -> paren (p > 0) (go 1 h ++ " :: " ++ go 0 t)
      PCon c []  -> c
      PCon c as  -> paren (p > 1) (unwords (c : map (go 2) as))
    paren b s = if b then "(" ++ s ++ ")" else s
