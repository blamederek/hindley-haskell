module Lexer (Token (..), Tok (..), tokenize) where

import Data.Char
import Data.List (isPrefixOf)
import Syntax

data Tok
  = TInt Integer
  | TStr String
  | TLower Name
  | TUpper Name
  | TTyVar Name
  | TKey String    -- keywords and symbols
  | TEOF
  deriving (Eq, Show)

data Token = Token { tokPos :: Pos, tok :: Tok } deriving (Show)

keywords :: [String]
keywords =
  [ "let", "rec", "and", "in", "fun", "function", "match", "with"
  , "if", "then", "else", "type", "of", "true", "false", "mod", "_" ]

-- Longest symbols first.
symbols :: [String]
symbols =
  [ "->", "::", ";;", "<>", "<=", ">=", "&&", "||", "|>"
  , "(", ")", "[", "]", ";", ",", "|", "=", "<", ">"
  , "+", "-", "*", "/", "^", "@", ":" ]

tokenize :: String -> Either (Pos, String) [Token]
tokenize = go (Pos 1 1)
  where
    go p [] = Right [Token p TEOF]
    go p s@(c : cs)
      | c == '\n'           = go (Pos (line p + 1) 1) cs
      | isSpace c           = go (adv 1 p) cs
      | "(*" `isPrefixOf` s = comment p (1 :: Int) (adv 2 p) (drop 2 s)
      | isDigit c =
          let (ds, rest) = span isDigit s
          in emit (TInt (read ds)) (length ds) rest
      | isAlpha c || c == '_' =
          let (w, rest) = span isWord s
              t | w `elem` keywords = TKey w
                | isUpper c         = TUpper w
                | otherwise         = TLower w
          in emit t (length w) rest
      | c == '\'' =
          let (w, rest) = span isWord cs
          in if null w then Left (p, "expected a type variable after '")
             else emit (TTyVar w) (length w + 1) rest
      | c == '"'            = string p (adv 1 p) "" cs
      | otherwise =
          case [ sym | sym <- symbols, sym `isPrefixOf` s ] of
            (sym : _) -> emit (TKey sym) (length sym) (drop (length sym) s)
            []        -> Left (p, "unexpected character " ++ show c)
      where
        emit t n rest = (Token p t :) <$> go (adv n p) rest

    adv n p = p { column = column p + n }
    isWord c = isAlphaNum c || c == '_' || c == '\''

    comment start depth p s = case s of
      []                 -> Left (start, "unterminated comment")
      ('*' : ')' : rest) | depth == 1 -> go (adv 2 p) rest
                         | otherwise  -> comment start (depth - 1) (adv 2 p) rest
      ('(' : '*' : rest) -> comment start (depth + 1) (adv 2 p) rest
      ('\n' : rest)      -> comment start depth (Pos (line p + 1) 1) rest
      (_ : rest)         -> comment start depth (adv 1 p) rest

    string start p acc s = case s of
      ('"' : rest)       -> (Token start (TStr (reverse acc)) :) <$> go (adv 1 p) rest
      ('\\' : e : rest)
        | Just x <- lookup e [('n', '\n'), ('t', '\t'), ('"', '"'), ('\\', '\\')]
                         -> string start (adv 2 p) (x : acc) rest
        | otherwise      -> Left (p, "unknown escape \\" ++ [e])
      (c : rest) | c /= '\n' -> string start (adv 1 p) (c : acc) rest
      _                  -> Left (start, "unterminated string")
