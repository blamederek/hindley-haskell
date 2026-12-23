{-# LANGUAGE LambdaCase #-}
module Parser (parseProgram, parseExpression) where

import Control.Monad (unless, when)
import Control.Monad.State (StateT, evalStateT, gets, modify)
import Control.Monad.Trans.Class (lift)
import Lexer
import Syntax

type Parser = StateT [Token] (Either (Pos, String))

parseProgram :: String -> Either (Pos, String) [Decl]
parseProgram src = tokenize src >>= evalStateT program

parseExpression :: String -> Either (Pos, String) Expr
parseExpression src =
  tokenize src >>= evalStateT (expr <* accept ";;" <* expectEOF)

-- Primitives -----------------------------------------------------------------

peek :: Parser Tok
peek = gets (\case (t : _) -> tok t; [] -> TEOF)

peekSecond :: Parser Tok
peekSecond = gets (\case (_ : t : _) -> tok t; _ -> TEOF)

position :: Parser Pos
position = gets (\case (t : _) -> tokPos t; [] -> Pos 1 1)

advance :: Parser ()
advance = modify (\case [t] -> [t]; ts -> drop 1 ts)

failure :: String -> Parser a
failure msg = do
  p <- position
  t <- peek
  lift (Left (p, msg ++ ", but found " ++ describe t))
  where
    describe = \case
      TInt n   -> show n
      TStr s   -> show s
      TLower n -> n
      TUpper n -> n
      TTyVar n -> '\'' : n
      TKey k   -> "'" ++ k ++ "'"
      TEOF     -> "end of input"

accept :: String -> Parser Bool
accept k = do
  t <- peek
  if t == TKey k then advance >> pure True else pure False

expect :: String -> Parser ()
expect k = accept k >>= \ok -> unless ok (failure ("expected '" ++ k ++ "'"))

expectEOF :: Parser ()
expectEOF = peek >>= \t -> unless (t == TEOF) (failure "expected end of input")

lowerName :: Parser Name
lowerName = peek >>= \case
  TLower n -> advance >> pure n
  _        -> failure "expected a lowercase name"

sepBy1 :: Parser a -> String -> Parser [a]
sepBy1 p s = do
  x <- p
  more <- accept s
  if more then (x :) <$> sepBy1 p s else pure [x]

-- Declarations ---------------------------------------------------------------

program :: Parser [Decl]
program = do
  _ <- accept ";;"
  peek >>= \case
    TEOF -> pure []
    _    -> do
      d <- decl
      peek >>= \t ->
        unless (t `elem` [TEOF, TKey ";;", TKey "let", TKey "type"])
          (failure "expected ';;' or a new declaration")
      (d :) <$> program

decl :: Parser Decl
decl = do
  p <- position
  peek >>= \case
    TKey "type" -> advance >> DType p <$> sepBy1 typeDef "and"
    TKey "let"  -> do
      advance
      b <- binding
      inside <- accept "in"
      if inside then DExpr p . ELet b <$> expr else pure (DLet p b)
    _ -> DExpr p <$> expr

typeDef :: Parser TypeDef
typeDef = do
  params <- peek >>= \case
    TTyVar v -> advance >> pure [v]
    TKey "(" -> advance >> sepBy1 tyVar "," <* expect ")"
    _        -> pure []
  name <- lowerName
  expect "="
  _ <- accept "|"
  TypeDef name params <$> sepBy1 constructor "|"
  where
    tyVar = peek >>= \case
      TTyVar v -> advance >> pure v
      _        -> failure "expected a type variable"
    constructor = peek >>= \case
      TUpper c -> do
        advance
        hasArg <- accept "of"
        (,) c <$> if hasArg then Just <$> typeExpr else pure Nothing
      _ -> failure "expected a constructor name"

typeExpr :: Parser TypeExpr
typeExpr = do
  t <- tupleType
  arrow <- accept "->"
  if arrow then TEArrow t <$> typeExpr else pure t
  where
    tupleType = sepBy1 appType "*" >>= \case
      [t] -> pure t
      ts  -> pure (TETuple ts)
    appType = atomType >>= postfix
    postfix t = peek >>= \case
      TLower n -> advance >> postfix (TECon n [t])
      _        -> pure t
    atomType = peek >>= \case
      TTyVar v -> advance >> pure (TEVar v)
      TLower n -> advance >> pure (TECon n [])
      TKey "(" -> do
        advance
        ts <- sepBy1 typeExpr ","
        expect ")"
        case ts of
          [t] -> pure t
          _   -> peek >>= \case
            TLower n -> advance >> pure (TECon n ts)
            _        -> failure "expected a type name"
      _ -> failure "expected a type"

-- Bindings -------------------------------------------------------------------

binding :: Parser Bind
binding = do
  recursive <- accept "rec"
  if recursive
    then Rec <$> sepBy1 recursiveClause "and"
    else do
      t <- peek
      next <- peekSecond
      case t of
        TLower n | startsPattern next || next `elem` [TKey "=", TKey ":"] -> do
          advance
          NonRec (PVar n) <$> functionBody
        _ -> do
          p <- pattern_
          expect "="
          NonRec p <$> expr
  where
    recursiveClause = do
      n <- lowerName
      body <- functionBody
      unless (isLambda body) (failure ("'let rec " ++ n ++ "' must define a function"))
      pure (n, body)
    isLambda = \case
      ELam _ _ -> True
      ELoc _ e -> isLambda e
      EAnn e _ -> isLambda e
      _        -> False

-- | Parses @p1 p2 ... [: t] = e@ into nested lambdas.
functionBody :: Parser Expr
functionBody = do
  params <- manyWhile startsPattern atomPattern
  annotated <- accept ":"
  ret <- if annotated then Just <$> typeExpr else pure Nothing
  expect "="
  body <- expr
  pure (foldr ELam (maybe body (EAnn body) ret) params)

manyWhile :: (Tok -> Bool) -> Parser a -> Parser [a]
manyWhile ok p = peek >>= \t ->
  if ok t then (:) <$> p <*> manyWhile ok p else pure []

-- Patterns -------------------------------------------------------------------

startsPattern :: Tok -> Bool
startsPattern = \case
  TInt _   -> True
  TStr _   -> True
  TLower _ -> True
  TUpper _ -> True
  TKey k   -> k `elem` ["_", "(", "[", "true", "false"]
  _        -> False

pattern_ :: Parser Pattern
pattern_ = do
  p <- constructed
  cons <- accept "::"
  if cons then (\q -> PCon "::" [p, q]) <$> pattern_ else pure p
  where
    constructed = peek >>= \case
      TUpper c -> do
        advance
        next <- peek
        if startsPattern next
          then PCon c . pure <$> atomPattern
          else pure (PCon c [])
      _ -> atomPattern

atomPattern :: Parser Pattern
atomPattern = peek >>= \case
  TInt n       -> advance >> pure (PInt n)
  TStr s       -> advance >> pure (PStr s)
  TLower n     -> advance >> pure (PVar n)
  TUpper c     -> advance >> pure (PCon c [])
  TKey "_"     -> advance >> pure PWild
  TKey "true"  -> advance >> pure (PCon "true" [])
  TKey "false" -> advance >> pure (PCon "false" [])
  TKey "-"     -> advance >> peek >>= \case
    TInt n -> advance >> pure (PInt (negate n))
    _      -> failure "expected a number after '-'"
  TKey "[" -> do
    advance
    done <- accept "]"
    ps <- if done then pure [] else sepBy1 pattern_ ";" <* expect "]"
    pure (foldr (\h t -> PCon "::" [h, t]) (PCon "[]" []) ps)
  TKey "(" -> do
    advance
    done <- accept ")"
    if done then pure (PCon "()" []) else do
      p <- pattern_
      annotated <- accept ":"
      if annotated then (PAnn p <$> typeExpr) <* expect ")" else do
        comma <- accept ","
        rest <- if comma then sepBy1 pattern_ "," else pure []
        expect ")"
        pure (if null rest then p else PTuple (p : rest))
  _ -> failure "expected a pattern"

-- Expressions ----------------------------------------------------------------

data Assoc = L | R

operators :: [(String, (Int, Assoc))]
operators =
     [("|>", (1, L)), ("||", (2, R)), ("&&", (3, R))]
  ++ [(o, (4, L)) | o <- ["=", "<>", "<", ">", "<=", ">="]]
  ++ [("^", (5, R)), ("@", (5, R)), ("::", (6, R))]
  ++ [("+", (7, L)), ("-", (7, L))]
  ++ [("*", (8, L)), ("/", (8, L)), ("mod", (8, L))]

expr :: Parser Expr
expr = climb 1

climb :: Int -> Parser Expr
climb minPrec = operand >>= loop
  where
    loop lhs = do
      t <- peek
      p <- position
      case t of
        TKey o | Just (prec, assoc) <- lookup o operators, prec >= minPrec -> do
          advance
          rhs <- climb (case assoc of L -> prec + 1; R -> prec)
          loop (ELoc p (combine o lhs rhs))
        _ -> pure lhs
    combine o a b = case o of
      "&&" -> EIf a b (ECon "false")
      "||" -> EIf a (ECon "true") b
      "|>" -> EApp b a
      "::" -> EApp (EApp (ECon "::") a) b
      "@"  -> EApp (EApp (EVar "append") a) b
      _    -> EApp (EApp (EVar o) a) b

operand :: Parser Expr
operand = do
  p <- position
  peek >>= \case
    TKey "-" -> do
      advance
      e <- operand
      pure (ELoc p (case strip e of
                      EInt n -> EInt (negate n)
                      _      -> EApp (EVar "~-") e))
    TKey "let" -> do
      advance
      b <- binding
      expect "in"
      ELoc p . ELet b <$> expr
    TKey "fun" -> do
      advance
      params <- manyWhile startsPattern atomPattern
      when (null params) (failure "expected a parameter")
      expect "->"
      body <- expr
      pure (ELoc p (foldr ELam body params))
    TKey "function" -> do
      advance
      as <- arms
      pure (ELoc p (ELam (PVar "$arg") (EMatch (EVar "$arg") as)))
    TKey "match" -> do
      advance
      scrutinee <- expr
      expect "with"
      ELoc p . EMatch scrutinee <$> arms
    TKey "if" -> do
      advance
      c <- expr
      expect "then"
      a <- expr
      expect "else"
      ELoc p . EIf c a <$> expr
    _ -> do
      f <- atom
      args <- manyWhile startsAtom atom
      pure (foldl (\g x -> ELoc p (EApp g x)) f args)
  where
    strip = \case ELoc _ e -> strip e; e -> e

arms :: Parser [(Pattern, Expr)]
arms = accept "|" >> sepBy1 arm "|"
  where arm = (,) <$> pattern_ <* expect "->" <*> expr

startsAtom :: Tok -> Bool
startsAtom = \case
  TInt _   -> True
  TStr _   -> True
  TLower _ -> True
  TUpper _ -> True
  TKey k   -> k `elem` ["(", "[", "true", "false"]
  _        -> False

atom :: Parser Expr
atom = do
  p <- position
  ELoc p <$> bare
  where
    bare = peek >>= \case
      TInt n       -> advance >> pure (EInt n)
      TStr s       -> advance >> pure (EStr s)
      TLower n     -> advance >> pure (EVar n)
      TUpper c     -> advance >> pure (ECon c)
      TKey "true"  -> advance >> pure (ECon "true")
      TKey "false" -> advance >> pure (ECon "false")
      TKey "["     -> do
        advance
        done <- accept "]"
        es <- if done then pure [] else sepBy1 expr ";" <* expect "]"
        pure (foldr (\h t -> EApp (EApp (ECon "::") h) t) (ECon "[]") es)
      TKey "(" -> advance >> parenthesised
      _ -> failure "expected an expression"
    parenthesised = do
      t <- peek
      next <- peekSecond
      case t of
        TKey ")" -> advance >> pure (ECon "()")
        TKey o | next == TKey ")", isSection o -> advance >> advance >> pure (EVar o)
        _ -> do
          e <- expr
          annotated <- accept ":"
          if annotated then (EAnn e <$> typeExpr) <* expect ")" else do
            comma <- accept ","
            rest <- if comma then sepBy1 expr "," else pure []
            expect ")"
            pure (if null rest then e else ETuple (e : rest))
    isSection o = o `elem` map fst operators && o `notElem` ["&&", "||", "|>", "::", "@"]
