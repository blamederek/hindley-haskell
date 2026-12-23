{-# LANGUAGE LambdaCase #-}
-- | Algorithm J with mutable (IntMap-backed) type variables and level-based
-- generalisation.
module Infer (TypeError (..), Checked (..), checkDecl) where

import Control.Monad (forM, forM_, unless, when, zipWithM_)
import Control.Monad.State (StateT, get, gets, modify, put, runStateT)
import Control.Monad.Trans.Class (lift)
import qualified Data.IntMap as IntMap
import Data.List (nub, (\\))
import qualified Data.Map as Map
import Env
import Exhaustive
import Syntax
import Types

data TypeError = TypeError Pos String

data Checked = Checked
  { checkedEnv      :: TypeEnv
  , checkedNames    :: [(Name, Type)]   -- what the declaration introduced
  , checkedWarnings :: [(Pos, String)]
  }

data Var = Unbound Int | Link Type

data InferState = InferState
  { next     :: Int
  , vars     :: IntMap.IntMap Var
  , level    :: Int
  , here     :: Pos
  , named    :: Map.Map Name Type       -- 'a in annotations
  , warnings :: [(Pos, String)]
  }

type Infer = StateT InferState (Either TypeError)

throw :: String -> Infer a
throw msg = gets here >>= \p -> lift (Left (TypeError p msg))

warn :: String -> Infer ()
warn w = modify (\s -> s { warnings = warnings s ++ [(here s, w)] })

freshAt :: Int -> Infer Type
freshAt l = do
  s <- get
  let v = next s
  put s { next = v + 1, vars = IntMap.insert v (Unbound l) (vars s) }
  pure (TVar v)

fresh :: Infer Type
fresh = gets level >>= freshAt

enterLevel :: Infer a -> Infer a
enterLevel m = do
  modify (\s -> s { level = level s + 1 })
  x <- m
  modify (\s -> s { level = level s - 1 })
  pure x

setVar :: Int -> Var -> Infer ()
setVar v x = modify (\s -> s { vars = IntMap.insert v x (vars s) })

-- | Follow links until reaching a constructor or an unbound variable.
prune :: Type -> Infer Type
prune t@(TVar v) = gets (IntMap.lookup v . vars) >>= \case
  Just (Link t') -> do
    r <- prune t'
    setVar v (Link r)
    pure r
  _ -> pure t
prune t = pure t

zonk :: Type -> Infer Type
zonk t = prune t >>= \case
  TCon n ts -> TCon n <$> mapM zonk ts
  v         -> pure v

unify :: Type -> Type -> Infer ()
unify expected actual = go expected actual
  where
    go a b = do
      a' <- prune a
      b' <- prune b
      case (a', b') of
        (TVar x, TVar y) | x == y -> pure ()
        (TVar x, t) -> bind x t
        (t, TVar y) -> bind y t
        (TCon n as, TCon m bs)
          | n == m, length as == length bs -> zipWithM_ go as bs
          | otherwise -> report "type mismatch"

    bind v t = do
      l <- gets (levelOf v . vars)
      adjust v l t
      setVar v (Link t)

    -- Occurs check, which also lowers the levels of variables that escape.
    adjust v l t = prune t >>= \case
      TVar w
        | w == v    -> report "cannot construct an infinite type"
        | otherwise -> do
            lw <- gets (levelOf w . vars)
            setVar w (Unbound (min l lw))
      TCon _ ts -> mapM_ (adjust v l) ts

    levelOf v m = case IntMap.lookup v m of
      Just (Unbound l) -> l
      _                -> 0

    report what = do
      ts <- mapM zonk [expected, actual]
      case prettyTypes ts of
        [e, a] -> throw (what ++ "\n  expected: " ++ e ++ "\n  actual:   " ++ a)
        _      -> throw what

substitute :: [(Int, Type)] -> Type -> Type
substitute s t@(TVar v)  = maybe t id (lookup v s)
substitute s (TCon n ts) = TCon n (map (substitute s) ts)

instantiate :: Scheme -> Infer Type
instantiate (Forall vs t) = do
  s <- mapM (\v -> (,) v <$> fresh) vs
  pure (substitute s t)

generalize :: Type -> Infer Scheme
generalize t = do
  t' <- zonk t
  s <- get
  let deeper v = case IntMap.lookup v (vars s) of
        Just (Unbound l) -> l > level s
        _                -> False
  pure (Forall (filter deeper (freeVars t')) t')

instantiateCon :: ConInfo -> Infer ([Type], Type)
instantiateCon info = do
  s <- mapM (\v -> (,) v <$> fresh) (conVars info)
  pure (map (substitute s) (conArgs info), substitute s (conResult info))

lookupCon :: TypeEnv -> Name -> Infer ConInfo
lookupCon env c =
  maybe (throw ("unknown constructor " ++ c)) pure (Map.lookup c (cons env))

-- | Translate a written type, resolving type variables with the given action.
fromTypeExpr :: Map.Map Name Int -> (Name -> Infer Type) -> TypeExpr -> Infer Type
fromTypeExpr known var = go
  where
    go = \case
      TEVar v     -> var v
      TEArrow a b -> fn <$> go a <*> go b
      TETuple ts  -> TCon "*" <$> mapM go ts
      TECon n ts  -> case Map.lookup n known of
        Nothing -> throw ("unknown type " ++ n)
        Just k
          | k /= length ts -> throw ("type " ++ n ++ " expects " ++ show k ++ " argument(s)")
          | otherwise      -> TCon n <$> mapM go ts

annotation :: TypeEnv -> TypeExpr -> Infer Type
annotation env = fromTypeExpr (types env) variable
  where
    variable v = gets (Map.lookup v . named) >>= \case
      Just t  -> pure t
      Nothing -> do
        t <- freshAt 1
        modify (\s -> s { named = Map.insert v t (named s) })
        pure t

extend :: [(Name, Scheme)] -> TypeEnv -> TypeEnv
extend bs env = env { values = foldr (uncurry Map.insert) (values env) bs }

distinct :: [Name] -> Infer ()
distinct ns = case ns \\ nub ns of
  []      -> pure ()
  (n : _) -> throw (n ++ " is bound more than once")

inferPattern :: TypeEnv -> Pattern -> Infer (Type, [(Name, Type)])
inferPattern env = \case
  PWild    -> (\t -> (t, [])) <$> fresh
  PVar n   -> (\t -> (t, [(n, t)])) <$> fresh
  PInt _   -> pure (tInt, [])
  PStr _   -> pure (tString, [])
  PTuple ps -> do
    (ts, bs) <- unzip <$> mapM (inferPattern env) ps
    pure (TCon "*" ts, concat bs)
  PAnn p te -> do
    (t, bs) <- inferPattern env p
    annotation env te >>= \u -> unify u t
    pure (t, bs)
  PCon c ps -> do
    info <- lookupCon env c
    (args, result) <- instantiateCon info
    unless (length args == length ps) $
      throw ("constructor " ++ c ++ " expects " ++ show (length args) ++ " argument(s)")
    bs <- forM (zip args ps) $ \(a, p) -> do
      (t, b) <- inferPattern env p
      unify a t
      pure b
    pure (result, concat bs)

analyse :: TypeEnv -> [Pattern] -> Infer ()
analyse env = mapM_ warn . checkPatterns env

infer :: TypeEnv -> Expr -> Infer Type
infer env = \case
  ELoc p e -> do
    old <- gets here
    modify (\s -> s { here = p })
    t <- infer env e
    modify (\s -> s { here = old })
    pure t
  EInt _ -> pure tInt
  EStr _ -> pure tString
  EVar n -> case Map.lookup n (values env) of
    Just s  -> instantiate s
    Nothing -> throw ("unbound variable " ++ n)
  ECon c -> do
    (args, result) <- lookupCon env c >>= instantiateCon
    pure (foldr fn result args)
  ETuple es -> TCon "*" <$> mapM (infer env) es
  EApp f x -> do
    tf <- infer env f
    tx <- infer env x
    r <- fresh
    prune tf >>= \case
      TCon "->" [a, b] -> unify a tx >> unify b r
      _                -> unify (fn tx r) tf
    pure r
  ELam p body -> do
    (tp, bs) <- inferPattern env p
    distinct (map fst bs)
    analyse env [p]
    tb <- infer (extend [ (n, Forall [] t) | (n, t) <- bs ] env) body
    pure (fn tp tb)
  ELet b body -> do
    bs <- inferBind env b
    infer (extend bs env) body
  EIf c a b -> do
    infer env c >>= unify tBool
    ta <- infer env a
    infer env b >>= unify ta
    pure ta
  EMatch scrutinee as -> do
    ts <- infer env scrutinee
    result <- fresh
    forM_ as $ \(p, body) -> do
      (tp, bs) <- inferPattern env p
      unify ts tp
      distinct (map fst bs)
      infer (extend [ (n, Forall [] t) | (n, t) <- bs ] env) body >>= unify result
    analyse env (map fst as)
    pure result
  EAnn e te -> do
    expected <- annotation env te
    infer env e >>= unify expected
    pure expected

inferBind :: TypeEnv -> Bind -> Infer [(Name, Scheme)]
inferBind env = \case
  NonRec p e -> do
    bs <- enterLevel $ do
      te <- infer env e
      (tp, bs) <- inferPattern env p
      unify tp te
      pure bs
    distinct (map fst bs)
    analyse env [p]
    forM bs $ \(n, t) -> (,) n <$> generalize t
  Rec defs -> do
    let names = map fst defs
    distinct names
    ts <- enterLevel $ do
      ts <- mapM (const fresh) defs
      let env' = extend [ (n, Forall [] t) | (n, t) <- zip names ts ] env
      zipWithM_ (\t (_, e) -> infer env' e >>= unify t) ts defs
      pure ts
    zip names <$> mapM generalize ts

declareTypes :: TypeEnv -> [TypeDef] -> Infer TypeEnv
declareTypes env defs = do
  distinct (map typeName defs)
  distinct (concatMap (map fst . typeCons) defs)
  forM_ defs $ \d -> do
    when (Map.member (typeName d) (types env)) $
      throw ("type " ++ typeName d ++ " is already defined")
    forM_ (typeCons d) $ \(c, _) ->
      when (Map.member c (cons env)) $
        throw ("constructor " ++ c ++ " is already defined")
  -- All names are in scope first, so definitions may be mutually recursive.
  let known = foldr (\d -> Map.insert (typeName d) (length (typeParams d)))
                    (types env) defs
  infos <- forM defs $ \d -> do
    distinct (typeParams d)
    let ids      = [0 .. length (typeParams d) - 1]
        params   = zip (typeParams d) (map TVar ids)
        result   = TCon (typeName d) (map TVar ids)
        siblings = [ (c, maybe 0 (const 1) a) | (c, a) <- typeCons d ]
        var v    = maybe (throw ("unbound type variable '" ++ v)) pure (lookup v params)
    forM (zip [0 ..] (typeCons d)) $ \(tag, (c, arg)) -> do
      args <- mapM (fromTypeExpr known var) (maybe [] pure arg)
      pure (c, ConInfo ids args result tag siblings)
  pure env { types = known, cons = foldr (uncurry Map.insert) (cons env) (concat infos) }

checkDecl :: TypeEnv -> Decl -> Either TypeError Checked
checkDecl env d = do
  (result, final) <- runStateT run (InferState 1000 IntMap.empty 0 start Map.empty [])
  let (env', names) = result
  pure (Checked env' names (warnings final))
  where
    start = case d of
      DType p _ -> p
      DLet p _  -> p
      DExpr p _ -> p
    run = case d of
      DType _ defs -> (\e -> (e, [])) <$> declareTypes env defs
      DLet _ b -> do
        bs <- inferBind env b
        pure (extend bs env, [ (n, t) | (n, Forall _ t) <- bs ])
      DExpr _ e -> do
        t <- enterLevel (infer env e) >>= zonk
        pure (env, [("-", t)])
