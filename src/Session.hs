-- | Glue between parsing, checking and evaluation.
module Session
  ( Session (..), Outcome (..), newSession, load, typeOf, renderError
  ) where

import Control.Monad
import qualified Data.Map as Map
import Env
import Eval
import Infer
import Parser
import Stdlib
import Syntax
import Types

data Session = Session { typeEnv :: TypeEnv, runtime :: Runtime }

-- | What one declaration produced, ready to be shown.
data Outcome = Outcome
  { outWarnings :: [String]
  , outLines    :: [String]
  }

renderError :: String -> Pos -> String -> String
renderError kind (Pos l c) msg =
  kind ++ " at line " ++ show l ++ ", column " ++ show c ++ ": " ++ msg

-- | Parse and type-check a whole source text before running any of it.
check :: TypeEnv -> String -> Either String (TypeEnv, [(Decl, Checked)])
check env0 src = do
  decls <- either (Left . uncurry (renderError "Syntax error")) Right (parseProgram src)
  foldM step (env0, []) decls >>= \(env, done) -> pure (env, reverse done)
  where
    step (env, done) d = case checkDecl env d of
      Left (TypeError p m) -> Left (renderError "Type error" p m)
      Right c              -> Right (checkedEnv c, (d, c) : done)

-- | Returns the new session and an action that evaluates each declaration.
load :: Session -> String -> Either String ([(Decl, Checked)], (Outcome -> IO ()) -> IO Session)
load session src = do
  (env, checked) <- check (typeEnv session) src
  let run emit = do
        rt <- foldM (step emit) (runtime session) checked
        pure (Session env rt)
  pure (checked, run)
  where
    step emit rt (d, c) = do
      (rt', ls) <- execute rt d c
      _ <- emit (Outcome (map warning (checkedWarnings c)) ls)
      pure rt'
    warning (p, m) = renderError "Warning" p m

execute :: Runtime -> Decl -> Checked -> IO (Runtime, [String])
execute rt d c = case d of
  DType _ defs -> do
    let new = [ (name, (tag, maybe 0 (const 1) arg))
              | def <- defs, (tag, (name, arg)) <- zip [0 ..] (typeCons def) ]
    pure ( rt { tags = foldr (uncurry Map.insert) (tags rt) new }
         , [ "type " ++ typeName def | def <- defs ] )
  DLet _ b -> do
    bs <- evalBind rt b
    let rt' = rt { bound = foldr (uncurry Map.insert) (bound rt) bs }
        shown (n, t) =
          "val " ++ n ++ " : " ++ prettyType t ++ " = "
            ++ maybe "?" showValue (Map.lookup n (bound rt'))
    pure (rt', map shown (checkedNames c))
  DExpr _ e -> do
    v <- eval rt e
    pure (rt, [ "- : " ++ prettyType t ++ " = " ++ showValue v | (_, t) <- checkedNames c ])

typeOf :: Session -> String -> Either String String
typeOf session src = do
  e <- either (Left . uncurry (renderError "Syntax error")) Right (parseExpression src)
  case checkDecl (typeEnv session) (DExpr (Pos 1 1) e) of
    Left (TypeError p m) -> Left (renderError "Type error" p m)
    Right c              -> Right (unlines [ prettyType t | (_, t) <- checkedNames c ])

newSession :: IO Session
newSession =
  case load (Session initialEnv initialRuntime) stdlib of
    Left err       -> ioError (userError ("standard library: " ++ err))
    Right (_, run) -> run (const (pure ()))
