module Main (main) where

import Control.Exception
import Control.Monad
import Data.IORef
import Data.List (isInfixOf)
import System.Exit

import Eval (RuntimeError (..))
import Session

data Expect = Gives String | Fails String

-- | Everything the program prints back, or the first error.
runProgram :: Session -> String -> IO String
runProgram session src = case load session src of
  Left err -> pure err
  Right (_, run) -> do
    out <- newIORef []
    let emit o = modifyIORef out (++ outWarnings o ++ outLines o)
    result <- try (run emit)
    seen <- unlines <$> readIORef out
    pure $ case result of
      Left (RuntimeError m) -> seen ++ "Runtime error: " ++ m
      Right _               -> seen

cases :: [(String, Expect)]
cases =
  [ ("fun x -> x", Gives "'a -> 'a = <fun>")
  , ("fun f g x -> f (g x)", Gives "('a -> 'b) -> ('c -> 'a) -> 'c -> 'b")
  , ("let id x = x in (id 1, id true)", Gives "int * bool = (1, true)")
  , ("map", Gives "('a -> 'b) -> 'a list -> 'b list")
  , ("fold_left", Gives "('a -> 'b -> 'a) -> 'a -> 'b list -> 'a")
  , ("let rec fact n = if n = 0 then 1 else n * fact (n - 1) ;; fact 20",
      Gives "int = 2432902008176640000")
  , ("sum (map (fun x -> x * x) [1; 2; 3])", Gives "int = 14")
  , ("map Some [1; 2]", Gives "int option list = [Some 1; Some 2]")
  , ("fold_left (+) 0 (range 1 100)", Gives "int = 5050")
  , ("2 + 3 * 4 - 1", Gives "int = 13")
  , ("[1] @ [2] = [1; 2] && 1 < 2", Gives "bool = true")
  , ("type ('k, 'v) entry = E of 'k * 'v ;; E (1, \"a\")",
      Gives "(int, string) entry = E (1, \"a\")")
    -- static errors
  , ("1 + true", Fails "type mismatch")
  , ("fun x -> x x", Fails "infinite type")
  , ("fun f -> (f 1, f true)", Fails "type mismatch")
  , ("fun x -> let y = x in (y + 1, y ^ \"\")", Fails "type mismatch")
  , ("(fun x -> x : int -> bool)", Fails "type mismatch")
  , ("nope", Fails "unbound variable nope")
  , ("Some 1 2", Fails "type mismatch")
  , ("fun (x, x) -> x", Fails "bound more than once")
  , ("type t = A of missing", Fails "unknown type missing")
  , ("print \"ran\" ;; 1 + \"x\"", Fails "Type error")
    -- pattern analysis
  , ("function Some x -> x", Gives "for example: None")
  , ("function (true, _) -> 1 | (_, true) -> 2", Gives "(false, false)")
  , ("function [] -> 0 | [_] -> 1", Gives "_ :: _ :: _")
  , ("function 0 -> 1 | 1 -> 2", Gives "for example: 2")
  , ("function _ -> 0 | 1 -> 1", Gives "unused match case: 1")
    -- runtime
  , ("1 / 0", Fails "division by zero")
  , ("(fun x -> x) = (fun x -> x)", Fails "cannot compare functions")
  ]

main :: IO ()
main = do
  session <- newSession
  failures <- forM cases $ \(src, expected) -> do
    out <- runProgram session src
    let wanted = case expected of Gives s -> s; Fails s -> s
    if wanted `isInfixOf` out
      then pure 0
      else do
        putStrLn ("FAIL: " ++ src ++ "\n  wanted: " ++ wanted ++ "\n  got: " ++ out)
        pure (1 :: Int)
  let failed = sum failures
  putStrLn (show (length cases - failed) ++ "/" ++ show (length cases) ++ " tests passed")
  unless (failed == 0) exitFailure
