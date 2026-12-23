{-# LANGUAGE LambdaCase #-}
module Main (main) where

import Control.Exception
import Control.Monad
import Data.List (isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe, isJust)
import System.Environment
import System.Exit
import System.IO

import Eval (RuntimeError (..))
import Infer (Checked (..))
import Session
import Types

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  session <- newSession
  getArgs >>= \case
    []              -> banner >> repl session
    ["run", file]   -> withFile' file (runSource session)
    ["check", file] -> withFile' file (checkSource session)
    _ -> die "usage: hindley [run FILE | check FILE]"
  where
    banner = putStrLn "Hindley: a small ML with type inference. Type :help for help."
    withFile' file k = readFile file >>= k >>= \ok -> unless ok exitFailure

runSource :: Session -> String -> IO Bool
runSource session src = case load session src of
  Left err       -> complain err >> pure False
  Right (_, run) -> isJust <$> guarded (run (mapM_ complain . outWarnings))

checkSource :: Session -> String -> IO Bool
checkSource session src = case load session src of
  Left err -> complain err >> pure False
  Right (checked, _) -> do
    forM_ checked $ \(_, c) -> do
      forM_ (checkedWarnings c) $ \(p, m) -> complain (renderError "Warning" p m)
      forM_ (checkedNames c) $ \(n, t) -> putStrLn (n ++ " : " ++ prettyType t)
    pure True

complain :: String -> IO ()
complain = hPutStrLn stderr

-- | Run an action, turning runtime failures and Ctrl-C into messages.
guarded :: IO a -> IO (Maybe a)
guarded action =
  (Just <$> action) `catches`
    [ Handler $ \(RuntimeError m) -> report ("Runtime error: " ++ m)
    , Handler $ \case
        StackOverflow -> report "Runtime error: stack overflow"
        UserInterrupt -> report "Interrupted"
        other         -> throwIO other
    ]
  where report m = complain m >> pure Nothing

repl :: Session -> IO ()
repl session = prompt "> " >>= \case
  Nothing -> pure ()
  Just l -> case words l of
    []          -> repl session
    [":quit"]   -> pure ()
    [":q"]      -> pure ()
    [":help"]   -> putStr help >> repl session
    (":type" : _) | Just e <- stripPrefix ":type" l -> do
      either complain putStr (typeOf session e)
      repl session
    [":load", file] ->
      try (readFile file) >>= \case
        Left err  -> complain (show (err :: IOException)) >> repl session
        Right src -> evaluate' src
    _ -> more l >>= maybe (pure ()) evaluate'
  where
    more acc
      | ";;" `isSuffixOf` trimEnd acc = pure (Just acc)
      | otherwise = prompt "| " >>= \case
          Nothing -> pure Nothing
          Just l  -> more (acc ++ "\n" ++ l)
    trimEnd = reverse . dropWhile (`elem` " \t\r") . reverse

    evaluate' src = case load session src of
      Left err -> complain err >> repl session
      Right (_, run) -> guarded (run display) >>= repl . fromMaybe session
    display o = mapM_ complain (outWarnings o) >> mapM_ putStrLn (outLines o)

    prompt p = do
      putStr p
      hFlush stdout
      eof <- isEOF
      if eof then pure Nothing else Just <$> getLine

    help = unlines
      [ "End declarations and expressions with ;;"
      , "  :type EXPR   show the inferred type without evaluating"
      , "  :load FILE   load definitions from a file"
      , "  :quit        leave"
      ]
