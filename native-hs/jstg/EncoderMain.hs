-- SPDX-License-Identifier: Apache-2.0
-- | CLI: @worker-encode DOC BINDING@. TEST-ONLY harness: the short-name
-- lookup below is NOT a production selection rule. Production
-- integration must select by exact qualified identity with
-- ambiguous/missing refusal; this CLI refuses on ambiguous short
-- names instead of guessing.
--
-- Finds the binding named BINDING in the JSTG document DOC, runs the
-- committed gate-first lowerer ('Lowerer.lowerPlusOneWorker') on that
-- binding value, and prints the EXACT T1 bytes to stdout with NO
-- trailing newline (the grammar forbids newlines; stdout uses
-- 'putStr', never 'putStrLn'). All diagnostics, refusals and usage go
-- to stderr.
--
-- Exit codes: 0 lowered; 1 gate/refusal (emits nothing on stdout),
-- including missing or AMBIGUOUS binding names; 2 usage/parse errors.
-- The binding name is only a lookup key and a transport label: only
-- a gate pass authorizes rendering.
--
-- NOTE: production selection is 'T1Encoder.selectTopWorker' (exact
-- unit+module+name+ns identity over the document top-level bindings
-- array with distinct missing/ambiguous refusal). This CLI
-- intentionally stays a TEST-ONLY short-name harness ('findBinding'
-- below) and must NOT be promoted to a production selection rule.
module Main (main) where

import Jstg.Json (JVal (..), parseJson)
import Lowerer (lowerPlusOneWorker)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError)
import T1Encoder (renderT1, selectTopWorker)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [docPath, "--worker", unit, modName, name, ns] -> runWorker docPath unit modName name ns
    [docPath, binding] -> run docPath binding
    _ -> do
      prog <- getProgName
      hPutStrLn stderr ("usage: " ++ prog ++ " DOC BINDING")
      hPutStrLn stderr ("   or: " ++ prog ++ " DOC --worker UNIT MODULE NAME NS")
      exitWith (ExitFailure 2)

-- | Production selection: exact qualified identity over the document
-- top-level bindings array ('selectTopWorker'), with distinct
-- missing/ambiguous refusal. Same gate-first lowering and exact T1
-- stdout contract as the test harness below.
runWorker :: FilePath -> String -> String -> String -> String -> IO ()
runWorker docPath unit modName name ns = do
  prog <- getProgName
  docVal <- readDoc prog docPath
  entry <-
    case selectTopWorker unit modName name ns docVal of
      Left why -> do
        hPutStrLn stderr (prog ++ ": refused: " ++ why)
        exitWith (ExitFailure 1)
      Right found -> return found
  emit prog name entry

-- | Read and parse the document (shared by both modes).
readDoc :: String -> FilePath -> IO JVal
readDoc prog docPath = do
  content <-
    catchIOError
      (readFile docPath)
      ( \e -> do
          hPutStrLn stderr (prog ++ ": cannot read doc: " ++ show e)
          exitWith (ExitFailure 2)
      )
  case parseJson content of
    Left err -> do
      hPutStrLn stderr (prog ++ ": JSON parse error: " ++ err)
      exitWith (ExitFailure 2)
    Right val -> return val

-- | Gate-first lower and exact-T1 emit (shared by both modes).
emit :: String -> String -> JVal -> IO ()
emit prog label entry = do
  nodes <-
    case lowerPlusOneWorker entry of
      Left why -> do
        hPutStrLn stderr (prog ++ ": refused: " ++ why)
        exitWith (ExitFailure 1)
      Right lowered -> return lowered
  case renderT1 label nodes of
    Left why -> do
      hPutStrLn stderr (prog ++ ": " ++ why)
      exitWith (ExitFailure 1)
    Right line -> do
      putStr line
      exitSuccess

run :: FilePath -> String -> IO ()
run docPath binding = do
  prog <- getProgName
  docVal <- readDoc prog docPath
  entry <-
    case findBinding docVal binding of
      [] -> do
        hPutStrLn stderr (prog ++ ": refused: no binding named " ++ binding)
        exitWith (ExitFailure 1)
      [found] -> return found
      _ -> do
        hPutStrLn stderr (prog ++ ": refused: ambiguous binding name " ++ binding)
        exitWith (ExitFailure 1)
  emit prog binding entry

-- | Collect EVERY binding entry whose @binder.id.name@ equals the
-- wanted name. The caller refuses on zero (missing) or more than one
-- (ambiguous) match: a short name never silently selects. The
-- returned values are whole binding entries (@{binder, rhs, ...}@),
-- which is what the gate consumes.
findBinding :: JVal -> String -> [JVal]
findBinding (JObj kvs) want =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just (JObj bkvs), Just _) ->
      case lookup "id" bkvs of
        Just (JObj ikvs) ->
          case lookup "name" ikvs of
            Just (JStr got) | got == want -> JObj kvs : descend
            _ -> descend
        _ -> descend
    _ -> descend
  where
    descend = concatMap (\(_, v) -> findBinding v want) kvs
findBinding (JArr vs) want = concatMap (`findBinding` want) vs
findBinding _ _ = []
