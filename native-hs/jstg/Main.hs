-- SPDX-License-Identifier: Apache-2.0
-- | Tiny driver: parse each JSTG document path on the command line and
-- print its header plus one worker-shape line per top-level binding.
module Main (main) where

import Jstg.Json (parseJson)
import Jstg.Model (Doc (..), docWorkerShapes, readDoc)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      prog <- getProgName
      hPutStrLn stderr ("usage: " ++ prog ++ " FILE.jstg.json [FILE...]")
      exitFailure
    files -> do
      failures <- mapM report files
      if or failures then exitFailure else return ()

report :: FilePath -> IO Bool
report path = do
  content <- readFile path
  case parseJson content of
    Left err -> do
      hPutStrLn stderr (path ++ ": JSON parse error: " ++ err)
      return True
    Right val ->
      case readDoc val of
        Left err -> do
          hPutStrLn stderr (path ++ ": JSTG read error: " ++ err)
          return True
        Right doc -> do
          putStrLn ("file: " ++ path)
          putStrLn
            ( "module: " ++ docModuleName doc
                ++ " (unit " ++ docModuleUnit doc ++ ")"
            )
          putStrLn ("format: " ++ docFormat doc ++ " version: " ++ docVersion doc)
          putStrLn ("opt: " ++ docOpt doc)
          putStrLn ("strings: " ++ show (docStrings doc))
          mapM_ (putStrLn . ("worker: " ++)) (docWorkerShapes doc)
          return False
