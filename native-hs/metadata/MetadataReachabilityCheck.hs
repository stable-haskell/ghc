-- SPDX-License-Identifier: Apache-2.0
-- | Focused test transport, not a production pruning CLI. Emit one result per
-- canonical fixture, in argv order. Exit 0 means all fixtures were read and
-- decided, including semantic refusals; check_oracle.py must independently
-- compare every result with the protected Python implementation. Unreadable,
-- malformed or oversized fixture transport exits 2, never a semantic PASS.
module Main (main) where

import Control.Exception (IOException, evaluate, try)
import Data.List (sort)
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataReachability (Reachability (..), analyzeReachability)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO
  ( IOMode (ReadMode), hGetContents, hPutStrLn, hSetEncoding
  , hSetNewlineMode, noNewlineTranslation, stderr, utf8, withFile
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    "--analyze" : paths@(_ : _) -> mapM_ analyzeFile paths
    _ -> bad "usage: MetadataReachabilityCheck --analyze FIXTURE.json [...]"

bad :: String -> IO a
bad message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 2)

-- Bound this test transport to 1 Mi characters before forcing the full input.
-- Production UTF-8 byte admission and resource control stay caller obligations.
strictFixture :: FilePath -> IO (Either IOException String)
strictFixture path = try $ withFile path ReadMode $ \handle -> do
  hSetEncoding handle utf8
  hSetNewlineMode handle noNewlineTranslation
  source <- hGetContents handle
  let bounded = take 1048577 source
  _ <- evaluate (length bounded)
  pure bounded

analyzeFile :: FilePath -> IO ()
analyzeFile path = do
  input <- strictFixture path
  source <- case input of
    Left reason -> bad (path ++ ": " ++ show reason)
    Right value
      | length value > 1048576 -> bad (path ++ ": fixture character bound exceeded")
      | otherwise -> pure value
  value <- either (bad . ((path ++ ": ") ++)) pure (parseCanonical source)
  (entry, links) <- case value of
    JObj fields
      | sort (map fst fields) == ["entry", "links"]
      , Just entry <- lookup "entry" fields
      , Just (JArr links) <- lookup "links" fields -> pure (entry, links)
    _ -> bad (path ++ ": fixture must contain exactly entry and links")
  let result = case analyzeReachability entry links of
        Left reason -> JObj [("error", JStr reason), ("status", JStr "refused")]
        Right reached -> JObj
          [ ("reachable", JArr (map JStr (reachableKeys reached)))
          , ("roots", JArr (map JStr (rootKeys reached)))
          , ("status", JStr "ok")
          ]
  putStrLn (renderCanonical result)
