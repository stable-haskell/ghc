-- SPDX-License-Identifier: Apache-2.0
-- | Test transport only: emit one complete metadata plan/refusal per fixture.
-- Exit 0 means all inputs were decided, not that differential checks passed.
-- check_prune_plan_oracle.py compares the externally sandboxed capture against
-- the unchanged Python prune_program_jar output. No ZIP library is linked here.
module Main (main) where

import Control.Exception (IOException, evaluate, try)
import Data.List (sort)
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPrunePlan (PruneCounts (..), PrunePlan (..), planMetadataPrune)
import MetadataReachability (Reachability (..))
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
    _ -> bad "usage: MetadataPrunePlanCheck --analyze FIXTURE.json [...]"

bad :: String -> IO a
bad message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 2)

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
  result <- case planMetadataPrune entry links of
    Left reason -> pure (JObj [("error", JStr reason), ("status", JStr "refused")])
    Right plan -> either bad pure (planValue plan)
  putStrLn (renderCanonical result)

planValue :: PrunePlan -> Either String JVal
planValue plan = do
  let counts = pruneCounts plan
      reach = planReachability plan
  fields <- mapM number
    [ ("modules", moduleCount counts)
    , ("original_bindings", originalBindings counts)
    , ("kept_bindings", keptBindings counts)
    , ("original_static_defs", originalStaticDefs counts)
    , ("kept_static_defs", keptStaticDefs counts)
    ]
  pure (JObj
    [ ("counts", JObj fields)
    , ("links", JArr (prunedLinks plan))
    , ("reachable", JArr (map JStr (reachableKeys reach)))
    , ("roots", JArr (map JStr (rootKeys reach)))
    , ("status", JStr "ok")
    ])
  where
    -- This finite fixture transport uses the existing canonical JSON number
    -- model. The PURE API's Integer counts have no such artificial bound.
    number (name, n)
      | n >= 0 && n < 2147483648 = Right (name, JNum (fromInteger n))
      | otherwise = Left "test transport count is outside canonical JSON range"
