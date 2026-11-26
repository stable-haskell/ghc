-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, pure unit checks for the v1 frontend producer seed record.
-- Build with: make native-frontend-producer-check-build
-- No processes, no network, no filesystem access.
module Main (main) where

import Control.Exception (throwIO)
import FrontendProducer (emitFrontendProducerSeeds)
import InstalledResources
  ( FrontendProducerSeeds (..), RefusalCode (..), ResourceRefusal (..)
  , parseFrontendProducerSeeds, refusalExitCode )

check :: String -> Bool -> IO ()
check label ok = if ok then putStrLn ("PASS " ++ label)
  else throwIO (userError ("FAIL " ++ label))

expectEmitRefusal :: String -> Either String a -> IO ()
expectEmitRefusal label result = check label $ case result of
  Left _ -> True
  Right _ -> False

expectCode :: String -> RefusalCode -> Either ResourceRefusal a -> IO ()
expectCode label code result = check label $ case result of
  Left refusal -> refusalCode refusal == code && refusalExitCode refusal == 2
  Right _ -> False

shaA :: String
shaA = replicate 64 'a'

rootA, rootB :: String
rootA = "/nix/store/" ++ replicate 32 'a' ++ "-coreutils-9.11"
rootB = "/nix/store/" ++ replicate 32 'b' ++ "-gmp-6.3.0"

manyRoots :: Int -> [String]
manyRoots n =
  ["/nix/store/" ++ replicate 32 'a' ++ "-n" ++ show i | i <- [1 .. n]]

main :: IO ()
main = do
  -- Round-trip: the emitter output is byte-exact and the v1 parser
  -- admits it with the bound identity.
  case emitFrontendProducerSeeds shaA [rootA, rootB] of
    Left err -> throwIO (userError ("FAIL emit good record: " ++ err))
    Right record -> do
      check "emitted record is byte-exact"
        (record == "frontend " ++ shaA ++ "\n" ++ rootA ++ "\n" ++ rootB ++ "\n")
      check "good record round-trips"
        (parseFrontendProducerSeeds "producer" record
          == Right (FrontendProducerSeeds shaA [rootA, rootB]))
  -- Emitter refusals mirror the v1 bounds.
  expectEmitRefusal "emitter short sha refuses"
    (emitFrontendProducerSeeds (take 63 shaA) [rootA])
  expectEmitRefusal "emitter uppercase sha refuses"
    (emitFrontendProducerSeeds (map toUpperA shaA) [rootA])
  expectEmitRefusal "emitter non-store root refuses"
    (emitFrontendProducerSeeds shaA ["/etc/passwd"])
  expectEmitRefusal "emitter zero roots refuses"
    (emitFrontendProducerSeeds shaA [])
  expectEmitRefusal "emitter 65 roots refuse"
    (emitFrontendProducerSeeds shaA (manyRoots 65))
  expectEmitRefusal "emitter blank root refuses"
    (emitFrontendProducerSeeds shaA [""])
  -- Parser refusals pin the same bounds on the reader side.
  expectCode "parser bad sha refuses" MalformedResource
    (parseFrontendProducerSeeds "producer" ("frontend xyz\n" ++ rootA ++ "\n"))
  expectCode "parser non-store root refuses" MalformedResource
    (parseFrontendProducerSeeds "producer"
      ("frontend " ++ shaA ++ "\n/etc/passwd\n"))
  expectCode "parser zero roots refuses" MalformedResource
    (parseFrontendProducerSeeds "producer" ("frontend " ++ shaA ++ "\n"))
  expectCode "parser 65 roots refuse" MalformedResource
    (parseFrontendProducerSeeds "producer"
      (unlines (("frontend " ++ shaA) : manyRoots 65)))
  expectCode "parser blank line refuses" MalformedResource
    (parseFrontendProducerSeeds "producer"
      ("frontend " ++ shaA ++ "\n\n" ++ rootA ++ "\n"))
  putStrLn "PASS frontend-producer checks"

toUpperA :: Char -> Char
toUpperA 'a' = 'A'
toUpperA c = c
