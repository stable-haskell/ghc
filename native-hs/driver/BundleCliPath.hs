-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B14 of the unified in-process driver: the CLI execution path
-- for multi-target builds. A command line such as
-- @ghc -fjvm Foo.hs --and -fclr Foo.hs@ is split into one argv per leg
-- and handed to the checked bundle assembly. Pure and total: no process
-- delegation and no file reads (INV-COMP-006).
-- See Note [Unified driver bundle CLI path].
module BundleCliPath
  ( legSeparator
  , splitLegs
  , describeLegsSelection
  , runLegsCli
  , bundleCliPathSelfCheck
  ) where

import Data.List (isPrefixOf)

import DriverBundleAssembly (assembleBundleArgv, renderBundleManifest)
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DiagSeverity (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  )
import UnifiedBackend (describeDriverSelection)

-- Note [Unified driver bundle CLI path]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multi-target builds are spelled as several ordinary compiler argvs
-- joined by the single token @--and@. 'splitLegs' cuts on that token
-- only, so every leg keeps exactly the argv the single-target path
-- already classifies ('planUnifiedDriver'); no leg syntax is invented.
-- An empty leg (leading, trailing or doubled separator) is refused
-- rather than skipped, because dropping it would silently build fewer
-- targets than the user asked for. An argv without the separator is not
-- a bundle: 'describeLegsSelection' answers 'Nothing', so the one-leg
-- entrypoints keep their bytes. 'runLegsCli' feeds the legs to the
-- checked assembly (Note [Unified driver bundle assembly]); the CLI
-- adds no semantics beyond the split. Nothing here spawns a process or
-- reads a file.

-- | The token separating legs on the command line.
legSeparator :: String
legSeparator = "--and"

-- | Cut an argv into legs. 'Nothing' when there is no separator (not a
-- bundle); @Just (Left _)@ when any leg is empty. Total.
-- See Note [Unified driver bundle CLI path].
splitLegs :: [String] -> Maybe (Either String [[String]])
splitLegs args
  | legSeparator `notElem` args = Nothing
  | any null legs = Just (Left "bundle: empty leg around --and")
  | otherwise = Just (Right legs)
  where
    legs :: [[String]]
    legs = go args
    go :: [String] -> [[String]]
    go xs = case break (== legSeparator) xs of
      (leg, []) -> [leg]
      (leg, _ : rest) -> leg : go rest

-- | Per-leg plan lines for a bundle argv, without any sources: each leg
-- is classified by the shared single-leg description. 'Nothing' when
-- the argv is not a bundle. Total.
-- See Note [Unified driver bundle CLI path].
describeLegsSelection :: [String] -> Maybe String
describeLegsSelection args = fmap render (splitLegs args)
  where
    render :: Either String [[String]] -> String
    render (Left refusal) = "plan: refuse: " ++ refusal
    render (Right legs) =
      "bundle: legs=" ++ show (length legs) ++ concatMap (\l -> "\n  " ++ describeDriverSelection l) legs

-- | Run a bundle argv through the checked assembly and render the
-- manifest line. 'Nothing' when the argv is not a bundle. Total.
-- See Note [Unified driver bundle CLI path].
runLegsCli
  :: [String] -> [MstgInput] -> [(String, [String])] -> [String]
  -> Maybe (Either DriverDiag String)
runLegsCli args inputs deps boot = fmap run (splitLegs args)
  where
    run :: Either String [[String]] -> Either DriverDiag String
    run (Left refusal) = Left (DriverDiag "cli" DiagError refusal)
    run (Right legs) =
      fmap renderBundleManifest
        (assembleBundleArgv [(l, Nothing) | l <- legs] inputs deps boot)

-- | Offline self-check rows. Pure and total.
bundleCliPathSelfCheck :: [SelfCheckItem]
bundleCliPathSelfCheck =
  [ SelfCheckItem "cli-single-leg-is-not-a-bundle"
      (splitLegs ["-fjvm", "Foo.hs"] == Nothing)
  , SelfCheckItem "cli-splits-two-legs"
      (splitLegs ["-fjvm", "Foo.hs", "--and", "-fclr", "Foo.hs"]
        == Just (Right [["-fjvm", "Foo.hs"], ["-fclr", "Foo.hs"]]))
  , SelfCheckItem "cli-refuses-empty-leg"
      (all refused [["--and", "Foo.hs"], ["Foo.hs", "--and"], ["a", "--and", "--and", "b"]])
  , SelfCheckItem "cli-manifest-names-both-legs"
      (fmap (fmap (isPrefixOf "manifest: legs=2 key=")) (runLegsCli twoLegs sample deps ["Prelude"])
        == Just (Right True))
  , SelfCheckItem "cli-refuses-conflicting-leg"
      (fmap (either ddStage id) (runLegsCli ["-fjvm", "-fclr", "x.hs", "--and", "-fclr", "x.hs"] sample deps ["Prelude"])
        == Just "cli")
  ]
  where
    twoLegs :: [String]
    twoLegs = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]
    sample :: [MstgInput]
    sample = [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    refused :: [String] -> Bool
    refused a = case splitLegs a of
      Just (Left _) -> True
      Just (Right _) -> False
      Nothing -> False
