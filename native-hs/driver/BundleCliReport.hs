-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B16 of the unified in-process driver: one report entrypoint
-- for multi-target bundle command lines. It renders the per-leg plan
-- (B14), the manifest line (B13/B14) and, when the command line carries
-- @--verify-manifest=LINE@, the B15 verification verdict. Pure and
-- total: no process delegation and no file reads (INV-COMP-006).
-- See Note [Unified driver bundle CLI report].
module BundleCliReport
  ( verifyFlag
  , extractVerifyClaim
  , bundleCliReport
  , bundleCliReportSelfCheck
  ) where

import Data.List (isPrefixOf)

import BundleCliPath (describeLegsSelection, runLegsCli)
import BundleCliVerify (verifyLegsCli)
import InTreeMstgPipeline (MstgInput (..), SelfCheckItem (..))

-- Note [Unified driver bundle CLI report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- B14 prints a manifest and B15 can verify one, but a caller had to wire
-- the two by hand. 'bundleCliReport' is the single entry: the optional
-- @--verify-manifest=LINE@ token is removed from the argv BEFORE the
-- legs are split, so it never reaches a leg and cannot change how a leg
-- is classified. A second verify token is refused rather than picking
-- one, and an empty claim is refused (it can only be a forgery or a
-- shell-quoting slip). Without the token the report is plan lines plus
-- the manifest line; with it, the claim is checked first and a stale or
-- malformed claim refuses before any report line is returned, so a
-- consumer never sees a manifest that was not vouched for. An argv that
-- is not a bundle answers 'Nothing', keeping the one-leg entrypoints
-- byte-identical. Nothing here spawns a process or reads a file.

-- | The option carrying a claimed manifest line to verify.
verifyFlag :: String
verifyFlag = "--verify-manifest="

-- | Split the argv into the remaining tokens and the claimed line.
-- @Left@ on a repeated or empty claim. Total.
-- See Note [Unified driver bundle CLI report].
extractVerifyClaim :: [String] -> Either String ([String], Maybe String)
extractVerifyClaim args = case claims of
  [] -> Right (rest, Nothing)
  [c] | null c -> Left "report: empty --verify-manifest claim"
      | otherwise -> Right (rest, Just c)
  _ -> Left "report: repeated --verify-manifest"
  where
    claims :: [String]
    claims = [drop (length verifyFlag) a | a <- args, verifyFlag `isPrefixOf` a]
    rest :: [String]
    rest = [a | a <- args, not (verifyFlag `isPrefixOf` a)]

-- | Plan, manifest and optional verdict for a bundle argv. 'Nothing'
-- when the argv (minus the verify token) is not a bundle. Total.
-- See Note [Unified driver bundle CLI report].
bundleCliReport
  :: [String] -> [MstgInput] -> [(String, [String])] -> [String]
  -> Maybe (Either String [String])
bundleCliReport args inputs deps boot = case extractVerifyClaim args of
  Left refusal -> if any (== "--and") args then Just (Left refusal) else Nothing
  Right (rest, claim) -> do
    plan <- describeLegsSelection rest
    built <- runLegsCli rest inputs deps boot
    pure $ case built of
      Left diag -> Left (show diag)
      Right manifest -> case claim of
        Nothing -> Right (lines plan ++ [manifest])
        Just c -> case verifyLegsCli rest c inputs deps boot of
          Just (Left why) -> Left why
          Just (Right ()) -> Right (lines plan ++ [manifest, "verify: ok"])
          Nothing -> Left "report: not a bundle"

-- | Offline self-check rows. Pure and total.
bundleCliReportSelfCheck :: [SelfCheckItem]
bundleCliReportSelfCheck =
  [ SelfCheckItem "report-plan-and-manifest"
      (fmap (fmap length) (bundleCliReport twoLegs sample deps ["Prelude"]) == Just (Right 4))
  , SelfCheckItem "report-verifies-fresh-claim"
      (fmap (fmap last) (bundleCliReport (twoLegs ++ [verifyFlag ++ fresh]) sample deps ["Prelude"])
        == Just (Right "verify: ok"))
  , SelfCheckItem "report-refuses-stale-claim"
      (bundleCliReport (twoLegs ++ [verifyFlag ++ "manifest: legs=9 key=0 executables=x emitted=0 reused=0"])
         sample deps ["Prelude"] == Just (Left "manifest: stale legs"))
  , SelfCheckItem "report-refuses-repeated-claim"
      (bundleCliReport (twoLegs ++ [verifyFlag ++ "a", verifyFlag ++ "b"]) sample deps ["Prelude"]
        == Just (Left "report: repeated --verify-manifest"))
  , SelfCheckItem "report-refuses-empty-claim"
      (bundleCliReport (twoLegs ++ [verifyFlag]) sample deps ["Prelude"]
        == Just (Left "report: empty --verify-manifest claim"))
  , SelfCheckItem "report-not-a-bundle"
      (bundleCliReport ["-fjvm", "Foo.hs"] sample deps ["Prelude"] == Nothing)
  ]
  where
    twoLegs :: [String]
    twoLegs = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]
    sample :: [MstgInput]
    sample = [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    fresh :: String
    fresh = case runLegsCli twoLegs sample deps ["Prelude"] of
      Just (Right l) -> l
      _ -> ""
