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
  , provenanceTag
  , bundleCliReceipt
  , bundleCliReceiptSelfCheck
  ) where

import Data.List (isPrefixOf)

import BundleCliPath (describeLegsSelection, runLegsCli, splitLegs)
import BundleCliVerify (verifyLegsCli)
import InTreeMstgPipeline (MstgInput (..), SelfCheckItem (..))
import UnifiedBackend (backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..), planUnifiedDriver)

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

-- Note [Unified driver bundle receipt provenance]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The B16 report says WHAT was built; a receipt consumer also needs to
-- know WHICH legs and backends the manifest covers and whether the
-- manifest was vouched for. 'bundleCliReceipt' appends one
-- @provenance:@ line to the report: the leg count, the backend flag of
-- every leg in command-line order (resolved through 'planUnifiedDriver',
-- the same classifier the single-leg path uses, so a spelling is never
-- re-matched here) and @claim=verified@ or @claim=none@. A leg that does
-- not plan to a compile job refuses the whole receipt rather than being
-- omitted: a provenance line naming fewer backends than the manifest
-- covers would be a false receipt. The line is derived only from the
-- argv, so it is as deterministic as the manifest it accompanies. B16
-- 'bundleCliReport' is unchanged; the receipt is a strict extension.
-- Nothing here spawns a process or reads a file.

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
  (_ : _ : _) -> Left "report: repeated --verify-manifest"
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

-- | The provenance line for a bundle argv (verify token already removed):
-- leg count, per-leg backend flags, claim status. @Left@ when a leg does
-- not plan to a compile job. 'Nothing' when not a bundle. Total.
-- See Note [Unified driver bundle receipt provenance].
provenanceTag :: Bool -> [String] -> Maybe (Either String String)
provenanceTag verified args = fmap render (splitLegs args)
  where
    render :: Either String [[String]] -> Either String String
    render (Left refusal) = Left refusal
    render (Right legs) = do
      flags <- mapM legFlag legs
      Right ("provenance: legs=" ++ show (length legs)
        ++ " backends=" ++ commaSep flags
        ++ " claim=" ++ (if verified then "verified" else "none"))
    legFlag :: [String] -> Either String String
    legFlag leg = case planUnifiedDriver leg of
      Left refusal -> Left ("receipt: leg refused: " ++ refusal)
      Right (PlanServeDaemon _) -> Left "receipt: daemon leg in bundle"
      Right (PlanCompileJob job) -> Right (backendFlag (cjBackend job))
    commaSep :: [String] -> String
    commaSep [] = ""
    commaSep (x : xs) = x ++ concatMap (',' :) xs

-- | 'bundleCliReport' plus the provenance line. Same refusals as the
-- report, then any provenance refusal. 'Nothing' when not a bundle.
-- Total. See Note [Unified driver bundle receipt provenance].
bundleCliReceipt
  :: [String] -> [MstgInput] -> [(String, [String])] -> [String]
  -> Maybe (Either String [String])
bundleCliReceipt args inputs deps boot = do
  report <- bundleCliReport args inputs deps boot
  pure $ do
    ls <- report
    case extractVerifyClaim args of
      Left refusal -> Left refusal
      Right (rest, claim) -> case provenanceTag (claim /= Nothing) rest of
        Nothing -> Left "report: not a bundle"
        Just (Left why) -> Left why
        Just (Right tag) -> Right (ls ++ [tag])

-- | Total final line of a report: @""@ on the empty report. A report
-- accepted here is never empty, so the empty case only fails the
-- self-check closed instead of calling partial 'last'.
-- See Note [Unified driver bundle receipt provenance].
finalReportLine :: [String] -> String
finalReportLine [] = ""
finalReportLine [line] = line
finalReportLine (_ : rest) = finalReportLine rest

-- | Offline self-check rows for the receipt layer. Pure and total.
-- See Note [Unified driver bundle receipt provenance].
bundleCliReceiptSelfCheck :: [SelfCheckItem]
bundleCliReceiptSelfCheck =
  [ SelfCheckItem "receipt-names-backends"
      (fmap (fmap finalReportLine) (bundleCliReceipt twoLegs sample deps ["Prelude"])
        == Just (Right "provenance: legs=2 backends=-fjvm,-fclr claim=none"))
  , SelfCheckItem "receipt-marks-verified-claim"
      (fmap (fmap finalReportLine) (bundleCliReceipt (twoLegs ++ [verifyFlag ++ fresh]) sample deps ["Prelude"])
        == Just (Right "provenance: legs=2 backends=-fjvm,-fclr claim=verified"))
  , SelfCheckItem "receipt-refuses-stale-claim"
      (bundleCliReceipt (twoLegs ++ [verifyFlag ++ "manifest: legs=9 key=0 executables=x emitted=0 reused=0"])
         sample deps ["Prelude"] == Just (Left "manifest: stale legs"))
  , SelfCheckItem "receipt-refuses-daemon-leg"
      (fmap (either (const True) (const False))
         (provenanceTag False ["--make", "--and", "--lsp"]) == Just True)
  , SelfCheckItem "receipt-not-a-bundle"
      (bundleCliReceipt ["-fjvm", "Foo.hs"] sample deps ["Prelude"] == Nothing)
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
      Just (Left _) -> ""
      Nothing -> ""

-- | Offline self-check rows. Pure and total.
bundleCliReportSelfCheck :: [SelfCheckItem]
bundleCliReportSelfCheck =
  [ SelfCheckItem "report-plan-and-manifest"
      (fmap (fmap length) (bundleCliReport twoLegs sample deps ["Prelude"]) == Just (Right 4))
  , SelfCheckItem "report-verifies-fresh-claim"
      (fmap (fmap finalReportLine) (bundleCliReport (twoLegs ++ [verifyFlag ++ fresh]) sample deps ["Prelude"])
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
      Just (Left _) -> ""
      Nothing -> ""
