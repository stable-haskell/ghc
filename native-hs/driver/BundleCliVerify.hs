-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B15 of the unified in-process driver: verification of a
-- multi-target bundle manifest line against the command line that
-- claims to have produced it. The @--and@-joined argv (B14) is re-run
-- through the checked assembly and the claimed line must equal the
-- fresh one; a mismatch names the first field that differs. Pure and
-- total: no process delegation and no file reads (INV-COMP-006).
-- See Note [Unified driver bundle CLI verification].
module BundleCliVerify
  ( ManifestLine (..)
  , parseManifestLine
  , verifyLegsCli
  , bundleCliVerifySelfCheck
  ) where

import Data.List (isPrefixOf)

import BundleCliPath (runLegsCli)
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DiagSeverity (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  )

-- Note [Unified driver bundle CLI verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The manifest line printed by the bundle CLI path is the only artifact
-- a downstream consumer sees. Phase B15 lets that consumer re-check it:
-- 'verifyLegsCli' re-derives the line from the same argv and sources
-- through 'runLegsCli' and refuses unless the claimed line matches.
-- The claimed line is parsed into its space-separated @name=value@
-- fields first, so the refusal can say which field is stale (leg count,
-- key, executables, emitted or reused counts) instead of only "differs".
-- A line that does not parse is refused before any build. The key is a
-- 64-bit cache identity (Note [Unified driver bundle assembly]), so
-- this verifies reproducibility of the receipt, not integrity of the
-- produced files. An argv that is not a bundle answers 'Nothing', like
-- the rest of the CLI path. Nothing here spawns a process or reads a
-- file.

-- | The fields of a manifest line, in line order.
data ManifestLine = ManifestLine
  { mlLegs :: !String
  , mlKey :: !String
  , mlExecutables :: !String
  , mlEmitted :: !String
  , mlReused :: !String
  } deriving (Eq, Show)

-- | Parse @manifest: legs=N key=K executables=E emitted=M reused=R@.
-- Total; 'Nothing' unless exactly those five fields appear in order.
-- See Note [Unified driver bundle CLI verification].
parseManifestLine :: String -> Maybe ManifestLine
parseManifestLine line = case words line of
  ["manifest:", l, k, e, m, r] ->
    ManifestLine <$> field "legs=" l <*> field "key=" k <*> field "executables=" e
      <*> field "emitted=" m <*> field "reused=" r
  _ -> Nothing
  where
    field :: String -> String -> Maybe String
    field prefix s
      | prefix `isPrefixOf` s, v@(_ : _) <- drop (length prefix) s = Just v
      | otherwise = Nothing

-- | Re-derive the manifest line for a bundle argv and compare it with
-- the claimed one. 'Nothing' when the argv is not a bundle. Total.
-- See Note [Unified driver bundle CLI verification].
verifyLegsCli
  :: [String] -> String -> [MstgInput] -> [(String, [String])] -> [String]
  -> Maybe (Either String ())
verifyLegsCli args claimedLine inputs deps boot = fmap check (runLegsCli args inputs deps boot)
  where
    check :: Either DriverDiag String -> Either String ()
    check (Left diag) = Left (show diag)
    check (Right freshLine) = case (parseManifestLine claimedLine, parseManifestLine freshLine) of
      (Nothing, _) -> Left "manifest: malformed claimed line"
      (_, Nothing) -> Left "manifest: malformed fresh line"
      -- Field equality is necessary but not sufficient: the claim
      -- must be the fresh line byte-for-byte. 'parseManifestLine'
      -- goes through 'words', so a claim with doubled spaces, tabs
      -- or a trailing blank would otherwise verify against a line
      -- no producer ever emitted. Byte identity is checked only
      -- after the field rows, so a stale field still names itself.
      (Just c, Just f) -> case firstStale c f of
        Left why -> Left why
        Right () | claimedLine == freshLine -> Right ()
                 | otherwise -> Left "manifest: stale formatting"

    firstStale :: ManifestLine -> ManifestLine -> Either String ()
    firstStale c f = case [n | (n, same) <- rows c f, not same] of
      (n : _) -> Left ("manifest: stale " ++ n)
      [] -> Right ()

    rows :: ManifestLine -> ManifestLine -> [(String, Bool)]
    rows c f =
      [ ("legs", mlLegs c == mlLegs f)
      , ("key", mlKey c == mlKey f)
      , ("executables", mlExecutables c == mlExecutables f)
      , ("emitted", mlEmitted c == mlEmitted f)
      , ("reused", mlReused c == mlReused f)
      ]

-- | Offline self-check rows. Pure and total.
bundleCliVerifySelfCheck :: [SelfCheckItem]
bundleCliVerifySelfCheck =
  [ SelfCheckItem "verify-accepts-fresh-line"
      (verifyLegsCli twoLegs fresh sample deps ["Prelude"] == Just (Right ()))
  , SelfCheckItem "verify-refuses-changed-sources"
      (fmap (either (const "refused") (const "ok"))
         (verifyLegsCli twoLegs fresh [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]] deps ["Prelude"])
        == Just "refused")
  , SelfCheckItem "verify-refuses-malformed-line"
      (verifyLegsCli twoLegs "manifest: legs=2" sample deps ["Prelude"]
        == Just (Left "manifest: malformed claimed line"))
  , SelfCheckItem "verify-not-a-bundle"
      (verifyLegsCli ["-fjvm", "Foo.hs"] fresh sample deps ["Prelude"] == Nothing)
  , SelfCheckItem "verify-empty-leg-refuses"
      (fmap (either (const True) (const False)) (verifyLegsCli ["--and", "Foo.hs"] fresh sample deps ["Prelude"])
        == Just True)
  ]
  where
    twoLegs :: [String]
    twoLegs = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]
    sample :: [MstgInput]
    sample = [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    fresh :: String
    fresh = either (const "") id (maybe (Left (DriverDiag "cli" DiagError "none")) id (runLegsCli twoLegs sample deps ["Prelude"]))
