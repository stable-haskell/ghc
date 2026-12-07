# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for stamp-qualified Decl-SCC cutoff (Goal 0037, w184-12).

Audit finding: the granular early-cutoff key was declaration hashes
alone. ``planGranularCutoff`` is target-blind, so an unchanged source
snapshot reused cached binaries across a backend/ABI/epoch switch,
while ``DeclSccAbiCasStore`` correctly missed; and the store trust path
served digest-tampered rows (``lookupEntry`` never rechecked
``sceDigest``), silently accepted trailing bytes after a frozen entry
(``thawEntry`` ignored the envelope suffix), and accepted non-canonical
uppercase digests (``checkSha256Hex`` used ``isHexDigit`` while
``MstgCasHasher.hashToHex`` only ever emits lowercase).

Fix (additive, existing source-only analyses keep compiling):
``cutoffRequiresFullRecompile`` / ``planGranularCutoffForBuild`` in
``native-hs/declscc/DeclSccGranularCutoff.hs`` requalify the cutoff
against the cached and current ``ArtifactABI`` stamps (INV-COMP-008);
``lookupEntry`` enforces the digest recheck, ``thawEntry`` refuses
trailing bytes, and ``checkSha256Hex`` requires lowercase hex.

Regression: a backend switch (jvm25 -> clr10) with identical sources
made the unqualified cutoff reuse everything; the qualified plan
recompiles all SCCs, agreeing with ``planUnitReuse``.

Positive (+): an unchanged stamp keeps the body-only cutoff (exactly
the edited SCC recompiles); an epoch-only drift keeps the cutoff under
``ModeReuseAbi`` (mirroring the store) and escalates to a full
recompile under ``ModeRegenCodegen``; a calling-layer move recompiles
everything; valid digests, roundtrips, and fresh entries verify.

Negative (-): digest-tampered rows miss at lookup, trailing bytes and
truncated envelopes fail closed, uppercase/non-hex digests are refused,
and tampered records never address the cache.

The live leg compiles the embedded ``ProbeCutoff`` Haskell probe
(``-Wall -Werror``) against the real library sources and runs its 21
legs; it skips loudly when no GHC toolchain is present.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
LIB = ROOT / "native-hs/declscc/DeclSccGranularCutoff.hs"
STORE = ROOT / "native-hs/declscc/DeclSccAbiCasStore.hs"
GRAPH = ROOT / "native-hs/declscc/DeclSccGraph.hs"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

EDITED_HS_FILES = [LIB, STORE]


class CutoffQualifierFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The two audited library files exist."""
        for path in EDITED_HS_FILES + [GRAPH]:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The stamp-qualification regression fix is in place."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("cutoffRequiresFullRecompile",
                      "planGranularCutoffForBuild",
                      "Note [Qualified Cutoff Stamp]",
                      "INV-COMP-008",
                      "cutoffRequiresFullRecompile mode cachedTarget"):
            self.assertIn(token, lib, "regression leg missing: " + token)

    def test_target_blind_core_preserved(self) -> None:
        """Additive-only change: existing source-only signatures keep compiling."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("planGranularCutoff ::",
                      "planGranularCutoffExports ::",
                      "granularRecompileSet ::",
                      "granularReuseSet ::"):
            self.assertIn(token, lib, "compat signature missing: " + token)
        store = STORE.read_text(encoding="utf-8")
        for token in ("lookupEntry :: SccStoreKey -> SccCasStore -> Maybe SccCacheEntry",
                      "thawEntry :: B.ByteString -> Either String SccCacheEntry",
                      "verifyEntryDigest :: SccCacheEntry -> Either String ()"):
            self.assertIn(token, store, "compat signature missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) qualifier policy legs: reuse kept, regen escalates."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("Planner.ModeRegenCodegen",
                      "abiBackendEpoch cachedAbi /= ABI.abiBackendEpoch currentAbi",
                      "planGranularCutoffExports graph oldAbi newAbi oldMods newMods",
                      "isLowerHex",
                      "hashToHex' only ever emits lowercase"):
            self.assertIn(token, lib, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: corrupt index rows fail closed."""
        store = STORE.read_text(encoding="utf-8")
        for token in ("sceDigest entry == storeKeyDigest (sceKey entry)",
                      "trailing bytes after entry blobs (refusing corrupt index)",
                      "miss (hence a recompile) rather than a trusted hit"):
            self.assertIn(token, store, "negative (-) leg missing: " + token)
        lib = LIB.read_text(encoding="utf-8")
        self.assertIn("granular ABI hash is not lowercase hex", lib)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags."""
        for path in EDITED_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name)

    def test_no_new_lint_classes(self) -> None:
        """No partial-prelude, flag, or synthetic-emitter findings on slice files."""
        findings, _ = lint.lint_roots(EDITED_HS_FILES + [GRAPH])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_qualified_note_defined_once_and_referenced(self) -> None:
        """The new Note is defined once and See-referenced by the new API."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Qualified Cutoff Stamp\]", bare)), 1,
                         "cutoff Note must be defined exactly once")
        self.assertGreaterEqual(len(re.findall(r"See Note \[Qualified Cutoff Stamp\]", lib)), 2,
                                "new API must See-reference the Note")


PROBE_HS = r"""-- ProbeCutoff: stamp-qualified Decl-SCC cutoff + corrupt CAS index
-- refusal probe for Goal 0037 / w184-12 (INV-COMP-008, INV-QUAL-007).
-- Regression (R): the target-blind cutoff reuses across a backend
-- switch; the qualified cutoff must demand a full rebuild instead,
-- agreeing with the store. Positive (P): an unchanged stamp keeps the
-- body-only cutoff; epoch-only drift is tolerated under reuse and
-- escalates under regen. Negative (N1..N3): tampered digests miss at
-- lookup, trailing bytes are refused, uppercase digests are refused.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as B
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import DeclSccGranularCutoff
  ( DeclAbiRecord (..)
  , GranularPlan
  , checkSha256Hex
  , cutoffRequiresFullRecompile
  , granularRecompileSet
  , granularReuseSet
  , planGranularCutoff
  , planGranularCutoffForBuild
  )
import DeclSccAbiCasStore
  ( SccCacheEntry (..)
  , countRecompile
  , emptyStore
  , freezeEntry
  , insertEntry
  , insertFreshEntry
  , lookupEntry
  , planUnitReuse
  , storeKeyFor
  , thawEntry
  , verifyEntryDigest
  )
import DeclSccToMstg (SccWork (..))
import SurfaceSyntax (Module (..))

hexA :: String
hexA = replicate 64 'a'

hexB :: String
hexB = replicate 64 'b'

hexC :: String
hexC = replicate 64 'c'

tinyGraph :: Map (String, String) [(String, String)]
tinyGraph =
  Map.fromList
    [ (("M", "a"), [(("M", "b"))])
    , (("M", "b"), [])
    ]

oldAbi :: Map (String, String) DeclAbiRecord
oldAbi =
  Map.fromList
    [ (("M", "a"), DeclAbiRecord "a" hexA hexB)
    , (("M", "b"), DeclAbiRecord "b" hexA hexB)
    ]

newBodyAbi :: Map (String, String) DeclAbiRecord
newBodyAbi =
  Map.fromList
    [ (("M", "a"), DeclAbiRecord "a" hexA hexB)
    , (("M", "b"), DeclAbiRecord "b" hexA hexC)
    ]

sampleTarget :: ABI.TargetProfileId
sampleTarget = ABI.TargetProfileId
  { ABI.tpGhcSource = "ghc-9.14"
  , ABI.tpBackend = ABI.TargetJvm25
  , ABI.tpBits = ABI.Bits64
  , ABI.tpPurity = ABI.ProfilePure
  }

sampleAbi :: ABI.ArtifactABI
sampleAbi = ABI.ArtifactABI
  { ABI.abiTarget = sampleTarget
  , ABI.abiWireSchemaHash = ABI.wireSchemaHash "declscc-mstg-3.0"
  , ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v1"]
  , ABI.abiRtsAndPrimopHash = ABI.rtsPrimopHash ["rts=declscc-0.1"]
  , ABI.abiExportedInterfaceHash = ABI.exportedInterfaceHash ["export:declscc:boot"]
  , ABI.abiBackendEpoch = ABI.epochZero
  }

mkWork :: String -> SccWork
mkWork key = SccWork
  { swMembers = []
  , swKey = key
  , swHsem = hexA
  , swHmstg = hexB
  , swBinds = []
  }

sampleEntry :: SccCacheEntry
sampleEntry =
  insertFreshEntry (mkWork "scc:a") sampleTarget sampleAbi Map.empty

clrTarget :: ABI.TargetProfileId
clrTarget = sampleTarget { ABI.tpBackend = ABI.TargetClr10 }

abiCalling2 :: ABI.ArtifactABI
abiCalling2 = sampleAbi
  { ABI.abiCallingAndClosureHash = ABI.callingClosureHash ["closure:layout=v2"] }

epoch2 :: ABI.ArtifactABI
epoch2 = sampleAbi { ABI.abiBackendEpoch = ABI.epochOf "pass-2" }

noMods :: [Module]
noMods = [Module
  { modName = "M"
  , modExports = Nothing
  , modImports = []
  , modDecls = []
  }]

type Tally = IORef (Int, Int)

check :: Tally -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

isLeft :: Either a b -> Bool
isLeft v = case v of
  Left _ -> True
  Right _ -> False

legBaseline :: Tally -> IO ()
legBaseline ref = do
  let plan :: GranularPlan
      plan = planGranularCutoff tinyGraph oldAbi newBodyAbi
  check ref "baseline body-only recompiles exactly b"
    (granularRecompileSet plan == Set.singleton "b")

legTamperedDigest :: Tally -> IO ()
legTamperedDigest ref = do
  let tampered = sampleEntry { sceDigest = replicate 64 '0' }
      store = insertEntry tampered emptyStore
      key = storeKeyFor (mkWork "scc:a") sampleTarget sampleAbi
  check ref "N1 tampered-digest entry refused at lookup"
    (case lookupEntry key store of
      Nothing -> True
      Just _ -> False)
  check ref "control verifyEntryDigest still rejects tamper"
    (isLeft (verifyEntryDigest tampered))
  check ref "control fresh entry verifies"
    (verifyEntryDigest sampleEntry == Right ())

legTrailingBytes :: Tally -> IO ()
legTrailingBytes ref = do
  let framed = freezeEntry sampleEntry `B.append` B.pack [0]
  check ref "N2 trailing bytes after frozen entry refused"
    (isLeft (thawEntry framed))
  check ref "control exact freeze/thaw roundtrips"
    (case thawEntry (freezeEntry sampleEntry) of
      Left _ -> False
      Right back -> sceDigest back == sceDigest sampleEntry)

legUpperHex :: Tally -> IO ()
legUpperHex ref = do
  check ref "N3 uppercase hex digest refused"
    (isLeft (checkSha256Hex (replicate 64 'F')))
  check ref "control lowercase hex digest accepted"
    (checkSha256Hex hexA == Right ())
  check ref "control truncated digest refused"
    (isLeft (checkSha256Hex "abc"))

legQualifierBackend :: Tally -> IO ()
legQualifierBackend ref = do
  let unqualified :: GranularPlan
      unqualified = planGranularCutoff tinyGraph oldAbi oldAbi
  check ref "R unqualified cutoff reuses across backends (hole)"
    (granularRecompileSet unqualified == Set.empty)
  check ref "R qualifier fires on backend switch"
    (cutoffRequiresFullRecompile Planner.ModeReuseAbi
      sampleTarget sampleAbi clrTarget sampleAbi)
  let qualified :: GranularPlan
      qualified = planGranularCutoffForBuild Planner.ModeReuseAbi
        sampleTarget sampleAbi clrTarget sampleAbi
        tinyGraph oldAbi oldAbi noMods noMods
  check ref "R qualified plan recompiles everything on backend switch"
    (granularRecompileSet qualified == Set.fromList ["a", "b"])
  let works = [mkWork "scc:a", mkWork "scc:b"]
      store = foldr insertEntry emptyStore
        [insertFreshEntry w sampleTarget sampleAbi Map.empty | w <- works]
      depGraph = Planner.DependencyGraph
        (Map.fromList [("scc:a", ["scc:b"]), ("scc:b", [])])
      storePlan = planUnitReuse Planner.ModeReuseAbi
        clrTarget sampleAbi depGraph works store
  check ref "R store agrees: cross-backend full recompile"
    (countRecompile storePlan == 2)

legQualifierSameAndLayer :: Tally -> IO ()
legQualifierSameAndLayer ref = do
  check ref "P qualifier quiet on identical stamp"
    (not (cutoffRequiresFullRecompile Planner.ModeReuseAbi
      sampleTarget sampleAbi sampleTarget sampleAbi))
  let qualified :: GranularPlan
      qualified = planGranularCutoffForBuild Planner.ModeReuseAbi
        sampleTarget sampleAbi sampleTarget sampleAbi
        tinyGraph oldAbi newBodyAbi noMods noMods
  check ref "P qualified plan keeps body-only cutoff"
    (granularRecompileSet qualified == Set.singleton "b"
      && Set.member "a" (granularReuseSet qualified))
  check ref "P qualifier fires on calling-layer switch"
    (cutoffRequiresFullRecompile Planner.ModeReuseAbi
      sampleTarget sampleAbi sampleTarget abiCalling2)
  let layerPlan :: GranularPlan
      layerPlan = planGranularCutoffForBuild Planner.ModeReuseAbi
        sampleTarget sampleAbi sampleTarget abiCalling2
        tinyGraph oldAbi oldAbi noMods noMods
  check ref "P layer switch recompiles everything"
    (granularRecompileSet layerPlan == Set.fromList ["a", "b"])

legQualifierEpoch :: Tally -> IO ()
legQualifierEpoch ref = do
  check ref "P reuse mode keeps cutoff on epoch-only drift"
    (not (cutoffRequiresFullRecompile Planner.ModeReuseAbi
      sampleTarget sampleAbi sampleTarget epoch2))
  let kept :: GranularPlan
      kept = planGranularCutoffForBuild Planner.ModeReuseAbi
        sampleTarget sampleAbi sampleTarget epoch2
        tinyGraph oldAbi newBodyAbi noMods noMods
  check ref "P epoch drift under reuse keeps body-only cutoff"
    (granularRecompileSet kept == Set.singleton "b")
  check ref "P regen mode escalates on epoch drift"
    (cutoffRequiresFullRecompile Planner.ModeRegenCodegen
      sampleTarget sampleAbi sampleTarget epoch2)
  let regen :: GranularPlan
      regen = planGranularCutoffForBuild Planner.ModeRegenCodegen
        sampleTarget sampleAbi sampleTarget epoch2
        tinyGraph oldAbi newBodyAbi noMods noMods
  check ref "P epoch drift under regen recompiles everything"
    (granularRecompileSet regen == Set.fromList ["a", "b"])

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  legBaseline ref
  legTamperedDigest ref
  legTrailingBytes ref
  legUpperHex ref
  legQualifierBackend ref
  legQualifierSameAndLayer ref
  legQualifierEpoch ref
  (p, f) <- readIORef ref
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  if f == 0 then exitSuccess else exitFailure
"""


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    # Anchor on the `?=` assignment: recipe lines like
    # `PINNED_GHC="$(PINNED_GHC)" ...` must not match.
    match = re.search(r"^PINNED_GHC\s*\?=\s*(\S+)", text, re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class CutoffProbeLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC toolchain: cutoff probe deferred")
        tmp = Path(tempfile.mkdtemp(prefix="w184-12-cutoff-"))
        cls._tmp = tmp
        (tmp / "ProbeCutoff.hs").write_text(PROBE_HS, encoding="utf-8")
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts",
             "-hide-all-packages",
             "-package", "base", "-package", "bytestring", "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
             "-main-is", "Main", str(tmp / "ProbeCutoff.hs"),
             "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        if build.returncode != 0:
            raise AssertionError("probe build failed:\n" + build.stderr[-4000:])
        run = subprocess.run(
            [str(tmp / "probe"), "+RTS", "-N2", "-RTS"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        cls._returncode = run.returncode
        cls._output = run.stdout + run.stderr

    def test_live_tally_clean(self) -> None:
        """All 21 probe legs green under -Wall -Werror."""
        self.assertEqual(self._returncode, 0, "probe failed:\n" + self._output[-4000:])
        match = re.search(r"probe passed (\d+) failed (\d+)", self._output)
        self.assertIsNotNone(match, "missing tally in probe output")
        assert match is not None
        self.assertEqual(match.group(2), "0", "probe failures:\n" + self._output)
        self.assertEqual(match.group(1), "21", "leg count regressed:\n" + self._output)

    def test_live_regression_leg_markers(self) -> None:
        """Regression: qualified cutoff refuses cross-backend reuse."""
        for marker in ("R qualifier fires on backend switch",
                       "R qualified plan recompiles everything on backend switch",
                       "R store agrees: cross-backend full recompile"):
            self.assertIn(marker, self._output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+): cutoff kept on identical stamps and reuse epochs."""
        for marker in ("P qualified plan keeps body-only cutoff",
                       "P layer switch recompiles everything",
                       "P epoch drift under reuse keeps body-only cutoff",
                       "P epoch drift under regen recompiles everything"):
            self.assertIn(marker, self._output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-): corrupt index rows and digests fail closed."""
        for marker in ("N1 tampered-digest entry refused at lookup",
                       "N2 trailing bytes after frozen entry refused",
                       "N3 uppercase hex digest refused"):
            self.assertIn(marker, self._output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
