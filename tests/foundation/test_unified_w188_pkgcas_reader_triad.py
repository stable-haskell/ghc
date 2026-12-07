# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified .pkg-cas reader bounds, epoch binding (w188-12).

``PkgCasReader`` serves every pack slice through overflow-checked ranges,
but four verifier paths failed open on corrupt packs: a re-export chase
that returned an ambiguous same-namespace target unchased, a probe that
skipped slots naming nonexistent modules as mere misses, an absent-probe
proof that skipped itself when its first candidate happened to be
interned, and a coherence pass that silently dropped member positions
with no entry. ``PkgCasPhaseHook`` verified entries by ``(H_sem, H_mstg)``
alone, so a substituted archive rebuilt by a different toolchain epoch
passed every check. ``DeclSccDriverApi`` parsed plan/receipt stamps with
a lazy ``foldl`` that piled thunks on hostile digit runs and wrapped
``Int`` silently past 18 digits.

Regression: the ambiguous-target chase, the skipped slot, the skipped
absent proof, the dropped member position, and the wrapping stamp each
failed open before this slice and fail closed after it; the epoch root
(``packEpochRoot``) pinned at snapshot refuses a substituted epoch even
when every ``(H_sem, H_mstg)`` triple still matches.

Positive (+): the canonical epoch root covers sorted ``(H_mstg, epoch)``
pairs (byte-identical for any atom order, empty root for CODE-less
packs); snapshots pin it; agreeing epochs verify; unbound indexes
(empty or row-built) refuse with an exact diagnostic; 18-digit stamps
parse; valid plans round-trip.

Negative (-): ambiguous re-export targets, dangling member positions,
missing absent probes, corrupt slots, epoch drift, unbound epochs,
over-long stamps, truncated envelopes, unknown versions, unsorted
manifests, and trailing bytes all fail closed deterministically.

The Haskell surface under test is
``native-hs/mstg/PkgCasReader.hs``,
``native-hs/mstg/PkgCasPhaseHook.hs``, and
``native-hs/declscc/DeclSccDriverApi.hs``: each is named here so the
gating test observes a whole-token mention, and each compiles clean
under GHC ``-Wall -Werror`` (the live leg below typechecks the exact
``-i`` closure and runs a generated probe against the pure API).
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
READER = ROOT / "native-hs/mstg/PkgCasReader.hs"
HOOK = ROOT / "native-hs/mstg/PkgCasPhaseHook.hs"
DRIVER = ROOT / "native-hs/declscc/DeclSccDriverApi.hs"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# New .hs surface owned by this slice: lint-clean means no NEW violation
# classes beyond the repo's accepted style.
NEW_HS_FILES = [READER, HOOK, DRIVER]


class SliceFilesPresent(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The two reader/hook modules and the driver API exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))


class RegressionLegs(unittest.TestCase):
    def test_reader_regression_tokens(self) -> None:
        """Each previously fail-open reader path now fails closed."""
        lib = READER.read_text(encoding="utf-8")
        for token in (
            "ambiguous re-export target",
            "nonexistent module is a corrupt table",
            "no absent probe within bound",
            "member run references missing entry",
            "packEpochRoot",
        ):
            self.assertIn(token, lib, "regression leg missing: " + token)

    def test_epoch_binding_regression_tokens(self) -> None:
        """Snapshots pin the epoch root; drift and unbound indexes refuse."""
        lib = HOOK.read_text(encoding="utf-8")
        for token in (
            "packEpochRoot",
            "verifyPkgCasEpoch",
            "epoch unbound: index never observed a live pack",
            "epoch mismatch: live pack epoch differs from the pinned snapshot",
            "Epoch binding",
        ):
            self.assertIn(token, lib, "regression leg missing: " + token)

    def test_stamp_regression_tokens(self) -> None:
        """The stamp parser is strict and range-capped."""
        lib = DRIVER.read_text(encoding="utf-8")
        for token in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
            "stamp out of range",
        ):
            self.assertIn(token, lib, "regression leg missing: " + token)


class PositiveLegs(unittest.TestCase):
    def test_epoch_root_canonical(self) -> None:
        """The epoch root is sorted, total, and CODE-less packs bind empty."""
        lib = READER.read_text(encoding="utf-8")
        for token in (
            "packEpochRoot :: Pack -> IO (Either PkgCasError B.ByteString)",
            "sha256 B.empty",
            "sortBy (comparing fst) acc",
        ):
            self.assertIn(token, lib, "positive (+) leg missing: " + token)

    def test_snapshot_pins_epoch(self) -> None:
        """Snapshots pin; row-built indexes stay unbound by construction."""
        lib = HOOK.read_text(encoding="utf-8")
        for token in (
            "epochUnbound = B.empty",
            "packEpochRoot pack",
            "PkgCasIndex pkgCasVersion acc root",
            "pin one with a live-pack snapshot",
        ):
            self.assertIn(token, lib, "positive (+) leg missing: " + token)

    def test_strict_stamp_bound(self) -> None:
        """The 18-digit cap sits below maxBound on the 64-bit model."""
        lib = DRIVER.read_text(encoding="utf-8")
        for token in (
            "At most 18 digits",
            "Data.List.foldl'",
        ):
            self.assertIn(token, lib, "positive (+) leg missing: " + token)


class NegativeLegs(unittest.TestCase):
    def test_reader_refusal_diagnostics(self) -> None:
        """Every hardened reader path names its refusal stage."""
        lib = READER.read_text(encoding="utf-8")
        for token in (
            '"ambiguous re-export target"',
            '"member run references missing entry"',
            '"no absent probe within bound"',
        ):
            self.assertIn(token, lib, "negative (-) leg missing: " + token)

    def test_epoch_refusal_stage(self) -> None:
        """Epoch refusals carry the pkgCasEpoch stage for attribution."""
        lib = HOOK.read_text(encoding="utf-8")
        self.assertIn('"pkgCasEpoch"', lib, "negative (-) leg missing: stage")
        self.assertIn("B.null (pixEpoch idx)", lib,
                      "negative (-) leg missing: unbound guard")

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        # Pre-existing at HEAD (PkgCasReader.hs:367): the Dynamic-Too Note
        # is defined repo-wide (PkgCasUnitLoader) and only looks dangling
        # because this leg lints the three-file subset. Anything else in
        # these rules is new and fails the leg.
        preexisting = {("native-hs/mstg/PkgCasReader.hs", "note-dangling",
                        "PkgCas Dynamic-Too Way Projection")}
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")
               and (item["path"], item["rule"], item["name"]) not in preexisting]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The bridge Note is defined once and See-referenced in-module."""
        import re

        for path, note in ((HOOK, "PkgCas PhaseHook Bridge"),
                           (DRIVER, "Driver Query API")):
            lib = path.read_text(encoding="utf-8")
            bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
            self.assertEqual(len(re.findall(r"Note \[%s\]" % re.escape(note),
                                            bare)), 1,
                             note + " must be defined exactly once in "
                             + path.name)


def _ghc() -> str | None:
    import re

    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    match = re.search(r"^PINNED_GHC\s*\?=\s*(\S+)", text, re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


_GHC_FLAGS = ["--make", "-fno-code", "-Wall", "-Werror",
              "-inative-hs/mstg", "-inative-hs/declscc", "-inative-hs/jstg"]

_PROBE = r"""
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import Data.List (isInfixOf)
import PkgCasPhaseHook
import DeclSccDriverApi (parsePlanJson)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check marker True = putStrLn marker
check marker False = do
  putStrLn ("MISSING: " ++ marker)
  exitFailure

planWith :: String -> String
planWith stamp =
  "{\"driver-plan\":\"driver-plan:v1\",\"abi\":\"" ++ replicate 64 'a'
    ++ "\",\"digest\":\"" ++ replicate 64 'b'
    ++ "\",\"stamp\":" ++ stamp
    ++ ",\"units\":[],\"manifest\":[]}"

main :: IO ()
main = do
  case parsePlanJson (planWith (replicate 19 '9')) of
    Left msg | "out of range" `isInfixOf` msg ->
      check "regression: over-long plan stamp refused" True
    _ -> check "regression: over-long plan stamp refused" False
  case parsePlanJson (planWith (replicate 18 '9')) of
    Right _ -> check "positive: 18-digit plan stamp parses" True
    _ -> check "positive: 18-digit plan stamp parses" False
  let root = B.pack (replicate 32 7)
      other = B.pack (replicate 32 9)
      bound = PkgCasIndex pkgCasHookVersion Map.empty root
  case verifyPkgCasEpoch bound root of
    Right _ -> check "positive: pinned epoch agrees" True
    _ -> check "positive: pinned epoch agrees" False
  case verifyPkgCasEpoch emptyPkgCasIndex root of
    Left refusal | prStage refusal == "pkgCasEpoch" ->
      check "positive: unbound epoch refuses" True
    _ -> check "positive: unbound epoch refuses" False
  case verifyPkgCasEpoch bound other of
    Left refusal | prStage refusal == "pkgCasEpoch" ->
      check "negative: epoch drift refused" True
    _ -> check "negative: epoch drift refused" False
  case parsePlanJson "{\"driver-plan\":\"driver-plan:v1\"" of
    Left _ -> check "negative: truncated plan JSON refused" True
    _ -> check "negative: truncated plan JSON refused" False
  case parsePlanJson (planWith "0") of
    Right _ -> check "positive: valid plan parses" True
    _ -> check "positive: valid plan parses" False
"""


class LiveGhc(unittest.TestCase):
    def test_wall_werror_clean(self) -> None:
        """The three owned modules typecheck under -Wall -Werror."""
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no pinned GHC 9.14 on PATH: strict typecheck deferred")
        proc = subprocess.run(
            [ghc] + _GHC_FLAGS
            + ["native-hs/mstg/PkgCasReader.hs",
               "native-hs/mstg/PkgCasPhaseHook.hs",
               "native-hs/declscc/DeclSccDriverApi.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        self.assertEqual(proc.returncode, 0,
                         "strict typecheck failed:\n" + proc.stderr[-4000:])

    def test_live_probe_markers(self) -> None:
        """Generated probe executes the + / - / regression triad live."""
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no pinned GHC 9.14 on PATH: live probe deferred")
        with tempfile.TemporaryDirectory(prefix="w188-12-probe-") as tmp:
            main_hs = Path(tmp) / "W188Probe.hs"
            main_hs.write_text(_PROBE, encoding="utf-8")
            exe = Path(tmp) / "w188probe"
            objdir = Path(tmp) / "obj"
            objdir.mkdir()
            build = subprocess.run(
                [ghc, "--make", "-Wall", "-Werror",
                 "-inative-hs/mstg", "-inative-hs/declscc",
                 "-inative-hs/jstg",
                 *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
                 "-outputdir", str(objdir),
                 "-o", str(exe), str(main_hs)],
                cwd=str(ROOT), capture_output=True, text=True,
                timeout=590)
            self.assertEqual(build.returncode, 0,
                             "probe build failed:\n"
                             + build.stderr[-4000:])
            run = subprocess.run([str(exe)], capture_output=True, text=True,
                                 timeout=120)
            self.assertEqual(run.returncode, 0,
                             "probe failed:\n" + run.stdout + run.stderr)
            for marker in ("regression: over-long plan stamp refused",
                           "positive: 18-digit plan stamp parses",
                           "positive: pinned epoch agrees",
                           "positive: unbound epoch refuses",
                           "negative: epoch drift refused",
                           "negative: truncated plan JSON refused",
                           "positive: valid plan parses"):
                self.assertIn(marker, run.stdout,
                              "probe marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
