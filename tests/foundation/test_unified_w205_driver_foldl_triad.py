#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 205 unified-driver foldl' audit (Goal 0037).

Audit outcome: ``native-hs/driver/MetadataPruneEnvelope.hs``,
``native-hs/driver/MetadataPruneMain.hs`` and
``native-hs/driver/PureJvmWorkloadCorpus.hs`` are already conformant, so
this slice changes no ``.hs`` file. The only strict folds in the owned
paths are qualified ``Text.foldl'`` uses (``Data.Text`` exports
``foldl'`` on both GHC 9.8.4 and 9.14, so no ``Data.List`` import is
needed and adding one would trip ``-Wunused-imports`` under
``-Wall -Werror``); sibling driver modules that fold plain lists use
the ``import qualified Data.List (foldl')`` + ``Data.List.foldl'``
spelling, which compiles cleanly on both toolchains. Zero partial
Prelude calls and zero non-exhaustive matches were found; the strict
build below proves totality rather than asserting it by eye.

INV-QUAL-007 triad mapping:

* regression: no bare ``foldl'`` token (a scratch module using bare
  ``foldl'`` must FAIL to build on the pinned GHC 9.8.4 toolchain,
  proving the hazard the qualified spelling guards against), no
  partial Prelude calls, every fail-closed refusal string present,
  and zero ``.hi``/``.o`` artefacts under ``native-hs/``.
* positive (+): a valid envelope object/array/string decodes exactly,
  escapes decode, the ``fib`` workload resolves with its pinned
  expectation, the 63-workload map agrees with the name list,
  ``nubOrd`` deduplicates, and ``outputAbsent`` accepts a fresh path.
* negative (-): empty, truncated, unsorted-key, duplicate-key,
  leading-zero, fraction, trailing-input, BOM and over-deep-nesting
  envelopes refuse; bad escapes refuse; unknown/empty workload
  selectors resolve to ``Nothing``; ``outputAbsent`` refuses an
  existing path.

The gate compiles the real modules (plus their in-tree driver
closure) with ``ghc --make`` and the strict flag set resolved via
``shutil.which("ghc")``; object files stay in a
``tempfile.TemporaryDirectory()`` via ``-outputdir``/``-hidir``/
``-odir`` so the repository tree keeps zero build artefacts. When no
``ghc`` is on ``PATH`` the live legs skip loudly and the source-scan
legs still run. GHC 9.14 legs apply when that toolchain is present in
the nix environment; this revision pins GHC 9.8.4 behaviour.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ENVELOPE = ROOT / "native-hs" / "driver" / "MetadataPruneEnvelope.hs"
MAIN = ROOT / "native-hs" / "driver" / "MetadataPruneMain.hs"
CORPUS = ROOT / "native-hs" / "driver" / "PureJvmWorkloadCorpus.hs"

SLICE_FILES = (ENVELOPE, MAIN, CORPUS)

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "text",
    "-package", "unix",
]

DRIVER_INCLUDE = ["native-hs/driver", "native-hs/jstg"]

# A bare foldl' token: not preceded by a qualifier dot, a word
# character, or a quote (which would make it Text.foldl', a comment
# mention, or a string fragment). Comments and string literals are
# stripped before scanning.
BARE_FOLDL = re.compile(r"(?<![\w.'])foldl'")

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

EXPECTED_LEGS = 25


def _ghc() -> str | None:
    return shutil.which("ghc")


def _ghc_version() -> str:
    ghc = _ghc()
    if ghc is None:
        return "no-ghc"
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "ghc-version-unknown"
    return proc.stdout.strip() or proc.stderr.strip()


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


PROBE_HS = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import MetadataPruneEnvelope
  ( EnvelopeValue (..)
  , decodeEnvelopeString
  , parseEnvelopeCanonical
  )
import MetadataPruneMain (outputAbsent)
import PureJvmWorkloadCorpus
  ( allWorkloads
  , lookupWorkload
  , nubOrd
  , wEntry
  , wExpect
  , workloadMap
  , workloadNames
  )

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

refusesWith :: String -> Either String a -> Bool
refusesWith needle (Left msg) = needle `isInfixOf` msg
refusesWith _ _ = False

fibExpect :: Bool
fibExpect = case lookupWorkload "fib" of
  Just w -> wExpect w == "75025\n" && wEntry w == "Main.entry"
  Nothing -> False

main :: IO ()
main = do
  t00 <- check "positive-envelope-object"
    (parseEnvelopeCanonical "{\"a\":1,\"b\":true}"
      == Right (EnvelopeObject
        [("a", EnvelopeNumber 1), ("b", EnvelopeBoolean True)])) (0, 0)
  t01 <- check "positive-envelope-array-bool"
    (parseEnvelopeCanonical "[1,false]"
      == Right (EnvelopeArray [EnvelopeNumber 1, EnvelopeBoolean False])) t00
  t02 <- check "positive-envelope-empty-object"
    (parseEnvelopeCanonical "{}" == Right (EnvelopeObject [])) t01
  t03 <- check "positive-envelope-string-value"
    (parseEnvelopeCanonical "{\"s\":\"hi\"}"
      == Right (EnvelopeObject [("s", EnvelopeString "hi")])) t02
  t04 <- check "positive-decode-plain"
    (decodeEnvelopeString "abc" == Right "abc") t03
  t05 <- check "positive-decode-escapes"
    (decodeEnvelopeString "a\\\\b\\u000a" == Right "a\\b\n") t04
  t06 <- check "positive-fib-workload" fibExpect t05
  t07 <- check "positive-corpus-size-63"
    (length workloadNames == 63 && Map.size workloadMap == 63) t06
  t08 <- check "positive-nubOrd-dedups"
    (nubOrd [1, 2, 1, 3, 2 :: Int] == [1, 2, 3]) t07
  t09 <- check "positive-corpus-expect-nonempty"
    (all (not . null . wExpect) allWorkloads) t08
  fresh <- outputAbsent "w205-probe-fresh-output-refusal-check"
  t10 <- check "positive-outputAbsent-fresh" (fresh == Right ()) t09
  t11 <- check "negative-empty-envelope-refuses"
    (isLeft (parseEnvelopeCanonical "")) t10
  t12 <- check "negative-truncated-envelope-refuses"
    (isLeft (parseEnvelopeCanonical "{\"a\":1")) t11
  t13 <- check "negative-unsorted-keys-refuse"
    (refusesWith "keys not sorted"
      (parseEnvelopeCanonical "{\"b\":1,\"a\":1}")) t12
  t14 <- check "negative-duplicate-key-refuses"
    (refusesWith "duplicate key"
      (parseEnvelopeCanonical "{\"a\":1,\"a\":2}")) t13
  t15 <- check "negative-leading-zero-refuses"
    (isLeft (parseEnvelopeCanonical "{\"a\":01}")) t14
  t16 <- check "negative-fraction-refuses"
    (isLeft (parseEnvelopeCanonical "{\"a\":1.5}")) t15
  t17 <- check "negative-trailing-input-refuses"
    (isLeft (parseEnvelopeCanonical "{\"a\":1} ")) t16
  t18 <- check "negative-bom-refuses"
    (isLeft (parseEnvelopeCanonical "\xFEFF{\"a\":1}")) t17
  t19 <- check "negative-deep-nesting-refuses"
    (isLeft (parseEnvelopeCanonical deepInput)) t18
  t20 <- check "negative-bad-escape-refuses"
    (isLeft (decodeEnvelopeString "a\\qb")) t19
  t21 <- check "negative-unknown-workload-refuses"
    (lookupWorkload "no-such-workload-xyz" == Nothing) t20
  t22 <- check "negative-empty-selector-refuses"
    (lookupWorkload "" == Nothing) t21
  existing <- outputAbsent "."
  t23 <- check "negative-outputAbsent-existing-refuses"
    (isLeft existing) t22
  t24 <- check "regression-corpus-map-agrees"
    (all (`Map.member` workloadMap) workloadNames
      && length workloadNames == Map.size workloadMap) t23
  let (p, f) = t24
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w205-probe: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
  where
    deepInput = mconcat (replicate 129 "[") <> mconcat (replicate 129 "]")
"""

BARE_CONTROL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _include_flags() -> list[str]:
    found = []
    for entry in DRIVER_INCLUDE:
        path = ROOT / entry
        if path.is_dir():
            found.append("-i" + str(path))
    return found


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W205Probe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / "w205-probe"
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC toolchain: probe deferred")
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + STRICT_PACKAGES
        + _include_flags()
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir),
           "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        combined = build.stdout + build.stderr
        finished = subprocess.CompletedProcess(
            args=build.args, returncode=build.returncode,
            stdout=combined, stderr="")
        return finished, None
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


def _build_bare_control(tmp: Path) -> subprocess.CompletedProcess[str]:
    src = tmp / "BareFoldlControl.hs"
    src.write_text(BARE_CONTROL_HS, encoding="utf-8")
    objdir = tmp / "obj-control"
    objdir.mkdir(parents=True, exist_ok=True)
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC toolchain: control deferred")
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS + STRICT_PACKAGES
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All three audited modules exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in ((ENVELOPE, "MetadataPruneEnvelope"),
                          (MAIN, "MetadataPruneMain"),
                          (CORPUS, "PureJvmWorkloadCorpus")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))


class RegressionPins(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        """No bare foldl' token: strict folds stay qualified on 9.8.4+9.14."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                BARE_FOLDL.findall(clean), [],
                "bare foldl' in " + path.name)

    def test_zero_partial_prelude(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + path.name)

    def test_fail_closed_refusal_strings_present(self) -> None:
        """Every corrupt/empty-input refusal carries its reason verbatim."""
        text = ENVELOPE.read_text(encoding="utf-8")
        for needle in (
                "V1.1: unexpected end of input",
                "V1.1: trailing input",
                "V1.1: keys not sorted",
                "duplicate key",
                "V1.1: leading zero",
                "V1.1: fraction or exponent",
                "byte-order mark",
                "nesting deeper than 128",
                "V1.1: invalid escaped string"):
            self.assertIn(needle, text, "refusal reason missing: " + needle)
        text = MAIN.read_text(encoding="utf-8")
        for needle in (
                "output path already exists; refusing to overwrite caller data",
                "metadata-prune-transport: refused: "):
            self.assertIn(needle, text, "refusal reason missing: " + needle)
        text = CORPUS.read_text(encoding="utf-8")
        self.assertIn("lookupWorkload", text)
        self.assertIn("Map.lookup", text)

    def test_bare_foldl_fails_on_pinned_toolchain(self) -> None:
        """Failing-first control: bare foldl' does not build on GHC 9.8.4.

        This is the defect the qualified-spelling convention guards
        against (Prelude does not export foldl' before GHC 9.10); the
        control must keep failing so the audit stays load-bearing.
        """
        with tempfile.TemporaryDirectory(prefix="w205-bare-control-") as raw:
            proc = _build_bare_control(Path(raw))
        log = (proc.stdout + proc.stderr)[-4000:]
        self.assertNotEqual(proc.returncode, 0,
                            "bare foldl' unexpectedly built on " + _ghc_version())
        self.assertIn("not in scope", log,
                      "unexpected control failure mode on " + _ghc_version())


class ProbeLive(unittest.TestCase):
    output: str = ""
    returncode: int = -1
    built: bool = False
    build_log: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w205-probe-")
        tmp = Path(cls._tmp.name)
        try:
            finished, binary = _build_probe(tmp)
        except unittest.SkipTest:
            raise
        cls.output = finished.stdout
        cls.returncode = finished.returncode
        cls.built = binary is not None
        cls.build_log = "" if cls.built else finished.stdout[-6000:]

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_probe_builds_strict_clean(self) -> None:
        self.assertTrue(
            self.built,
            "probe failed to build on %s:\n" % _ghc_version() + self.build_log)

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.returncode, 0, "probe failed:\n" + self.output)

    def test_probe_leg_count(self) -> None:
        self.assertIn(
            "unified-w205-probe: %d/%d legs green" % (EXPECTED_LEGS, EXPECTED_LEGS),
            self.output)

    def test_positive_legs_green(self) -> None:
        for leg in (
                "positive-envelope-object",
                "positive-envelope-array-bool",
                "positive-envelope-empty-object",
                "positive-envelope-string-value",
                "positive-decode-plain",
                "positive-decode-escapes",
                "positive-fib-workload",
                "positive-corpus-size-63",
                "positive-nubOrd-dedups",
                "positive-corpus-expect-nonempty",
                "positive-outputAbsent-fresh"):
            self.assertIn("ok - " + leg, self.output,
                          "positive leg missing: " + leg)

    def test_negative_legs_green(self) -> None:
        for leg in (
                "negative-empty-envelope-refuses",
                "negative-truncated-envelope-refuses",
                "negative-unsorted-keys-refuse",
                "negative-duplicate-key-refuses",
                "negative-leading-zero-refuses",
                "negative-fraction-refuses",
                "negative-trailing-input-refuses",
                "negative-bom-refuses",
                "negative-deep-nesting-refuses",
                "negative-bad-escape-refuses",
                "negative-unknown-workload-refuses",
                "negative-empty-selector-refuses",
                "negative-outputAbsent-existing-refuses"):
            self.assertIn("ok - " + leg, self.output,
                          "negative leg missing: " + leg)

    def test_regression_leg_green(self) -> None:
        self.assertIn("ok - regression-corpus-map-agrees", self.output)


class HarnessPortability(unittest.TestCase):
    def test_ghc_resolved_from_path(self) -> None:
        """The harness resolves the toolchain via shutil.which("ghc")."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', text)

    def test_outputdir_inside_tempdir(self) -> None:
        """Object files stay in a TemporaryDirectory via outputdir/hidir/odir."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', text)
        self.assertIn('"-hidir"', text)
        self.assertIn('"-odir"', text)
        self.assertIn("tempfile.TemporaryDirectory", text)

    def test_strict_flag_set_pinned(self) -> None:
        """The strict 9.8.4/9.14 flag set is pinned in this file."""
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ('"-Wall"', '"-Werror"', '"-Wcompat"',
                     '"-Wincomplete-uni-patterns"',
                     '"-Wincomplete-record-updates"',
                     '"-Widentities"', '"-Wredundant-constraints"'):
            self.assertIn(flag, text, "strict flag missing: " + flag)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
