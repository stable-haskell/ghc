#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 209 declscc totality audit (Goal 0037).

Audit outcome: ``native-hs/declscc/DeclSccBootWaveBridge.hs``,
``native-hs/declscc/DeclSccToMstg.hs``,
``native-hs/declscc/GhcParserExtractor.hs``,
``native-hs/declscc/HindleyMilnerTc.hs`` and
``native-hs/declscc/ParallelUnitParser.hs`` carried zero partial
Prelude calls (``head``/``tail``/``init``/``last``/``fromJust``/
``!!``/``read``) but ten lazy ``foldl`` sites (seven in
``HindleyMilnerTc``, three in ``ParallelUnitParser``) plus one
``error`` crash arm in ``GhcParserExtractor.lamToExpr`` (an
unreachable-by-guard catch-all that is now an explicit ``Left``).
This slice ports every fold to the qualified ``Data.List.foldl'``
spelling (with ``import qualified Data.List (foldl')``) and makes the
lambda binder picker total; no other ``.hs`` file is touched.

INV-QUAL-007 triad mapping:

* regression: no bare ``foldl'`` token outside import lines, no lazy
  ``foldl``, no partial Prelude calls, no ``error``/``undefined``,
  every ``foldl'`` qualified as ``Data.List.foldl'``, a failing-first
  control (bare ``foldl'`` does NOT build on GHC 9.8.4, where Prelude
  predates its export, so the qualified spelling stays load-bearing),
  the 207-node boot corpus counts, singleton ``H_mstg`` digests are
  64-hex SHA-256, and a no-op cutover seals with zero recompiles.
* positive (+): a singleton parses, an empty-decl module parses, the
  singleton compiles to exactly one value SCC with deterministic
  ``H_mstg`` bytes, the empty-decl module compiles to zero SCCs, the
  207-node boot plan is non-empty with byte-identical sequential and
  parallel blobs, a body edit invalidates exactly its own SCC, an
  interface edit invalidates a cone larger than one, parallel parses
  return in input order, and the real GHC 9.14 parser extracts the
  same singleton.
* negative (-): empty files, garbage, unbound identifiers, signature
  mismatches, unknown boot edits, regrouped wave schedules, corrupt
  ABI hashes, and GHC-level garbage all refuse with ``Left`` reasons
  (no ``Prelude.head`` exception can escape: any crash would abort
  the probe before its tally line).

The gate compiles all five modules with ``ghc --make -fno-code``
under the strict flag set on BOTH GHC 9.8.4 and GHC 9.14, then
builds and runs a 22-leg probe binary per toolchain (object files
stay in a ``tempfile.TemporaryDirectory()`` via ``-outputdir``/
``-hidir``/``-odir`` so the tree keeps zero build artefacts). Linking
the probe pulls in ``MstgCasHasher`` (OS crypto via CommonCrypto on
macOS, libcrypto on Linux), so ``-optl-lcrypto`` is passed on Linux
only, mirroring ``CAS_CRYPTO_LD``. The probe takes ``--ghc-libdir``
resolved via ``<ghc> --print-libdir`` because a relocated binary
cannot use the session default. When a toolchain family is absent its
legs skip loudly; source-scan legs always run.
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

BRIDGE = ROOT / "native-hs" / "declscc" / "DeclSccBootWaveBridge.hs"
TOMSTG = ROOT / "native-hs" / "declscc" / "DeclSccToMstg.hs"
EXTRACTOR = ROOT / "native-hs" / "declscc" / "GhcParserExtractor.hs"
HMTC = ROOT / "native-hs" / "declscc" / "HindleyMilnerTc.hs"
PARALLEL = ROOT / "native-hs" / "declscc" / "ParallelUnitParser.hs"

SLICE_FILES = (BRIDGE, TOMSTG, EXTRACTOR, HMTC, PARALLEL)

MODULES = {
    BRIDGE: "DeclSccBootWaveBridge",
    TOMSTG: "DeclSccToMstg",
    EXTRACTOR: "GhcParserExtractor",
    HMTC: "HindleyMilnerTc",
    PARALLEL: "ParallelUnitParser",
}

# Modules that legitimately fold strictly (their only folds are
# Data.List.foldl'); the other three must carry no fold token at all.
FOLD_MODULES = (HMTC, PARALLEL)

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
    "-package", "ghc",
    "-package", "ghc-boot",
]

SLICE_INCLUDES = ["native-hs/declscc", "native-hs/mstg", "native-hs/jstg"]

# A bare foldl' token: not preceded by a qualifier dot, a word
# character, or a quote (which would make it Data.List.foldl', a
# comment mention, or a string fragment). Import lines are dropped
# before scanning so the qualifying import itself is not flagged.
BARE_FOLDL = re.compile(r"(?<![\w.'])foldl'")

# A lazy foldl token (foldl not followed by a prime).
LAZY_FOLDL = re.compile(r"(?<![\w.'])foldl(?!')")

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

CRASH = re.compile(r"(?<![\w'])error\b|(?<![\w'])undefined\b")

EXPECTED_LEGS = 22


def strip_noise(src: str, drop_imports: bool = False) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        if drop_imports and re.match(r"\s*import\b", line):
            continue
        out.append(line)
    return "\n".join(out)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _pinned_ghc() -> str | None:
    # PINNED_GHC is a $(or $(wildcard ...), ...) expression: pull the
    # literal /nix/store/.../bin/ghc paths out of it instead.
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    for match in re.finditer(r"/nix/store/[A-Za-z0-9._-]+/bin/ghc", text):
        if Path(match.group(0)).is_file():
            return match.group(0)
    return None


def _candidate_ghcs() -> list[str]:
    seen: list[str] = []
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found and found not in seen:
            seen.append(found)
    pinned = _pinned_ghc()
    if pinned and pinned not in seen:
        seen.append(pinned)
    return seen


def _ghc_family(ghc: str) -> str:
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "unknown"
    out = proc.stdout + proc.stderr
    if "9.8.4" in out:
        return "9.8"
    if "9.14" in out:
        return "9.14"
    return "unknown"


def _resolve_toolchains() -> dict[str, str]:
    """Map toolchain family ('9.8' / '9.14') to its ghc binary."""
    out: dict[str, str] = {}
    for path in _candidate_ghcs():
        family = _ghc_family(path)
        if family in ("9.8", "9.14"):
            out.setdefault(family, path)
    return out


def _ghc_libdir(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--print-libdir"], capture_output=True, text=True,
            timeout=60, cwd=str(ROOT))
    except (OSError, subprocess.SubprocessError):
        return None
    libdir = proc.stdout.strip()
    return libdir or None


def _include_flags() -> list[str]:
    found = []
    for entry in SLICE_INCLUDES:
        path = ROOT / entry
        if path.is_dir():
            found.append("-i" + str(path))
    return found


PROBE_HS = r"""module Main (main) where

import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccBootWaveBridge
  ( BootCutoverReport (..)
  , BootEditKind (..)
  , applyBootEdit
  , bootAbiHashes207
  , bootAbiRecords207
  , bootGraph207
  , bootNodeCount
  , lowerWaveParallel
  , planBootInvalidation
  , planBootWaves
  , renderBootBlob
  , verifyBootCutover
  )
import DeclSccToMstg (DeclUnit (..), SccWork (..), compileModules)
import DeclSccWaveScheduler (waveCount, waveLevels)
import GhcParserExtractor (parseHsUnitGhc)
import ParallelUnitParser (ParseError (..), parseModuleText, parseUnitParallel)
import SurfaceSyntax (Module (..))

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

singletonSrc :: String
singletonSrc = "module M where\nf :: Int\nf = 1\n"

main :: IO ()
main = do
  args <- getArgs
  libdir <- case args of
    ["--ghc-libdir", d] -> return (Just d)
    _ -> do
      hPutStrLn stderr "usage: w209-probe --ghc-libdir <dir>"
      exitFailure
  let parsedSingleton = parseModuleText "M.hs" singletonSrc
  t00 <- check "positive-parse-singleton"
    (case parsedSingleton of
      Right m -> modName m == "M"
      Left _ -> False) (0, 0)
  t01 <- check "positive-parse-empty-decls"
    (case parseModuleText "M.hs" "module M where\n" of
      Right m -> null (modDecls m)
      Left _ -> False) t00
  let compiledSingleton = case parsedSingleton of
        Left _ -> Left "parse failed"
        Right m -> compileModules [m]
  t02 <- check "positive-compile-singleton"
    (case compiledSingleton of
      Right du -> duValueSccCount du == 1
      Left _ -> False) t01
  t03 <- check "positive-hsem-deterministic"
    (case parsedSingleton of
      Left _ -> False
      Right m -> case (compileModules [m], compileModules [m]) of
        (Right a, Right b) ->
          not (null (duSccWork a))
          && map swHmstg (duSccWork a) == map swHmstg (duSccWork b)
        _ -> False) t02
  t04 <- check "positive-compile-empty-decls"
    (case parseModuleText "M.hs" "module M where\n" of
      Right m -> case compileModules [m] of
        Right du -> duValueSccCount du == 0
        Left _ -> False
      Left _ -> False) t03
  let bootPlan = planBootWaves
  t05 <- check "positive-boot-plan-nonempty"
    (case bootPlan of
      Right plan -> waveCount plan > 0
      Left _ -> False) t04
  t06 <- check "positive-boot-blob-agrees"
    (case bootPlan of
      Right plan ->
        renderBootBlob plan bootAbiHashes207
        == lowerWaveParallel plan bootAbiHashes207 (waveLevels plan)
      Left _ -> False) t05
  t07 <- check "positive-boot-body-edit-singleton"
    (case applyBootEdit BootBodyEdit "Pkg00.d00" bootAbiRecords207 of
      Right new ->
        planBootInvalidation bootGraph207 bootAbiRecords207 new
        == Right (Set.singleton "Pkg00.d00")
      Left _ -> False) t06
  t08 <- check "positive-boot-interface-cone"
    (case applyBootEdit BootInterfaceEdit "Pkg00.d00" bootAbiRecords207 of
      Right new -> case planBootInvalidation bootGraph207 bootAbiRecords207 new of
        Right inv -> Set.size inv > 1 && Set.member "Pkg00.d00" inv
        Left _ -> False
      Left _ -> False) t07
  par <- parseUnitParallel
    [("A.hs", "module A where\na = 1\n"), ("B.hs", "module B where\nb = 2\n")]
  t09 <- check "positive-parallel-parse-order"
    (case par of
      [Right ma, Right mb] -> modName ma == "A" && modName mb == "B"
      _ -> False) t08
  gext <- parseHsUnitGhc libdir [("M.hs", singletonSrc)]
  t10 <- check "positive-ghc-extractor-singleton"
    (case gext of
      Right [b] -> modName b == "M"
      _ -> False) t09
  t11 <- check "negative-empty-file-refuses"
    (case parseModuleText "E.hs" "" of
      Left e -> "empty file" `isInfixOf` peMsg e
      Right _ -> False) t10
  t12 <- check "negative-garbage-refuses"
    (isLeft (parseModuleText "M.hs" "module M where\nf = = =\n")) t11
  t13 <- check "negative-unbound-refuses"
    (case parseModuleText "M.hs" "module M where\nf = g\n" of
      Right m -> case compileModules [m] of
        Left msg -> "resolve" `isInfixOf` msg
        Right _ -> False
      Left _ -> False) t12
  t14 <- check "negative-sig-mismatch-refuses"
    (case parseModuleText "M.hs" "module M where\nf :: Bool\nf = 1\n" of
      Right m -> isLeft (compileModules [m])
      Left _ -> False) t13
  t15 <- check "negative-boot-unknown-edit-refuses"
    (case applyBootEdit BootBodyEdit "Nope.x" bootAbiRecords207 of
      Left msg -> "unknown declaration" `isInfixOf` msg
      Right _ -> False) t14
  t16 <- check "negative-boot-regroup-refuses"
    (case bootPlan of
      Right plan -> case lowerWaveParallel plan bootAbiHashes207 [] of
        Left msg -> "regroups" `isInfixOf` msg
        Right _ -> False
      Left _ -> False) t15
  t17 <- check "negative-corrupt-boot-hash-refuses"
    (case bootPlan of
      Right plan ->
        isLeft (renderBootBlob plan (Map.insert "Pkg00.d00" "zzz" bootAbiHashes207))
      Left _ -> False) t16
  gbad <- parseHsUnitGhc libdir [("B.hs", "module M where\nf = = =\n")]
  t18 <- check "negative-ghc-garbage-refuses" (isLeft gbad) t17
  t19 <- check "regression-boot-corpus-207"
    (Map.size bootGraph207 == 207
      && Map.size bootAbiRecords207 == 207
      && bootNodeCount == 207) t18
  t20 <- check "regression-singleton-hmstg-sha256"
    (case compiledSingleton of
      Right du -> not (null (duSccWork du))
        && all (\w -> length (swHmstg w) == 64) (duSccWork du)
      Left _ -> False) t19
  t21 <- check "regression-cutover-noop-empty"
    (case bootPlan of
      Right plan -> case verifyBootCutover plan bootAbiHashes207
                         (waveLevels plan) bootGraph207
                         bootAbiRecords207 bootAbiRecords207 Set.empty of
        Right rep -> bcrWaves rep == waveCount plan
        Left _ -> False
      Left _ -> False) t20
  let (p, f) = t21
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w209-probe: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
"""

BARE_CONTROL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _build_strict(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS + STRICT_PACKAGES
        + _include_flags()
        + [str(path) for path in SLICE_FILES]
        + ["-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )


def _build_bare_control(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    src = tmp / "BareFoldlControl.hs"
    src.write_text(BARE_CONTROL_HS, encoding="utf-8")
    objdir = tmp / "obj-control"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS + STRICT_PACKAGES
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )


def _build_probe(ghc: str, tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W209Probe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / "w209-probe"
    # MstgCasHasher links OS crypto (CommonCrypto on macOS, libcrypto
    # on Linux): mirror CAS_CRYPTO_LD from the root Makefile.
    crypto = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + STRICT_PACKAGES
        + _include_flags()
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)]
        + crypto
        + ["-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        combined = build.stdout + build.stderr
        finished = subprocess.CompletedProcess(
            args=build.args, returncode=build.returncode,
            stdout=combined, stderr="")
        return finished, None
    libdir = _ghc_libdir(ghc)
    if libdir is None:
        finished = subprocess.CompletedProcess(
            args=build.args, returncode=1,
            stdout="no --print-libdir for " + ghc, stderr="")
        return finished, None
    run = subprocess.run(
        [str(binary), "--ghc-libdir", libdir],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All five audited modules exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in MODULES.items():
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))


class RegressionPins(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        """No bare foldl' token: strict folds stay qualified on 9.8.4+9.14."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"),
                                drop_imports=True)
            self.assertEqual(
                BARE_FOLDL.findall(clean), [],
                "bare foldl' in " + path.name)

    def test_zero_lazy_foldl(self) -> None:
        """No lazy foldl token anywhere in the five modules."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"),
                                drop_imports=True)
            self.assertEqual(
                LAZY_FOLDL.findall(clean), [],
                "lazy foldl in " + path.name)

    def test_qualified_foldl_prime_spelling(self) -> None:
        """Folding modules import it qualified; the rest fold nothing."""
        for path in FOLD_MODULES:
            text = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", text,
                          "missing qualified import: " + path.name)
            code = strip_noise(text, drop_imports=True)
            self.assertGreater(len(re.findall(r"Data\.List\.foldl'", code)), 0,
                               "unused qualified import: " + path.name)
        for path in SLICE_FILES:
            if path in FOLD_MODULES:
                continue
            code = strip_noise(path.read_text(encoding="utf-8"),
                               drop_imports=True)
            self.assertEqual(re.findall(r"foldl", code), [],
                             "unexpected fold in " + path.name)

    def test_zero_partial_prelude(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + path.name)

    def test_zero_error_undefined(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                CRASH.findall(clean), [],
                "crash call in " + path.name)

    def test_fail_closed_refusal_strings_present(self) -> None:
        """Every corrupt/empty-input refusal carries its reason verbatim."""
        needles = {
            BRIDGE: (
                "boot bridge: edit targets an unknown declaration",
                "boot bridge: missing lowering hash",
                "regroups the canonical waves",
                "inverts the canonical wave order",
                "body-pull set is not exactly the direct refs",
            ),
            TOMSTG: (
                "missing checked scheme",
                "duplicate occurrence names",
                "unknown constructor",
            ),
            EXTRACTOR: (
                "outside the DeclSCC subset",
                "GHC.Parser.parseModule failed",
            ),
            HMTC: (
                "type mismatch",
                "occurs check",
            ),
            PARALLEL: (
                "empty file",
                "trailing input",
                "unexpected top-level input",
            ),
        }
        for path, wants in needles.items():
            text = path.read_text(encoding="utf-8")
            for needle in wants:
                self.assertIn(needle, text,
                              "refusal reason missing in " + path.name
                              + ": " + needle)

    def test_bare_foldl_refused_on_ghc98(self) -> None:
        """Failing-first control: bare foldl' must NOT build on GHC 9.8.4.

        Prelude predates the foldl' export there, so the qualified
        spelling the audit mandates is load-bearing on that toolchain
        (on 9.14 the same spelling is a uniformity convention enforced
        by the source scan above).
        """
        toolchains = _resolve_toolchains()
        ghc = toolchains.get("9.8")
        if ghc is None:
            self.skipTest("no GHC 9.8.4 on PATH: bare-foldl control deferred")
        with tempfile.TemporaryDirectory(prefix="w209-bare-control-") as raw:
            assert ghc is not None
            proc = _build_bare_control(ghc, Path(raw))
        log = (proc.stdout + proc.stderr)[-4000:]
        self.assertNotEqual(proc.returncode, 0,
                            "bare foldl' unexpectedly built on 9.8.4")
        self.assertIn("not in scope", log,
                      "unexpected control failure mode on 9.8.4")


class StrictCompile(unittest.TestCase):
    def _check_family(self, family: str) -> None:
        toolchains = _resolve_toolchains()
        ghc = toolchains.get(family)
        if ghc is None:
            self.skipTest("no GHC " + family + " on PATH: strict leg deferred")
        with tempfile.TemporaryDirectory(prefix="w209-strict-") as raw:
            assert ghc is not None
            proc = _build_strict(ghc, Path(raw))
        log = (proc.stdout + proc.stderr)[-6000:]
        self.assertEqual(proc.returncode, 0,
                         "strict -fno-code build failed on GHC "
                         + family + ":\n" + log)

    def test_strict_compile_98(self) -> None:
        self._check_family("9.8")

    def test_strict_compile_914(self) -> None:
        self._check_family("9.14")


POSITIVE_LEGS = (
    "positive-parse-singleton",
    "positive-parse-empty-decls",
    "positive-compile-singleton",
    "positive-hsem-deterministic",
    "positive-compile-empty-decls",
    "positive-boot-plan-nonempty",
    "positive-boot-blob-agrees",
    "positive-boot-body-edit-singleton",
    "positive-boot-interface-cone",
    "positive-parallel-parse-order",
    "positive-ghc-extractor-singleton",
)

NEGATIVE_LEGS = (
    "negative-empty-file-refuses",
    "negative-garbage-refuses",
    "negative-unbound-refuses",
    "negative-sig-mismatch-refuses",
    "negative-boot-unknown-edit-refuses",
    "negative-boot-regroup-refuses",
    "negative-corrupt-boot-hash-refuses",
    "negative-ghc-garbage-refuses",
)

REGRESSION_LEGS = (
    "regression-boot-corpus-207",
    "regression-singleton-hmstg-sha256",
    "regression-cutover-noop-empty",
)


class ProbeLive(unittest.TestCase):
    results: dict[str, tuple[str, int, bool, str]] = {}

    @classmethod
    def setUpClass(cls) -> None:
        toolchains = _resolve_toolchains()
        if "9.8" not in toolchains or "9.14" not in toolchains:
            raise unittest.SkipTest(
                "needs both GHC 9.8.4 and GHC 9.14 on PATH: probe deferred")
        cls._tmpdirs: list[tempfile.TemporaryDirectory[str]] = []
        cls.results = {}
        for family in ("9.8", "9.14"):
            tmp = tempfile.TemporaryDirectory(prefix="w209-probe-")
            cls._tmpdirs.append(tmp)
            finished, binary = _build_probe(toolchains[family], Path(tmp.name))
            cls.results[family] = (
                finished.stdout, finished.returncode,
                binary is not None,
                "" if binary is not None else finished.stdout[-6000:])

    @classmethod
    def tearDownClass(cls) -> None:
        for tmp in getattr(cls, "_tmpdirs", []):
            tmp.cleanup()

    def test_probe_builds_strict_clean(self) -> None:
        for family, (_, _, built, log) in self.results.items():
            self.assertTrue(
                built,
                "probe failed to build on GHC " + family + ":\n" + log)

    def test_probe_runs_green(self) -> None:
        for family, (output, returncode, _, _) in self.results.items():
            self.assertEqual(returncode, 0,
                             "probe failed on GHC " + family + ":\n" + output)

    def test_probe_leg_count(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            self.assertIn(
                "unified-w209-probe: %d/%d legs green" % (EXPECTED_LEGS, EXPECTED_LEGS),
                output, "tally missing on GHC " + family)

    def test_positive_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in POSITIVE_LEGS:
                self.assertIn("ok - " + leg, output,
                              "positive leg missing on GHC " + family
                              + ": " + leg)

    def test_negative_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in NEGATIVE_LEGS:
                self.assertIn("ok - " + leg, output,
                              "negative leg missing on GHC " + family
                              + ": " + leg)

    def test_regression_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in REGRESSION_LEGS:
                self.assertIn("ok - " + leg, output,
                              "regression leg missing on GHC " + family
                              + ": " + leg)


class HarnessPortability(unittest.TestCase):
    def test_ghcs_resolved_from_path(self) -> None:
        """The harness resolves toolchains via shutil.which (plus PINNED_GHC)."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc-9.8.4")', text)
        self.assertIn('shutil.which("ghc-9.14.1")', text)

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

    def test_crypto_flag_wired_for_linux(self) -> None:
        """The MstgCasHasher link pulls -optl-lcrypto on Linux only."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-optl-lcrypto"', text)
        self.assertIn("MstgCasHasher", text)
        self.assertIn("sys.platform", text)

    def test_ghc_libdir_resolved_per_toolchain(self) -> None:
        """The probe takes --ghc-libdir from <ghc> --print-libdir."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"--ghc-libdir"', text)
        self.assertIn('"--print-libdir"', text)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
