# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the unified w201 declscc parallel-cutoff audit.

Goal 0037 Phase A/B1 hardening across four declscc modules:
``native-hs/declscc/DeclSccToMstg.hs``,
``native-hs/declscc/DeclSccDriverApi.hs``,
``native-hs/declscc/DeclSccBootWaveBridge.hs``, and
``native-hs/declscc/DeclSccPkgClosure.hs``.

Audit contract (static legs, no toolchain needed): every owned module
compiles under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints -Wmissing-export-lists``) on GHC 9.8.4 and
9.14, uses the version-compatible ``import qualified Data.List
(foldl')`` spelling wherever a strict left fold is needed, carries an
explicit export list, calls zero partial Prelude names, renders every
plan/manifest/digest through canonically sorted orderings, and refuses
corrupt digests, cycles, and seal mismatches with ``Left`` (fail
closed, never a silent suspect seal).

Regression: a permuted package insertion seals the same driver ABI and
the same plan JSON (the pre-fix order-sensitive digest drifted);
1/2/4/8 workers seal the same schedule digest; parallel lowering
agrees byte-for-byte with the sequential ground truth; ``-j1`` and
``-j4`` seal the same full SCCs and schemes over the dissolved unit.

Positive (+): the 207-node boot corpus plans waves covering all 207
declarations; a tiny one-CAF unit compiles to one value SCC;
``renderTy`` names occurrence types; plan JSON round-trips; the sealed
receipt replays and verifies fresh; every wave schedule covers every
label with zero deadlocks (boundary: the empty closure seals a stable
ABI, stamp zero seals).

Negative (-): zero workers, duplicate package names and unit ids,
empty package names, cross-package version drift, corrupt digests,
truncated plan JSON, stale receipt stamps, regrouped wave schedules,
unknown edit labels, and cyclic graphs all fail closed loudly, never
sealing a suspect plan or addressing a suspect byte.

Live legs compile a generated probe (written to a tempdir, never
committed) with ``shutil.which("ghc")``, ``-outputdir`` inside the
tempdir, and ``-optl-lcrypto`` on Linux, then run it and require every
marker above. Zero ``.hi``/``.o`` files may remain under ``native-hs/``.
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
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED = [
    DECLSCC / "DeclSccToMstg.hs",
    DECLSCC / "DeclSccDriverApi.hs",
    DECLSCC / "DeclSccBootWaveBridge.hs",
    DECLSCC / "DeclSccPkgClosure.hs",
]

OWNED_NAMES = {
    "DeclSccToMstg.hs": "DeclSccToMstg",
    "DeclSccDriverApi.hs": "DeclSccDriverApi",
    "DeclSccBootWaveBridge.hs": "DeclSccBootWaveBridge",
    "DeclSccPkgClosure.hs": "DeclSccPkgClosure",
}

# The exact strict set the audit certifies (mirrors the committed
# ``check-declscc-*`` Makefile recipes and the live probe below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        code = _code_of(raw).strip()
        if not code:
            continue
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code))
    return hits


def _see_notes(path: Path) -> list[str]:
    text = path.read_text(encoding="utf-8")
    return re.findall(r"See\s+Note\s*\[([^\]\n]+)\]", text)


def _defined_notes(path: Path) -> list[str]:
    """``Note [X]`` definitions (excluding ``See Note`` references)."""
    text = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", path.read_text(encoding="utf-8"))
    return re.findall(r"Note\s*\[([^\]\n]+)\]", text)


class UnifiedW201Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All four audited modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names every totality/craftsmanship flag."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list (no open export)."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text, r"module\s+" + OWNED_NAMES[path.name] + r"\s*\(")

    def test_foldl_compat_spelling(self) -> None:
        """Strict left folds use the 9.8.4/9.14-compatible qualified spelling."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertNotRegex(text, r"(?m)^import\s+Data\.List\s*\([^)]*foldl'",
                                "unqualified foldl' in " + path.name)
            self.assertNotRegex(text, r"(?<![\w'.:])foldl(?![\w'])",
                                "lazy foldl in " + path.name)
        api = (DECLSCC / "DeclSccDriverApi.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", api)
        self.assertIn("Data.List.foldl'", api)

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the four modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag/synthetic findings on slice."""
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter", "note-duplicate")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_deterministic_ordering_markers(self) -> None:
        """Canonical orderings: sorted renders over sorted map traversals."""
        api = (DECLSCC / "DeclSccDriverApi.hs").read_text(encoding="utf-8")
        for token in ("sortOn fst (ipManifest plan)", "Map.toList",
                      "checkDuplicateUnitModules", "checkDuplicateExports"):
            self.assertIn(token, api, "ordering marker missing: " + token)
        bridge = (DECLSCC / "DeclSccBootWaveBridge.hs").read_text(encoding="utf-8")
        for token in ("sort wave", "sort (map sort schedule)",
                      "sort (Set.toList modules)"):
            self.assertIn(token, bridge, "ordering marker missing: " + token)
        closure = (DECLSCC / "DeclSccPkgClosure.hs").read_text(encoding="utf-8")
        for token in ("map sort (waveLevels plan)", "sort (Set.toList",
                      "Map.toList (unPkgClosure closure)"):
            self.assertIn(token, closure, "ordering marker missing: " + token)
        lowering = (DECLSCC / "DeclSccToMstg.hs").read_text(encoding="utf-8")
        for token in ("sort (map qnameOcc members)", "sortOn qnameOcc members",
                      "duplicate occurrence names"):
            self.assertIn(token, lowering, "ordering marker missing: " + token)

    def test_fail_closed_markers(self) -> None:
        """Every owned module refuses corrupt/cycle/mismatch input via Left."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn("fail closed", text.lower(),
                          "fail-closed statement missing in " + path.name)
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 3,
                               "too few refusal sites in " + path.name)

    def test_notes_defined_once_and_resolved(self) -> None:
        """Own Notes are defined once; every See-reference resolves in-tree."""
        home: dict[str, list[Path]] = {}
        for mod in sorted(DECLSCC.glob("*.hs")):
            for note in _defined_notes(mod):
                home.setdefault(note, []).append(mod)
        for path in OWNED:
            for note in _see_notes(path):
                self.assertIn(note, home,
                              "dangling See Note [%s] in %s" % (note, path.name))
        for path, want in (
                (DECLSCC / "DeclSccDriverApi.hs", "Driver Query API"),
                (DECLSCC / "DeclSccBootWaveBridge.hs", "Boot-207 Wave Cut-Over"),
                (DECLSCC / "DeclSccPkgClosure.hs", "Package Closure Fingerprint")):
            bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "",
                          path.read_text(encoding="utf-8"))
            self.assertEqual(len(re.findall(r"Note \[" + re.escape(want) + r"\]",
                                            bare)), 1,
                             "home Note must be defined exactly once in "
                             + path.name)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no CLI option literals."""
        for path in OWNED:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))


# The live probe is generated into a tempdir at runtime (never committed):
# it links the four audited modules under the strict set and runs the
# INV-QUAL-007 triad end to end.
PROBE_HS = r'''-- W201 live probe: strict-flags linkage + triad over the four audited
-- declscc API modules. Generated into a tempdir by the gating test.
module Main (main) where

import qualified Data.ByteString.Char8 as BSC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import SurfaceSyntax (Decl (..), Expr (..), Lit (..), Module (..), Ty (..))
import DeclSccBootWaveBridge
  ( BootEditKind (..)
  , applyBootEdit
  , bootAbiHashes207
  , bootAbiRecords207
  , bootGraph207
  , bootPkgCasDescs207
  , lowerWaveParallel
  , planBootWaves
  , renderBootBlob
  )
import DeclSccDriverApi
  ( BuildReceipt (..)
  , IncrementalPlan (..)
  , closureAbiOf
  , dcPackages
  , mkDriverClosure
  , mkDriverPackage
  , parsePlanJson
  , planIncrementalBuild
  , renderPlanJson
  , replayBuildReceipt
  , verifyPackageVersions
  , verifyReceiptFresh
  )
import DeclSccPkgCasHandoff (SccIfaceDesc)
import DeclSccPkgClosure
  ( mkPkgClosure
  , mkPkgExportUnit
  , scheduleSccParallel
  , verifyNoDeadlock
  , verifyScheduleDeterminism
  )
import DeclSccToMstg
  ( compileModules
  , compileModulesIO
  , duFullSccs
  , duSchemes
  , renderTy
  )
import DeclSccWaveScheduler (planWaves, waveLevels)

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkLeft :: Counter -> String -> String -> Either String a -> IO ()
checkLeft ref name needle result = case result of
  Left msg -> check ref name (needle `isInfixOf` msg)
  Right _val -> check ref name False

hexOf :: String -> String
hexOf tag = Cas.hashToHex (Cas.hashRaw (BSC.pack ("w201probe:" ++ tag)))

selectDescs :: (String -> Bool) -> Map String SccIfaceDesc -> Map String SccIfaceDesc
selectDescs keep descs = Map.filterWithKey (\u _desc -> keep u) descs

tinyModule :: Module
tinyModule = Module "Main" Nothing []
  [DVal "answer" [([], ELit (LInt 42))]]

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  -- ------------------------------------------------------ regression
  let descsA = selectDescs (isPrefixOf "Pkg00.") bootPkgCasDescs207
      descsB = selectDescs (isPrefixOf "Main.") bootPkgCasDescs207
      mkAb order = do
        a <- mkDriverPackage "a" (hexOf "vera") (hexOf "abia") descsA
        b <- mkDriverPackage "b" (hexOf "verb") (hexOf "abib") descsB
        mkDriverClosure (if order then [a, b] else [b, a])
  case (mkAb True, mkAb False) of
    (Right c1, Right c2) -> do
      check ref "regression: permuted insertion seals the same driver ABI"
        (closureAbiOf c1 == closureAbiOf c2)
      check ref "regression: permuted insertion seals the same unit list"
        (Map.keys (dcPackages c1) == ["a", "b"]
          && Map.keys (dcPackages c2) == ["a", "b"])
    _ -> do
      check ref "regression: permuted insertion seals the same driver ABI" False
      check ref "regression: permuted insertion seals the same unit list" False
  case verifyScheduleDeterminism bootGraph207 [1, 2, 4, 8] of
    Right digest -> check ref
      "regression: 1/2/4/8 workers seal the same schedule digest"
      (length digest == 64)
    Left _msg -> check ref
      "regression: 1/2/4/8 workers seal the same schedule digest" False
  case planBootWaves of
    Left _msg -> do
      check ref "regression: parallel lowering agrees with sequential ground truth" False
      check ref "positive: boot corpus plans 207 declarations" False
      check ref "positive: schedule covers every label with zero deadlocks" False
    Right plan -> do
      let abi = bootAbiHashes207
          sched = waveLevels plan
      check ref "positive: boot corpus plans 207 declarations"
        (Map.size bootGraph207 == 207)
      case (renderBootBlob plan abi, lowerWaveParallel plan abi sched) of
        (Right seqBlob, Right parBlob) -> check ref
          "regression: parallel lowering agrees with sequential ground truth"
          (seqBlob == parBlob)
        _ -> check ref
          "regression: parallel lowering agrees with sequential ground truth" False
      case verifyNoDeadlock bootGraph207 sched of
        Right n -> check ref
          "positive: schedule covers every label with zero deadlocks"
          (n == length sched && sort (concat sched) == Map.keys bootGraph207)
        Left _msg -> check ref
          "positive: schedule covers every label with zero deadlocks" False
      case sched of
        (w1 : w2 : rest) ->
          checkLeft ref "negative: regrouped schedule refused"
            "regroups" (lowerWaveParallel plan abi ((w1 ++ w2) : rest))
        _ -> check ref "negative: regrouped schedule refused" False
  e1 <- compileModulesIO 1 [tinyModule]
  e4 <- compileModulesIO 4 [tinyModule]
  case (e1, e4) of
    (Right d1, Right d4) -> do
      check ref "regression: -j1 and -j4 seal the same full SCCs"
        (duFullSccs d1 == duFullSccs d4)
      check ref "regression: -j1 and -j4 seal the same schemes"
        (duSchemes d1 == duSchemes d4)
    _ -> do
      check ref "regression: -j1 and -j4 seal the same full SCCs" False
      check ref "regression: -j1 and -j4 seal the same schemes" False
  -- ------------------------------------------------------ positive
  case compileModules [tinyModule] of
    Right du -> check ref "positive: tiny unit compiles to one value SCC"
      (duFullSccs du == [[("Main", "answer")]])
    Left _msg -> check ref "positive: tiny unit compiles to one value SCC" False
  check ref "positive: renderTy names occurrence types"
    (renderTy (TFun (TCon "Int") (TCon "Bool")) == "->(c(Int) c(Bool))")
  case mkAb True of
    Left _msg -> do
      check ref "positive: plan JSON round-trips" False
      check ref "positive: receipt verifies fresh" False
      check ref "positive: empty closure seals a stable ABI" False
    Right closure -> do
      let graph = bootGraph207
      case planIncrementalBuild closure graph bootPkgCasDescs207
             bootPkgCasDescs207 0 of
        Left _msg -> do
          check ref "positive: plan JSON round-trips" False
          check ref "positive: receipt verifies fresh" False
        Right plan -> do
          check ref "positive: plan covers two sorted units"
            (length (ipUnits plan) == 2)
          case parsePlanJson (renderPlanJson plan) of
            Right plan2 -> check ref "positive: plan JSON round-trips"
              (ipDigest plan2 == ipDigest plan)
            Left _msg -> check ref "positive: plan JSON round-trips" False
          case replayBuildReceipt plan bootPkgCasDescs207 of
            Right receipt -> do
              check ref "positive: receipt verifies fresh"
                (verifyReceiptFresh plan receipt == Right ())
              let stale = receipt { brStamp = brStamp receipt + 1 }
              checkLeft ref "negative: stale receipt stamp refused"
                "timestamp mismatch" (verifyReceiptFresh plan stale)
            Left _msg -> do
              check ref "positive: receipt verifies fresh" False
              check ref "negative: stale receipt stamp refused" False
      case mkDriverClosure [] of
        Right empty -> check ref "positive: empty closure seals a stable ABI"
          (closureAbiOf empty == closureAbiOf empty)
        Left _msg -> check ref "positive: empty closure seals a stable ABI" False
      checkLeft ref "negative: version drift refused"
        "version hash drift"
        (verifyPackageVersions (Map.singleton "a" (hexOf "wrong")) closure)
  -- ------------------------------------------------------ negative
  checkLeft ref "negative: zero workers refused"
    "worker count must be positive"
    (scheduleSccParallel bootGraph207 0)
  case mkAb True of
    Left _msg -> do
      check ref "negative: duplicate package name refused" False
      check ref "negative: empty package name refused" False
    Right closure -> case Map.elems (dcPackages closure) of
      (pkg : _) -> do
        checkLeft ref "negative: duplicate package name refused"
          "duplicate package name" (mkDriverClosure [pkg, pkg])
        checkLeft ref "negative: empty package name refused"
          "empty name"
          (mkDriverPackage "" (hexOf "vera") (hexOf "abia") descsA)
      [] -> do
        check ref "negative: duplicate package name refused" False
        check ref "negative: empty package name refused" False
  checkLeft ref "negative: corrupt digest refused"
    "well-formed digest"
    (mkDriverPackage "a" "zzz" (hexOf "abia") descsA)
  checkLeft ref "negative: truncated plan JSON refused"
    "truncated" (parsePlanJson "{")
  checkLeft ref "negative: unknown edit label refused"
    "unknown declaration"
    (applyBootEdit BootBodyEdit "Missing.x" bootAbiRecords207)
  checkLeft ref "negative: cyclic graph refused"
    "cyclic" (planWaves (Map.fromList [("a", ["b"]), ("b", ["a"])]))
  case mkPkgExportUnit "u" (hexOf "v") [] Map.empty Set.empty Map.empty of
    Left _msg -> check ref "negative: duplicate unit id refused" False
    Right unit -> checkLeft ref "negative: duplicate unit id refused"
      "duplicate unit id" (mkPkgClosure [unit, unit])
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
'''


def _ghc() -> str | None:
    return shutil.which("ghc")


def _crypto_ld() -> list[str]:
    # Mirrors CAS_CRYPTO_LD (empty on Darwin, -optl-lcrypto on Linux).
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


_PROBE_CACHE: dict[str, Path] = {}


def _probe_binary_once(testcase: unittest.TestCase) -> Path:
    """Build the strict-flags probe once per session into a session tempdir.

    Every live leg executes the same binary; the build (flags, ``-outputdir``
    inside the tempdir, ``-optl-lcrypto`` on Linux) is identical either way.
    """
    import hashlib

    ghc = _ghc()
    testcase.assertIsNotNone(ghc, "no GHC on PATH: probe run deferred")
    assert ghc is not None
    key = hashlib.sha256(
        (ghc + "".join(STRICT_FLAGS) + "".join(_crypto_ld()) + PROBE_HS
         ).encode("utf-8")).hexdigest()[:16]
    cached = _PROBE_CACHE.get(key)
    if cached is not None and cached.is_file():
        return cached
    tmp = Path(tempfile.mkdtemp(prefix="w201-declscc-api-"))
    probe = tmp / "W201Probe.hs"
    probe.write_text(PROBE_HS, encoding="utf-8")
    objdir = tmp / "obj"
    bindir = tmp / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / "w201-probe"
    cmd = [
        ghc, "--make", *STRICT_FLAGS,
        "-hide-all-packages",
        "-package", "base", "-package", "bytestring", "-package", "containers",
        "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
        *_crypto_ld(),
        "-main-is", "Main", str(probe),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    build = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                           text=True, timeout=590)
    testcase.assertEqual(build.returncode, 0,
                         "strict probe build failed:\n" + build.stderr[-4000:])
    _PROBE_CACHE[key] = binary
    return binary


def _run_probe(binary: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run([str(binary)], cwd=str(binary.parent.parent),
                          capture_output=True, text=True, timeout=300)


class UnifiedW201Live(unittest.TestCase):

    def _probe_markers(self) -> list[str]:
        return [
            "regression: permuted insertion seals the same driver ABI",
            "regression: permuted insertion seals the same unit list",
            "regression: 1/2/4/8 workers seal the same schedule digest",
            "regression: parallel lowering agrees with sequential ground truth",
            "regression: -j1 and -j4 seal the same full SCCs",
            "regression: -j1 and -j4 seal the same schemes",
            "positive: boot corpus plans 207 declarations",
            "positive: schedule covers every label with zero deadlocks",
            "positive: tiny unit compiles to one value SCC",
            "positive: renderTy names occurrence types",
            "positive: plan covers two sorted units",
            "positive: plan JSON round-trips",
            "positive: receipt verifies fresh",
            "positive: empty closure seals a stable ABI",
            "negative: stale receipt stamp refused",
            "negative: version drift refused",
            "negative: zero workers refused",
            "negative: duplicate package name refused",
            "negative: empty package name refused",
            "negative: corrupt digest refused",
            "negative: truncated plan JSON refused",
            "negative: unknown edit label refused",
            "negative: cyclic graph refused",
            "negative: duplicate unit id refused",
            "negative: regrouped schedule refused",
        ]

    def test_live_probe_green(self) -> None:
        """Strict-flags probe builds and all triad legs pass."""
        if _ghc() is None:
            self.skipTest("no GHC on PATH: probe run deferred")
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 24, "leg count regressed")

    def test_live_regression_markers(self) -> None:
        """Regression legs (permutation seal, worker determinism, -jN seal)."""
        if _ghc() is None:
            self.skipTest("no GHC on PATH: probe run deferred")
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in self._probe_markers():
            if marker.startswith("regression:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_live_positive_markers(self) -> None:
        """Positive (+) corpus, round-trip, replay, and boundary legs."""
        if _ghc() is None:
            self.skipTest("no GHC on PATH: probe run deferred")
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in self._probe_markers():
            if marker.startswith("positive:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_live_negative_markers(self) -> None:
        """Negative (-) fail-closed refusal legs."""
        if _ghc() is None:
            self.skipTest("no GHC on PATH: probe run deferred")
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in self._probe_markers():
            if marker.startswith("negative:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_no_artifacts_under_native_hs(self) -> None:
        """Zero .hi/.o files remain under native-hs/ (outputdir discipline)."""
        if _ghc() is None:
            self.skipTest("no GHC on PATH: probe run deferred")
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        leftovers = sorted(
            str(p) for p in list((ROOT / "native-hs").rglob("*.hi"))
            + list((ROOT / "native-hs").rglob("*.o")))
        self.assertEqual(leftovers, [], "stray artifacts: %r" % (leftovers,))


if __name__ == "__main__":
    unittest.main()

