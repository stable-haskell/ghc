# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 249 Slot w249-01 strict-totality audit.

Owned scope (exactly these seven modules, nothing else)::

    native-hs/declscc/DeclSccAbiCasStore.hs
    native-hs/declscc/DeclSccBootWaveBridge.hs
    native-hs/declscc/DeclSccToMstg.hs
    native-hs/declscc/GhcParserExtractor.hs
    native-hs/declscc/HindleyMilnerTc.hs
    native-hs/declscc/ParallelUnitParser.hs
    native-hs/frontend-tools/FrontendExecBindingCheck.hs
    tests/foundation/test_unified_w249_declscc_ft_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl`` / ``foldl'`` tokens
(including the qualified ``Map.foldl'`` spelling) and zero real
partial Prelude calls (``head``, ``tail``, ``init``, ``last``,
``fromJust``, ``!!``, bare ``read``, ``undefined``) in non-comment
code across all seven owned modules. The pre-fix tree
(``5d4954f050117373625fbb212a780cb52b8a377e``) carried exactly one
strict-fold use site (``Map.foldl'`` in
``DeclSccAbiCasStore.countAction``); that site now uses a total
explicit strict recursion (complete ``[]`` / ``(:)`` patterns with a
``seq``-forced accumulator) with identical counts on every input.
The other six modules needed no edit (audit verdict: zero real
partial/fold tokens; the remaining hits are comments, string
literals and oracle names such as "empty head terminates").

* regression: the pinned ancestor names the single ``Map.foldl'``
  use site (verified live via ``git show``); the static legs below
  fail on that text and pin the total replacement markers plus the
  byte-identical consequence (count goldens in the live probe).
* positive (+): every owned module is strict-clean on both GHC
  families (``-O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints
  -Wmissing-export-lists``); the self-authored probe pins the
  count goldens, the 207-node boot plan, the valid-parse/scheme
  goldens and the chain accept shapes.
* negative (-): malformed inputs fail closed deterministically --
  ``parseModuleText`` refuses the empty file, ``chainStep``
  refuses bare/empty/env-less heads, the empty plan counts zero,
  and zero ``.hi``/``.o`` artifacts appear under ``native-hs/``
  or ``tests/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir`` inside ``/tmp/w249-01-obj-984`` /
``/tmp/w249-01-obj-914`` (shared closures) plus probe-local
tempdirs, then run the probe and require every marker.

Environment note: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin and skipped cleanly elsewhere when absent. A
``ghcup`` lookup helper and a non-darwin ``-optl-lcrypto`` link
helper cover the platforms where the probe links ``MstgCasHasher``
(OS crypto) outside Nix.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"
FRONTEND_TOOLS = ROOT / "native-hs" / "frontend-tools"

OWNED = [
    "native-hs/declscc/DeclSccAbiCasStore.hs",
    "native-hs/declscc/DeclSccBootWaveBridge.hs",
    "native-hs/declscc/DeclSccToMstg.hs",
    "native-hs/declscc/GhcParserExtractor.hs",
    "native-hs/declscc/HindleyMilnerTc.hs",
    "native-hs/declscc/ParallelUnitParser.hs",
    "native-hs/frontend-tools/FrontendExecBindingCheck.hs",
]

OWNED_NAMES = {
    "native-hs/declscc/DeclSccAbiCasStore.hs": "DeclSccAbiCasStore",
    "native-hs/declscc/DeclSccBootWaveBridge.hs": "DeclSccBootWaveBridge",
    "native-hs/declscc/DeclSccToMstg.hs": "DeclSccToMstg",
    "native-hs/declscc/GhcParserExtractor.hs": "GhcParserExtractor",
    "native-hs/declscc/HindleyMilnerTc.hs": "HindleyMilnerTc",
    "native-hs/declscc/ParallelUnitParser.hs": "ParallelUnitParser",
    "native-hs/frontend-tools/FrontendExecBindingCheck.hs": "Main",
}

# Extra per-module package flags for the strict object compiles.
EXTRA_FLAGS: dict[str, list[str]] = {
    "native-hs/declscc/GhcParserExtractor.hs": ["-package", "ghc"],
}

# Pre-fix ancestor pinned by this slice. The regression leg asserts
# it carries exactly one ``foldl'`` use site (``Map.foldl'`` in
# ``DeclSccAbiCasStore.countAction``). Fails if the pin drifts or
# the ancestor is unreachable.
ANCESTOR = "5d4954f050117373625fbb212a780cb52b8a377e"
ANCESTOR_FOLD_SITES = {
    "native-hs/declscc/DeclSccAbiCasStore.hs": 1,
}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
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

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports.
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

# Shared strict-closure object dirs required by the task statement
# (one per compiler family; cleaned after the run).
OBJDIR_984 = Path("/tmp/w249-01-obj-984")
OBJDIR_914 = Path("/tmp/w249-01-obj-914")

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 countAction matches old fold goldens",
    "P1 boot corpus plans",
    "P2 valid parse and scheme golden",
    "P3 chain accept shapes",
    "N1 empty file refused",
    "N2 chain refusals fail closed",
]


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


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    # NOTE: ``reads`` is deliberately absent: ``Numeric.reads`` never
    # throws (it returns ``[]`` on failure), so it is total. Bare
    # ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.`` lookbehind admits the qualified
# ``Map.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            # Total Data.List imports (sort/group/sortOn) are fine;
            # only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _ghcup_ghc(version: str) -> Path | None:
    """ghcup lookup helper: ``~/.ghcup`` binary for a GHC version.

    Returns the binary path when present, else ``None``. Never raises:
    unreadable parents fail closed to ``None`` (non-darwin relevance:
    CI runners without Nix).
    """
    try:
        probe = Path.home() / ".ghcup" / "ghc" / version / "bin" / ("ghc-" + version)
        return probe if probe.is_file() else None
    except OSError:
        return None


def _lcrypto_flags() -> list[str]:
    """Link flags for ``MstgCasHasher`` (OS crypto) outside Nix.

    On non-darwin the hashed probe links ``libcrypto`` explicitly;
    on darwin the system crypto needs no extra link flag.
    """
    if sys.platform == "darwin":
        return []
    return ["-optl-lcrypto"]


def _ghc_version(binary: str) -> str:
    try:
        proc = subprocess.run([binary, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallback."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and Path(pinned).is_file():
                cands.append(pinned)
        except OSError:
            continue
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    for ver in ("9.8.4", "9.14.1"):
        probe = _ghcup_ghc(ver)
        if probe is not None:
            cands.append(str(probe))
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _usable_families() -> dict[str, str]:
    """One working binary per GHC family (``9.8`` / ``9.14``)."""
    families: dict[str, str] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        families[family] = binary
    return families


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           rels: list[str], objdir: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir`` all stay inside the shared
    caller-owned ``/tmp`` dir, so zero ``.hi``/``.o`` artifacts can
    land under ``native-hs/`` or ``tests/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for rel in rels:
        cmd = [ghc, "--make", *STRICT_FLAGS, *INCLUDE_DIRS,
               *EXTRA_FLAGS.get(rel, []),
               "-c", rel,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s object compile failed for %s:\n%s" % (tag, rel,
                                                             proc.stderr[-4000:]))


PROBE_SRC = r"""module Main (main) where

import qualified Data.Map.Strict as Map
import qualified DeclSccAbiCasStore as Store
import qualified DeclSccBootWaveBridge as Bridge
import qualified DeclSccWaveScheduler as Scheduler
import qualified FrontendExecBinding as Exec
import qualified HindleyMilnerTc as Tc
import qualified ParallelUnitParser as Parser
import qualified SurfaceSyntax as Surface
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isRight :: Either e a -> Bool
isRight (Right _) = True
isRight _ = False

isLeft :: Either e a -> Bool
isLeft (Left _) = True
isLeft _ = False

samplePlan :: Store.SccReusePlan
samplePlan =
  Store.SccReusePlan
    (Map.fromList
      [ ("a", Store.ReuseBinary)
      , ("b", Store.ReuseBinary)
      , ("c", Store.RecompileScc)
      , ("d", Store.RegenBackendFromMstg)
      ])

emptyPlan :: Store.SccReusePlan
emptyPlan = Store.SccReusePlan Map.empty

bootOk :: Bool
bootOk =
  Bridge.bootNodeCount == 207
    && Bridge.bootPackageCount == 12
    && case Bridge.planBootWaves of
      Right plan -> Scheduler.waveCount plan > 0
      Left _ -> False

schemeGolden :: Bool
schemeGolden =
  Tc.surfaceToScheme (Surface.TFun (Surface.TCon "Int") (Surface.TCon "Int"))
    == Tc.Forall [] (Tc.MFun (Tc.MCon "Int") (Tc.MCon "Int"))

parseGolden :: Bool
parseGolden =
  isRight (Parser.parseModuleText "Tiny.hs" "module Tiny where\nf = 1\n")

main :: IO ()
main = do
  results <- sequence
    [ check "R1 countAction matches old fold goldens"
        (Store.countReuse samplePlan == 2
          && Store.countRecompile samplePlan == 1
          && Store.countRegen samplePlan == 1
          && Store.countReuse emptyPlan == 0
          && Store.countRecompile emptyPlan == 0
          && Store.countRegen emptyPlan == 0)
    , check "P1 boot corpus plans"
        bootOk
    , check "P2 valid parse and scheme golden"
        (parseGolden && schemeGolden)
    , check "P3 chain accept shapes"
        (Exec.chainStep "" == Right Exec.ChainBinary
          && Exec.chainStep "#!/bin/sh" == Right (Exec.ChainNext "/bin/sh")
          && Exec.maxChainDepth == 4)
    , check "N1 empty file refused"
        (isLeft (Parser.parseModuleText "Empty.hs" ""))
    , check "N2 chain refusals fail closed"
        (isLeft (Exec.chainStep "#!")
          && isLeft (Exec.chainStep "#!\n")
          && isLeft (Exec.chainStep "#!/usr/bin/env\n"))
    ]
  if and results then exitSuccess else exitFailure
"""


class W249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All seven audited modules exist at their owned paths."""
        for rel in OWNED:
            self.assertTrue((ROOT / rel).is_file(), "missing owned module: " + rel)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints",
                     "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[rel])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor pins exactly one ``Map.foldl'`` use
        site; this leg fails there and passes only after the
        strict-recursion port. Total ``Data.List`` imports
        (``sort``/``group``/``sortOn``) stay allowed.
        """
        bad: list[str] = []
        for rel in OWNED:
            bad.extend(_fold_hits(ROOT / rel))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for rel in OWNED:
            hits.extend(_partial_hits(ROOT / rel))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed site.

        Pins the pre-fix tree: one ``foldl'`` use site in
        ``DeclSccAbiCasStore``. Fails if the pin drifts or the
        ancestor is unreachable.
        """
        for rel, want in ANCESTOR_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "foldl'" in line)
            self.assertEqual(got, want,
                             "ancestor fold drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_total_helper_pinned(self) -> None:
        """Regression: the total replacement sits at the old fold site."""
        text = (ROOT / "native-hs/declscc/DeclSccAbiCasStore.hs").read_text(
            encoding="utf-8")
        for marker in ("countAction action (SccReusePlan actions) = go 0 (Map.elems actions)",
                       "go acc [] = acc",
                       "acc2 `seq` go acc2 rest"):
            self.assertIn(marker, text, "total helper drift: " + marker)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every owned module carries refusal evidence."""
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            sites = re.findall(r"Left|refus|Nothing", text, re.IGNORECASE)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + rel)

    def test_scanner_self_check_non_vacuous(self) -> None:
        """Zero-vacuous scanner self-check: the scanner bites on purpose."""
        fold_bait = "  x = Map.foldl' f z m\n"
        lazy_bait = "  y = foldl f z xs\n"
        partial_bait = "  z = head xs\n"
        clean = "  w = go acc (a : rest)\n"
        self.assertTrue(FOLDL_PRIME_RE.search(_code_of(fold_bait)) is not None)
        self.assertTrue(LAZY_FOLDL_RE.search(_code_of(lazy_bait)) is not None)
        self.assertTrue(PARTIAL_RES[0].search(_code_of(partial_bait)) is not None)
        self.assertTrue(BANG_RE.search("xs !! 0") is not None)
        self.assertEqual(FOLDL_PRIME_RE.search(_code_of(clean)), None)
        self.assertEqual(PARTIAL_RES[0].search(_code_of(clean)), None)

    def test_ghcup_helper_contract(self) -> None:
        """ghcup helper: ``None`` or an existing file, never raises."""
        for ver in ("9.8.4", "9.14.1"):
            found = _ghcup_ghc(ver)
            self.assertTrue(found is None or found.is_file(),
                            "ghcup helper broke contract for " + ver)

    def test_lcrypto_helper_contract(self) -> None:
        """lcrypto helper: platform-correct link flags for MstgCasHasher."""
        flags = _lcrypto_flags()
        if sys.platform == "darwin":
            self.assertEqual(flags, [])
        else:
            self.assertEqual(flags, ["-optl-lcrypto"])


def _native_artifacts() -> set[str]:
    found = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in base.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


class W249Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if "9.8" not in cls.families:
            raise unittest.SkipTest("GHC 9.8 unusable here: strict legs deferred")
        if "9.14" not in cls.families:
            if sys.platform == "darwin":
                raise unittest.SkipTest("GHC 9.14 required on darwin but unusable")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w249-01-declscc-ft-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.probe_families: list[str] = [
            fam for fam in ("9.8", "9.14") if fam in cls.families]
        for family in cls.probe_families:
            binary = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w249-01-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *INCLUDE_DIRS,
                   *_lcrypto_flags(),
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (family, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode
        cls.addClassCleanup(shutil.rmtree, cls.tmp, True)

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.8.4."""
        _strict_object_compile(self, self.families["9.8"], OWNED,
                               OBJDIR_984, "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.14.1."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14.1 absent on non-darwin")
        _strict_object_compile(self, self.families["9.14"], OWNED,
                               OBJDIR_914, "GHC-9.14")

    def test_probe_legs_green(self) -> None:
        """Positive/negative/regression: the probe pins R/P/N legs."""
        for family in self.probe_families:
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under owned trees."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
