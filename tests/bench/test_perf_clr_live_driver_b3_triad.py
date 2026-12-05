# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 131 performance slice
(perf/clr-live-driver-b3).

CLR ``JstgToCil`` lowering, RTS census, ILC pipeline, daemon, live
bundle emitter, JSON telemetry, target probes, oracle dispatch, and
PE verification O(N log N) single-pass optimization under
``native-hs/clr/``: strict ``Map``/``Set`` single passes,
``ShowS``/difference-list builders, and sorted linear merges replace
quadratic ``(++)``/``nub``/``elem`` scans and redundant traversals,
with deterministic CIL/IL/JSON bytes and fail-closed refusal
behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/clr/PerfClrLiveDriverB3Check.hs``):

* regression: every B3 shape this slice adds is pinned present in
  source and absent at ``HEAD`` (``Note [B3 CLR Live Driver Perf]``
  defined once in ``JstgToCil.hs`` plus its strict-set/single-pass
  helpers in all ten owned modules, the three check legs, and the
  slice commit scope); the live gate legs fail on the pre-fix tree
  (new helpers missing) and pass here.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 99 asserts pass -- B3/legacy
  agreement (56), corpus-scale single-pass behavior (13), and
  fail-closed refusals (30); every ``See Note`` reference resolves;
  no benchmark-name special-casing and no new toggle mechanisms.
  Nine of the ten owned modules are covered live; the tenth
  (``ClrPerfJsonEmitter``, whose ``ClrBenchCorpus``/``MstgAst``/
  ``ClrTelemetryProfiler`` imports live outside sparse worktrees)
  is covered by a dedicated stub-``typecheck`` leg that compiles the
  real rewired module warning-clean against minimal API stubs, so
  the ``(++)``-chain to ``ShowS`` rewrite is proven well-typed here
  and byte-identical by construction (the sibling Tier11 retained
  byte-content legs re-run at harvest on full ``master``).
* negative (-): corrupt/out-of-contract inputs still fail closed --
  truncated DLLs, unknown RIDs, bad targets, unconfined paths,
  refused macros, hot/cold overlap, empty app names, and bad stub
  bytes; the owned sources gain zero benchmark literals and zero
  toggle mechanisms relative to ``HEAD``.

Run::

    python3 -m unittest tests.bench.test_perf_clr_live_driver_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``perf-clr-live-driver-b3-check`` binary with ``-Wall -Werror
-Wincomplete-patterns -O0`` and runs it, asserting the exact triad
tally (56 + 13 + 30 = 99 asserts). The stub leg typechecks the real
``ClrPerfJsonEmitter.hs`` with ``-fno-code`` against minimal stubs
for its three out-of-worktree imports.
"""

from __future__ import annotations

import glob
import re
import subprocess
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
JSTGTOCIL = REPO / "native-hs" / "clr" / "JstgToCil.hs"
RTSGEN = REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs"
ILC = REPO / "native-hs" / "clr" / "ClrIlcPipeline.hs"
EMITTER = REPO / "native-hs" / "clr" / "ClrLiveExeEmitter.hs"
JSONEMIT = REPO / "native-hs" / "clr" / "ClrPerfJsonEmitter.hs"
DAEMON = REPO / "native-hs" / "clr" / "ClrCompilerDaemon.hs"
DRIVER = REPO / "native-hs" / "clr" / "ClrCompilerMain.hs"
TARGET = REPO / "native-hs" / "clr" / "ClrTargetInfo.hs"
ORACLE = REPO / "native-hs" / "clr" / "CilSimOracle.hs"
VERIFIER = REPO / "native-hs" / "clr" / "PeCliVerifier.hs"
CHECK = REPO / "native-hs" / "clr" / "PerfClrLiveDriverB3Check.hs"

#: Slice sources scanned by the shape legs (ten implementation files
#: plus the new check binary).
EDITED = [JSTGTOCIL, RTSGEN, ILC, EMITTER, JSONEMIT, DAEMON, DRIVER,
          TARGET, ORACLE, VERIFIER, CHECK]

#: The single new Note this slice defines.
NEW_NOTES = ["B3 CLR Live Driver Perf"]

#: Files this slice may touch (ten implementation files plus the new
#: check and this triad test).
OWNED = {
    "native-hs/clr/CilSimOracle.hs",
    "native-hs/clr/ClrCompilerDaemon.hs",
    "native-hs/clr/ClrCompilerMain.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrLiveExeEmitter.hs",
    "native-hs/clr/ClrPerfJsonEmitter.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/PeCliVerifier.hs",
    "native-hs/clr/PerfClrLiveDriverB3Check.hs",
    "tests/bench/test_perf_clr_live_driver_b3_triad.py",
}

#: Benchmark/workload literals that must never appear in the slice
#: sources (INV-QUAL-006: zero benchmark-name special-casing).
BANNED_TOKENS = (
    '"nqueens"',
    '"tail-sum"',
    '"primes"',
    '"fib"',
    '"tak"',
    '"collatz"',
    '"nofib"',
    '"binary-trees"',
    '"spectral-norm"',
    '"bernoulli"',
    '"mvar-pingpong"',
    '"atomic-primops-cas"',
)

#: Toggle mechanisms that must not grow relative to HEAD
#: (INV-QUAL-006: zero new flags).
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
    "getenv",
)


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001).

    ``PATH`` first, then the coordinator oracle bindist, then any
    Nix store GHC 9.14 install; the version probe keeps the pin
    exact in every case.
    """
    candidates: list[str] = []
    found = which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")))
    for candidate in candidates:
        try:
            proc = subprocess.run([candidate, "--version"],
                                  capture_output=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and "9.14" in (
                (proc.stdout or b"").decode("utf-8", "replace")):
            return candidate
    return None


PINNED_GHC = find_pinned_ghc()

COMMON_INC = ["-inative-hs/clr", "-inative-hs/codegen",
              "-inative-hs/jstg"]
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "unix"]
STRICT_FLAGS = ["-O0", "-Wall", "-Werror", "-Wincomplete-patterns"]


def compile_check(src: Path, work: Path, tag: str) -> tuple[Path, Path]:
    """Build a gate binary (``-Wall -Werror -Wincomplete-patterns``).

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = ([PINNED_GHC, "--make"] + STRICT_FLAGS + ["-threaded",
           "-rtsopts"] + COMMON_PKGS + COMMON_INC
           + ["-main-is", "Main", str(src),
              "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)])
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} -Wall -Werror build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = known-failing legs failed); anything
    else is a crash."""
    out = work / out_name
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run([str(exe), "+RTS", "-M512m", "-RTS"],
                              cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


def head_text(rel: str) -> str | None:
    """The ``HEAD`` blob for a repo-relative path, or None when the
    path is new (untracked) or git is unavailable."""
    try:
        proc = subprocess.run(["git", "show", "HEAD:" + rel],
                              cwd=REPO, capture_output=True, text=True,
                              timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def status_paths() -> list[str]:
    """Working-tree plus committed-diff paths for the scope leg."""
    paths: list[str] = []
    for args in (["git", "status", "--porcelain"],
                 ["git", "diff", "--name-only", "HEAD"]):
        try:
            proc = subprocess.run(args, cwd=REPO, capture_output=True,
                                  text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode != 0:
            continue
        for line in proc.stdout.splitlines():
            path = line[3:] if line.startswith("?? ") or (
                len(line) > 3 and line[2] == " ") else line
            path = path.strip().strip('"')
            if path:
                paths.append(path)
    seen: list[str] = []
    for path in paths:
        if path not in seen:
            seen.append(path)
    return seen


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="perf-clr-live-driver-b3-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None
        super().tearDownClass()

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionB3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    PINS: tuple[tuple[Path, str], ...] = (
        (JSTGTOCIL, "Note [B3 CLR Live Driver Perf]"),
        (JSTGTOCIL, "dedupSortedB3 :: Ord a => [a] -> [a]"),
        (JSTGTOCIL, "distinctCountB3 :: Ord a => [a] -> Int"),
        (JSTGTOCIL, "concatDiffB3 :: [[a]] -> [a] -> [a]"),
        (JSTGTOCIL,
         "when (distinctCountB3 (map (length . projOf) tupArms) > 1)"),
        (RTSGEN, "rtsCensusB3 :: (Int, Int, Int)"),
        (RTSGEN, "countRtsMethodsB3 :: Int"),
        (RTSGEN, "countRtsInstrsB3 :: Int"),
        (ILC, "sortedNubB3 :: Ord a => [a] -> [a]"),
        (ILC, "parseRidB3 :: String -> Maybe TargetRid"),
        (ILC, "minusSortedB3 :: Ord a => [a] -> [a] -> [a]"),
        (ILC, "intersectSortedB3 :: Ord a => [a] -> [a] -> [a]"),
        (ILC, "rootDescriptorXmlB3Text"),
        (EMITTER, "bundleNotesTextB3 :: RealKernel -> Maybe (String, String) -> String"),  # noqa: E501
        (EMITTER,
         "emitRealKernelB3 :: RealKernel -> Either String (LiveBundle, String)"),  # noqa: E501
        (JSONEMIT, "renderFullReportB3 :: String -> Bool -> Maybe DotnetInfo"),
        (JSONEMIT, "renderDashboardPreviewB3 :: String -> Bool"),
        (JSONEMIT, "renderDotnetB3 :: DotnetInfo -> ShowS"),
        (DAEMON, "stripRoutingB3 :: [String] -> [String]"),
        (DAEMON, "normalizeDaemonRequestB3"),
        (DAEMON, "daemonCacheFromListB3 :: [(String, String)] -> DaemonCache"),
        (DAEMON, "daemonCacheToListB3 :: DaemonCache -> [(String, String)]"),
        (DRIVER, "parseClrArgsB3 :: String -> [String] -> Either String ClrOptions"),  # noqa: E501
        (DRIVER, "clrInfoTextB3 :: Bool -> String"),
        (DRIVER, "runtimeConfigJsonB3 :: String -> String"),
        (TARGET, "renderCppDefinesB3 :: Bool -> String"),
        (TARGET, "clrLeakedHostMacrosB3 :: [String] -> [String]"),
        (ORACLE, "methodKeyB3 :: String -> String -> String"),
        (ORACLE, "dispatchIndexB3 :: [(String, String)] -> Map.Map String [(String, String)]"),  # noqa: E501
        (ORACLE, "lookupDispatchB3 :: Map.Map String [(String, String)] -> String -> String -> [(String, String)]"),  # noqa: E501
        (VERIFIER, "dedupSortedB3 :: Ord a => [a] -> [a]"),
        (VERIFIER, "allDistinctB3 :: Ord a => [a] -> Bool"),
        (VERIFIER, "countDistinctB3 :: Ord a => [a] -> Int"),
        (CHECK, "perf-clr-live-driver-b3-agree"),
        (CHECK, "perf-clr-live-driver-b3-scale"),
        (CHECK, "perf-clr-live-driver-b3-refuse"),
        (CHECK, "tally: asserts="),
    )

    def test_b3_pins_present(self) -> None:
        """New B3 shapes exist with exact spellings."""
        for path, frag in self.PINS:
            with self.subTest(path=path.name, frag=frag):
                self.assertIn(frag, path.read_text(encoding="utf-8"))

    def test_note_defined_once(self) -> None:
        """``Note [B3 CLR Live Driver Perf]`` is defined exactly once
        (in the lowering core) and referenced from every other owned
        module."""
        defs = [str(p) for p in EDITED
                if re.search(r"^-- Note \[B3 CLR Live Driver Perf\]$",
                             p.read_text(encoding="utf-8"),
                             re.MULTILINE)]
        self.assertEqual(defs, [str(JSTGTOCIL)],
                         msg=f"Note definition sites: {defs}")
        for path in (RTSGEN, ILC, EMITTER, JSONEMIT, DAEMON, DRIVER,
                     TARGET, ORACLE, VERIFIER):
            with self.subTest(path=path.name):
                self.assertIsNotNone(
                    re.search(r"[Ss]ee Note \[B3 CLR Live Driver Perf\]",
                              path.read_text(encoding="utf-8")),
                    msg=f"no See Note in {path.name}")

    def test_pins_absent_at_head(self) -> None:
        """New B3 shapes are absent at ``HEAD`` (fail on the pre-fix
        tree, pass here)."""
        for path, frag in self.PINS:
            rel = str(path.relative_to(REPO))
            with self.subTest(path=path.name, frag=frag):
                base = head_text(rel)
                if base is None:
                    continue
                self.assertNotIn(frag, base,
                                 msg=f"{frag} already at HEAD in {rel}")

    def test_slice_commit_scope(self) -> None:
        """Only owned files are touched (working tree plus HEAD diff)."""
        for path in status_paths():
            if not path or path.startswith(".build/") or path == ".build":
                continue
            if path.endswith("/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, OWNED,
                              msg=f"unowned file touched: {path}")

    @staticmethod
    def _added_lines(path: Path) -> list[str]:
        """Lines this slice adds: the ``+`` hunk lines for tracked
        files, the whole file for the new (untracked) check/test.
        Pre-existing ``_ ->`` in untouched hunks is out of scope."""
        try:
            proc = subprocess.run(["git", "diff", "-U0", "--", str(path)],
                                  cwd=REPO, capture_output=True, text=True,
                                  timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return []
        if proc.returncode != 0:
            return []
        added = [ln[1:] for ln in proc.stdout.splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        if not added and path.is_file():
            try:
                proc = subprocess.run(
                    ["git", "status", "--porcelain=v1", "--", str(path)],
                    cwd=REPO, capture_output=True, text=True, timeout=60)
            except (OSError, subprocess.TimeoutExpired):
                return []
            if proc.stdout.strip().startswith("??"):
                return path.read_text(encoding="utf-8").splitlines()
        return added

    def test_zero_partials_and_wildcards(self) -> None:
        """No partial Prelude names and no catch-all ``_ ->`` on the
        lines this slice adds (pre-existing wildcards in untouched
        hunks are out of scope)."""
        partials = (r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
                    r"\bfromJust\b", r"!!", r"\bread\b")
        for path in EDITED:
            added = self._added_lines(path)
            with self.subTest(path=path.name):
                for frag in partials:
                    hits = [ln for ln in added
                            if re.search(
                                frag, re.sub(r'"[^"]*"', '""', ln))]
                    self.assertEqual(hits, [],
                                     msg=f"partial {frag!r} in {path.name}")
                hits = [ln for ln in added
                        if re.match(r"^\s*_ ->", ln)]
                self.assertEqual(hits, [],
                                 msg=f"catch-all wildcard in {path.name}")


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: B3 shapes hold in source."""

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[str, int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference (same rule as the sibling triads)."""
        defs: dict[str, set[str]] = {}
        refs: list[tuple[str, int, str]] = []
        for path in EDITED:
            lines = path.read_text(encoding="utf-8").splitlines()
            file_defs = set()
            for i, line in enumerate(lines):
                match = re.match(r"^-- Note \[([^\]]+)\]", line)
                if match:
                    file_defs.add(
                        re.sub(r"\s+", " ", match.group(1)).strip())
                for ref in re.finditer(r"[Ss]ee Note \[([^\]]+)\]", line):
                    rest = line[ref.end():]
                    if re.match(r"\s+in\s+'?[A-Z]", rest):
                        continue
                    refs.append((str(path), i + 1,
                                 re.sub(r"\s+", " ", ref.group(1)).strip()))
            defs[str(path)] = file_defs
        return defs, refs

    def test_note_cross_references_resolve(self) -> None:
        """INV-QUAL-004: every in-scope ``See Note`` reference in the
        owned files resolves to a ``Note`` definition."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        dangling = [(path, lineno, ref) for path, lineno, ref in refs
                    if ref not in union]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: each new slice Note is defined once
        and has at least one inbound ``See`` reference."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)

    def test_no_benchmark_special_casing(self) -> None:
        """Zero benchmark-name special-casing (INV-QUAL-006): no
        added slice line carries a benchmark id as a code literal."""
        for path in EDITED:
            added = RegressionB3Tests._added_lines(path)
            with self.subTest(path=path.name):
                for token in BANNED_TOKENS:
                    hits = [ln for ln in added if token in ln]
                    self.assertEqual(hits, [],
                                     msg=f"benchmark literal in {path.name}")

    def test_no_new_toggle_mechanisms(self) -> None:
        """Zero new toggles (INV-QUAL-006): no added slice line
        introduces a toggle mechanism. Scoped to added lines only, so
        pre-existing mechanisms and sparse-worktree metric drift in
        ``tests/provenance`` cannot fail this gate."""
        for path in EDITED:
            added = RegressionB3Tests._added_lines(path)
            with self.subTest(path=path.name):
                for token in MECHANISM_TOKENS:
                    hits = [ln for ln in added if token in ln]
                    self.assertEqual(hits, [],
                                     msg=f"new toggle in {path.name}")


class RefusalShapeTests(unittest.TestCase):
    """negative (-) leg, source-shape: fail-closed pins stay put."""

    PINS: tuple[tuple[Path, str], ...] = (
        (ILC, "refusing hot/cold closure overlap"),
        (ILC, "refusing empty app name for B3 root descriptor"),
        (ILC, "refusing unconfined path"),
        (ILC, "refusing remote path"),
        (DRIVER, "refuses host macro -D"),
        (TARGET, "refusing non-CLR target triple"),
        (TARGET, "need >= 10 (.NET 10 baseline)"),
        (EMITTER, "empty app name"),
        (ORACLE, "negative shift count"),
        (VERIFIER, "needs stack"),
        (CHECK, "refuse-emit-empty-app"),
        (CHECK, "refuse-descriptor-overlap"),
        (CHECK, "refuse-elf-empty"),
    )

    def test_refusal_shapes_present(self) -> None:
        """Every fail-closed behavior this slice preserves is pinned."""
        for path, frag in self.PINS:
            with self.subTest(path=path.name, frag=frag):
                self.assertIn(frag, path.read_text(encoding="utf-8"))


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``perf-clr-live-driver-b3-check`` binary,
    ``-Wall -Werror -Wincomplete-patterns -O0`` build."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = cls._live_tmp and Path(cls._live_tmp.name, "slice-check")
        assert cls.work is not None
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work,
                                         "perfclrlivedriverb3")
        cls.gate_out = run_gate(cls.exe, cls.work,
                                "perfclrlivedriverb3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under ``-Wall -Werror
        -Wincomplete-patterns``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_agree_leg_passes(self) -> None:
        """The agreement leg passes with exact counts (56 asserts)."""
        self.assertIn(
            "Pass: perf-clr-live-driver-b3-agree -- asserts=56 failed=0",
            self.gate_out)

    def test_scale_leg_passes(self) -> None:
        """The scaling leg passes with exact counts (13 asserts)."""
        self.assertIn(
            "Pass: perf-clr-live-driver-b3-scale -- asserts=13 failed=0",
            self.gate_out)

    def test_refuse_leg_passes(self) -> None:
        """The refusal leg passes with exact counts (30 asserts)."""
        self.assertIn(
            "Pass: perf-clr-live-driver-b3-refuse -- asserts=30 failed=0",
            self.gate_out)

    def test_tally_exact(self) -> None:
        """The full tally is exact (99 asserts, zero failures)."""
        self.assertIn("tally: asserts=99 failed=0", self.gate_out)


class LiveJsonStubTypecheckTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the real ``ClrPerfJsonEmitter.hs`` (whose
    ``ClrBenchCorpus``/``MstgAst``/``ClrTelemetryProfiler`` imports
    live outside sparse worktrees) typechecks ``-Wall -Werror
    -Wincomplete-patterns -fno-code`` against minimal API stubs."""

    STUB_MSTGAST = """-- Minimal MstgAst stub for the B3 JSON-emitter typecheck.
module MstgAst
  ( MstgIdent (..)
  , MstgModule (..)
  , miName
  , mstgName
  ) where

data MstgIdent = MstgIdent String
  deriving (Eq, Show)

data MstgModule = MstgModule String
  deriving (Eq, Show)

miName :: MstgIdent -> String
miName (MstgIdent name) = name

mstgName :: MstgModule -> String
mstgName (MstgModule name) = name
"""

    STUB_CORPUS = """-- Minimal ClrBenchCorpus stub for the B3 JSON-emitter typecheck.
module ClrBenchCorpus
  ( KernelSpec (..)
  , kernelModules
  ) where

import MstgAst (MstgIdent, MstgModule)

data KernelSpec = KernelSpec
  { ksName :: String
  , ksExpected :: Integer
  , ksEntry :: MstgIdent
  , ksNotes :: String
  } deriving (Eq, Show)

kernelModules :: KernelSpec -> [MstgModule]
kernelModules _spec = []
"""

    STUB_TELEMETRY = """-- Minimal ClrTelemetryProfiler stub for the B3 JSON-emitter typecheck.
module ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , StaticMetrics (..)
  , heapAllocSites
  ) where

data KernelTelemetry = KernelTelemetry
  { ktEval :: (Integer, Int)
  , ktOracle :: Integer
  , ktNodes :: NodeCounts
  , ktStatic :: StaticMetrics
  } deriving (Eq, Show)

data NodeCounts = NodeCounts
  { ncCon :: Int
  , ncAllocCon :: Int
  , ncVirtualCon :: Int
  , ncUnboxedRet :: Int
  , ncPureRec :: Int
  , ncDirectCall :: Int
  , ncTmc :: Int
  , ncCharge :: Int
  , ncAllocSel :: Int
  } deriving (Eq, Show)

data StaticMetrics = StaticMetrics
  { smCilBytes :: Int
  , smInstrs :: Int
  , smTail :: Int
  , smVolatile :: Int
  , smValuetupleHits :: Int
  , smTmcHits :: Int
  , smMethods :: Int
  , smMaxStack :: Int
  } deriving (Eq, Show)

heapAllocSites :: NodeCounts -> Int
heapAllocSites nc = ncAllocCon nc + ncAllocSel nc
"""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = cls._live_tmp and Path(cls._live_tmp.name, "stub-check")
        assert cls.work is not None
        cls.work.mkdir(parents=True, exist_ok=True)
        if PINNED_GHC is None:
            raise unittest.SkipTest("no pinned GHC 9.14 (stub build)")
        stub_dir = cls.work / "stubs"
        stub_dir.mkdir(parents=True, exist_ok=True)
        (stub_dir / "MstgAst.hs").write_text(cls.STUB_MSTGAST,
                                             encoding="utf-8")
        (stub_dir / "ClrBenchCorpus.hs").write_text(cls.STUB_CORPUS,
                                                    encoding="utf-8")
        (stub_dir / "ClrTelemetryProfiler.hs").write_text(
            cls.STUB_TELEMETRY, encoding="utf-8")
        log = cls.work / "stub-build.log"
        cmd = ([PINNED_GHC, "--make", "-fno-code"] + STRICT_FLAGS
               + ["-hide-all-packages", "-package", "base",
                  "-i" + str(stub_dir), str(JSONEMIT),
                  "-outputdir", str(cls.work / "stub-obj")])
        try:
            with open(log, "w", encoding="utf-8") as handle:
                proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                      stderr=subprocess.STDOUT, text=True,
                                      timeout=600)
        except subprocess.TimeoutExpired as exc:
            raise AssertionError(f"stub typecheck timed out: {exc}")
        cls.stub_log = log
        cls.stub_rc = proc.returncode

    def test_stub_typecheck_is_warning_clean(self) -> None:
        """The real rewired ``ClrPerfJsonEmitter.hs`` typechecks clean
        under ``-Wall -Werror -Wincomplete-patterns``."""
        self.assertEqual(self.stub_rc, 0,
                         msg="stub typecheck failed:\n"
                         + self.stub_log.read_text(
                             encoding="utf-8")[-4000:])


if __name__ == "__main__":
    unittest.main()

