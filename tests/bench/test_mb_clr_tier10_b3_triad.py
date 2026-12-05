from __future__ import annotations

"""P0 multibackend CLR triad: Tier10 B3 corpus/report/profiler linearization.

Single-pass registry search, strict census, difference-list NoFib
reports, fused needle counting, and single-pass oracle partitioning
for the unified CLR/.NET 10 backend, all general-purpose and
benchmark-agnostic (INV-QUAL-006: no benchmark-name
special-casing anywhere in this slice).

Owned paths (this test plus)::

    native-hs/clr/ClrBenchCorpus.hs
    native-hs/clr/ClrLiveBenchCorpus.hs
    native-hs/clr/ClrNofibHarness.hs
    native-hs/clr/ClrTelemetryProfiler.hs
    native-hs/clr/ClrLiveKernelCommon.hs
    native-hs/clr/MbClrTier10B3Check.hs
    tests/bench/test_mb_clr_tier10_b3_triad.py

Slice overview: the corpus layer replaces filter-then-first-hit
registry searches and whole-list comprehensions with first-hit
walks and single-pass projections; the NoFib harness replaces
filter-then-singleton-match class/search builds and
``concat (intersperse ...)`` report assembly with exact-unique
walks and right-nested ``ShowS`` composition; the profiler
replaces ``breakSubstring`` split-pair scans with a prefix-walk
census fused across both carrier needles; the oracle builder
replaces the two-pass top-decl filter pair and ``unlines`` build
with one ``foldr`` partition and difference-list rendering. Legacy
entry points delegate to the B10 cores with byte-identical output
where the shape is shared. The canonical MSTG->CIL lowering path
(``JstgToCil``/``MstgToCilDll``) is untouched and stays 100% pure
(INV-TEST-004).

Run::

    python3 -m unittest tests.bench.test_mb_clr_tier10_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-tier10-b3-check`` binary with the strict Tier10 flag set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) and runs it, asserting the exact triad
tally (81 asserts). Retained legs rebuild and rerun the sibling
``mb-clr-tier9-b3`` / ``mb-clr-tier8-b3`` / ``mb-clr-tier7-b3`` /
``mb-clr-cil-emit-b3`` / ``mb-clr-tier6-b3`` / ``mb-clr-tier5-b3``
gates with their documented flags, asserting zero failures (no
regressions from the shared-file edits; the Tier10 additions are
additive and value-identical). Live ``dotnet`` legs skip honestly
when .NET 10 is absent. The flag-sprawl leg asserts the Tier10 slice
introduces zero new flags.
"""

import glob
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
BENCH = REPO / "native-hs" / "clr" / "ClrBenchCorpus.hs"
LIVE = REPO / "native-hs" / "clr" / "ClrLiveBenchCorpus.hs"
NOFIB = REPO / "native-hs" / "clr" / "ClrNofibHarness.hs"
PROF = REPO / "native-hs" / "clr" / "ClrTelemetryProfiler.hs"
COMMON = REPO / "native-hs" / "clr" / "ClrLiveKernelCommon.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrTier10B3Check.hs"
EDITED = [BENCH, LIVE, NOFIB, PROF, COMMON, CHECK]
NEW_NOTES = ["Tier10 B3 Corpus Builders", "Tier10 B3 Live Corpus Builders",
             "Tier10 B3 NoFib Linearization",
             "Tier10 B3 Single-Pass Telemetry", "Tier10 B3 Oracle Builders"]
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-tier10-b3:"
#: Files this slice may touch (the five implementation files, the new
#: slice check, plus this triad test).
OWNED = {
    "native-hs/clr/ClrBenchCorpus.hs",
    "native-hs/clr/ClrLiveBenchCorpus.hs",
    "native-hs/clr/ClrNofibHarness.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
    "native-hs/clr/ClrLiveKernelCommon.hs",
    "native-hs/clr/MbClrTier10B3Check.hs",
    "tests/bench/test_mb_clr_tier10_b3_triad.py",
}
#: Files this lane must never touch (the sibling lowering lane;
#: ``CilAst``/``CilDllWriter``/``PeCliVerifier`` are consumed but
#: never edited). ``ClrTelemetryProfiler.hs`` is Tier10-owned in this
#: slice (fused needle counting); the remaining Tier9 runner/emitter
#: files are owned by the sibling slice and must stay untouched.
FORBIDDEN = {
    "native-hs/clr/CilAst.hs",
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrAotSingleCapOpt.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/PeCliVerifier.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/ClrLiveExeEmitter.hs",
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/ClrCompilerDaemon.hs",
    "native-hs/clr/CilSimOracle.hs",
}
#: The exact triad tally asserted by the gate binary.
EXPECTED_TALLY = "tally: asserts=81 failed=0"


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001)."""
    candidates: list[str] = []
    found = which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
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


def find_dotnet() -> str | None:
    """Resolve a .NET 10 ``dotnet`` (PATH first, then the Nix store)."""
    found = which("dotnet")
    if found:
        return found
    for candidate in sorted(
            glob.glob("/nix/store/*dotnet-sdk-10.0.302/share/dotnet/dotnet")):
        if Path(candidate).is_file():
            return candidate
    for candidate in sorted(
            glob.glob("/nix/store/*dotnet-sdk-wrapped-10.0.302/bin/dotnet")):
        if Path(candidate).is_file():
            return candidate
    return None


def slice_rev() -> str:
    """The slice intro commit hash, or "" when absent (pre-commit)."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", f"--grep=^{SLICE_PREFIX}",
             "--format=%H"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    if proc.returncode != 0:
        return ""
    return proc.stdout.strip()


def touched_paths() -> list[str] | None:
    """Paths touched by the slice commit, or None when the commit is
    absent (callers fall back to ``git status``)."""
    rev = slice_rev()
    if not rev:
        return None
    try:
        proc = subprocess.run(
            ["git", "diff-tree", "--no-commit-id", "--name-only",
             "-r", rev],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]


def status_paths() -> list[str]:
    """Working-tree paths from ``git status`` (fallback only)."""
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    paths = []
    for line in proc.stdout.splitlines():
        path = line[3:] if len(line) > 3 else line
        path = path.strip().strip('"')
        if path:
            paths.append(path)
    return paths


STRICT_FLAGS = ["-O0", "-Wall", "-Werror", "-Wcompat",
                "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                "-Widentities", "-Wredundant-constraints",
                "-Wmissing-export-lists"]
BASE_FLAGS = ["-O0", "-Wall", "-Werror"]
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "process"]
TIER10_PKGS = COMMON_PKGS
TIER9_PKGS = COMMON_PKGS + ["-package", "unix"]
COMMON_INC = ["-inative-hs/clr", "-inative-hs/jstg",
              "-inative-hs/mstg", "-inative-hs/codegen"]


def compile_check(src: Path, work: Path, tag: str,
                  flags: list[str] = STRICT_FLAGS,
                  pkgs: list[str] = TIER10_PKGS) -> tuple[Path, Path]:
    """Build a gate binary into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = ([PINNED_GHC, "--make"] + flags + ["-threaded", "-rtsopts"]
           + pkgs + COMMON_INC
           + ["-main-is", "Main", str(src),
              "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)])
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} gate build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             args: list[str] | None = None,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = failing legs failed the tally gate);
    anything else is a crash."""
    out = work / out_name
    cmd = [str(exe)] + (args or []) + ["+RTS", "-M512m", "-RTS"]
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run(cmd, cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="mb-clr-tier10-b3-")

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


class RegressionTier10B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_bench_builders_present(self) -> None:
        """The Tier10 bench-registry builders exist with exact shapes."""
        text = BENCH.read_text(encoding="utf-8")
        for frag in ("kernelNamesB10 :: [KernelSpec] -> [String]",
                     "kernelNames = kernelNamesB10 allKernels",
                     "lookupKernelB10 :: String -> [KernelSpec] -> Maybe KernelSpec",  # noqa: E501
                     "lookupKernel name = lookupKernelB10 name allKernels",
                     "Note [Tier10 B3 Corpus Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_bench_hot_paths_gone(self) -> None:
        """The old filter-then-first-hit registry search and
        whole-list ``map`` projection are gone from the bench
        corpus."""
        text = BENCH.read_text(encoding="utf-8")
        for frag in ("filter ((== name) . ksName)",
                     "map ksName allKernels"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_live_builders_present(self) -> None:
        """The Tier10 live-corpus builders exist with exact shapes."""
        text = LIVE.read_text(encoding="utf-8")
        for frag in ("liveCellCountB10 :: [LiveCell] -> Int",
                     "liveCellCount = liveCellCountB10 allLiveCells",
                     "liveCellIdsB10 :: [LiveCell] -> [(String, String)]",
                     "liveCellIds = liveCellIdsB10 allLiveCells",
                     "lookupLiveCellB10 :: String -> String -> [LiveCell] -> Maybe LiveCell",  # noqa: E501
                     "lookupLiveCell bid variant = lookupLiveCellB10 bid variant allLiveCells",  # noqa: E501
                     "Note [Tier10 B3 Live Corpus Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_live_hot_paths_gone(self) -> None:
        """The old comprehension-then-first-hit search, pair
        projection, and ``length`` census are gone from the live
        corpus."""
        text = LIVE.read_text(encoding="utf-8")
        for frag in ("[c | c <- allLiveCells, cellBenchmark c == bid",
                     "[(cellBenchmark c, cellVariant c) | c <- allLiveCells]",
                     "liveCellCount = length allLiveCells"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_nofib_builders_present(self) -> None:
        """The Tier10 NoFib builders exist with exact shapes."""
        text = NOFIB.read_text(encoding="utf-8")
        for frag in ("nofibKernelClassB10 :: NofibKernel -> Either String CilTypeDef",  # noqa: E501
                     "nofibKernelClass = nofibKernelClassB10",
                     "findKernelB10 :: String -> [NofibKernel] -> Maybe NofibKernel",  # noqa: E501
                     "nofibReportJsonB10 :: [NofibResult] -> String",
                     "nofibReportJson = nofibReportJsonB10",
                     "rowJsonB10 :: NofibResult -> ShowS",
                     "Note [Tier10 B3 NoFib Linearization]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_nofib_hot_paths_gone(self) -> None:
        """The old filter-then-match class/search builds and the
        ``concat (intersperse ...)`` report assembly are gone."""
        text = NOFIB.read_text(encoding="utf-8")
        for frag in ("filter defines (caTypes",
                     "filter ((== n) . nkName)",
                     "filter ((== name) . nkName)",
                     "concat (intersperse \",\""):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_profiler_builders_present(self) -> None:
        """The Tier10 profiler builders exist with exact shapes."""
        text = PROF.read_text(encoding="utf-8")
        for frag in ("countSubB10 :: ByteString -> ByteString -> Int",
                     "countSub = countSubB10",
                     "countBothB10 :: ByteString -> ByteString -> ByteString -> (Int, Int)",  # noqa: E501
                     "smValuetupleHits = fst needleHits",
                     "smTmcHits = snd needleHits",
                     "Note [Tier10 B3 Single-Pass Telemetry]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_profiler_hot_paths_gone(self) -> None:
        """The old ``breakSubstring`` split-pair scans are gone from
        the profiler."""
        text = PROF.read_text(encoding="utf-8")
        for frag in ("BS.breakSubstring",):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_common_builders_present(self) -> None:
        """The Tier10 oracle builders exist with exact shapes."""
        text = COMMON.read_text(encoding="utf-8")
        for frag in ("isTopDeclB10 :: String -> Bool",
                     "partitionTopB10 :: [String] -> ([String], [String])",
                     "unlinesB10 :: [String] -> ShowS",
                     "mkNativeSourceB10 :: String -> String",
                     "mkNativeSource = mkNativeSourceB10",
                     "Note [Tier10 B3 Oracle Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_common_hot_paths_gone(self) -> None:
        """The old two-pass top-decl filter pair and the ``unlines``
        build are gone from the oracle path."""
        text = COMMON.read_text(encoding="utf-8")
        for frag in ("filter isTopDecl rawLines",
                     "filter (not . isTopDecl) rawLines",
                     "  in unlines"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_no_new_lowering_flags(self) -> None:
        """Zero new flags: no ``-fclr-``/``-fjvm-``/``GHC_`` toggles on
        the lines this slice adds to the implementation files."""
        for path in [BENCH, LIVE, NOFIB, PROF, COMMON]:
            added = RegressionTier10B3Tests._added_lines(path)
            with self.subTest(path=path.name):
                for frag in ("-fclr-", "-fjvm-", "GHC_", "-dmstg-",
                             "--opt-mstg"):
                    self.assertNotIn(frag, "\n".join(added),
                                     msg=f"new flag in {path.name}: {frag}")

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier10-b3`` legs exist with the exact
        triad counts (17 bench + 17 live + 19 nofib + 14 profiler
        + 14 common)."""
        text = CHECK.read_text(encoding="utf-8")
        for frag in ("mb-clr-tier10-b3-bench",
                     "mb-clr-tier10-b3-live",
                     "mb-clr-tier10-b3-nofib",
                     "mb-clr-tier10-b3-profiler",
                     "mb-clr-tier10-b3-common",
                     "expectedAsserts = 17 + 17 + 19 + 14 + 14",
                     "\"fib20\"",
                     "\"collatz27\"",
                     "\"higher-order-pap\"",
                     "\"bogus-unit\"",
                     "\"unit-a\""):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_commit_scope(self) -> None:
        """The slice commit (or, pre-commit, the working tree) touches
        only owned files, never the sibling lowering lane (safe ``git
        log`` resolution, zero bare ``git status`` when the commit
        exists)."""
        paths = touched_paths()
        if paths is None:
            paths = status_paths()
        for path in paths:
            if not path or path.startswith(".build/") or path == ".build":
                continue
            if path.endswith("/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, OWNED,
                              msg=f"unowned file touched: {path}")
                self.assertNotIn(path, FORBIDDEN,
                                 msg=f"sibling-lane file touched: {path}")

    def test_no_sibling_lane_edits(self) -> None:
        """The sibling lowering-lane files are byte-identical to HEAD."""
        try:
            proc = subprocess.run(
                ["git", "diff", "--name-only", "HEAD", "--",
                 "native-hs/clr/CilAst.hs",
                 "native-hs/clr/ClrFfiLowering.hs",
                 "native-hs/clr/ClrIlcPipeline.hs",
                 "native-hs/clr/ClrAotSingleCapOpt.hs",
                 "native-hs/clr/GhcClrRtsGen.hs",
                 "native-hs/clr/CilDllWriter.hs",
                 "native-hs/clr/PeCliVerifier.hs",
                 "native-hs/clr/CilBlobSig.hs",
                 "native-hs/clr/JstgToCil.hs",
                 "native-hs/clr/ClrLiveExeEmitter.hs",
                 "native-hs/clr/ClrLiveRunner.hs",
                 "native-hs/clr/ClrTargetInfo.hs",
                 "native-hs/clr/ClrCompilerDaemon.hs",
                 "native-hs/clr/CilSimOracle.hs"],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            self.skipTest("git unavailable")
        if proc.returncode != 0:
            self.skipTest("git diff unavailable")
        self.assertEqual(proc.stdout.strip(), "",
                         msg=f"sibling-lane diff:\n{proc.stdout.strip()}")

    @staticmethod
    def _added_lines(path: Path) -> list[str]:
        """Lines this slice adds: the ``+`` hunk lines for tracked
        files, the whole file for the new (untracked) check/test.
        Pre-existing partials in untouched hunks are out of scope."""
        try:
            proc = subprocess.run(
                ["git", "diff", "-U0", "--", str(path)],
                cwd=REPO, capture_output=True, text=True, timeout=60)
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
                    cwd=REPO, capture_output=True, text=True,
                    timeout=60)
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
    """positive (+) leg, unconditional: Tier10 shapes hold in source."""

    @staticmethod
    def _added_ranges(path: Path) -> list[tuple[int, int]] | None:
        """1-based ``[start, end)`` added-line ranges for ``path``
        from unstaged plus staged ``-U0`` hunks; ``None`` means the
        whole file is new (untracked or newly added)."""
        ranges: list[tuple[int, int]] = []
        for cached in ([], ["--cached"]):
            try:
                proc = subprocess.run(
                    ["git", "diff", "-U0"] + cached + ["--", str(path)],
                    cwd=REPO, capture_output=True, text=True, timeout=60)
            except (OSError, subprocess.TimeoutExpired):
                continue
            if proc.returncode != 0:
                continue
            for line in proc.stdout.splitlines():
                match = re.match(
                    r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@", line)
                if not match:
                    continue
                start = int(match.group(1))
                count = int(match.group(2)) if match.group(2) else 1
                if count > 0:
                    ranges.append((start, start + count))
        if ranges:
            return ranges
        try:
            proc = subprocess.run(
                ["git", "status", "--porcelain=v1", "--", str(path)],
                cwd=REPO, capture_output=True, text=True,
                timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return []
        flag = proc.stdout.strip()[:2]
        if flag in ("??", "A "):
            return None
        return []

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
        """INV-QUAL-004: every in-scope ``See Note`` reference on the
        lines this slice adds resolves to a ``Note`` definition.
        Pre-existing references in untouched hunks are out of scope
        (same rule as the partials leg)."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        ranges = {str(path): self._added_ranges(path) for path in EDITED}
        dangling = [(path, lineno, ref) for path, lineno, ref in refs
                    if ref not in union
                    and (ranges[path] is None
                         or any(start <= lineno < end
                                for start, end in ranges[path]))]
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

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the lowering
        # path in the lines this slice adds. Pre-existing corpus
        # fixtures in untouched hunks are out of scope; the check
        # exercises real-corpus kernels (fib20, collatz27,
        # higher-order-pap) as data, and the B10 bodies branch on
        # shapes only.
        _bench_ids = [
            "nqueens", "tail-sum", "primes", "word-bitops",
            "carry-overflow", "bytearray-compare-copy", "fib", "tak",
            "collatz", "rb-tree-map", "bernoulli", "mvar-pingpong",
            "atomic-primops-cas", "stm-contended-bank", "thread-ring",
            "thread-enumerate", "exception-catch-unwind",
            "ffi-downcall-upcall", "bytestring-builder-binary",
            "text-utf8-pipeline", "binary-protocol-codec",
            "huffman-codec-roundtrip", "mtl-service-pipeline",
            "json-parse-render", "addr-scan-copy",
        ]
        quoted = re.compile('"(?:' + "|".join(_bench_ids) + ')"')
        for path in EDITED:
            added = RegressionTier10B3Tests._added_lines(path)
            with self.subTest(path=path.name):
                hits = quoted.findall("\n".join(added))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-tier10-b3-check`` binary, strict-flags
    build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "tier10b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "tier10b3-check.out")

    def test_build_is_strict_clean(self) -> None:
        """The slice gate builds clean under the strict Tier10 flags."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")
        log_text = self.log.read_text(encoding="utf-8")
        self.assertNotIn("warning", log_text.lower(),
                         msg=f"warnings in gate build:\n{log_text[-2000:]}")

    def test_bench_leg_passes(self) -> None:
        """The bench leg passes with exact counts (17 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier10-b3-bench -- asserts=17 failed=0",
            self.gate_out)

    def test_live_leg_passes(self) -> None:
        """The live leg passes with exact counts (17 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier10-b3-live -- asserts=17 failed=0",
            self.gate_out)

    def test_nofib_leg_passes(self) -> None:
        """The NoFib leg passes with exact counts (19 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier10-b3-nofib -- asserts=19 failed=0",
            self.gate_out)

    def test_profiler_leg_passes(self) -> None:
        """The profiler leg passes with exact counts (14 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier10-b3-profiler -- asserts=14 failed=0",
            self.gate_out)

    def test_common_leg_passes(self) -> None:
        """The common leg passes with exact counts (14 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier10-b3-common -- asserts=14 failed=0",
            self.gate_out)

    def test_tally_exact(self) -> None:
        """The full tally is exact (81 asserts, zero failures)."""
        self.assertIn(EXPECTED_TALLY, self.gate_out)


class LiveSiblingNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: retained sibling gates (shared-file edits must not
    regress them), documented ``-Wall -Werror`` builds."""

    SIBLINGS = {
        "tier9b3": (REPO / "native-hs" / "clr" / "MbClrTier9B3Check.hs",
                    ["tally: asserts=137 failed=0"],
                    STRICT_FLAGS),
        "tier8b3": (REPO / "native-hs" / "clr" / "MbClrTier8B3Check.hs",
                    ["tally: asserts=133 failed=0"],
                    STRICT_FLAGS),
        "tier7b3": (REPO / "native-hs" / "clr" / "MbClrTier7B3Check.hs",
                    ["tally: asserts=127 failed=0"],
                    STRICT_FLAGS),
        "cilemitb3": (REPO / "native-hs" / "clr" / "MbClrCilEmitB3Check.hs",
                      ["tally: asserts=53 failed=0"],
                      BASE_FLAGS),
        "tier6b3": (REPO / "native-hs" / "clr" / "MbClrTier6B3Check.hs",
                    ["mb-clr-tier6-b3-determinism",
                     "mb-clr-tier6-b3-blob",
                     "mb-clr-tier6-b3-corrupt"],
                    BASE_FLAGS),
        "tier5b3": (REPO / "native-hs" / "clr" / "MbClrTier5B3Check.hs",
                    ["mb-clr-tier5-b3"],
                    BASE_FLAGS),
    }

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.results: dict[str, str] = {}
        for tag, (src, _wants, flags) in cls.SIBLINGS.items():
            if tag == "tier9b3":
                pkgs = TIER9_PKGS
            else:
                pkgs = COMMON_PKGS
            work = Path(cls._live_tmp.name, tag)
            work.mkdir(parents=True, exist_ok=True)
            _log, exe = compile_check(src, work, tag, flags=flags,
                                      pkgs=pkgs)
            cls.results[tag] = run_gate(exe, work, f"{tag}-check.out")

    def test_sibling_gates_pass(self) -> None:
        """Every retained sibling gate passes after this slice: the
        expected legs print and no leg reports failure."""
        for tag, (_src, wants, _flags) in self.SIBLINGS.items():
            with self.subTest(tag=tag):
                for want in wants:
                    self.assertIn(want, self.results[tag],
                                  msg=f"{tag} output suffix:\n"
                                  f"{self.results[tag][-2000:]}")
                self.assertNotIn("FAIL", self.results[tag],
                                 msg=f"{tag} failures:\n"
                                 f"{self.results[tag][-2000:]}")
                self.assertNotIn("Fail:", self.results[tag],
                                 msg=f"{tag} failures:\n"
                                 f"{self.results[tag][-2000:]}")


class FlagSprawlTests(unittest.TestCase):
    """Zero new flags: the Tier10 slice adds no toggles, so the audit
    must report no drift attributable to Tier10 files or symbols."""

    TIER10_MARKERS = ("MbClrTier10B3", "lookupKernelB10", "kernelNamesB10",
                      "lookupLiveCellB10", "liveCellIdsB10",
                      "liveCellCountB10", "nofibKernelClassB10",
                      "findKernelB10", "nofibReportJsonB10", "rowJsonB10",
                      "countSubB10", "countBothB10", "isTopDeclB10",
                      "partitionTopB10", "unlinesB10", "mkNativeSourceB10",
                      "Tier10 B3")

    def test_no_tier10_flag_drift(self) -> None:
        try:
            proc = subprocess.run(
                [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                cwd=REPO, capture_output=True, text=True, timeout=600)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"flag audit unavailable: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        for marker in self.TIER10_MARKERS:
            with self.subTest(marker=marker):
                self.assertNotIn(marker, combined,
                                 msg=f"Tier10 drift in flag audit: {marker}")


class LiveDotnetTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: real .NET 10 SDK presence for the Tier10-optimized
    emission. Skips honestly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.dotnet = find_dotnet()
        cls.ghc = PINNED_GHC

    def test_dotnet_sdk_is_10(self) -> None:
        """A .NET 10 SDK resolves and reports a 10.x version."""
        if self.dotnet is None:
            self.skipTest("no dotnet SDK (live .NET leg)")
        try:
            proc = subprocess.run([self.dotnet, "--version"],
                                  capture_output=True, text=True,
                                  timeout=120)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"dotnet unavailable: {exc}")
        self.assertEqual(proc.returncode, 0, msg="dotnet --version failed")
        self.assertTrue(proc.stdout.strip().startswith("10."),
                        msg=f"not .NET 10: {proc.stdout.strip()!r}")


if __name__ == "__main__":
    unittest.main()

