from __future__ import annotations

"""P0 multibackend CLR triad: Tier11 B3 driver/descriptor/report linearization.

First-hit RID search, sorted-merge closure splits, reversed-accumulator
argument parsing, first-hit routing stripping, single-pass case-fold
probes, and ``ShowS`` difference-list bundle, descriptor, preview, and
JSON rendering for the unified CLR/.NET 10 backend, all
general-purpose and benchmark-agnostic (INV-QUAL-006: no
benchmark-name special-casing anywhere in this slice).

Owned paths (this test plus)::

    native-hs/clr/ClrCompilerDaemon.hs
    native-hs/clr/ClrTargetInfo.hs
    native-hs/clr/ClrCompilerMain.hs
    native-hs/clr/ClrIlcPipeline.hs
    native-hs/clr/ClrLiveExeEmitter.hs
    native-hs/clr/ClrPerfJsonEmitter.hs
    native-hs/clr/MbClrTier11B3Check.hs
    tests/bench/test_mb_clr_tier11_b3_triad.py

Slice overview: the daemon layer replaces the four-comparison routing
predicate and filter-based stripping with O(1)-reject predicates and
one-pass stripping; the target layer replaces the per-hostile
``elem`` rescans with one strict hit-flag pass and renders the
``-D`` block through a builder; the driver replaces the lowered-copy
language/suffix probes with allocation-free fold-case probes,
replaces quadratic flag re-appending with reversed accumulation, and
renders every bundle text through ``ShowS`` builders; the ILC layer
replaces the filtered RID search and per-element closure scans with
first-hit search and linear sorted merges, rendering the B3
descriptor through a builder; the emitter fuses note-text preview
with bundle construction; the JSON layer replaces per-character
``concatMap`` escape, recursive joins, and per-metric ``sum``
traversals with single-pass builders and one strict totals fold,
streaming rows and cells with no intermediate lists. Legacy entry
points delegate to the B11 cores with byte-identical output where the
shape is shared.

Run::

    python3 -m unittest tests.bench.test_mb_clr_tier11_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-tier11-b3-check`` binary with the strict Tier11 flag set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) and runs it, asserting the exact triad
tally (105 asserts). Retained legs rebuild and rerun the sibling
``mb-clr-tier10-b3`` / ``mb-clr-tier9-b3`` / ``mb-clr-tier8-b3`` gates
with their documented flags, asserting zero failures (no regressions
from the shared-file edits; the Tier11 additions are additive and
value-identical). Live ``dotnet`` legs skip honestly when .NET 10 is
absent. The flag-sprawl leg asserts the Tier11 slice introduces zero
new flags.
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
DAEMON = REPO / "native-hs" / "clr" / "ClrCompilerDaemon.hs"
TARGET = REPO / "native-hs" / "clr" / "ClrTargetInfo.hs"
MAIN = REPO / "native-hs" / "clr" / "ClrCompilerMain.hs"
ILC = REPO / "native-hs" / "clr" / "ClrIlcPipeline.hs"
EMITTER = REPO / "native-hs" / "clr" / "ClrLiveExeEmitter.hs"
PERF = REPO / "native-hs" / "clr" / "ClrPerfJsonEmitter.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrTier11B3Check.hs"
EDITED = [DAEMON, TARGET, MAIN, ILC, EMITTER, PERF, CHECK]
NEW_NOTES = ["Tier11 B3 Daemon Routing", "Tier11 B3 Target Probes",
             "Tier11 B3 Driver Linearization",
             "Tier11 B3 ILC Linearization", "Tier11 B3 Emitter Preview",
             "Tier11 B3 JSON Builders"]
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-tier11-b3:"
#: Files this slice may touch (the six implementation files, the new
#: slice check, plus this triad test).
OWNED = {
    "native-hs/clr/ClrCompilerDaemon.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/ClrCompilerMain.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrLiveExeEmitter.hs",
    "native-hs/clr/ClrPerfJsonEmitter.hs",
    "native-hs/clr/MbClrTier11B3Check.hs",
    "tests/bench/test_mb_clr_tier11_b3_triad.py",
}
#: Files this lane must never touch (the sibling corpus, lowering,
#: runner, oracle, and writer lanes; the Tier10 corpus/profiler files
#: are owned by the sibling slice and must stay untouched).
FORBIDDEN = {
    "native-hs/clr/ClrBenchCorpus.hs",
    "native-hs/clr/ClrLiveBenchCorpus.hs",
    "native-hs/clr/ClrNofibHarness.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
    "native-hs/clr/ClrLiveKernelCommon.hs",
    "native-hs/clr/CilAst.hs",
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/ClrAotSingleCapOpt.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/PeCliVerifier.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/CilSimOracle.hs",
}
#: The exact triad tally asserted by the gate binary.
EXPECTED_TALLY = "tally: asserts=105 failed=0"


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
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "process"]
TIER11_PKGS = COMMON_PKGS + ["-package", "unix"]
COMMON_INC = ["-inative-hs/clr", "-inative-hs/jstg",
              "-inative-hs/mstg", "-inative-hs/codegen"]


def compile_check(src: Path, work: Path, tag: str,
                  flags: list[str] = STRICT_FLAGS,
                  pkgs: list[str] = TIER11_PKGS) -> tuple[Path, Path]:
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
            prefix="mb-clr-tier11-b3-")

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


class RegressionTier11B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_daemon_builders_present(self) -> None:
        """The Tier11 daemon routing builders exist with exact shapes."""
        text = DAEMON.read_text(encoding="utf-8")
        for frag in ("isRoutingB11 :: String -> Bool",
                     "stripRoutingB11 :: [String] -> [String]",
                     "normalizeDaemonRequestB11",
                     "normalizeDaemonRequest = normalizeDaemonRequestB11",
                     "Note [Tier11 B3 Daemon Routing]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_daemon_hot_paths_gone(self) -> None:
        """The old four-comparison predicate and filter-based routing
        strip are gone from the daemon request path."""
        text = DAEMON.read_text(encoding="utf-8")
        for frag in ("filter (not . isRouting)",
                     "a == \"--daemon\" || a == \"--daemon-serve\""):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_target_builders_present(self) -> None:
        """The Tier11 target probe builders exist with exact shapes."""
        text = TARGET.read_text(encoding="utf-8")
        for frag in ("clrLeakedHostMacrosB11 :: [String] -> [String]",
                     "clrLeakedHostMacros = clrLeakedHostMacrosB11",
                     "renderCppDefinesB11 :: Bool -> ShowS",
                     "Note [Tier11 B3 Target Probes]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_target_hot_paths_gone(self) -> None:
        """The old per-hostile ``elem`` rescan is gone from the leak
        probe."""
        text = TARGET.read_text(encoding="utf-8")
        for frag in ("filter (`elem` defs) hostileHostMacros",):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_driver_builders_present(self) -> None:
        """The Tier11 driver builders exist with exact shapes."""
        text = MAIN.read_text(encoding="utf-8")
        for frag in ("parseXLangB11 :: String -> Either String (Maybe String)",  # noqa: E501
                     "parseXLangClr = parseXLangB11",
                     "srcSuffixesB11 :: [String]",
                     "isSuffixOfFoldCaseB11 :: String -> String -> Bool",  # noqa: E501
                     "hasSrcSuffixB11 :: String -> Bool",
                     "parseClrArgsB11 :: String -> [String] -> Either String ClrOptions",  # noqa: E501
                     "parseClrArgs = parseClrArgsB11",
                     "runtimeConfigJsonB11 :: String -> ShowS",
                     "depsJsonB11 :: String -> ShowS",
                     "launcherScriptB11 :: String -> ShowS",
                     "clrInfoTextB11 :: Bool -> ShowS",
                     "nativeManifestB11 :: [FilePath] -> ShowS",
                     "Note [Tier11 B3 Driver Linearization]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_driver_hot_paths_gone(self) -> None:
        """The old quadratic flag appends and lowered-copy probes are
        gone from the driver."""
        text = MAIN.read_text(encoding="utf-8")
        for frag in ("optClrArgs o ++ [a]",
                     "optSources o ++ [a]",
                     "optRtsOpts o ++ words a",
                     "optClrRefs o ++ [r]",
                     "optXOverrides o ++ [(a, lang)]",
                     "map toLower raw",
                     "any (`isSuffixOf` map toLower f)"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_ilc_builders_present(self) -> None:
        """The Tier11 ILC builders exist with exact shapes."""
        text = ILC.read_text(encoding="utf-8")
        for frag in ("parseRidB11 :: String -> Maybe TargetRid",
                     "parseRid = parseRidB11",
                     "minusSortedB11 :: Ord a => [a] -> [a] -> [a]",
                     "intersectSortedB11 :: Ord a => [a] -> [a] -> [a]",
                     "rootDescriptorXmlB11",
                     "rootDescriptorXmlB3Checked",
                     "Note [Tier11 B3 ILC Linearization]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_ilc_hot_paths_gone(self) -> None:
        """The old filtered RID search and per-element closure scans
        are gone from the ILC descriptor path."""
        text = ILC.read_text(encoding="utf-8")
        for frag in ("filter ((== s) . ridName)",
                     "not (c `elem` hotSet)",
                     "[c | c <- sortedNubB8 coldClosures, c `elem` hotSet]"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_emitter_builders_present(self) -> None:
        """The Tier11 emitter preview builders exist with exact shapes."""
        text = EMITTER.read_text(encoding="utf-8")
        for frag in ("bundleNotesTextB11 :: RealKernel -> Maybe (String, String) -> ShowS",  # noqa: E501
                     "emitPreviewB11 :: RealKernel -> Either String (LiveBundle, String)",  # noqa: E501
                     "emitRealKernel kernel = fst <$> emitPreviewB11 kernel",
                     "Note [Tier11 B3 Emitter Preview]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_emitter_hot_paths_gone(self) -> None:
        """The old standalone one-shot bundle walk is gone: emission
        routes through the fused preview core."""
        text = EMITTER.read_text(encoding="utf-8")
        for frag in ("emitRealKernel kernel = do",):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_perf_builders_present(self) -> None:
        """The Tier11 JSON builders exist with exact shapes."""
        text = PERF.read_text(encoding="utf-8")
        for frag in ("jsonEscapeB11 :: String -> ShowS",
                     "jsonEscape s = jsonEscapeB11 s \"\"",
                     "intercalateB11 :: String -> [String] -> ShowS",
                     "totalsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> TotalsB11",  # noqa: E501
                     "renderTotals rows = renderTotalsB11 (totalsB11 rows)",
                     "renderKernelRowB11 :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> ShowS",  # noqa: E501
                     "renderCellB11 :: (KernelSpec, KernelTelemetry, KernelTelemetry, String) -> ShowS",  # noqa: E501
                     "renderKernelRowsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS",  # noqa: E501
                     "renderCellsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS",  # noqa: E501
                     "data TotalsB11 = TotalsB11",
                     "Note [Tier11 B3 JSON Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_perf_hot_paths_gone(self) -> None:
        """The old per-character ``concatMap`` escape, recursive joins,
        per-metric ``sum`` traversals, and intermediate row/cell lists
        are gone from the JSON report path."""
        text = PERF.read_text(encoding="utf-8")
        for frag in ("concatMap esc s",
                     "sum [snd (ktEval t0)",
                     "sum [smInstrs (ktStatic t0)",
                     "join sep (x : xs) = x ++ sep",
                     "concatMap cellsFor rows",
                     "map renderKernelRow rows"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_no_new_lowering_flags(self) -> None:
        """Zero new flags: every ``-fclr-``/``-fjvm-``/``GHC_``/
        ``-dmstg-``/``--opt-mstg`` token on the lines this slice adds
        already exists at HEAD, so the slice introduces no novel
        toggles (the B11 driver walk reuses the exact legacy flag
        literals byte-for-byte; only HEAD-absent names fail)."""
        flag_re = re.compile(r"-fclr-[A-Za-z-]+|-fjvm-[A-Za-z-]+"
                             r"|-dmstg-[A-Za-z-]+|--opt-mstg[A-Za-z-]*"
                             r"|GHC_[A-Z_]+")
        for path in [DAEMON, TARGET, MAIN, ILC, EMITTER, PERF]:
            added = self._added_lines(path)
            try:
                proc = subprocess.run(
                    ["git", "show", "HEAD:" + str(path.relative_to(REPO))],
                    cwd=REPO, capture_output=True, text=True, timeout=60)
                baseline = proc.stdout if proc.returncode == 0 else ""
            except (OSError, subprocess.TimeoutExpired):
                baseline = ""
            new_flags = set(flag_re.findall("\n".join(added)))
            old_flags = set(flag_re.findall(baseline))
            with self.subTest(path=path.name):
                self.assertEqual(new_flags - old_flags, set(),
                                 msg=f"novel flags in {path.name}: "
                                 f"{sorted(new_flags - old_flags)}")

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier11-b3`` legs exist with the exact
        triad counts (16 daemon + 15 target + 18 driver-args + 14
        driver-render + 16 ilc + 12 emitter + 14 perf)."""
        text = CHECK.read_text(encoding="utf-8")
        for frag in ("mb-clr-tier11-b3-daemon",
                     "mb-clr-tier11-b3-target",
                     "mb-clr-tier11-b3-driver-args",
                     "mb-clr-tier11-b3-driver-render",
                     "mb-clr-tier11-b3-ilc",
                     "mb-clr-tier11-b3-emitter",
                     "mb-clr-tier11-b3-perf",
                     "expectedAsserts = 16 + 15 + 18 + 14 + 16 + 12 + 14",
                     "\"Both\"",
                     "\"ffi_helper\"",
                     "\"osx-arm64\""):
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
                 "native-hs/clr/ClrBenchCorpus.hs",
                 "native-hs/clr/ClrLiveBenchCorpus.hs",
                 "native-hs/clr/ClrNofibHarness.hs",
                 "native-hs/clr/ClrTelemetryProfiler.hs",
                 "native-hs/clr/ClrLiveKernelCommon.hs",
                 "native-hs/clr/CilAst.hs",
                 "native-hs/clr/ClrFfiLowering.hs",
                 "native-hs/clr/ClrAotSingleCapOpt.hs",
                 "native-hs/clr/GhcClrRtsGen.hs",
                 "native-hs/clr/CilDllWriter.hs",
                 "native-hs/clr/PeCliVerifier.hs",
                 "native-hs/clr/CilBlobSig.hs",
                 "native-hs/clr/JstgToCil.hs",
                 "native-hs/clr/ClrLiveRunner.hs",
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
    """positive (+) leg, unconditional: Tier11 shapes hold in source."""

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
        # exercises real-corpus kernels (fib20) and closure names
        # (Both/Cold/Hot) as data, and the B11 bodies branch on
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
            added = RegressionTier11B3Tests._added_lines(path)
            with self.subTest(path=path.name):
                hits = quoted.findall("\n".join(added))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-tier11-b3-check`` binary, strict-flags
    build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "tier11b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "tier11b3-check.out")

    def test_build_is_strict_clean(self) -> None:
        """The slice gate builds clean under the strict Tier11 flags."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")
        log_text = self.log.read_text(encoding="utf-8")
        self.assertNotIn("warning", log_text.lower(),
                         msg=f"warnings in gate build:\n{log_text[-2000:]}")

    def test_daemon_leg_passes(self) -> None:
        """The daemon leg passes with exact counts (16 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-daemon -- asserts=16 failed=0",
            self.gate_out)

    def test_target_leg_passes(self) -> None:
        """The target leg passes with exact counts (15 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-target -- asserts=15 failed=0",
            self.gate_out)

    def test_driver_args_leg_passes(self) -> None:
        """The driver-args leg passes with exact counts (18 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-driver-args -- asserts=18 failed=0",
            self.gate_out)

    def test_driver_render_leg_passes(self) -> None:
        """The driver-render leg passes with exact counts (14 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-driver-render -- asserts=14 failed=0",
            self.gate_out)

    def test_ilc_leg_passes(self) -> None:
        """The ILC leg passes with exact counts (16 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-ilc -- asserts=16 failed=0",
            self.gate_out)

    def test_emitter_leg_passes(self) -> None:
        """The emitter leg passes with exact counts (12 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-emitter -- asserts=12 failed=0",
            self.gate_out)

    def test_perf_leg_passes(self) -> None:
        """The perf leg passes with exact counts (14 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier11-b3-perf -- asserts=14 failed=0",
            self.gate_out)

    def test_tally_exact(self) -> None:
        """The full tally is exact (105 asserts, zero failures)."""
        self.assertIn(EXPECTED_TALLY, self.gate_out)


class LiveSiblingNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: retained sibling gates (shared-file edits must not
    regress them), documented ``-Wall -Werror`` builds."""

    SIBLINGS = {
        "tier10b3": (REPO / "native-hs" / "clr" / "MbClrTier10B3Check.hs",
                     ["tally: asserts=81 failed=0"],
                     STRICT_FLAGS),
        "tier9b3": (REPO / "native-hs" / "clr" / "MbClrTier9B3Check.hs",
                    ["tally: asserts=137 failed=0"],
                    STRICT_FLAGS),
        "tier8b3": (REPO / "native-hs" / "clr" / "MbClrTier8B3Check.hs",
                    ["tally: asserts=133 failed=0"],
                    STRICT_FLAGS),
    }

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.results: dict[str, str] = {}
        for tag, (src, _wants, flags) in cls.SIBLINGS.items():
            if tag == "tier9b3":
                pkgs = TIER11_PKGS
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
    """Zero new flags: the Tier11 slice adds no toggles, so the audit
    must report no drift attributable to Tier11 files or symbols."""

    TIER11_MARKERS = ("MbClrTier11B3", "isRoutingB11", "stripRoutingB11",
                      "normalizeDaemonRequestB11", "clrLeakedHostMacrosB11",
                      "renderCppDefinesB11", "parseXLangB11",
                      "hasSrcSuffixB11", "isSuffixOfFoldCaseB11",
                      "parseClrArgsB11", "runtimeConfigJsonB11",
                      "depsJsonB11", "launcherScriptB11", "clrInfoTextB11",
                      "nativeManifestB11", "parseRidB11", "minusSortedB11",
                      "intersectSortedB11", "rootDescriptorXmlB11",
                      "bundleNotesTextB11", "emitPreviewB11",
                      "jsonEscapeB11", "intercalateB11", "totalsB11",
                      "TotalsB11", "renderTotalsB11", "renderKernelRowB11",
                      "renderCellB11", "renderKernelRowsB11",
                      "renderCellsB11", "Tier11 B3")

    def test_no_tier11_flag_drift(self) -> None:
        try:
            proc = subprocess.run(
                [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                cwd=REPO, capture_output=True, text=True, timeout=600)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"flag audit unavailable: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        for marker in self.TIER11_MARKERS:
            with self.subTest(marker=marker):
                self.assertNotIn(marker, combined,
                                 msg=f"Tier11 drift in flag audit: {marker}")


class LiveDotnetTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: real .NET 10 SDK presence for the Tier11-optimized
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

