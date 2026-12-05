from __future__ import annotations

"""P0 perf triad: BATCH 136 native CLR runner/corpus/harness/profiler O(N log N).

Single-pass strict folds, first-hit/exact-unique walks, ``ShowS``
difference-list rendering, ``IORef`` difference-list timing
accumulators, and shared oracle splices for the remaining untouched
``native-hs/clr/`` runner, corpus, harness, and profiler modules, all
general-purpose and benchmark-agnostic (INV-QUAL-006: no
benchmark-name special-casing anywhere in this slice).

Owned paths (this test plus)::

    native-hs/clr/ClrBenchCorpus.hs
    native-hs/clr/ClrBenchMain.hs
    native-hs/clr/ClrLiveBenchCorpus.hs
    native-hs/clr/ClrLiveKernelCommon.hs
    native-hs/clr/ClrLiveKernelsTier1.hs
    native-hs/clr/ClrLiveKernelsTier2.hs
    native-hs/clr/ClrLiveKernelsTier2b.hs
    native-hs/clr/ClrLiveKernelsTier3.hs
    native-hs/clr/ClrLiveKernelsTier4.hs
    native-hs/clr/ClrLiveMain.hs
    native-hs/clr/ClrLiveNofibCorpus.hs
    native-hs/clr/ClrLiveNofibKernels.hs
    native-hs/clr/ClrLiveRunner.hs
    native-hs/clr/ClrNofibHarness.hs
    native-hs/clr/ClrNofibLiveExe.hs
    native-hs/clr/ClrNofibLiveMain.hs
    native-hs/clr/ClrTelemetryProfiler.hs
    native-hs/clr/PerfNativeClrRunnerB3Check.hs
    tests/bench/test_perf_native_clr_runner_b3_triad.py

Slice overview: the runner gains ``checkSamplesB3`` (one strict walk
replacing three ``any`` traversals) and ``countIfB3`` (one strict
census behind ``length . filter``); the live driver accumulates timing
samples on the right of ``IORef`` difference lists instead of
left-nested ``(++)``; the profiler fuses the method-body census
(``bodyCensusB3``), resolves entries in one ``foldr`` pass
(``resolveEntryB3``), and counts nodes with strict folds; the harness
reports ``(total, passed)`` in one fold (``reportCountsB3``), resolves
the JSTG leg first-hit (``findJstgEntryB3``), and assembles queens rows
as difference lists; the NoFib corpus and live-exe wrapper search
exact-unique first-hit (``lookupProgramB3``/``findEntryB3``); the
bench runner renders kernel lines via ``ShowS`` (``oneLineB3``); the
oracle builder shares one indented splice. Legacy entry points
delegate with byte-identical output where the shape is shared. The
canonical MSTG->CIL lowering path is untouched (INV-TEST-004), and
every reference oracle keeps its exact meaning and values.

Run::

    python3 -m unittest tests.bench.test_perf_native_clr_runner_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``perf-native-clr-runner-b3-check`` binary with the task flag set
(``-O0 -Wall -Werror -Wincomplete-patterns``) plus the bench-runner
binary, then runs the check with ``--runner`` and asserts the exact
triad tally (258 asserts). The retained legs rebuild and rerun the
sibling ``mb-clr-tier10-b3`` and ``mb-clr-tier9-b3`` gates with their
documented flags, asserting zero failures (no regressions from the
shared-file edits; the B3 additions are additive and value-identical).
The flag-sprawl leg asserts the slice introduces zero new CLI flags.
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
CLR = REPO / "native-hs" / "clr"
CHECK = CLR / "PerfNativeClrRunnerB3Check.hs"
RUNNER_SRC = CLR / "ClrBenchMain.hs"
EDITED = [
    CLR / "ClrBenchMain.hs",
    CLR / "ClrLiveKernelCommon.hs",
    CLR / "ClrLiveMain.hs",
    CLR / "ClrLiveNofibCorpus.hs",
    CLR / "ClrLiveRunner.hs",
    CLR / "ClrNofibHarness.hs",
    CLR / "ClrNofibLiveExe.hs",
    CLR / "ClrTelemetryProfiler.hs",
    CHECK,
]
#: Files this lane must never touch (the sibling lowering, emission,
#: verification, target-info, daemon, FFI, AOT, and perf-JSON lanes).
FORBIDDEN = {
    "native-hs/clr/CilAst.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/CilSimOracle.hs",
    "native-hs/clr/ClrAotSingleCapOpt.hs",
    "native-hs/clr/ClrCompilerDaemon.hs",
    "native-hs/clr/ClrCompilerMain.hs",
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrLiveExeEmitter.hs",
    "native-hs/clr/ClrPerfJsonEmitter.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/CabalClrSources.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/PeCliVerifier.hs",
}
#: Files this slice may touch (the eight edited implementation files,
#: the new slice check, plus this triad test).
OWNED = {
    "native-hs/clr/ClrBenchMain.hs",
    "native-hs/clr/ClrLiveKernelCommon.hs",
    "native-hs/clr/ClrLiveMain.hs",
    "native-hs/clr/ClrLiveNofibCorpus.hs",
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/ClrNofibHarness.hs",
    "native-hs/clr/ClrNofibLiveExe.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
    "native-hs/clr/PerfNativeClrRunnerB3Check.hs",
    "tests/bench/test_perf_native_clr_runner_b3_triad.py",
}
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "BATCH 136:"
#: The exact triad tally asserted by the gate binary.
EXPECTED_TALLY = "tally: asserts=258 failed=0"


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
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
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


BASE_FLAGS = ["-O0", "-Wall", "-Werror", "-Wincomplete-patterns"]
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "process"]
COMMON_INC = ["-inative-hs/clr", "-inative-hs/jstg",
              "-inative-hs/mstg", "-inative-hs/codegen"]


def compile_check(src: Path, work: Path, tag: str,
                  flags: list[str] = BASE_FLAGS,
                  pkgs: list[str] = COMMON_PKGS) -> tuple[Path, Path]:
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
    """Run a gate binary (``+RTS -M2G -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = failing legs failed the tally gate);
    anything else is a crash."""
    out = work / out_name
    cmd = [str(exe)] + (args or []) + ["+RTS", "-M2G", "-RTS"]
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run(cmd, cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SourceShapeTest(unittest.TestCase):
    """Regression: the B3 helpers, note, and ownership hold."""

    def test_b3_helpers_present(self) -> None:
        """Every edited file exposes its B3 entry point."""
        expected = {
            "ClrBenchMain.hs": ["oneLineB3"],
            "ClrLiveKernelCommon.hs": ["indented"],
            "ClrLiveMain.hs": ["countIfB3"],
            "ClrLiveNofibCorpus.hs": ["lookupProgramB3"],
            "ClrLiveRunner.hs": ["checkSamplesB3", "countIfB3",
                                 "Note [B3 CLR Runner Perf]"],
            "ClrNofibHarness.hs": ["reportCountsB3", "findJstgEntryB3",
                                   "bodyB3", "queensAsmN"],
            "ClrNofibLiveExe.hs": ["findEntryB3"],
            "ClrTelemetryProfiler.hs": ["bodyCensusB3", "resolveEntryB3"],
        }
        for name, frags in expected.items():
            text = (CLR / name).read_text(encoding="utf-8")
            for frag in frags:
                self.assertIn(frag, text, f"{name} lacks {frag}")

    def test_note_cross_reference(self) -> None:
        """The canonical note lives in ClrLiveRunner; every edited
        module points at it (mechanical Note discipline)."""
        runner = (CLR / "ClrLiveRunner.hs").read_text(encoding="utf-8")
        self.assertIn("-- Note [B3 CLR Runner Perf]", runner)
        for name in ["ClrBenchMain.hs", "ClrLiveKernelCommon.hs",
                     "ClrLiveMain.hs", "ClrLiveNofibCorpus.hs",
                     "ClrNofibHarness.hs", "ClrNofibLiveExe.hs",
                     "ClrTelemetryProfiler.hs"]:
            text = (CLR / name).read_text(encoding="utf-8")
            self.assertIn("Note [B3 CLR Runner Perf]", text,
                          f"{name} lacks the B3 note reference")

    def test_no_new_cli_flags(self) -> None:
        """Zero new flags: no added string literal introduces a
        ``--`` long flag in the edited product files."""
        rev = slice_rev()
        if not rev:
            self.skipTest("slice commit absent (pre-commit run)")
        try:
            proc = subprocess.run(
                ["git", "diff-tree", "--no-commit-id", "-U0", "-r", rev,
                 "--"] + [str(p.relative_to(REPO)) for p in EDITED
                          if p != CHECK],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise AssertionError(f"flag diff failed: {exc}")
        added_flags = [ln for ln in proc.stdout.splitlines()
                       if ln.startswith("+") and not ln.startswith("+++")
                       and re.search(r'"--[a-z]', ln)]
        self.assertEqual(added_flags, [])

    def test_no_benchmark_literals_on_added_lines(self) -> None:
        """INV-QUAL-006: added lines carry no benchmark names."""
        rev = slice_rev()
        if not rev:
            self.skipTest("slice commit absent (pre-commit run)")
        try:
            proc = subprocess.run(
                ["git", "diff-tree", "--no-commit-id", "-U0", "-r", rev,
                 "--"] + [str(p.relative_to(REPO)) for p in EDITED],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise AssertionError(f"diff failed: {exc}")
        bench = re.compile(
            r"collatz|nqueens|tak\b|rfib|fannkuch|selsort|queens|primes|"
            r"bernoulli|paraffins|ackermann|fibheaps|integrate|exp3_8|"
            r"wheel-sieve|digits-of-e1")
        hits = [ln for ln in proc.stdout.splitlines()
                if ln.startswith("+") and not ln.startswith("+++")
                and bench.search(ln)]
        self.assertEqual(hits, [])

    def test_slice_touches_owned_only(self) -> None:
        """The slice commit (or working tree pre-commit) stays inside
        OWNED and never touches FORBIDDEN."""
        touched = touched_paths()
        if touched is None:
            touched = status_paths()
            self.assertTrue(touched, "no touched paths visible")
        for path in touched:
            self.assertIn(path, OWNED, f"slice touches unowned {path}")
            self.assertNotIn(path, FORBIDDEN,
                             f"slice touches forbidden {path}")


class SliceGateTest(unittest.TestCase):
    """+/-/regression gate: build the check and runner, run the tally."""

    def test_check_build_and_tally(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-runner-") as tmp:
            work = Path(tmp)
            _, check = compile_check(CHECK, work, "b3-slice")
            _, runner = compile_check(RUNNER_SRC, work, "b3-bench-runner")
            text = run_gate(check, work, "b3-tally.log",
                            args=["--runner", str(runner)])
        self.assertIn(EXPECTED_TALLY, text)
        self.assertNotIn("FAIL", text)


class RetainedGatesTest(unittest.TestCase):
    """Regression: the sibling Tier9/Tier10 gates still pass on the
    shared edited files (additive, value-identical edits only)."""

    TIER10_FLAGS = ["-O0", "-Wall", "-Werror", "-Wcompat",
                    "-Wincomplete-uni-patterns",
                    "-Wincomplete-record-updates", "-Widentities",
                    "-Wredundant-constraints", "-Wmissing-export-lists"]
    TIER10_PKGS = COMMON_PKGS
    TIER9_PKGS = COMMON_PKGS + ["-package", "unix"]

    def _retained(self, src_name: str, tag: str,
                  flags: list[str], pkgs: list[str],
                  tally: str, extra_args: list[str] | None = None) -> None:
        with tempfile.TemporaryDirectory(prefix=f"{tag}-") as tmp:
            work = Path(tmp)
            _, check = compile_check(CLR / src_name, work, tag,
                                     flags=flags, pkgs=pkgs)
            text = run_gate(check, work, f"{tag}.log", args=extra_args)
        self.assertIn(tally, text)
        self.assertNotIn("FAIL", text)

    def test_retained_tier10(self) -> None:
        self._retained("MbClrTier10B3Check.hs", "b3-tier10",
                       self.TIER10_FLAGS, self.TIER10_PKGS,
                       "tally: asserts=81 failed=0")

    def test_retained_tier9(self) -> None:
        self._retained("MbClrTier9B3Check.hs", "b3-tier9",
                       self.TIER10_FLAGS, self.TIER9_PKGS,
                       "tally: asserts=137 failed=0")


if __name__ == "__main__":
    unittest.main()
