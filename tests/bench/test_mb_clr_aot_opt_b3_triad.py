# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 ``mb-clr-aot-opt-b3`` slice.

B3 NativeAOT/ILC compilation and runner optimizations, all
general-purpose (INV-QUAL-006: zero benchmark-name special-casing):

* ``ClrTargetInfo``: total bindist triple selection plus a fail-closed
  target-triple gate (host triples never pass as the CLR target);
* ``ClrIlcPipeline``: cold-trimmed root descriptors (hot closures keep
  ``Preserve="all"``, cold closures drop to code-only roots, trimming
  cold reflection/stack-trace retention), fail-closed deterministic
  ``ilc``/linker response-file emission, and a candidate-file verifier;
* ``ClrTelemetryProfiler``: one shared verification per profile
  (``profileKernelOnce`` threading a single ``DllSummary`` through the
  ``*In`` variants instead of two profiler-owned full parses);
* ``ClrLiveRunner``: fail-closed timing statistics and dashboard cell
  gates (empty/non-finite/negative samples refused, stored ratios and
  classifications cross-checked).

Owned paths (this test plus)::

    native-hs/clr/ClrTargetInfo.hs
    native-hs/clr/ClrIlcPipeline.hs
    native-hs/clr/ClrTelemetryProfiler.hs
    native-hs/clr/ClrLiveRunner.hs
    native-hs/clr/MbClrAotOptB3Check.hs
    tests/bench/test_mb_clr_aot_opt_b3_triad.py

Slice overview: the CLR backend now selects triples fail-closed,
roots cold closures without forced reflection metadata, emits
response files through checked gates, profiles kernels with one
shared verification, and validates dashboard cells before they
enter the pairing.

Run::

    python3 -m unittest tests.bench.test_mb_clr_aot_opt_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-aot-opt-b3-check`` binary with ``-Wall -Werror -O0`` and
runs it, asserting the exact leg tallies. A second leg rebuilds the
existing ``ClrPhase4AotAndNofibCheck`` binary and asserts it still
exits 0 (no regressions from the additive-only implementation
changes).

INV-QUAL-007 triad mapping:

* regression: the new entry points and their exact shapes are pinned
  present (the pre-fix tree lacks every one of them), the wrapper
  paths stay message-identical to the pre-slice originals, and the
  slice commit touches only owned files.
* positive (+): valid behaviour that must stay green — triple
  selection on both bindists, checked emitters agreeing with the
  canonical paths, deterministic emission under permutation, the
  ``tak`` real-corpus profile agreeing across both paths at both pass
  levels, every classification boundary validating, plus the live
  gate runs below.
* negative (-): fail-closed behaviour — empty app names, absolute /
  ``..`` / remote response-file inputs, hot/cold overlap, truncated /
  RID-swapped / subset / duplicated / unsorted response files,
  corrupt or empty images, unknown entries, empty / non-finite /
  negative timing samples, and malformed dashboard cells all refuse
  deterministically; plus the ``audit_flag_sprawl.py --check`` gate
  proving zero new flags.
"""

from __future__ import annotations

import glob
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
TARGETINFO = REPO / "native-hs" / "clr" / "ClrTargetInfo.hs"
ILCPIPELINE = REPO / "native-hs" / "clr" / "ClrIlcPipeline.hs"
TELEMETRY = REPO / "native-hs" / "clr" / "ClrTelemetryProfiler.hs"
RUNNER = REPO / "native-hs" / "clr" / "ClrLiveRunner.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrAotOptB3Check.hs"
EDITED = [TARGETINFO, ILCPIPELINE, TELEMETRY, RUNNER, CHECK]
#: Implementation files scanned for benchmark-name literals. The
#: slice leg (``MbClrAotOptB3Check.hs``) is intentionally excluded:
#: it names the ``tak`` corpus kernel for genuine real-corpus
#: coverage (INV-QUAL-006 bans special-casing by benchmark identity,
#: not naming a corpus kernel in a test).
IMPL_EDITED = [TARGETINFO, ILCPIPELINE, TELEMETRY, RUNNER]
NEW_NOTES = ["B3 Cold-Trimmed Roots", "B3 Single-Verify Telemetry"]
#: Files this slice may touch (the four implementation files, the
#: slice leg, plus this triad test).
OWNED = {
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/MbClrAotOptB3Check.hs",
    "tests/bench/test_mb_clr_aot_opt_b3_triad.py",
}
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-aot-opt-b3:"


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


def compile_check(src: Path, work: Path, tag: str,
                  opt: str = "-O0",
                  extra_packages: tuple[str, ...] = ()) -> tuple[Path, Path]:
    """Build a gate binary (``-Wall -Werror``) into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = [PINNED_GHC, "--make", opt, "-Wall", "-Werror", "-threaded",
           "-rtsopts", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "containers",
           "-package", "directory", "-package", "filepath"]
    for package in extra_packages:
        cmd += ["-package", package]
    cmd += ["-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg",
            "-inative-hs/codegen",
            "-main-is", "Main", str(src),
            "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)]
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
            f"{tag} -Wall -Werror build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             timeout: int = 1800,
             rts: tuple[str, ...] = ("+RTS", "-M512m", "-RTS"),
             expect_zero: bool = False) -> str:
    """Run a gate binary under a bounded heap cap. Exit 0/1 both mean
    "ran to verdicts" (1 = failing legs); anything else is a crash.
    With ``expect_zero``, a nonzero exit itself fails the gate."""
    out = work / out_name
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run([str(exe), *rts],
                              cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    if expect_zero and proc.returncode != 0:
        raise AssertionError(
            f"check binary exited {proc.returncode}, expected 0:\n"
            f"{text[-3000:]}")
    return text


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="mb-clr-aot-opt-b3-")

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


class RegressionSourcePins(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_triple_gate_present(self) -> None:
        """The fail-closed triple gate exists with its exact shape
        (the pre-fix module had no triple validation at all)."""
        text = TARGETINFO.read_text(encoding="utf-8")
        self.assertIn("clrTargetTripleFor :: Bool -> String", text)
        self.assertIn("clrTargetTripleFor isAot", text)
        self.assertIn("clrValidateTriple :: String -> Either String Bool", text)
        self.assertIn('refusing non-CLR target triple: "', text)
        self.assertIn("clrTargetTripleFor", text.split(") where")[0])

    def test_cold_trim_present(self) -> None:
        """The B3 cold-trimmed descriptor exists with its hot/cold
        split (the pre-fix pipeline rooted everything Preserve=all)."""
        text = ILCPIPELINE.read_text(encoding="utf-8")
        for frag in ("rootDescriptorXmlB3",
                     "rootDescriptorXmlB3Checked",
                     '" />"',
                     'cold-trimmed',
                     "Note [B3 Cold-Trimmed Roots]",
                     "refusing hot/cold closure overlap: ",
                     "refusing empty app name for B3 root descriptor"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_checked_emission_present(self) -> None:
        """The checked response-file gates exist (the pre-fix
        emitters never refused an unconfined input)."""
        text = ILCPIPELINE.read_text(encoding="utf-8")
        for frag in ("ilcResponseFileChecked",
                     "nativeLinkerRspChecked",
                     "verifyIlcResponseFile",
                     "confineIlcInputs",
                     "refusing empty app name for ilc response file",
                     "refusing empty app name for native linker response file"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_single_verify_present(self) -> None:
        """The shared-summary telemetry path exists (the pre-fix
        profiler verified the image once per stage)."""
        text = TELEMETRY.read_text(encoding="utf-8")
        for frag in ("profileKernelOnce",
                     "staticMetricsIn",
                     "resolveEntryMethodIn",
                     "oracleKernelValueIn",
                     "Note [B3 Single-Verify Telemetry]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_cell_gates_present(self) -> None:
        """The fail-closed runner statistics exist (the pre-fix
        runner had no checked mean, ratio, or cell gate)."""
        text = RUNNER.read_text(encoding="utf-8")
        for frag in ("meanNsChecked",
                     "ratioChecked",
                     "validateBenchCell",
                     "non-positive native mean",
                     "ratio mismatch: recomputed "):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-aot-opt-b3`` leg exists with its four
        legs and the exact assertion tallies."""
        text = CHECK.read_text(encoding="utf-8")
        for frag in ('"b3-target-info"', '"b3-ilc"', '"b3-telemetry"',
                     '"b3-runner"', '"MB-CLR-AOT-OPT-B3: "',
                     "if total >= 60 && failed == 0"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_commit_scope(self) -> None:
        """The slice commit (or, pre-commit, the working tree) touches
        only owned files (safe ``git log`` resolution, zero bare
        ``git status`` when the commit exists)."""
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


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: shapes hold in source."""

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

    def test_wrapper_identity_documented(self) -> None:
        """The pre-slice entry points stay thin message-identical
        wrappers (no behaviour drift under the B3 refactor)."""
        text = TELEMETRY.read_text(encoding="utf-8")
        for frag in ("Thin wrapper over",
                     "Message-identical to",
                     "message-identical thin",
                     "byte-identical"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal in the
        # implementation files. The slice leg names the ``tak`` corpus
        # kernel for genuine real-corpus coverage and is excluded here.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render|addr-scan-copy)"')
        for path in IMPL_EDITED:
            with self.subTest(path=path.name):
                hits = quoted.findall(path.read_text(encoding="utf-8"))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-aot-opt-b3-check`` binary,
    ``-Wall -Werror -O0`` build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "b3-check.out")

    def test_build_is_warning_clean(self) -> None:
        """The slice gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_target_info_leg_passes(self) -> None:
        self.assertIn(
            "Pass: b3-target-info -- asserts=10 failed=0",
            self.gate_out)

    def test_ilc_leg_passes(self) -> None:
        self.assertIn(
            "Pass: b3-ilc -- asserts=43 failed=0",
            self.gate_out)

    def test_telemetry_leg_passes(self) -> None:
        self.assertIn(
            "Pass: b3-telemetry -- asserts=17 failed=0",
            self.gate_out)

    def test_runner_leg_passes(self) -> None:
        self.assertIn(
            "Pass: b3-runner -- asserts=24 failed=0",
            self.gate_out)

    def test_summary_tally_exact(self) -> None:
        """The exact INV-QUAL-007 triad tally: 94 assertions, none failing."""
        self.assertIn(
            "MB-CLR-AOT-OPT-B3: 94 assertions, 0 failures",
            self.gate_out)


class LivePhase4GateNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the existing ``ClrPhase4AotAndNofibCheck`` binary,
    ``-Wall -Werror -O1`` build (the exact ``check-clr-aot`` recipe),
    ``+RTS -N2 -M512m -RTS``. Additive-only slice changes must keep
    it green."""

    FULL_CHECK = REPO / "native-hs" / "clr" / "ClrPhase4AotAndNofibCheck.hs"

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "phase4-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(cls.FULL_CHECK, cls.work,
                                         "phase4", opt="-O1",
                                         extra_packages=("process",
                                                         "unix"))
        cls.gate_out = run_gate(cls.exe, cls.work, "phase4-check.out",
                                rts=("+RTS", "-N2", "-M512m", "-RTS"),
                                expect_zero=True)

    def test_build_is_warning_clean(self) -> None:
        """The Phase4 gate source builds clean under ``-Wall -Werror``."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_phase4_stays_green(self) -> None:
        """No regressions: the Phase4 binary exits 0 with zero
        failing assertions."""
        self.assertIn("failed=0", self.gate_out)


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: refusal taxonomy, canaries, artifact shape."""

    def test_refusal_taxonomy_stable(self) -> None:
        """Every out-of-contract input class the slice adds refuses
        with a fail-closed diagnostic."""
        ilc = ILCPIPELINE.read_text(encoding="utf-8")
        for frag in ("refusing empty app name for ilc response file",
                     "refusing empty app name for native linker response file",
                     "refusing empty app name for B3 root descriptor",
                     "refusing hot/cold closure overlap: ",
                     "refusing unconfined path: ",
                     "refusing remote path: ",
                     "ilc response file line "):
            with self.subTest(frag=frag):
                self.assertIn(frag, ilc)
        runner = RUNNER.read_text(encoding="utf-8")
        for frag in ("empty timing sample",
                     "non-positive native mean",
                     "negative target mean",
                     ": non-positive blocks",
                     ": empty oracle status",
                     ": classification mismatch"):
            with self.subTest(frag=frag):
                self.assertIn(frag, runner)

    def test_negative_canaries_present(self) -> None:
        """The tampered/corrupt/unknown-entry canaries exist in the
        slice leg (each must fail closed, never crash or pass)."""
        text = CHECK.read_text(encoding="utf-8")
        for name in ("refuse-truncated", "refuse-rid-swap",
                     "refuse-subset-refs", "refuse-dup-ref",
                     "refuse-unsorted-refs", "refuse-corrupt",
                     "refuse-unknown", "refuse-empty-app",
                     "refuse-b3-overlap", "refuse-abs-ref",
                     "refuse-dots-ref", "refuse-remote-ref",
                     "cell-refuse-", "mean-refuse-", "ratio-refuse-"):
            with self.subTest(name=name):
                self.assertIn(name, text)

    def test_truncated_image_refused(self) -> None:
        """The corrupt-image canary truncates to 64 bytes (a prefix
        that can never verify) and asserts refusal on both paths."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("BS.take 64 dll", text)

    def test_no_new_flags(self) -> None:
        """Zero new flags: the slice must not add compiler flags."""
        out = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"),
             "--check"],
            cwd=REPO, capture_output=True, text=True, timeout=120)
        self.assertEqual(out.returncode, 0,
                         msg="flag sprawl audit failed:\n"
                         f"{out.stdout[-2000:]}\n{out.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
