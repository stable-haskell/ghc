# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for closed-loop-remediation ``rem-p2-perf-sub2x``.

General exception/catch/unwind RTS fast path: 100% general-purpose
(identity-based ``Info`` + slot-count geometry in
``CatchFrame.tryUnwindSyncRaiseInline`` / ``Fiber.unwindRangeFast``; zero
benchmark, symbol, or constant special-casing), preserving INV-STACK-001..005
(explicit-stack accounting, no Java-stack-carried Haskell state) and
INV-RTS-001..002 (``throwTo`` delivery, masking, async-exception safety).

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* JVM numerator: ``P2ExceptionCatchFastpathCheck`` run live in both modes
  (flagless + ``-Dghcjvm.fastRuntime=true``), strict-javac built against
  the real RTS sources. Metrics are in-process ``System.nanoTime``
  per-operation costs (JVM startup excluded); the reported value per leg is
  the min over 3 fast-mode runs.
* Native denominator: the committed ``benchmarks``-style fixture
  ``tests/bench/fixtures/exception_catch_fastpath/Main.hs`` compiled with
  pinned native ``ghc -O2`` and run at two scales; per-op costs come from
  the cross-scale difference (process startup cancels out), min over 2 runs
  per scale. Exact outcome counters prove no dead code was eliminated.
* Gated ratios (``< 2.0``): sync catch, 8-deep nested catch, masked-region
  catch, ``throwTo`` delivery. Bare ``mask_`` is record-only by design:
  native ``mask_`` is a zero-stack-traffic annotation while any
  Haskell-stack RTS must materialize the restore frame, so the workloads
  are not symmetric; the binding mask constraint is exact restore +
  fail-closed deferral, pinned by the semantic legs. The native async leg
  is a deterministic single-threaded self-``throwTo`` (a cross-thread
  ping-pong flaked under host load with no closable race -- see the
  fixture); cross-thread interleave semantics stay pinned by the Java
  queue legs (LIFO order, masked deferral, empty drain).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fast-path engagement + decline pins (``p2-engage-jumps``
  proves the range-unwind pre-pass engaged on install;
  ``p2-decline-declines`` + ``p2-engage-declines`` prove the flagless
  decline leaves the stack untouched for the dispatcher slow path), the
  source-shape pins (no TEMP-PROBE/trace prints in the touched RTS files;
  ``tryUnwindSyncRaiseInline`` + ``unwindRangeFast`` present; no
  benchmark-name literals in the unwind code), and the retained
  ``Wave29AMExceptionUnwindFastPathCheck`` /
  ``Wave29ARExceptionUnwindSub2xCheck`` runs green in both modes.
* positive (+): valid general behaviour -- sync/nested/masked-catch/async
  live ratios ``< 2.0``; exact mask restore over all three ``Abi`` masks;
  async LIFO order + empty drain; ``STM_RETRY`` bypasses handlers; nested
  8-deep rethrow count exact.
* negative (-): refusals and fail-closed behaviour -- the Java check
  rejects CLI args (nonzero exit); the native fixture rejects bad argv and
  negative counts (nonzero exit); masked async is never delivered through
  the unmask-boundary bounce (fuel arms, request retained); ``STM_RETRY``
  never runs a handler; a flagless decline never moves the install path.
"""
from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2ExceptionCatchFastpathCheck.java"
AM_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave29AMExceptionUnwindFastPathCheck.java"
AR_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave29ARExceptionUnwindSub2xCheck.java"
FIXTURE = ROOT / "tests/bench/fixtures/exception_catch_fastpath/Main.hs"

CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
MAIN = ROOT / "jvm/rts/src/ghcjvm/rts/Main.java"
SCHEDULER = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"

RATIO_CAP = 2.0
JVM_REPEATS = 3
NATIVE_REPEATS = 2

# (sync, nestedRounds, mask, maskedCatch, async); scale 2 doubles all.
NATIVE_S1 = (2_000_000, 200_000, 10_000_000, 2_000_000, 100_000)
NATIVE_S2 = tuple(2 * c for c in NATIVE_S1)

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 180
NATIVE_BUILD_TIMEOUT = 600

# Gated ratio legs: (native metric key, native ops/scale fn, jvm metric key).
RATIO_LEGS = (
    ("sync", "p2-sync-ns-per-op"),
    ("nested", "p2-nested-ns-per-level"),
    ("masked-catch", "p2-masked-catch-ns-per-op"),
    ("async", "p2-async-ns-per-op"),
)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_checks(tmp: Path) -> Path:
    """Strict-javac the checks against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC),
         str(CHECK), str(AM_CHECK), str(AR_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, fast: bool,
               args: list[str] | None = None) -> subprocess.CompletedProcess:
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(classes), main]
    cmd += args or []
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _markers_and_metrics(out: str) -> tuple[set[str], dict[str, float]]:
    markers: set[str] = set()
    metrics: dict[str, float] = {}
    for line in out.splitlines():
        line = line.strip()
        if line.startswith("ok "):
            markers.add(line[3:].strip())
        m = re.match(r"metric (\S+)=(\S+)", line)
        if m:
            metrics[m.group(1)] = float(m.group(2))
    return markers, metrics


class ToolchainReportTests(unittest.TestCase):
    """Report the live toolchain; pin the fixture hash."""

    def test_toolchain_report(self) -> None:
        ghc = shutil.which("ghc")
        self.assertIsNotNone(ghc, msg="pinned native ghc is required")
        assert ghc is not None
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
        print("toolchain ghc: " + proc.stdout.strip()[:200])
        self.assertIn("9.14", proc.stdout, msg="expected GHC 9.14 series")
        self.assertTrue(_java_runs(), msg="java+ javac are required")
        java = shutil.which("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        print("toolchain java: " + (proc.stderr or proc.stdout).strip()
              .splitlines()[0][:200])
        self.assertTrue(FIXTURE.is_file(), msg=f"missing fixture: {FIXTURE}")
        digest = hashlib.sha256(FIXTURE.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("fixture sha256: " + digest)


class SourceShapeTests(unittest.TestCase):
    """Regression: the fast path stays general-purpose and probe-free."""

    def test_no_probe_debris(self) -> None:
        for path in (CATCH_FRAME, FIBER, MAIN, SCHEDULER):
            src = path.read_text()
            for token in ("TEMP-PROBE", "TRACE-PROBE", "TRACE-SPILL",
                          "TRACE-GROW", "TRACE-RESTORE", "TRACE-POP-SEGMENT",
                          "TRACE-SavedSegment", "probeFreshSpill",
                          "ghcjvm.probeFreshSpill"):
                self.assertNotIn(token, src,
                                 msg=f"{path.name} still carries {token}")
            self.assertNotIn("printStackTrace", src,
                             msg=f"{path.name} carries debug stack traces")

    def test_fast_path_present(self) -> None:
        catch = CATCH_FRAME.read_text()
        fiber = FIBER.read_text()
        for token in ("tryUnwindSyncRaiseInline", "unwindRangeFast",
                      "UNWIND_CATCH", "standardTrampoline"):
            self.assertIn(token, catch, msg=f"missing {token}")
        for token in ("unwindRangeFast", "unwindFastJumps",
                      "resetFuel", "pendingAsyncCount"):
            self.assertIn(token, fiber, msg=f"missing {token}")

    def test_no_benchmark_special_casing(self) -> None:
        # Strip line and block comments, then require zero benchmark,
        # symbol, or harness-name literals in the unwind code itself.
        stripped: list[str] = []
        for path in (CATCH_FRAME, FIBER):
            src = path.read_text()
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            src = "\n".join(
                line.split("//")[0] for line in src.splitlines())
            stripped.append(src)
        code = "\n".join(stripped).lower()
        for token in ("nofib", "criterion", "benchmark suite", "tak ",
                      "criterion.measurement", "bracket_nev", "modifyMVar_nev"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")
        self.assertNotIn("getsimpleName().equals".lower().replace(" ", ""),
                         code.replace(" ", ""),
                         msg="handler-name string dispatch in unwind code")


class CheckOutputCache:
    """Run each live leg once per session; share across test classes."""

    _tmpdirs: list = []
    classes: Path | None = None
    fast_runs: list[subprocess.CompletedProcess] = []
    flagless: subprocess.CompletedProcess | None = None
    am_fast: subprocess.CompletedProcess | None = None
    am_flagless: subprocess.CompletedProcess | None = None
    ar_fast: subprocess.CompletedProcess | None = None
    ar_flagless: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls.classes is not None:
            return
        assert _java_runs(), "java+javac are required"
        assert CHECK.is_file(), f"missing check: {CHECK}"
        tmpdir = tempfile.TemporaryDirectory(prefix="p2-exc-catch-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_checks(Path(tmpdir.name))
        assert cls.classes is not None
        for _ in range(JVM_REPEATS):
            proc = _run_check(cls.classes,
                              "ghcjvm.rts.P2ExceptionCatchFastpathCheck", True)
            assert proc.returncode == 0, ("fast check failed:\n"
                                                  + (proc.stdout or "")[-3000:]
                                                  + (proc.stderr or "")[-1000:])
            cls.fast_runs.append(proc)
        cls.flagless = _run_check(
            cls.classes, "ghcjvm.rts.P2ExceptionCatchFastpathCheck", False)
        assert cls.flagless.returncode == 0, ("flagless check failed:\n"
                                                      + (cls.flagless.stdout or "")[-3000:])
        cls.am_fast = _run_check(
            cls.classes, "ghcjvm.rts.Wave29AMExceptionUnwindFastPathCheck",
            True)
        cls.am_flagless = _run_check(
            cls.classes, "ghcjvm.rts.Wave29AMExceptionUnwindFastPathCheck",
            False)
        cls.ar_fast = _run_check(
            cls.classes, "ghcjvm.rts.Wave29ARExceptionUnwindSub2xCheck", True)
        cls.ar_flagless = _run_check(
            cls.classes, "ghcjvm.rts.Wave29ARExceptionUnwindSub2xCheck",
            False)


class RegressionTests(unittest.TestCase):
    """Regression: engagement, decline, and retained-check parity."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def test_fast_engagement_markers(self) -> None:
        cached = CheckOutputCache.fast_runs[0]
        markers, metrics = _markers_and_metrics(cached.stdout or "")
        self.assertIn("p2-fast=true", (cached.stdout or "").split())
        for marker in ("p2-sync-roundtrip", "p2-sync-clean",
                       "p2-nested-install", "p2-nested-count",
                       "p2-nested-clean", "p2-masked-catch-roundtrip",
                       "p2-masked-catch-clean", "p2-async-burst",
                       "p2-async-burst-count", "p2-engage-roundtrip",
                       "p2-engage-jumps"):
            self.assertIn(marker, markers, msg=f"missing {marker}")
        for key in ("p2-sync-ns-per-op", "p2-nested-ns-per-level",
                    "p2-masked-catch-ns-per-op", "p2-mask-ns-per-op",
                    "p2-async-ns-per-op"):
            self.assertIn(key, metrics, msg=f"missing metric {key}")
            self.assertGreater(metrics[key], 0.0)

    def test_flagless_decline_markers(self) -> None:
        cached = CheckOutputCache.flagless
        assert cached is not None
        markers, _ = _markers_and_metrics(cached.stdout or "")
        self.assertIn("p2-fast=false", (cached.stdout or "").split())
        for marker in ("p2-decline-declines", "p2-decline-armed",
                       "p2-decline-top", "p2-decline-pop", "p2-decline-clean",
                       "p2-engage-declines", "p2-engage-armed",
                       "p2-engage-mask", "p2-engage-top"):
            self.assertIn(marker, markers, msg=f"missing {marker}")

    def test_retained_checks_both_modes(self) -> None:
        for name, proc in (
                ("29AM fast", CheckOutputCache.am_fast),
                ("29AM flagless", CheckOutputCache.am_flagless),
                ("29AR fast", CheckOutputCache.ar_fast),
                ("29AR flagless", CheckOutputCache.ar_flagless)):
            assert proc is not None
            self.assertEqual(proc.returncode, 0, msg=f"{name} failed:\n"
                             + (proc.stdout or "")[-2000:])
            self.assertRegex(proc.stdout or "", r"0 failed",
                             msg=f"{name} reports failures")


class NativeCache:
    exe: Path | None = None
    scale_secs: dict[tuple[int, ...], dict[str, float]] = {}

    @classmethod
    def ensure_exe(cls, test: unittest.TestCase) -> Path:
        if cls.exe is not None:
            return cls.exe
        ghc = shutil.which("ghc")
        assert ghc is not None, "pinned native ghc is required"
        tmpdir = tempfile.TemporaryDirectory(prefix="p2-exc-native-")
        CheckOutputCache._tmpdirs.append(tmpdir)
        work = Path(tmpdir.name)
        objdir = work / "obj"
        objdir.mkdir()
        exe = work / "exbench"
        proc = subprocess.run(
            [ghc, "-O2", str(FIXTURE), "-odir", str(objdir),
             "-hidir", str(objdir), "-o", str(exe)],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=NATIVE_BUILD_TIMEOUT)
        assert proc.returncode == 0, ("native ghc -O2 failed:\n"
                                              + (proc.stderr or "")[-3000:])
        assert exe.is_file()
        cls.exe = exe
        return exe

    @classmethod
    def run_scale(cls, test: unittest.TestCase,
                  counts: tuple[int, ...]) -> dict[str, float]:
        if counts in cls.scale_secs:
            return cls.scale_secs[counts]
        exe = cls.ensure_exe(test)
        # Unmeasured warmup: page the freshly linked binary in and settle
        # the allocator so cold-start costs do not inflate the first scale
        # (which would corrupt the cross-scale difference).
        warmup = subprocess.run(
            [str(exe), *[str(c) for c in NATIVE_S1]],
            capture_output=True, text=True, timeout=RUN_TIMEOUT)
        assert warmup.returncode == 0, ("native warmup failed:\n"
                                        + (warmup.stdout or "")[-2000:]
                                        + (warmup.stderr or "")[-2000:])
        best: dict[str, float] | None = None
        for _ in range(NATIVE_REPEATS):
            proc = subprocess.run(
                [str(exe), *[str(c) for c in counts]],
                capture_output=True, text=True, timeout=RUN_TIMEOUT)
            assert proc.returncode == 0, ("native run failed:\n"
                                                 + (proc.stdout or "")[-2000:]
                                                 + (proc.stderr or "")[-2000:])
            secs: dict[str, float] = {}
            for line in (proc.stdout or "").splitlines():
                m = re.match(r"native-(\S+)-sec=(\S+)", line.strip())
                if m:
                    secs[m.group(1)] = float(m.group(2))
            for key in ("sync", "nested", "mask", "masked-catch", "async"):
                assert key in secs, f"missing native-{key}-sec"
            for line in (proc.stdout or "").splitlines():
                m = re.match(r"native-(\S+)-count=(\d+)/(\d+)", line.strip())
                if m:
                    assert int(m.group(2)) == int(m.group(3)), \
                        f"counter mismatch {m.group(1)}"
            if best is None or sum(secs.values()) < sum(best.values()):
                best = secs
        assert best is not None
        cls.scale_secs[counts] = best
        return best


def _native_per_op(test: unittest.TestCase, key: str,
                   ops_per_scale: tuple[int, int]) -> tuple[float, float]:
    s1 = NativeCache.run_scale(test, NATIVE_S1)
    s2 = NativeCache.run_scale(test, NATIVE_S2)
    t1, t2 = s1[key], s2[key]
    assert t2 > 0.0, f"non-positive native {key} time"
    per_op = (t2 - t1) / (ops_per_scale[1] - ops_per_scale[0]) * 1e9
    assert per_op > 0.0, (f"non-positive native {key} diff: "
                               f"t1={t1} t2={t2}")
    return per_op, t2


def _jvm_per_op(key: str) -> tuple[float, list[float]]:
    vals = []
    for proc in CheckOutputCache.fast_runs:
        _, metrics = _markers_and_metrics(proc.stdout or "")
        vals.append(metrics[key])
    return min(vals), vals


class RatioTests(unittest.TestCase):
    """Positive (+): live JVM/native per-op ratios stay under 2.0x."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def check_ratio(self, key: str, jvm_key: str,
                    ops1: int, ops2: int) -> None:
        native_ns, native_t2 = _native_per_op(self, key, (ops1, ops2))
        jvm_ns, samples = _jvm_per_op(jvm_key)
        ratio = jvm_ns / native_ns
        print(f"parity {key}: jvm={jvm_ns:.1f}ns native={native_ns:.1f}ns "
              f"ratio={ratio:.2f} "
              f"(jvm samples={[f'{v:.1f}' for v in samples]} "
              f"native-scale2-sec={native_t2:.3f})")
        self.assertLess(ratio, RATIO_CAP,
                        msg=f"{key} ratio {ratio:.2f} exceeds {RATIO_CAP}")

    def test_sync_ratio_sub2x(self) -> None:
        self.check_ratio("sync", "p2-sync-ns-per-op",
                         NATIVE_S1[0], NATIVE_S2[0])

    def test_nested_ratio_sub2x(self) -> None:
        # 8 handler deliveries per round on both sides.
        self.check_ratio("nested", "p2-nested-ns-per-level",
                         8 * NATIVE_S1[1], 8 * NATIVE_S2[1])

    def test_masked_catch_ratio_sub2x(self) -> None:
        self.check_ratio("masked-catch", "p2-masked-catch-ns-per-op",
                         NATIVE_S1[3], NATIVE_S2[3])

    def test_async_ratio_sub2x(self) -> None:
        self.check_ratio("async", "p2-async-ns-per-op",
                         NATIVE_S1[4], NATIVE_S2[4])

    def test_semantic_legs(self) -> None:
        cached = CheckOutputCache.fast_runs[0]
        markers, metrics = _markers_and_metrics(cached.stdout or "")
        for marker in ("p2-mask-restore-0", "p2-mask-restore-1",
                       "p2-mask-restore-2", "p2-async-masked-defers",
                       "p2-async-fuel", "p2-async-retained",
                       "p2-async-lifo-order", "p2-async-lifo-second",
                       "p2-async-drain-empty", "p2-async-clean",
                       "p2-retry-declines", "p2-retry-armed",
                       "p2-retry-depth", "p2-retry-clean"):
            self.assertIn(marker, markers, msg=f"missing {marker}")
        # Bare-mask micro-cost is record-only (workload asymmetry, see
        # module docstring); it must still be finite and stable.
        self.assertGreater(metrics["p2-mask-ns-per-op"], 0.0)
        print(f"record bare-mask: jvm={metrics['p2-mask-ns-per-op']:.1f}ns")


class NegativeTests(unittest.TestCase):
    """Negative (-): malformed inputs and masked/async edges fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def test_check_rejects_args(self) -> None:
        assert CheckOutputCache.classes is not None
        for fast in (False, True):
            proc = _run_check(CheckOutputCache.classes,
                              "ghcjvm.rts.P2ExceptionCatchFastpathCheck",
                              fast, ["bogus"])
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"check accepted args fast={fast}")

    def test_native_rejects_bad_argv(self) -> None:
        exe = NativeCache.ensure_exe(self)
        for argv in (["x"], ["1", "2"], ["-1", "0", "0", "0", "0"],
                     ["0", "0", "0", "0"]):
            proc = subprocess.run([str(exe), *argv], capture_output=True,
                                  text=True, timeout=60)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"native accepted {argv}")

    def test_masked_async_never_delivers(self) -> None:
        # Fail-closed edge (INV-RTS-002): the bounce arms fuel but the
        # request stays queued; delivery resumes only after unmasking.
        cached = CheckOutputCache.fast_runs[0]
        markers, _ = _markers_and_metrics(cached.stdout or "")
        for marker in ("p2-async-masked-defers", "p2-async-fuel",
                       "p2-async-retained", "p2-async-lifo-order",
                       "p2-async-drain-empty"):
            self.assertIn(marker, markers, msg=f"missing {marker}")

    def test_retry_never_handles(self) -> None:
        cached = CheckOutputCache.fast_runs[0]
        markers, _ = _markers_and_metrics(cached.stdout or "")
        for marker in ("p2-retry-declines", "p2-retry-armed",
                       "p2-retry-clean"):
            self.assertIn(marker, markers, msg=f"missing {marker}")


if __name__ == "__main__":
    unittest.main()
