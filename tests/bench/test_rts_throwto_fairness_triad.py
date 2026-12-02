# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-throwto-fairness-deep (Astra Item 1/5 follow-up).

General RTS wake-attribution repair on the Scheduler/Fiber/MVar slice
(INV-RTS-001/002/004, INV-QUAL-006, zero benchmark, symbol, or workload
special-casing):

* Defect: the single-capability ``postHandoffWakeLocked`` bypass and the
  ``tryDirectWakeLocked`` direct wake applied real owner wakes (a BLOCKED
  fiber requeued with a matching token) without the ``RtsCounters`` wake
  bump that the inbox-fallback ``applyWake`` performs. With
  ``-Dghcjvm.rts.counters=true`` a contended MVar ping-pong or thread ring
  therefore showed parks with no matching wakes: the hot path stayed
  invisible while the cold fallback counted, and park/wake pairings never
  closed. The fix attributes both bypass arms structurally (one bump per
  applied wake on the already-proved gate, no new branches on declined
  paths, no benchmark or symbol identity anywhere near it).
* Fairness is verified, not changed: FIFO waiter order, exact token-ring
  advance with no starvation, stale-token refusal, and identical
  ok-sets across default and fast runtime modes.

INV-QUAL-007 triad mapping (all legs live in this module plus the check
``jvm/rts/test/ghcjvm/rts/ThrowToFairnessCountersCheck.java``):

* regression: source-shape pins (both bypass bumps + the
  ``ThrowToFairnessWakeAttribution`` marker, gate conjuncts intact) and the
  no-special-casing scan; the exact failing-first reproducer compiles the
  pre-change parent source (resolved before the marker, never bare ``HEAD:``
  once committed) and shows ``FAIL fair:count-bypass-wake`` /
  ``FAIL fair:count-direct-wake`` with every functional leg still ok.
* positive (+): the new check passes in default, fast, counters, and
  fast+counters modes (counter deltas close exactly when ON, silent zeros
  when OFF); ``P2MVarThreadRingCheck`` and ``RtsPhaseCountersCheck`` pass
  under fast+counters (measurement on MVar contended wakeups, async
  ``throwTo`` direct/masked/slow/dead transitions, and scheduler slot
  transitions); ``test_slice_g_throwto_recycle_triad``,
  ``test_slot2_mvar_dispatch_trim_triad``, and
  ``tests.rts_conc.test_harness_r3`` stay green.
* negative (-): the check refuses CLI args; a stale-token wake after cancel
  is a pure no-op with zero wake movement; dead-target and declined-direct
  paths never over-count; counters OFF keeps every counter at zero.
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
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SCHEDULER = RT / "Scheduler.java"
FIBER = RT / "Fiber.java"
MVAR = RT / "MVar.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ThrowToFairnessCountersCheck.java"

MARKER = "ThrowToFairnessWakeAttribution"

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 600

_BUILT = False


def _ensure_built(test: unittest.TestCase | None = None) -> None:
    """Build rts + rts-test once per triad run."""
    global _BUILT
    if _BUILT:
        return
    if shutil.which("java") is None or shutil.which("javac") is None:
        if test is not None:
            test.skipTest("java+javac not on PATH (non-Nix host); live legs deferred")
        raise unittest.SkipTest("java+javac not on PATH (non-Nix host); live legs deferred")
    for module in ("rts", "rts-test"):
        build = REPO / "scripts" / "jvm_module_build_fast.py"
        subprocess.run(
            [sys.executable, str(build), module],
            cwd=str(REPO),
            check=True,
            capture_output=True,
            text=True,
            timeout=BUILD_TIMEOUT,
        )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-XX:+UseCompactObjectHeaders",
         *(extra_flags or []),
         "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=RUN_TIMEOUT,
    )


def _parent_commit() -> str:
    """Pre-change commit for the marker (never bare HEAD: once committed).

    Resolves the parent of the commit that introduced MARKER; falls back to
    HEAD while the fix is still uncommitted.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", MARKER, "--", str(SCHEDULER.relative_to(REPO))],
            cwd=str(REPO), capture_output=True, text=True, timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    parent = (proc.stdout or "").strip().split()
    if proc.returncode == 0 and parent and parent[0]:
        return parent[0]
    return "HEAD"


def _build_prefix_classes(tmp: Path, parent: str) -> Path:
    """Compile the full RTS + new check with the pre-change Scheduler.

    The parent-commit Scheduler.java shadows the tree copy via an overlay
    first on the source path; everything else is the current tree.
    """
    overlay = tmp / "overlay" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True)
    show = subprocess.run(
        ["git", "show", f"{parent}:jvm/rts/src/ghcjvm/rts/Scheduler.java"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    assert show.returncode == 0, "cannot materialize pre-change Scheduler"
    assert MARKER not in show.stdout, "parent still carries the marker"
    (overlay / "Scheduler.java").write_text(show.stdout, encoding="utf-8")
    classes = tmp / "prefix-classes"
    classes.mkdir()
    javac = shutil.which("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(tmp / "overlay") + os.pathsep + str(REPO / "jvm/rts/src")
         + os.pathsep + str(REPO / "jvm/rts/test"),
         str(CHECK)],
        cwd=str(REPO), capture_output=True, text=True, timeout=BUILD_TIMEOUT,
    )
    assert build.returncode == 0, "pre-change strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_prefix(classes: Path, extra_flags: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-XX:+UseCompactObjectHeaders",
         *extra_flags, "-cp", str(classes),
         "ghcjvm.rts.ThrowToFairnessCountersCheck"],
        cwd=str(REPO), capture_output=True, text=True, timeout=RUN_TIMEOUT,
    )


def _ok_lines(out: str) -> set[str]:
    return {ln.strip() for ln in out.splitlines() if ln.strip().startswith("ok ")}


FORBIDDEN_TOKENS = (
    "nofib",
    "shootout",
    "binary-trees",
    "ping-pong",
    "thread-ring",
)


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(shutil.which("java") and shutil.which("javac"),
                        msg="java+javac are required")
        for path in (SCHEDULER, FIBER, MVAR, CHECK):
            self.assertTrue(path.is_file(), msg=f"missing {path}")


class RegressionTests(unittest.TestCase):
    """Regression: the wake-attribution repair sites are present and general."""

    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def test_bypass_wake_attribution_shape(self) -> None:
        sched = SCHEDULER.read_text(encoding="utf-8")
        self.assertEqual(sched.count(MARKER), 2, msg="one marker per bypass arm")
        self.assertIn("RtsCounters.bumpWake();", sched)
        bypass = sched[sched.index("void postHandoffWakeLocked"):sched.index(
            "boolean tryDirectWakeLocked")]
        self.assertIn("enqueueLocked(c, fiber);", bypass)
        self.assertIn(MARKER, bypass)
        direct = sched[sched.index("boolean tryDirectWakeLocked"):sched.index(
            "void applyInboxMessage")]
        self.assertIn("enqueueLocked(c, fiber);", direct)
        self.assertIn(MARKER, direct)
        # The attribution sits inside the applied-wake arm only: the bump
        # follows the requeue and precedes the method's return, so declined
        # paths (stale token, wrong state, fallback) never reach it.
        self.assertLess(bypass.index("enqueueLocked(c, fiber);"),
                        bypass.index(MARKER))
        self.assertLess(bypass.index(MARKER), bypass.index("return;"))
        self.assertLess(direct.index("enqueueLocked(c, fiber);"),
                        direct.index(MARKER))
        self.assertLess(direct.index(MARKER), direct.index("return true;"))

    def test_gate_conjuncts_intact(self) -> None:
        sched = SCHEDULER.read_text(encoding="utf-8")
        gate = sched[sched.index("void postHandoffWakeLocked"):sched.index(
            "boolean tryDirectWakeLocked")]
        for token in ("singleCap", "c.inbox.isEmpty()", "pendingMigrationCount == 0",
                      "fiber.state == FiberState.BLOCKED", "fiber.waitToken == token",
                      "fiber.blockedOn instanceof MVar"):
            self.assertIn(token, gate, msg=f"bypass gate lost {token}")
        apply = sched[sched.index("private void applyWake"):sched.index(
            "private void applyWakeDoneLocked")]
        self.assertIn("RtsCounters.bumpWake();", apply,
                      msg="fallback attribution removed")

    def test_no_benchmark_special_casing(self) -> None:
        stripped: list[str] = []
        for path in (SCHEDULER, FIBER, MVAR, CHECK):
            src = path.read_text(encoding="utf-8")
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            stripped.append("\n".join(line.split("//")[0] for line in src.splitlines()))
        code = "\n".join(stripped)
        lowered = code.lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, lowered, msg=f"slice code mentions {token}")
        self.assertNotIn('getProperty("ghcjvm.fair', code)
        self.assertNotIn("System.getenv(\"FAIR", code)

    def test_failing_first_on_parent_source(self) -> None:
        parent = _parent_commit()
        with tempfile.TemporaryDirectory(prefix="throwto-fairness-prefix-") as raw:
            tmp = Path(raw)
            classes = _build_prefix_classes(tmp, parent)
            proc = _run_prefix(classes, ["-Dghcjvm.fastRuntime=true",
                                         "-Dghcjvm.rts.counters=true"])
        out = proc.stdout + proc.stderr
        # Exact failing-first reproducer: the fixed counter legs fail.
        self.assertNotEqual(proc.returncode, 0, msg="pre-change run must fail")
        self.assertIn("FAIL fair:count-bypass-wake", out)
        self.assertIn("FAIL fair:count-direct-wake", out)
        # Function is unchanged pre/post: every functional leg still passes.
        for leg in ("ok fair:mvar-ready", "ok fair:fifo-drained",
                    "ok fair:ring-final", "ok fair:count-stale-zero"):
            self.assertIn(leg, out, msg=f"pre-change function moved on {leg}")


class PositiveTests(unittest.TestCase):
    """Positive (+): counters close and existing suites stay green."""

    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def _run_modes(self) -> dict[str, subprocess.CompletedProcess[str]]:
        return {
            "default": _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck"),
            "fast": _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck",
                              ["-Dghcjvm.fastRuntime=true"]),
            "counters": _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck",
                                  ["-Dghcjvm.rts.counters=true"]),
            "fast-counters": _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck",
                                       ["-Dghcjvm.fastRuntime=true",
                                        "-Dghcjvm.rts.counters=true"]),
        }

    def test_check_green_all_modes(self) -> None:
        runs = self._run_modes()
        for mode, proc in runs.items():
            out = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 0, msg=f"{mode} failed:\n" + out[-3000:])
            self.assertIn("throwto-fairness-counters ok", out, msg=mode)

    def test_counter_deltas_close_when_on(self) -> None:
        runs = self._run_modes()
        for mode in ("counters", "fast-counters"):
            oks = _ok_lines(runs[mode].stdout)
            for leg in ("ok fair:count-bypass-wake", "ok fair:count-park-pair",
                        "ok fair:count-stale-zero", "ok fair:ring-final"):
                self.assertIn(leg, oks, msg=f"{mode} missing {leg}")
        fast_oks = _ok_lines(runs["fast-counters"].stdout)
        self.assertIn("ok fair:count-direct-wake", fast_oks)
        default_oks = _ok_lines(runs["counters"].stdout)
        self.assertIn("ok fair:count-fallback-wake", default_oks)

    def test_counters_off_silent(self) -> None:
        runs = self._run_modes()
        for mode in ("default", "fast"):
            oks = _ok_lines(runs[mode].stdout)
            self.assertIn("ok fair:off-wake-zero", oks, msg=mode)
            self.assertIn("ok fair:off-direct-zero", oks, msg=mode)

    def test_mvar_ring_counters_under_load(self) -> None:
        # Measurement: contended MVar wakeups + throwTo transitions with
        # counters enabled on the ThreadRing/MVarPingPong/SliceG shapes.
        for check in ("ghcjvm.rts.P2MVarThreadRingCheck",
                      "ghcjvm.rts.RtsPhaseCountersCheck"):
            proc = _java_run(check, ["-Dghcjvm.fastRuntime=true",
                                     "-Dghcjvm.rts.counters=true"])
            out = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 0, msg=f"{check} failed:\n" + out[-3000:])

    def test_slice_g_triad_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "-m", "unittest", "discover", "-s", "tests/bench",
             "-p", "test_slice_g_throwto_recycle_triad.py"],
            cwd=str(REPO), capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg="SliceG triad failed:\n" + out[-3000:])

    def test_slot2_triad_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "-m", "unittest", "discover", "-s", "tests/bench",
             "-p", "test_slot2_mvar_dispatch_trim_triad.py"],
            cwd=str(REPO), capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg="Slot2 triad failed:\n" + out[-3000:])

    def test_harness_r3_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "-m", "unittest", "discover", "-s", "tests/rts_conc",
             "-p", "test_harness_r3.py"],
            cwd=str(REPO), capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg="harness_r3 failed:\n" + out[-3000:])


class NegativeTests(unittest.TestCase):
    """Negative (-): refusals fail closed with zero counter movement."""

    @classmethod
    def setUpClass(cls) -> None:
        _ensure_built(cls)

    def test_cli_args_refused(self) -> None:
        proc = _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck", [])
        self.assertEqual(proc.returncode, 0)
        build_root = REPO / ".build"
        cp = (str(build_root / "jvm" / "rts") + ":"
              + str(build_root / "jvm" / "compiler") + ":"
              + str(build_root / "jvm" / "rts-test"))
        bogus = subprocess.run(
            ["java", "--enable-native-access=ALL-UNNAMED", "-cp", cp,
             "ghcjvm.rts.ThrowToFairnessCountersCheck", "--bogus"],
            cwd=str(REPO), capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertNotEqual(bogus.returncode, 0, msg="CLI args accepted")
        self.assertIn("takes no arguments", bogus.stdout + bogus.stderr)

    def test_stale_wake_never_counts(self) -> None:
        proc = _java_run("ghcjvm.rts.ThrowToFairnessCountersCheck",
                         ["-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.counters=true"])
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg=out[-3000:])
        oks = _ok_lines(proc.stdout)
        for leg in ("ok fair:stale-cancel", "ok fair:stale-noop",
                    "ok fair:count-stale-zero"):
            self.assertIn(leg, oks, msg=f"missing {leg}")


if __name__ == "__main__":
    unittest.main()
