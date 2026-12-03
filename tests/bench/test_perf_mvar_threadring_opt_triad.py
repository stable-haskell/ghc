# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the MVar contended-handoff episode-threading slice.

Slice: contended MVar slow paths thread their already-observed cell word /
episode through the wrap entry (``ensureContendedLocked(Object)``) and the
park hysteresis reset (``parkLocked(..., Contended known)``) instead of
re-reading the volatile ``state`` word, per Note [Contended Episode
Threading] in ``MVar.java``. The strict-alternation two-cell / token-ring
hand-off shape parks one fiber and hands off to it under the threaded
episode on every hop, so the saving lands on the hottest contended path
with no new allocation, flag, queue churn, or wake-protocol change.

Safety is the W29F invariant: lock-free fast paths only CAS flat words,
never a ``Contended`` word, and uninstalls run under the same ``RtsLock``
the caller already holds, so the witnessed word cannot change shape between
observation and use; the CAS guard still converges stale flat witnesses
identically. Ordering, waiter FIFO, trace lines, and bank writes are
untouched (INV-RTS-001..004, INV-STACK-001..005).

+ / - / regression:
  * regression: the Note marker and the observed-word overloads exist in
    ``MVar.java`` and the new ``MVarHandoffEpisodeOptCheck`` runs green.
    Fails before the slice (marker + check absent).
  * positive (+): strict-alternation two-cell / token-ring twins move exact
    integers with an empty owner inbox (zero fallback allocation), the
    waiter census stays steady with no overflow deque, FIFO/fork-join/read
    legs pass, the hammer conserves every value exactly once, and the
    retained ``SchedFiberHotPathOptCheck``,
    ``RtsDispatcherInfoApplyOptTriadCheck`` (``-Dghcjvm.allowUserFfi=true``),
    ``Slot2MVarDispatchTrimCheck``, and ``P2MVarThreadRingCheck`` gates stay
    green. The prose names no benchmark, symbol, or workload identity
    (INV-QUAL-006).
  * negative (-): empty ``tryTake`` misses with flag 0 and no park, full
    ``tryPutDirect`` refuses with flag 0 and the value intact, unknown /
    double cancel is LOST / false, a stale wake token is a pure no-op, and no
    new ``System.getProperty`` reads or runtime flags are added.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
MVAR = RT / "MVar.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "MVarHandoffEpisodeOptCheck.java"

# Slice marker: the episode-threading Note. History legs resolve the
# pre-change baseline through its introducing commit's parent (falling back
# to HEAD while uncommitted), never bare HEAD once committed.
MARKER = "Note [Contended Episode Threading]"

EPISODE_CHECK = "ghcjvm.rts.MVarHandoffEpisodeOptCheck"
EPISODE_TALLY = "mvar-handoff-episode-opt-cases ok"
SCHED_CHECK = "ghcjvm.rts.SchedFiberHotPathOptCheck"
SCHED_TALLY = "sched-fiber-opt-cases ok"
DISPATCH_CHECK = "ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck"
DISPATCH_TALLY_PREFIX = "ok rts-dispatcher-info-apply-opt-triad ("
SLOT2_CHECK = "ghcjvm.rts.Slot2MVarDispatchTrimCheck"
SLOT2_TALLY = "slot2-mvar-dispatch-trim-cases ok"
P2_CHECK = "ghcjvm.rts.P2MVarThreadRingCheck"
P2_TALLY = "p2-mvar-thread-ring-cases ok"

FAST_FLAGS: list[str] = ["-Dghcjvm.fastRuntime=true"]
FFI_FLAGS: list[str] = ["-Dghcjvm.allowUserFfi=true"]

# Benchmark / workload identity tokens: no new line carrying one may appear
# on the slice paths (INV-QUAL-006).
IDENTITY_TOKENS = (
    "pingpong",
    "ping-pong",
    "thread-ring",
    "thread_ring",
    "mvar-pingpong",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _history_available() -> bool:
    """True when git history compares are meaningful (else those legs skip)."""
    if not (REPO / ".git").exists():
        return False
    proc = subprocess.run(
        ["git", "rev-parse", "--is-inside-work-tree"],
        cwd=str(REPO), capture_output=True, text=True,
        check=False, timeout=60,
    )
    return proc.returncode == 0


def _baseline_ref() -> str | None:
    """Pre-change ref for history legs: introducing commit's parent, else HEAD."""
    if not _history_available():
        return None
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", MARKER, "--", CHECK.relative_to(REPO).as_posix()],
        cwd=str(REPO), capture_output=True, text=True,
        check=False, timeout=60,
    )
    toks = proc.stdout.strip().split()
    return toks[0] if toks else "HEAD"


def _show_at(ref: str, path: Path) -> str | None:
    """File bytes at ``ref``; None when the history is unavailable."""
    if not _history_available():
        return None
    try:
        proc = subprocess.run(
            ["git", "show", f"{ref}:{path.relative_to(REPO).as_posix()}"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
    except subprocess.CalledProcessError:
        return None
    return proc.stdout


_BUILT = False


def _ensure_built(test: unittest.TestCase | None = None) -> None:
    """Build rts + rts-test once per triad run (enforces -Xlint:all -Werror)."""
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
            timeout=900,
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
        timeout=300,
    )


def _assert_green(test: unittest.TestCase, check: str, tally: str,
                  extra_flags: list[str] | None = None) -> str:
    _ensure_built(test)
    proc = _java_run(check, extra_flags)
    test.assertEqual(proc.returncode, 0,
                     f"{check} failed flags={extra_flags}\n"
                     f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
    test.assertIn(tally, proc.stdout, f"{check} missing tally")
    test.assertNotIn("FAIL ", proc.stdout, f"{check} leg failed")
    return proc.stdout


class EpisodeRegression(unittest.TestCase):
    """The threading exists and pins the preserved protocol (fails pre-slice)."""

    def test_marker_and_overloads_exist(self):
        self.assertTrue(MVAR.is_file(), "MVar.java absent")
        src = _read(MVAR)
        self.assertIn(MARKER, src)
        self.assertIn("private Contended ensureContendedLocked(Object observed)", src)
        self.assertIn("parkLocked(Fiber f, int kind, boolean reader, String traceLine, Contended known)", src)
        self.assertIn("See Note [Contended Episode Threading]", src)

    def test_check_exists(self):
        self.assertTrue(CHECK.is_file(), "MVarHandoffEpisodeOptCheck.java absent")
        src = _read(CHECK)
        self.assertIn("mvar-handoff-episode-opt-cases ok", src)
        self.assertIn("Contended Episode Threading", src)

    def test_probe_runs_green_default(self):
        _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)

    def test_probe_runs_green_fastruntime(self):
        _assert_green(self, EPISODE_CHECK, EPISODE_TALLY, FAST_FLAGS)

    def test_history_prefix_lacks_marker(self):
        ref = _baseline_ref()
        if ref is None:
            self.skipTest("no .git history available; history compare skipped")
        old = _show_at(ref, MVAR)
        if old is None:
            self.skipTest("no baseline bytes available; history compare skipped")
        self.assertNotIn(MARKER, old, "baseline already carries the slice marker")


class EpisodePositive(unittest.TestCase):
    """Valid inputs keep working: exact values, steady census, retained gates."""

    def test_pong_exact_finals(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)
        for leg in ("ok epopt:pong-seed3-put-final",
                    "ok epopt:pong-seed11-put-final",
                    "ok epopt:pong-seed3-put-empty",
                    "ok epopt:pong-seed11-put-waiters",
                    "ok epopt:pong-seed3-put-inbox"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def test_ring_exact_finals(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)
        for leg in ("ok epopt:ring-seed5-put-final",
                    "ok epopt:ring-seed17-put-final",
                    "ok epopt:ring-seed5-put-empty",
                    "ok epopt:ring-seed17-put-waiters",
                    "ok epopt:ring-seed5-put-inbox"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def test_fast_mode_sync_legs(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY, FAST_FLAGS)
        for leg in ("ok epopt:pong-seed3-fast-final",
                    "ok epopt:ring-seed5-fast-final",
                    "ok epopt:fifo3-fast-order[0]",
                    "ok epopt:read-sync-hit",
                    "ok epopt:neg-syncTake-empty",
                    "ok epopt:neg-syncPut-full"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing fast + leg {leg}")

    def test_fifo_fork_read_legs(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)
        for leg in ("ok epopt:fifo3-put-drained",
                    "ok epopt:fork-join-exact",
                    "ok epopt:fork-fifo",
                    "ok epopt:read-contended-hit",
                    "ok epopt:read-refill-value",
                    "ok epopt:alloc-steady",
                    "ok epopt:no-overflow-deque"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def test_hammer_exactly_once(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)
        for leg in ("ok epopt:hammer-noError",
                    "ok epopt:hammer-count",
                    "ok epopt:hammer-exactlyOnce",
                    "ok epopt:hammer-quiescent",
                    "ok epopt:cancel-race-done"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing stress leg {leg}")

    def test_retained_sched_fiber_hotpath(self):
        _assert_green(self, SCHED_CHECK, SCHED_TALLY)
        _assert_green(self, SCHED_CHECK, SCHED_TALLY, FAST_FLAGS)

    def test_retained_dispatcher_info_apply(self):
        _ensure_built(self)
        proc = _java_run(DISPATCH_CHECK, FFI_FLAGS)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn(DISPATCH_TALLY_PREFIX, proc.stdout)
        self.assertNotIn("FAIL ", proc.stdout)

    def test_retained_slot2_and_p2_twins(self):
        _assert_green(self, SLOT2_CHECK, SLOT2_TALLY)
        _assert_green(self, P2_CHECK, P2_TALLY)

    def test_no_benchmark_specific_prose(self):
        ref = _baseline_ref()
        if ref is None:
            self.skipTest("no .git history available; prose compare skipped")
        for path in (MVAR, CHECK):
            old = _show_at(ref, path)
            if old is None:
                continue
            old_hits = [line for line in old.splitlines()
                        if any(t in line for t in IDENTITY_TOKENS)]
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in IDENTITY_TOKENS)]
            self.assertEqual(current, old_hits,
                             f"{path.name}: slice must add no benchmark-name lines")


class EpisodeNegative(unittest.TestCase):
    """Refusals fail closed: no park, no wake, no new surface."""

    def test_probe_refusal_legs(self):
        out = _assert_green(self, EPISODE_CHECK, EPISODE_TALLY)
        for leg in ("ok epopt:neg-tryTake-empty",
                    "ok epopt:neg-tryPutDirect-full",
                    "ok epopt:neg-full-intact",
                    "ok epopt:neg-double-cancel",
                    "ok epopt:neg-cancel-token-lost",
                    "ok epopt:neg-stale-noop",
                    "ok epopt:throwto-unlinked"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing - leg {leg}")

    def test_no_new_runtime_flags(self):
        st = subprocess.run(
            ["git", "status", "--short", "--",
             "docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
        self.assertEqual(st.stdout.strip(), "",
                         "flag-sprawl-registry.json must be untouched")
        ref = _baseline_ref()
        if ref is None:
            self.skipTest("no .git history available; property compare skipped")
        old = _show_at(ref, MVAR)
        if old is None:
            self.skipTest("no baseline bytes available; property compare skipped")
        self.assertEqual(_read(MVAR).count("System.getProperty"),
                         old.count("System.getProperty"),
                         "MVar.java: no new property reads")


if __name__ == "__main__":
    unittest.main()
