# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the MVar backoff-counters slice.

Slice: first ``RtsCounters`` (``-Dghcjvm.rts.counters=true``) measurement of
the ``MVar`` contended ping-pong / unpark fast path, driven by the new
``MVarBackoffCountersCheck`` production-path harness. Findings pinned here:

* the uncontended flat-word round-trip parks/wakes nothing;
* the strict-alternation ping-pong twin moves an exact integer with
  ``parks - wakes == 1`` (every wake resolves exactly one park; exactly one
  waiter stays parked at the end — no lost wakeup, no stray wake,
  INV-RTS-002) and a steady waiter census after warmup (zero per-hop
  allocation);
* the cumulative deterministic totals for the twin legs are
  ``fiberPark=34, fiberWake=33``.

Deliberately NOT changed: ``MVar.takeSlow`` keeps its documented
monolithic-cold shape (the flat-EMPTY arm re-reads the cell after
``ensureContendedLocked``). Fusing that re-read onto the returned episode is
behavior-identical but shrinks ``takeSlow`` below ``FreqInlineSize``, which
breaks the doubly-pinned cold contract
(``Wave42CapabilityInlineBudgetCheck`` /
``Wave29AXConcurrencyAndCancelSub2xCheck``: ``takeSlow`` must stay above
budget so C2 never inlines the park/block arms into ``take``). The
redundancy is load-bearing for that contract; removing it is rejected in
favor of this measurement. No benchmark, symbol, or workload identity
appears on any path (INV-QUAL-006).

+ / - / regression:
  * regression: the new probe exists and runs green with the exact
    deterministic counter totals. Fails before the slice (probe absent).
  * positive (+): uncontended inline exactness with zero parks/wakes,
    ping-pong exact final values with ``parks - wakes == 1`` and a steady
    waiter census, both counter modes green, and the retained
    ``Slot2MVarDispatchTrimCheck`` gate stays green; the prose names no
    benchmark (INV-QUAL-006).
  * negative (-): empty ``tryTake`` misses with flag 0 and no park,
    unknown-fiber cancel is LOST with no counter movement, and no new
    benchmark-name lines, property reads, or flags are added.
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
PROBE = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "MVarBackoffCountersCheck.java"

# Slice marker: the probe's fairness invariant. History legs resolve the
# pre-change baseline through its introducing commit's parent (falling back
# to HEAD while uncommitted), never bare HEAD: once committed.
MARKER = "parks - wakes == 1"

COUNTERS_FLAGS: list[str] = ["-Dghcjvm.rts.counters=true"]


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _baseline_ref() -> str:
    """Pre-change ref for history legs: introducing commit's parent, else HEAD."""
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", MARKER, "--", PROBE.relative_to(REPO).as_posix()],
        cwd=str(REPO), capture_output=True, text=True,
        check=False, timeout=60,
    )
    toks = proc.stdout.strip().split()
    return toks[0] if toks else "HEAD"


def _show_at(ref: str, path: Path) -> str:
    proc = subprocess.run(
        ["git", "show", f"{ref}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO), capture_output=True, text=True,
        check=True, timeout=60,
    )
    return proc.stdout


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


class BackoffRegression(unittest.TestCase):
    """The probe exists and pins the exact deterministic counter totals."""

    def test_probe_exists(self):
        self.assertTrue(PROBE.is_file(), "MVarBackoffCountersCheck.java missing")
        src = _read(PROBE)
        self.assertIn("parks - wakes == 1", src)

    def test_takeslow_stays_monolithic_cold(self):
        # Pinned contract (Wave42/Wave29AX): takeSlow must stay above
        # FreqInlineSize so C2 never inlines the park/block arms into take().
        # The flat-EMPTY re-read below is load-bearing for that size; a
        # fusion that deletes it breaks the cold gate and is rejected.
        src = _read(MVAR)
        start = src.index("private int takeSlow(Fiber f)")
        brace = src.index("{", start)
        body = src[brace:src.index("\n  }", brace)]
        self.assertIn("Object cur = state;", body)
        self.assertIn("cur == EMPTY", body)

    def test_probe_runs_green_with_counters(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck", COUNTERS_FLAGS)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("mvar-backoff-counters-cases done failures=0", proc.stdout)

    def test_deterministic_counter_totals(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck", COUNTERS_FLAGS)
        self.assertEqual(proc.returncode, 0)
        # Seed-1000 twin (16 rounds) is the last counting leg and refusals
        # never reset: 2 setup parks + 2/round, 1 seed wake + 2/round.
        self.assertIn('"fiberPark":34', proc.stdout)
        self.assertIn('"fiberWake":33', proc.stdout)


class BackoffPositive(unittest.TestCase):
    """Valid inputs keep working: exact values, fairness counts, retained gates."""

    def test_uncontended_inline_no_park_wake(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck", COUNTERS_FLAGS)
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok mvar-backoff:uncontended-empty",
                    "ok mvar-backoff:uncontended-no-park",
                    "ok mvar-backoff:uncontended-no-wake",
                    "ok mvar-backoff:uncontended-inbox"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_pingpong_exact_values_and_fairness(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck", COUNTERS_FLAGS)
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok mvar-backoff:pong-seed7-rounds8-final",
                    "ok mvar-backoff:pong-seed7-rounds8-empty",
                    "ok mvar-backoff:pong-seed7-rounds8-waiters",
                    "ok mvar-backoff:pong-seed7-rounds8-parks-positive",
                    "ok mvar-backoff:pong-seed7-rounds8-fairness",
                    "ok mvar-backoff:pong-seed7-rounds8-no-alloc",
                    "ok mvar-backoff:pong-seed1000-rounds16-final",
                    "ok mvar-backoff:pong-seed1000-rounds16-fairness",
                    "ok mvar-backoff:pong-seed1000-rounds16-no-alloc"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_probe_green_without_counters_flag(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok mvar-backoff:uncontended-counts-skipped-no-counters",
                    "ok mvar-backoff:pong-seed7-rounds8-counts-skipped-no-counters",
                    "ok mvar-backoff:pong-seed1000-rounds16-counts-skipped-no-counters",
                    "ok mvar-backoff:trytake-counts-skipped-no-counters",
                    "ok mvar-backoff:cancel-counts-skipped-no-counters"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_slot2_gate_stays_green(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot2MVarDispatchTrimCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
        self.assertIn("slot2-mvar-dispatch-trim-cases", proc.stdout)

    def test_no_benchmark_specific_prose(self):
        tokens = ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                  "contended-bank", "stm-contended", "mvar-pingpong")
        ref = _baseline_ref()
        old = _show_at(ref, MVAR).splitlines()
        old_hits = [line for line in old if any(t in line for t in tokens)]
        current = [line for line in _read(MVAR).splitlines()
                   if any(t in line for t in tokens)]
        self.assertEqual(current, old_hits,
                         "slice must add no benchmark-name lines (INV-QUAL-006)")


class BackoffNegative(unittest.TestCase):
    """Refusals fail closed: no park, no wake, no new surface."""

    def test_probe_refusal_legs(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.MVarBackoffCountersCheck", COUNTERS_FLAGS)
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok mvar-backoff:trytake-miss",
                    "ok mvar-backoff:trytake-no-park",
                    "ok mvar-backoff:trytake-still-empty",
                    "ok mvar-backoff:cancel-unknown",
                    "ok mvar-backoff:cancel-no-park",
                    "ok mvar-backoff:refusal-inbox"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_new_runtime_flags(self):
        # The registry may not be materialized in a sparse checkout; a clean
        # git status proves it is untouched without needing the worktree copy.
        st = subprocess.run(
            ["git", "status", "--short", "--",
             "docs/reports/flag-sprawl-registry.json"],
            cwd=str(REPO), capture_output=True, text=True,
            check=True, timeout=60,
        )
        self.assertEqual(st.stdout.strip(), "",
                         "flag-sprawl-registry.json must be untouched")
        ref = _baseline_ref()
        old = _show_at(ref, MVAR).count("System.getProperty")
        self.assertEqual(_read(MVAR).count("System.getProperty"), old,
                         "MVar.java: no new property reads")


if __name__ == "__main__":
    unittest.main()
