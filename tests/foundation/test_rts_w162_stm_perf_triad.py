# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W162 P2/RTS performance parity (STM retry path).

The TVar retry-wait set lived in two parallel collections: the ``watchers``
queue plus a duplicating ``edges`` ``ArrayList``. Every park paid an
``edges.add`` (+ ``ArrayList`` growth) under ``RtsLock``; every
``cancelWatch`` paid a full backward prune scan; every drained watch of every
committing transaction paid its own ``pruneDeadEdges`` ``RtsLock`` section in
the claim paths — O(P) lock-held work per commit/cancel under P-way fan-out
(contended multi-fiber commits and async cancels at retry parks), plus
old-gen retention of settled ``WaitEdge``/fiber references between drain and
prune (INV-HEAP-002). The slice (``jvm/rts/src/ghcjvm/rts/TVar.java`` only)
removes the parallel list: ``link`` appends only the ``Watch``,
``waitEdges`` derives the live BLOCKED edges from the single queue in
registration order, and the prune scans are gone. Lock hierarchy
(commitLock -> RtsLock -> edge), JMM pairing, the cancel contract (at most
one removal, stale/double reports ``false``), and RootSnapshot (which builds
waits from the fiber's ``stmWatchTokens``) are unchanged (INV-RTS-001..004);
generality is shape-only — any retry park on any workload (INV-QUAL-006);
zero new flags. See Note [Single-Queue Retry Wait Edges] in ``TVar.java``.

* regression: the parallel list, its per-park growth, and the prune scans
  are gone (``List<WaitEdge> edges``, ``void pruneDeadEdges``,
  ``pruneEdgesLocked``, ``edges.add(edge)`` all absent; ``waitEdges``
  iterates the watcher queue; Note/See-Note pair present), all present in
  the committed tree (verified against ``git show HEAD:``), and the new
  ``TVarSingleQueueEdgeCheck`` runs green. Fails before the slice
  (symbols present pre-change, Java check absent pre-change).
* positive (+): parked wait edges keep identity/kind/class/resource/waiter
  with the canonical edge first; waking commits and fan-out wakes drain both
  views with zero waiter residue; the 8-thread 2-TVar ring conserves; the
  retained STM checks (multi-TVar retry incl. its waitEdges legs, fused
  publish, contended-bank slot5) stay green.
* negative (-): unknown-token, double, and foreign-fiber cancels fail closed
  with no mutation; owner-side async cancel drains both views and readies
  the fiber; empty-read retry aborts; no new system-property flags; the
  benchmark-name line set is unchanged; ``audit_flag_sprawl`` attributes
  zero problems to this slice (the repo-wide registry staleness pre-exists
  and lives outside the slice's owned files).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
TVAR = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "TVar.java"
CHECK = "ghcjvm.rts.TVarSingleQueueEdgeCheck"
CHECK_SRC = (
    REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "TVarSingleQueueEdgeCheck.java"
)

PINNED_JVM_PASSED = 34
PINNED_SUMMARY = "tvar-single-queue-edge-cases 34"

# Java legs asserted in both modes below (positive split from negative by
# the "refused/empty/abort" naming used in the check).
POSITIVE_LEGS = (
    "ok sq: parkAB parks",
    "ok sq: edge-a one live",
    "ok sq: edge-b one live",
    "ok sq: canonical first",
    "ok sq: wake park",
    "ok sq: wake commit",
    "ok sq: wake ready",
    "ok sq: edge-a drained",
    "ok sq: edge-b drained",
    "ok sq: no waiter residue",
    "ok sq: fanout edges-a live",
    "ok sq: fanout edges-b live",
    "ok sq: fanout commit",
    "ok sq: fanout all ready",
    "ok sq: fanout edges-a empty",
    "ok sq: fanout edges-b empty",
    "ok sq: ring joins",
    "ok sq: ring conserves",
)

NEGATIVE_LEGS = (
    "ok sq: unknown park",
    "ok sq: unknown token false",
    "ok sq: unknown no mutation",
    "ok sq: unknown cleanup",
    "ok sq: single park",
    "ok sq: first cancel true",
    "ok sq: second cancel false",
    "ok sq: double drained",
    "ok sq: foreign park",
    "ok sq: foreign cancel false",
    "ok sq: foreign no mutation",
    "ok sq: async park",
    "ok sq: async edges-a empty",
    "ok sq: async edges-b empty",
    "ok sq: async ready",
    "ok sq: empty retry aborts",
)

RETAINED_CHECKS = (
    "ghcjvm.rts.StmMultiTVarRetryCheck",
    "ghcjvm.rts.StmFusedPublishCheck",
    "ghcjvm.rts.Slot5StmContendedBankSub2xCheck",
)

# Benchmark/workload identity tokens: the slice must add zero new lines
# carrying any of these (INV-QUAL-006). The file already carries one
# pre-existing line (a P2 remediation comment); pin exact equality.
BENCH_TOKENS = (
    "contended-bank",
    "stm-contended",
    "catch-unwind",
    "mvar-pingpong",
    "pingpong",
    "thread-ring",
    "thread_ring",
    "nofib",
    "criterion",
    "microbenchmark",
    "sync-profile",
)

REMOVED_TOKENS = (
    "List<WaitEdge> edges",
    "void pruneDeadEdges",
    "pruneEdgesLocked",
    "edges.add(edge)",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _pre_change_rev() -> str:
    """Return ``HEAD`` when uncommitted, else parent of the introducing commit."""
    dirty = subprocess.run(
        ["git", "status", "--short", "-uno", "--",
         TVAR.relative_to(REPO).as_posix()],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    intro = subprocess.run(
        ["git", "log", "-n", "1", "--format=%H",
         "-S", "Note [Single-Queue Retry Wait Edges]", "--",
         TVAR.relative_to(REPO).as_posix()],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    sha = intro.stdout.strip()
    return f"{sha}~1" if sha else "HEAD"


def _head_source(path: Path) -> str:
    """Committed (pre-change) bytes of a tracked file for fail-first proof."""
    rev = _pre_change_rev()
    proc = subprocess.run(
        ["git", "show", f"{rev}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(f"git show {rev} failed for {path}: {proc.stderr[-500:]}")
    return proc.stdout


def _head_has(path: Path) -> bool:
    rev = _pre_change_rev()
    proc = subprocess.run(
        ["git", "cat-file", "-e", f"{rev}:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO),
        capture_output=True,
        timeout=60,
    )
    return proc.returncode == 0


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


_BUILT = False


def _ensure_built() -> None:
    """Build rts-test once per triad run (full javac is minutes)."""
    global _BUILT
    if _BUILT:
        return
    make = os.environ.get("MAKE", "make")
    proc = subprocess.run(
        [make, "rts-test-build-fast"],
        cwd=str(REPO),
        env=_env(),
        capture_output=True,
        text=True,
        timeout=900,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"rts-test-build-fast rc={proc.returncode} "
            f"tail={proc.stdout[-1500:]} {proc.stderr[-1500:]}"
        )
    _BUILT = True


def _java_run(check: str) -> subprocess.CompletedProcess[str]:
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    _ensure_built()
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    extra: list[str] = []
    if os.environ.get("JAVA_HOME"):
        pass
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-XX:+UseCompressedOops",
         "-cp", cp, check],
        cwd=str(REPO),
        env=_env(),
        capture_output=True,
        text=True,
        timeout=300,
    )


class SingleQueueRegression(unittest.TestCase):
    """The parallel edge list and its prune scans are gone."""

    def test_note_pair_present(self) -> None:
        src = _read(TVAR)
        self.assertIn("Note [Single-Queue Retry Wait Edges]", src)
        # The See-Note side lives on the changed readers.
        self.assertIn("See Note [Single-Queue Retry Wait Edges]", src)

    def test_parallel_list_removed(self) -> None:
        src = _read(TVAR)
        for token in REMOVED_TOKENS:
            self.assertNotIn(token, src, f"parallel-list remnant: {token}")

    def test_wait_edges_derived_from_watchers(self) -> None:
        src = _read(TVAR)
        self.assertIn("for (Watch w : watchers)", src)
        self.assertIn("w.edge.state() == WaitEdge.State.BLOCKED", src)

    def test_absent_pre_change(self) -> None:
        old = _head_source(TVAR)
        for token in REMOVED_TOKENS:
            self.assertIn(token, old, f"{token} absent pre-change")
        self.assertNotIn("Note [Single-Queue Retry Wait Edges]", old)
        # The behavioral check itself is new in this slice.
        self.assertTrue(CHECK_SRC.is_file(), "TVarSingleQueueEdgeCheck.java absent")
        self.assertFalse(_head_has(CHECK_SRC), "check already present pre-change")

    def test_check_runs_green(self) -> None:
        proc = _java_run(CHECK)
        self.assertEqual(
            proc.returncode, 0,
            f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}",
        )
        self.assertIn(PINNED_SUMMARY, proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_name_lines_added(self) -> None:
        current = [l for l in _read(TVAR).splitlines()
                   if any(t in l for t in BENCH_TOKENS)]
        old = [l for l in _head_source(TVAR).splitlines()
               if any(t in l for t in BENCH_TOKENS)]
        self.assertEqual(current, old,
                         "slice must add no benchmark-name lines")

    def test_no_new_flags(self) -> None:
        import re

        src = _read(TVAR)
        props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", src))
        props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", src))
        old = _head_source(TVAR)
        old_props = set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", old))
        old_props |= set(re.findall(r"getBoolean\(\s*\"([^\"]+)\"", old))
        self.assertEqual(props, old_props, f"new system-property flag: {props}")


class SingleQueuePositive(unittest.TestCase):
    """Valid retry behavior is preserved end to end."""

    def test_check_positive_legs(self) -> None:
        proc = _java_run(CHECK)
        self.assertEqual(proc.returncode, 0)
        for leg in POSITIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_checks_stay_green(self) -> None:
        for check in RETAINED_CHECKS:
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{check} stdout={proc.stdout[-1500:]}\n"
                    f"stderr={proc.stderr[-1500:]}",
                )
                self.assertNotIn("FAIL", proc.stdout)


class SingleQueueNegative(unittest.TestCase):
    """Refusals and races fail closed with zero residue."""

    def test_check_negative_legs(self) -> None:
        proc = _java_run(CHECK)
        self.assertEqual(proc.returncode, 0)
        for leg in NEGATIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_flag_sprawl_adds_nothing(self) -> None:
        # The repo-wide registry is stale independently of this slice
        # (identical problem count with and without these changes; the
        # registry lives outside the slice's owned files, so the slice
        # neither fixes nor hides it). This leg pins the slice's share:
        # zero audit problems may reference the slice's files.
        proc = subprocess.run(
            [os.environ.get("PYTHON", "python3"),
             str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO),
            env=_env(),
            capture_output=True,
            text=True,
            timeout=300,
        )
        out = proc.stdout + proc.stderr
        mine = [l for l in out.splitlines()
                if "TVar" in l or "w162" in l or "SingleQueue" in l]
        self.assertEqual(mine, [], f"slice-attributed flag problems: {mine}")
        print(f"\nflag-sprawl repo-wide rc={proc.returncode} (pre-existing, "
              "none attributed to this slice)")


if __name__ == "__main__":
    unittest.main()
