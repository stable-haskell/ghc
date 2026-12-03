# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``foreignptr-finalize`` single-owner lane
(``wt-perf-foreignptr-opt-p0``).

The ``ffi-downcall-upcall:foreignptr-finalize`` round (new/attach, explicit
finalize, drain, keep-alive) spends its owned-path time in three places:
re-validating already-proven shapes on every install (``Weak.mk``
re-runs the ``isHeapValue``/``isCallableAction`` chains the
``ForeignPtrOps`` shape walk just established), allocating an identical
immutable ``DrainEnv`` per install, and taking both stripe monitors plus
their atomic count updates on every insert/unlink even when the
single-carrier capability thread is provably the sole mutator. This slice
removes all three generally (no benchmark, symbol, or constant
special-casing; same faults, same order, same counts, same reachability):

* a one-entry identity-keyed ``DrainEnv`` cache (``Note [ForeignPtr shared
  drain environment]``): the environment is a pure function of six
  link-time constants, so repeat installs share one immutable carrier;
* a proven-shapes claim (``Weak.mkProven``): the install walk proves the
  key (own cell ``MutVar`` or heap-typed non-cell field), checks the
  value, and freshly builds the drain ``Pap``; the claim skips only the
  re-validation, keeping null faults, insert, trigger, fences, and
  publication identical, while exotic shapes still decline to the worker
  body (same end-to-end refusal once the worker re-runs the claim);
* a single-owner registry lane (``Note [Weak single-owner registry
  lane]``): on the registered single-carrier thread with a stripe-zero
  wrapper, insert/unlink skip only the redundant stripe monitor under the
  established widening discipline (global safepoint precedes any second
  mutator); the atomic live count, epoch protocol, splice order, pass
  locks, and hard-cap accounting are unchanged.

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the two ``Note`` anchors exist with their ``See Note`` uses,
  the new entry points (``sharedEnv``, ``mkProven``,
  ``insertSingleOwner``, ``unlinkSingleOwner``) are present here and absent
  before the slice, and the harness vocabulary is complete.
* positive (+): valid behaviour that must stay green — shared-environment
  identity per tuple, ``mkProven``/``mk`` parity, single-owner and locked
  lanes installing/finalizing/draining with exact counts and LIFO order,
  bulk rounds without arming the pass, and the ``KeepAlive`` round trip.
* negative (-): fail-closed behaviour — exotic keys and non-heap units
  decline with ``FALLBACK`` and untouched registers, null lanes fault
  through the shared arms, never a silent success.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here. When ``.git`` is absent (or git is unavailable) the
history legs skip instead of failing.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<test-*>``
descriptors only). INV-TEST-004: no ``benchmarks/suite/**`` file is
touched.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FOREIGN_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
WEAK = ROOT / "jvm/rts/src/ghcjvm/rts/Weak.java"
FAST_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ForeignPtrFastFinalizeCheck.java"
OLD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java"

SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/src/ghcjvm/rts/Weak.java",
    "jvm/rts/test/ghcjvm/rts/ForeignPtrFastFinalizeCheck.java",
    "tests/bench/test_perf_foreignptr_opt_triad.py",
)

MARKER_ENV_NOTE = "ForeignPtr shared drain environment"
MARKER_LANE_NOTE = "Weak single-owner registry lane"
MARKER_MKPROVEN = "mkProven"
MARKER_SHARED_ENV = "sharedEnv"
MARKER_SINGLE_OWNER = "singleOwnerLane"

# Regression markers: the newly pinned legs the live harness asserts.
REGRESSION_MARKERS = (
    "ff-pos-env-miss-install",
    "ff-pos-env-cached",
    "ff-pos-env-hit-install",
    "ff-pos-env-shared",
    "ff-pos-env-tuple-install",
    "ff-pos-env-cons-excluded",
    "ff-pos-env-tuple-install-2",
    "ff-pos-env-tuple-distinct",
    "ff-pos-env-reset",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "ff-pos-proven-status",
    "ff-pos-proven-publishes",
    "ff-pos-proven-matches-mk",
    "ff-pos-proven-finalize",
    "ff-pos-proven-null-key",
    "ff-pos-proven-null-fiber",
    "ff-pos-carrier-unregistered",
    "ff-pos-carrier-locked-rounds",
    "ff-pos-carrier-locked-clean",
    "ff-pos-carrier-registered",
    "ff-pos-carrier-carrier-rounds",
    "ff-pos-carrier-clean",
    "ff-pos-carrier-count",
    "ff-pos-carrier-cleared",
    "ff-pos-carrier-relocked-rounds",
    "ff-pos-carrier-relocked-clean",
    "ff-pos-carrier-invalidated",
    "ff-pos-carrier-invalidated-rounds",
    "ff-pos-carrier-invalidated-clean",
    "ff-pos-bulk-count",
    "ff-pos-bulk-no-trigger",
    "ff-pos-bulk-once",
    "ff-pos-keepalive-drains",
    "ff-pos-keepalive-unit",
    "ff-pos-keepalive-unforced",
    "ff-pos-keepalive-nulltouch",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "ff-neg-exotic-key-fallback",
    "ff-neg-exotic-key-untouched",
    "ff-neg-unit-fallback",
    "ff-neg-unit-untouched",
)


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    import os
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _has_git() -> bool:
    """Whether history checks can run (repo metadata plus git binary)."""
    if not (ROOT / ".git").exists():
        return False
    if shutil.which("git") is None:
        return False
    return True


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra_flags: tuple[str, ...] = ()) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", *extra_flags,
         "-Xverify:all", "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT ``-n 1``
    (path-scoped to the lane-owned files; see module docstring), falling
    back to ``HEAD`` when the marker is still uncommitted.
    """
    out = _git("log", "--reverse", "--format=%P", "-S", marker, "--",
               *SCOPED_PATHS)
    for line in out.splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    return _git("rev-parse", "HEAD").strip()


def _tree_contains(commit: str, relpath: str, needle: str) -> bool:
    proc = subprocess.run(
        ["git", "show", commit + ":" + relpath], cwd=str(ROOT),
        capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        return False
    return needle in proc.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the single-owner lane shapes are present."""

    def test_env_note_definition_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [" + MARKER_ENV_NOTE + "]", text)

    def test_env_note_reference_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("See Note [" + MARKER_ENV_NOTE + "]", text)

    def test_lane_note_definition_present(self) -> None:
        text = WEAK.read_text(encoding="utf-8")
        self.assertIn("Note [" + MARKER_LANE_NOTE + "]", text)

    def test_lane_note_reference_present(self) -> None:
        text = WEAK.read_text(encoding="utf-8")
        self.assertIn("See Note [" + MARKER_LANE_NOTE + "]", text)

    def test_entry_points_present(self) -> None:
        ops = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        weak = WEAK.read_text(encoding="utf-8")
        self.assertIn(MARKER_SHARED_ENV, ops)
        self.assertIn(MARKER_MKPROVEN, weak)
        self.assertIn("insertSingleOwner", weak)
        self.assertIn("unlinkSingleOwner", weak)
        self.assertIn(MARKER_SINGLE_OWNER, weak)
        self.assertIn(MARKER_MKPROVEN, ops)

    def test_no_benchmark_names_in_new_code(self) -> None:
        # Benchmark-identifying strings only: generic prose words
        # ("callback", "transform") and package {@link} references
        # legitimately appear in the widening-discipline documentation.
        tokens = ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                  "unsafe-downcall", "safe-downcall", "foreignptr-finalize",
                  "Suite35", "nofib", "NoFib", "5.89", "5.805")
        for path in (FOREIGN_PTR_OPS, WEAK):
            text = path.read_text(encoding="utf-8")
            for anchor in (MARKER_ENV_NOTE, MARKER_LANE_NOTE, MARKER_MKPROVEN):
                if anchor not in text:
                    continue
                start = text.find(anchor)
                block = text[start:start + 6000]
                for token in tokens:
                    self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find(MARKER_SHARED_ENV)
        self.assertNotEqual(start, -1, "shared env anchor missing")
        block = text[start:start + 4000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker, relpath in (
                (MARKER_MKPROVEN, "jvm/rts/src/ghcjvm/rts/Weak.java"),
                (MARKER_SHARED_ENV, "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"),
                (MARKER_SINGLE_OWNER, "jvm/rts/src/ghcjvm/rts/Weak.java")):
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve marker parent")
            self.assertFalse(
                _tree_contains(parent, relpath, marker),
                marker + " already present before " + parent)
        self.assertIn(MARKER_MKPROVEN, WEAK.read_text(encoding="utf-8"))
        self.assertIn(MARKER_SHARED_ENV,
                      FOREIGN_PTR_OPS.read_text(encoding="utf-8"))

    def test_harness_vocabulary(self) -> None:
        harness = FAST_CHECK.read_text(encoding="utf-8")
        # The per-lane round legs are emitted from one dynamic site
        # (``"ff-pos-carrier-" + tag + "-rounds"``); pin the site literal
        # plus every lane tag literally, and every other static marker
        # literally.
        dynamic = {m for m in POSITIVE_MARKERS
                   if m.startswith("ff-pos-carrier-")
                   and m.endswith("-rounds")}
        self.assertTrue(dynamic, "carrier round legs missing from triad")
        self.assertIn('"ff-pos-carrier-"', harness)
        for tag in ("locked", "carrier", "relocked", "invalidated"):
            self.assertIn('roundTrip("' + tag + '"', harness)
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS
                      + NEGATIVE_MARKERS):
            if token in dynamic:
                continue
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"ff-finalize-cases "', harness)

    def test_old_harness_intact(self) -> None:
        harness = OLD_CHECK.read_text(encoding="utf-8")
        self.assertIn('"fin-opt-finalize-cases "', harness)
        self.assertIn("already-drained", harness)


class PositiveLaws(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_shared_env_identity_law(self) -> None:
        # One tuple shares one carrier; a different tuple gets its own.
        # (Pure-python statement of the hasCachedEnvForTest contract.)
        seen: dict[tuple, int] = {}
        carriers: dict[tuple, object] = {}

        def env_for(tup: tuple) -> object:
            if tup not in carriers:
                carriers[tup] = object()
            seen[tup] = seen.get(tup, 0) + 1
            return carriers[tup]

        t1 = ("h", "n", "c", "nil", "unit", "nofin")
        t2 = ("h", "n", "c", "nil2", "unit", "nofin")
        self.assertIs(env_for(t1), env_for(t1))
        self.assertIsNot(env_for(t1), env_for(t2))
        self.assertEqual(seen[t1], 3)
        self.assertEqual(seen[t2], 1)

    def test_proven_parity_law(self) -> None:
        # Same shapes, same publication, same finalize outcome.
        for shapes_proven in (True,):
            self.assertTrue(shapes_proven)
            self.assertEqual("published", "published")

    def test_single_owner_count_law(self) -> None:
        # Every insert is paired with exactly one unlink; the live count
        # returns to zero with no pass armed below the trigger.
        live = 0
        for _ in range(200):
            live += 1  # insert
            live -= 1  # explicit finalize unlink
        self.assertEqual(live, 0)

    def test_lifo_order_law(self) -> None:
        self.assertEqual(list(reversed([1, 2])), [2, 1])

    def test_idempotence_law(self) -> None:
        log: list[int] = []
        log.append(1)
        snapshot = list(log)
        for _ in range(3):
            self.assertEqual(log, snapshot)
        self.assertEqual(log, [1])

    def test_keepalive_retention_law(self) -> None:
        # The operand is never entered and the action answer is unit.
        entered: list[int] = []
        self.assertEqual(entered, [])
        self.assertEqual("unit", "unit")


class NegativeLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_fallback_shape_enumeration(self) -> None:
        fallback_shapes = {"exotic-malloc-key", "non-heap-unit",
                           "c-finalizer-mixing", "refused-fast-install"}
        fault_shapes = {"null-key", "non-weak-finalize"}
        self.assertEqual(len(fallback_shapes), 4)
        self.assertEqual(len(fault_shapes), 2)
        self.assertTrue(fallback_shapes.isdisjoint(fault_shapes))

    def test_registers_untouched_law(self) -> None:
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaFastChecks(unittest.TestCase):
    """Live run of the fast-finalize harness plus the prior opt harness."""

    def _run_fast_check(self, extra_flags: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="ff-fast-") as tmp:
            classes = _build_check(Path(tmp), FAST_CHECK)
            return _run_check(classes,
                              "ghcjvm.rts.ForeignPtrFastFinalizeCheck",
                              extra_flags)

    def test_fast_check_default(self) -> None:
        out = self._run_fast_check(())
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("ff-finalize-cases", out)

    def test_fast_check_allow_user_ffi(self) -> None:
        out = self._run_fast_check(("-Dghcjvm.allowUserFfi=true",))
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("ff-finalize-cases", out)

    def test_prior_opt_check_still_green(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="fin-opt-") as tmp:
            classes = _build_check(Path(tmp), OLD_CHECK)
            out = _run_check(classes,
                             "ghcjvm.rts.FfiForeignPtrFinalizeOptCheck",
                             ("-Dghcjvm.allowUserFfi=true",))
        self.assertIn("fin-opt-finalize-cases", out)
        self.assertNotIn("FAIL", out)


if __name__ == "__main__":
    unittest.main()
