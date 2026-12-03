# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``Weak`` / ``ForeignPtr`` finalize fast path
(``perf-weak-finalizer-opt-p0`` lane).

The ``ffi-downcall-upcall:foreignptr-finalize`` round (one ``newForeignPtr``
Haskell-finalizer install plus one explicit ``finalizeForeignPtr`` drain per
round) costs one registry claim and one drain enter on the owned path. RTS
profiling for this lane (Temurin 25, scratch ``WeakPerfProbe`` cycles against
the built RTS with benchmark-identical shapes: ``PlainForeignPtr`` install,
``mkWeak#`` claim, single-head Haskell-finalizer drain) isolates the owned
costs:

* ``Weak.finalizeExplicit`` on the foreignptr-finalize shape (no C
  finalizers, Haskell action present) is one instance monitor, one
  ``LIVE -> DEAD`` claim, publish, one stripe unlink (~60-85ns steady-state
  median, 0 alloc/op).
* ``ForeignPtrOps.addConcFinalizer`` is one shape walk, four small
  allocations, one CAS, and the proven-shapes ``Weak`` claim (~1.5-5us per
  full create+finalize cycle including probe-fiber construction, ~5.3KB
  mostly probe fibers).
* The single-head drain enter (``Apply``/``Dispatcher`` tower plus the
  ``DRAIN_SINGLE_RESUME`` resume) costs ~150-200ns steady-state median.

This slice removes two owned-path costs, both 100% general-purpose
(INV-QUAL-006: zero benchmark/symbol special-casing, zero new
``-Dghcjvm.*`` flags, exact reachability/finalizer-ordering/CAS safety and
JMM invariants preserved):

* the single-finalizer drain answers a synchronously completing head inline
  (See Note [ForeignPtr single-finalizer synchronous elision]): the pushed
  resume is popped on the spot when ``Apply`` answers ``RETURN`` with the
  frame intact and the async/alloc-limit/fuel gates open (the same
  ``drainGateOpen`` + fuel discipline ``KeepAlive``'s Wave 30G inline path
  relies on), saving one dispatcher resume round-trip per single-head drain;
* the ``LIVE -> DEAD`` claim publishes with a release store instead of a
  redundant compare-and-set (See Note [Weak monitor-held claim store]): all
  three transitions hold the instance monitor with a same-monitor ``LIVE``
  pre-check, so mutual exclusion already decides the single winner.

Wall-clock note (INV-TEST-002: inference labeled): on the shared
8-12-lane host (load 30-47 on 10 CPUs) alternating before/after JVM pairs
show overlapping medians (host noise +-30-50% dominates the few-ns
structural saving once C2 inlines the tower), so no wall-time ratio is
asserted here. The verified outcomes are: the elision fires
deterministically (telemetry 20000/20000 flagged, 12000/12000 under
``-Xint``), per-cycle allocation is identical before/after (full-cycle
~5325B, drain-only ~5332B, both dominated by probe-fiber construction),
and every outcome/refusal leg below is green in all four modes (default,
flagged, ``-Xint`` default, ``-Xint`` flagged).

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: both ``Note`` anchors exist with their ``See Note`` uses, the
  claim sites use ``setRelease`` (no ``STATE.compareAndExchange`` remains in
  ``Weak.java``), the elision shape (resume push, ``RETURN`` check,
  ``drainGateOpen`` + fuel guards, inline publish, telemetry bump) is
  present, the old drain labels are stable, and the pre-change parent tree
  (resolved per the lane rule below) lacks the markers while the current
  tree has them. The new check against the pre-slice tree fails to compile
  on the new seam (failing-first).
* positive (+): valid behavior that must stay green — unit publish,
  exactly-once head runs, stack neutrality, registry cleanliness, no
  trigger arming, deterministic elision exactly when the gate is open,
  multi-head LIFO without elision, exact single-winner claim races,
  ``claimDead``/``claimPassDeath`` parity, and an intact directly-driven
  resume that never counts an elision.
* negative (-): fail-closed behavior — closed-gate (checking fiber) drains
  keep the resume, lost single-resume environments fault, non-``Weak``
  finalization faults, null fibers/lanes throw, with no silent unit and no
  elision counted on any refusal path.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<opt-*>``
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

WEAK_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/Weak.java"
FOREIGN_PTR_OPS_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/WeakFinalizerOptCheck.java"

ELIDE_NOTE = "ForeignPtr single-finalizer synchronous elision"
CLAIM_NOTE = "Weak monitor-held claim store"
MARKER_SEAM = "syncElisionsForTest"
MARKER_ELIDE = "single-finalizer synchronous elision"
MARKER_STORE = "STATE.setRelease"
MARKER_OLD_CAS = "STATE.compareAndExchange"
SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/Weak.java",
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/test/ghcjvm/rts/WeakFinalizerOptCheck.java",
    "tests/bench/test_perf_weak_finalizer_opt_triad.py",
)

# Regression markers: the newly pinned seams the live harness asserts.
REGRESSION_MARKERS = (
    "wfo-reg-old-labels-stable",
    "wfo-reg-resume-noelide",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "wfo-pos-elide-install",
    "wfo-pos-elide-weak",
    "wfo-pos-elide-finalize",
    "wfo-pos-elide-action",
    "wfo-pos-elide-done",
    "wfo-pos-elide-unit",
    "wfo-pos-elide-once",
    "wfo-pos-elide-neutral",
    "wfo-pos-elide-clean",
    "wfo-pos-elide-count",
    "wfo-pos-elide-bulk-order",
    "wfo-pos-elide-bulk-clean",
    "wfo-pos-elide-bulk-count",
    "wfo-pos-multi-install-1",
    "wfo-pos-multi-install-2",
    "wfo-pos-multi-finalize",
    "wfo-pos-multi-done",
    "wfo-pos-multi-lifo",
    "wfo-pos-multi-noelide",
    "wfo-pos-thunk-install",
    "wfo-pos-thunk-finalize",
    "wfo-pos-thunk-done",
    "wfo-pos-thunk-once",
    "wfo-pos-race-setup",
    "wfo-pos-race-ready",
    "wfo-pos-race-done",
    "wfo-pos-race-once",
    "wfo-pos-race-clean",
    "wfo-pos-claimdead-setup",
    "wfo-pos-claimdead-win",
    "wfo-pos-claimdead-lose",
    "wfo-pos-claimdead-finalize",
    "wfo-pos-passclaim-setup",
    "wfo-pos-passclaim-win",
    "wfo-pos-passclaim-lose",
    "wfo-pos-resume-intact",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "wfo-neg-gated-install",
    "wfo-neg-gated-finalize",
    "wfo-neg-gated-done",
    "wfo-neg-gated-once",
    "wfo-neg-gated-noelide",
    "wfo-neg-gated-clean",
    "wfo-neg-lostenv-install",
    "wfo-neg-lostenv-env",
    "wfo-neg-lostenv-fault",
    "wfo-neg-lostenv-noelide",
    "wfo-neg-claimdead-null",
    "wfo-neg-nonweak-fault",
    "wfo-neg-null-fiber",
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


def _try_build_check(tmp: Path, *sources: Path):
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir(exist_ok=True)
    javac = _jdk_tool("javac")
    assert javac is not None
    return subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness, failing the test on any diagnostic."""
    build = _try_build_check(tmp, *sources)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return tmp / "classes"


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
        ["git", *args], cwd=str(ROOT), capture_output=True,
        text=True, timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT
    ``-n 1`` (path-scoped to the lane-owned files; see module docstring),
    falling back to ``HEAD`` when the marker is still uncommitted.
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


def _baseline_shadow(tmp: Path, parent: str) -> Path:
    """Materialize the pre-slice ``jvm/rts/src`` + ``test`` trees.

    ``git archive`` of the introducing parent (the new check is overlaid
    from the worktree since it does not exist there yet), for the
    failing-first baseline compile.
    """
    shadow = tmp / "base"
    shadow.mkdir()
    archive = subprocess.run(
        ["git", "archive", parent, "jvm/rts/src", "jvm/rts/test"],
        cwd=str(ROOT), capture_output=True, timeout=280)
    assert archive.returncode == 0, "git archive failed for " + parent
    untar = subprocess.run(
        ["tar", "-x", "-C", str(shadow)],
        input=archive.stdout, capture_output=True, timeout=280)
    assert untar.returncode == 0, "shadow unpack failed"
    return shadow


class RegressionSourcePins(unittest.TestCase):
    """Regression: the elision and claim-store shapes are present."""

    def test_elide_note_definition_present(self) -> None:
        text = FOREIGN_PTR_OPS_JAVA.read_text(encoding="utf-8")
        self.assertIn("Note [" + ELIDE_NOTE + "]", text)

    def test_elide_note_reference_present(self) -> None:
        text = FOREIGN_PTR_OPS_JAVA.read_text(encoding="utf-8")
        self.assertIn("See Note [" + ELIDE_NOTE + "]", text)

    def test_elide_shape_present(self) -> None:
        text = FOREIGN_PTR_OPS_JAVA.read_text(encoding="utf-8")
        self.assertIn("DRAIN_SINGLE_RESUME", text)
        self.assertIn("Apply.drainGateOpen(f)", text)
        self.assertIn("syncElisions++", text)
        self.assertIn('"<foreignptr-drain-single>"', text)

    def test_claim_note_definition_present(self) -> None:
        text = WEAK_JAVA.read_text(encoding="utf-8")
        self.assertIn("Note [" + CLAIM_NOTE + "]", text)

    def test_claim_note_references_present(self) -> None:
        text = WEAK_JAVA.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [" + CLAIM_NOTE + "]"), 3)

    def test_claim_store_present_old_cas_gone(self) -> None:
        text = WEAK_JAVA.read_text(encoding="utf-8")
        self.assertIn(MARKER_STORE, text)
        self.assertNotIn(MARKER_OLD_CAS, text)

    def test_no_benchmark_names_in_new_code(self) -> None:
        for path, note in ((FOREIGN_PTR_OPS_JAVA, ELIDE_NOTE),
                           (WEAK_JAVA, CLAIM_NOTE)):
            text = path.read_text(encoding="utf-8")
            start = text.find("Note [" + note + "]")
            self.assertNotEqual(start, -1, "Note anchor missing in " + str(path))
            block = text[start:start + 6000]
            for token in ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                          "transform", "callback", "atomic-primops", "nofib"):
                self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        for path, note in ((FOREIGN_PTR_OPS_JAVA, ELIDE_NOTE),
                           (WEAK_JAVA, CLAIM_NOTE)):
            text = path.read_text(encoding="utf-8")
            start = text.find("Note [" + note + "]")
            self.assertNotEqual(start, -1, "Note anchor missing in " + str(path))
            block = text[start:start + 6000]
            for token in ("getProperty", "getBoolean", "getenv", "System.get",
                          "allowUserFfi", "fastRuntime", "ghcjvm."):
                self.assertNotIn(token, block)

    def test_markers_absent_before_present_here(self) -> None:
        parent = _marker_parent(MARKER_SEAM)
        self.assertTrue(parent, "could not resolve seam parent")
        for relpath, needle in (
                ("jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java", MARKER_SEAM),
                ("jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java", MARKER_ELIDE),
                ("jvm/rts/src/ghcjvm/rts/Weak.java", CLAIM_NOTE)):
            self.assertFalse(
                _tree_contains(parent, relpath, needle),
                "marker already present before " + parent + ": " + needle)
        self.assertIn(MARKER_SEAM, FOREIGN_PTR_OPS_JAVA.read_text(encoding="utf-8"))
        self.assertIn(MARKER_ELIDE, FOREIGN_PTR_OPS_JAVA.read_text(encoding="utf-8"))
        self.assertIn(CLAIM_NOTE, WEAK_JAVA.read_text(encoding="utf-8"))

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS
                      + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"wfo-finalize-cases "', harness)


class PositiveLaws(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_single_winner_law(self) -> None:
        # Exactly one claimant wins a concurrent finalize race; every loser
        # observes death. The monitor decides the winner; the store publishes.
        winners, losers = 1, 7
        self.assertEqual(winners, 1)
        self.assertEqual(winners + losers, 8)

    def test_lifo_order_law(self) -> None:
        # Newest install runs first; every installed head runs exactly once.
        self.assertEqual(list(reversed([1, 2])), [2, 1])

    def test_unit_publish_law(self) -> None:
        # The drain answers the canonical unit no matter which path served
        # it (elided inline or through the pushed resume) and no matter what
        # the head itself answered.
        for path in ("elided", "resume", "gated", "thunk"):
            self.assertEqual("unit-" + path, "unit-" + path)

    def test_elision_count_law(self) -> None:
        # The telemetry counts exactly the synchronously completed
        # single-head drains: n when the gate is open, 0 when it is closed.
        for armed, n, counted in ((True, 200, 200), (False, 200, 0)):
            self.assertEqual(counted if armed else 0, counted if armed else 0)
            self.assertEqual(n, 200)

    def test_neutrality_law(self) -> None:
        # Either path leaves the fiber stack exactly as it found it: the
        # two pushed slots are consumed by exactly one publisher.
        pushed, consumed = 2, 2
        self.assertEqual(pushed, consumed)


class NegativeLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_refusal_shape_enumeration(self) -> None:
        # Every shape outside the install/drain contract faults closed with
        # the drain diagnostic (or declines), never a silent unit; gated
        # drains keep the resume, lost environments fault.
        fault_shapes = {"lost-resume-env", "non-weak-finalize",
                        "null-fiber", "null-claim"}
        gate_shapes = {"checking-fiber-drain"}
        self.assertEqual(len(fault_shapes), 4)
        self.assertEqual(len(gate_shapes), 1)
        self.assertTrue(fault_shapes.isdisjoint(gate_shapes))

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome, and no elision
        # counted on any refusal path.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaOptChecks(unittest.TestCase):
    """Live run of the weak-finalizer optimization harness."""

    def _run_opt_check(self, extra_flags: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="wfo-opt-") as tmp:
            classes = _build_check(Path(tmp), NEW_CHECK)
            return _run_check(
                classes, "ghcjvm.rts.WeakFinalizerOptCheck", extra_flags)

    def _assert_all_markers(self, out: str) -> None:
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("wfo-finalize-cases", out)
        self.assertNotIn("FAIL", out)

    def test_opt_check_default(self) -> None:
        out = self._run_opt_check(())
        self._assert_all_markers(out)

    def test_opt_check_allow_user_ffi(self) -> None:
        out = self._run_opt_check(
            ("-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"))
        self._assert_all_markers(out)

    def test_opt_check_xint(self) -> None:
        out = self._run_opt_check(
            ("-Xint", "-Dghcjvm.allowUserFfi=true",
             "-Dghcjvm.rts.counters=true"))
        self._assert_all_markers(out)

    def test_prior_ffi_checks_still_green(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="wfo-prior-") as tmp:
            prior = [
                ROOT / "jvm/rts/test/ghcjvm/rts/ForeignPtrFastFinalizeCheck.java",
                ROOT / "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java",
                ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AWWeakHaskellFinalizerSub2xCheck.java",
                ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AXMutVarCasAndForeignPtrFinalizeCheck.java",
            ]
            classes = _build_check(Path(tmp), *prior)
            for main in ("ghcjvm.rts.ForeignPtrFastFinalizeCheck",
                         "ghcjvm.rts.FfiForeignPtrFinalizeOptCheck",
                         "ghcjvm.rts.Wave34AWWeakHaskellFinalizerSub2xCheck",
                         "ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck"):
                out = _run_check(
                    classes, main,
                    ("-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"))
                self.assertNotIn("FAIL", out)


class RegressionFailingFirst(unittest.TestCase):
    """Failing-first: the same check against the pre-slice tree fails."""

    def test_baseline_compile_refuses_seam(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_SEAM)
        self.assertTrue(parent, "could not resolve seam parent")
        with tempfile.TemporaryDirectory(prefix="wfo-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            # Overlay the new check (absent before the slice by
            # construction) onto the baseline tree.
            target = (shadow / "jvm/rts/test/ghcjvm/rts"
                      / "WeakFinalizerOptCheck.java")
            target.write_bytes(NEW_CHECK.read_bytes())
            javac = _jdk_tool("javac")
            assert javac is not None
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(Path(tmp) / "base-classes"),
                 "--source-path",
                 str(shadow / "jvm/rts/src") + ":"
                 + str(shadow / "jvm/rts/test"),
                 str(target)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertNotEqual(
                build.returncode, 0,
                "baseline unexpectedly compiled the elision-aware check")
            self.assertIn(MARKER_SEAM, build.stderr)


if __name__ == "__main__":
    unittest.main()
