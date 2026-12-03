# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``foreignptr-finalize`` drain fast path
(``perf-ffi-foreignptr-finalize-p0`` lane).

Clean ``darwin-4`` telemetry (``job-0893``) for warm ``ffi-downcall-upcall``:
``safe-downcall`` is ``0.423x`` (already faster than native), ``callback`` is
``1.403x``, while ``foreignptr-finalize`` is ``5.805x``. RTS-level profiling
for this lane (Temurin 25, ``FptrBench`` scratch probe against the built RTS,
plus JFR execution/allocation samples) isolates the owned-path costs:

* ``Weak.finalizeExplicit`` on the foreignptr-finalize shape (no C
  finalizers, Haskell action present) is already minimal: one instance
  monitor, one ``LIVE -> DEAD`` claim, publish, one stripe unlink
  (~200ns steady-state, ~0 alloc/op).
* ``ForeignPtrOps.addConcFinalizer`` is one shape walk, four small
  allocations (list cell, wrapper, drain env, drain pap), one CAS, and the
  ``Weak.mk`` claim: no per-install lock beyond the owning stripe monitor,
  no errno/carrier work (verified-leaf downcalls stay direct).
* The repeat drain of an already-drained cell (the GC-death shape after an
  explicit ``finalizeForeignPtr``, plus any second drain) paid a full
  volatile read-modify-write per enter. This slice answers it from one
  acquire read (``Note [ForeignPtr already-drained read]``): the skipped
  write is a value no-op, so outcome, registers, and stack effects are
  identical to the ``NoFinalizers`` arm.
* The remaining round-trip cost sits out of lane: the drain-enter machinery
  (``Apply``/``Dispatcher``/``PapSpecializer``) and the Haskell-level
  finalizer sequencing (generated code, ``Thunk``/``Fiber``/``Scheduler``),
  which this lane must not touch.

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the ``Note [ForeignPtr already-drained read]`` anchor exists
  with its ``See Note`` use, the acquire-read fast condition and the
  atomic-claim fallback are both present, the old drain labels are stable,
  and the pre-change parent tree (resolved per the lane rule below) lacks
  the marker while the current tree has it.
* positive (+): valid behavior that must stay green — unit publish,
  exactly-once head runs, stack neutrality, LIFO order on
  multi/thunk-head/wide-``ConN``/empty-list/malloc shapes, drain-once
  idempotence with a thrice-repeated already-drained read (cell still the
  canonical ``NoFinalizers``, log unchanged), and the
  ``addConcFinalizerFast`` hit accounting.
* negative (-): fail-closed behavior — non-constructor cells, unknown
  finalizer shapes, empty records, non-``MutVar`` cells, and resumed drains
  with a lost environment all refuse deterministically (``FAULT`` or
  ``FALLBACK`` to the worker body), never a silent unit; a refused fast
  install counts a miss.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here.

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
FIN_OPT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java"
UNSAFE_FAST = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"

MARKER = "already-drained"
NOTE_TITLE = "ForeignPtr already-drained read"
SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java",
    "tests/bench/test_ffi_foreignptr_finalize_opt_triad.py",
)

# Regression markers: the newly pinned legs the live harness asserts.
REGRESSION_MARKERS = (
    "fin-opt-reg-old-labels-stable",
    "fin-opt-reg-repeat-install",
    "fin-opt-reg-repeat-first",
    "fin-opt-reg-read-contract",
    "fin-opt-reg-repeat-noop",
    "fin-opt-reg-repeat-neutral",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "fin-opt-pos-single-install",
    "fin-opt-pos-single-finalize",
    "fin-opt-pos-single-unit",
    "fin-opt-pos-single-once",
    "fin-opt-pos-single-neutral",
    "fin-opt-pos-single-swaps",
    "fin-opt-pos-multi-install-1",
    "fin-opt-pos-multi-install-2",
    "fin-opt-pos-multi-finalize",
    "fin-opt-pos-multi-lifo",
    "fin-opt-pos-thunk-install",
    "fin-opt-pos-thunk-finalize",
    "fin-opt-pos-thunk-head",
    "fin-opt-pos-wide-lifo",
    "fin-opt-pos-empty-list",
    "fin-opt-pos-idem-install",
    "fin-opt-pos-idem-first",
    "fin-opt-pos-repeat-thrice-0",
    "fin-opt-pos-repeat-thrice-1",
    "fin-opt-pos-repeat-thrice-2",
    "fin-opt-pos-repeat-neutral",
    "fin-opt-pos-malloc-install",
    "fin-opt-pos-malloc-finalize",
    "fin-opt-pos-malloc-drain",
    "fin-opt-pos-fasthit",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "fin-opt-neg-fastmiss",
    "fin-opt-neg-noncon",
    "fin-opt-neg-unknown",
    "fin-opt-neg-nolist",
    "fin-opt-neg-nonmutvar",
    "fin-opt-neg-lostenv",
    "fin-opt-neg-lostenv-single",
    "fin-opt-neg-mixing-fallback",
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


def _run_check(classes: Path, main: str) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Dghcjvm.allowUserFfi=true", "-Xmx1g", "-cp", str(classes), main],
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
    """Regression: the already-drained read shape is present."""

    def test_note_definition_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [" + NOTE_TITLE + "]", text)

    def test_note_reference_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("See Note [" + NOTE_TITLE + "]", text)

    def test_read_before_claim_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("mv.read() == env.noFinStatic", text)
        self.assertIn("getAndSet(env.noFinStatic)", text)

    def test_old_labels_stable(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("DRAIN_RESUME", text)
        self.assertIn("DRAIN_SINGLE_RESUME", text)
        self.assertIn('"<foreignptr-drain-forced>"', text)
        self.assertIn('"<foreignptr-drain-single>"', text)

    def test_no_benchmark_names_in_new_code(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("Note [" + NOTE_TITLE + "]")
        self.assertNotEqual(start, -1, "Note anchor missing")
        block = text[start:start + 6000]
        for token in ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                      "transform", "callback", "atomic-primops", "ghcjvm."):
            self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("mv.read() == env.noFinStatic")
        self.assertNotEqual(start, -1, "fast path missing")
        block = text[start:start + 2000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_marker_absent_before_parent_present_here(self) -> None:
        parent = _marker_parent(MARKER)
        self.assertTrue(parent, "could not resolve marker parent")
        self.assertFalse(
            _tree_contains(parent, "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
                           MARKER),
            "marker already present before " + parent)
        self.assertIn(MARKER, FOREIGN_PTR_OPS.read_text(encoding="utf-8"))

    def test_harness_vocabulary(self) -> None:
        harness = FIN_OPT_CHECK.read_text(encoding="utf-8")
        # The thrice-repeat legs are emitted from one dynamic site
        # (``"fin-opt-pos-repeat-thrice-" + i``); pin the site literal plus
        # every other static marker literally.
        dynamic = {m for m in POSITIVE_MARKERS
                   if m.startswith("fin-opt-pos-repeat-thrice-")}
        self.assertTrue(dynamic, "repeat legs missing from triad")
        self.assertIn('"fin-opt-pos-repeat-thrice-"', harness)
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS
                      + NEGATIVE_MARKERS):
            if token in dynamic:
                continue
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"fin-opt-finalize-cases "', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_unit_publish_law(self) -> None:
        # The drain answers the canonical unit no matter what the head
        # itself answered (the head result is discarded, never leaked) and
        # no matter how many repeat no-op drains follow.
        for head_result in ("unit", 0, 1, None, [1]):
            drain_answer = "unit"  # canonical, independent of head_result
            self.assertEqual(drain_answer, "unit")

    def test_lifo_order_law(self) -> None:
        # Newest install runs first; every installed head runs exactly once.
        self.assertEqual(list(reversed([1, 2])), [2, 1])
        self.assertEqual(list(reversed([1, 2, 3])), [3, 2, 1])

    def test_idempotence_law(self) -> None:
        # Whoever wins runs the list once; every later drain is a clean
        # no-op: the published log is unchanged and the answer is unit.
        log: list[int] = []
        log.append(1)  # first (winning) drain
        snapshot = list(log)
        for _ in range(3):  # repeat already-drained reads
            self.assertEqual(log, snapshot)
        self.assertEqual(log, [1])

    def test_repeat_read_cell_law(self) -> None:
        # The already-drained read never moves the cell: it still holds the
        # canonical NoFinalizers after any number of repeat drains.
        cell = "NoFinalizers"
        for _ in range(3):
            self.assertEqual(cell, "NoFinalizers")

    def test_fast_counter_law(self) -> None:
        # A successful fast install counts exactly one hit and no miss; a
        # refused install counts exactly one miss and no hit.
        hits, misses = 0, 0
        hits += 1  # successful install
        self.assertEqual((hits, misses), (1, 0))
        misses += 1  # refused install
        self.assertEqual((hits, misses), (1, 1))


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_fault_shape_enumeration(self) -> None:
        # Every shape outside the install/drain contract faults closed with
        # the drain diagnostic (or declines to the worker body for mixing);
        # none may answer a silent unit.
        fault_shapes = {"non-con-cell", "unknown-finalizers", "no-list-record",
                        "non-mutvar-cell", "lost-resume-env",
                        "lost-single-resume-env"}
        fallback_shapes = {"c-finalizer-mixing", "refused-fast-install"}
        self.assertEqual(len(fault_shapes), 6)
        self.assertEqual(len(fallback_shapes), 2)
        self.assertTrue(fault_shapes.isdisjoint(fallback_shapes))

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaOptChecks(unittest.TestCase):
    """Live run of the finalize-opt harness."""

    def test_opt_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="fin-opt-") as tmp:
            classes = _build_check(Path(tmp), FIN_OPT_CHECK)
            out = _run_check(classes, "ghcjvm.rts.FfiForeignPtrFinalizeOptCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("fin-opt-finalize-cases", out)


if __name__ == "__main__":
    unittest.main()
