# SPDX-License-Identifier: Apache-2.0
"""Pixel W180 JVM RTS triad: blocked-fiber stacks stay roots for weak liveness.

Cluster (``testsuite-pixel`` JVM RTS slice, owned: ``jvm/rts/``):
upstream GHC testsuite ``concurrent/should_run/T7970``. The native oracle
(``T7970.stdout``) keeps the ``mkWeakIORef`` weak alive before AND after the
``BlockedIndefinitely`` catch and runs no finalizer: a weak whose key is held
only by a blocked thread's own stack survives the pass. The pre-fix
``WeakTrace.drive`` killed that shape (the ``t7970`` legs of the new
``WeakBlockedStackRootCheck`` report 2 deaths with dead ``deRefWeak``): a
``CONDITIONAL`` waiter is retained only once its wait resource is already
marked, and a self-reachable (empty, stack-held) MVar never is, so the
waiter's stack contents stayed unmarked.

Fix (owned: ``jvm/rts/src/ghcjvm/rts/WeakTrace.java`` only): the pass now runs
in two phases (see Note [Blocked-fiber stacks stay roots for weak liveness]).
Phase A is the unchanged joint wait/weak fixed point whose retention bitmap
is the deadlock oracle (a self-reachable waiter stays census-unretained and
still receives ``BlockedIndefinitely``). Phase B latches ``freezeRetention``
(retention writes become no-ops), traces every non-``DONE`` fiber's stack
contents as additional weak-key roots, and iterates weak activation to a
fixed point. The census handed to ``PassResult`` stays exactly the phase-A
fixed point; ``DONE`` fibers still contribute nothing and unrooted keys still
die, so the repair cannot over-retain.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the pre-fix replay (fixed source with the Phase-B block
  excised) fails the phase-B predicate and goes red at runtime with the exact
  early-finalizer shape (``NOT OK t7970.no-deaths ... deaths=2`` plus dead
  ``deRefWeak`` legs), while the fixed source passes the predicate and the
  check runs green end to end.
* positive (+): the fixed source carries exactly one
  ``Note [Blocked-fiber stacks stay roots for weak liveness]`` definition
  with ``See`` references at the latch, guard, drive, and contents-trace
  sites; Phase B keeps the ``DONE`` exclusion, the budget guards, and the
  entry gate; ``WeakBlockedStackRootCheck`` passes all 9 legs (register-lane
  AND stack-lane keys live, 0 deaths).
* negative (-): corrupt/degenerate outcomes still fail closed at runtime: an
  unrooted key still dies, a key held only by a ``DONE`` fiber's stack still
  dies (2 deaths, dead ``deRefWeak``), the deadlock oracle is unchanged (the
  self-reachable waiter stays census-unretained), and the pass entry gate
  still refuses a non-``BLOCKED`` trigger with ``REFUSED``.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

WEAKTRACE = ROOT / "jvm/rts/src/ghcjvm/rts/WeakTrace.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/WeakBlockedStackRootCheck.java"

NOTE_TITLE = "Blocked-fiber stacks stay roots for weak liveness"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"
BCPROV = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home"))
JAVA = JAVA_HOME / "bin" / "java"
JAVAC = JAVA_HOME / "bin" / "javac"

CHECK_MAIN = "ghcjvm.rts.WeakBlockedStackRootCheck"


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _run_java(classpath: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(JAVA), "-Xmx1g", "-Xverify:all", "-cp", classpath, CHECK_MAIN],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)


def _phase_b_predicate(source: str) -> bool:
    """True when the Phase-B liveness repair is present in the source."""
    return (
        "ctx.freezeRetention = true;" in source
        and "traceFiberContents(ctx," in source
        and "private static void traceFiberContents(" in source
        and "snap.fibers().get(i).state != FiberState.DONE" in source
    )


# Exact Phase-B spans inserted by the fix; the replay excises both to
# restore the pre-fix single-phase drive. Kept literal so any future
# reshaping of the fix loudly updates the synthesis instead of silently
# testing the wrong delta.
_PHASE_B_DRIVE_SPAN = """\
      // Phase B. See Note [Blocked-fiber stacks stay roots for weak liveness].
      // Latch the deadlock-oracle retention flags, then trace every non-DONE
      // fiber's stack contents as additional weak-key roots and iterate weak
      // activation to a fixed point. Wait edges are NOT
      // re-walked here (their retention effect is phase-A-only by the latch);
      // transitive liveness through reached holders still flows via
      // traceStrong's holder edge, which marks contents without flipping
      // retention once latched. Budget guards still apply: a breach aborts
      // with zero deaths like any other pass failure.
      ctx.freezeRetention = true;
      ctx.takeRetainedDirty();
      for (int i = 0; i < snap.fibers().size(); i++) {
        if (!ctx.fiberLive[i] && snap.fibers().get(i).state != FiberState.DONE) {
          traceFiberContents(ctx, i, marked, ledger);
        }
      }
      boolean liveChanged = true;
      while (liveChanged) {
        ledger.beforeRound();
        liveChanged = activateWeaksAgainst(weaks, marked, ledger, ctx);
      }
"""


def _pre_fix_synthesis(source: str) -> str:
    """Excise the Phase-B block from the fixed source.

    The replay keeps the (unused) ``freezeRetention`` field, the frozen
    ``setRetained`` guard, and the ``traceFiberContents`` helper, so it still
    compiles; only the drive stops being two-phase, mirroring the pre-fix
    bytes. The replay must fail the phase-B predicate.
    """
    if _PHASE_B_DRIVE_SPAN not in source:
        raise AssertionError(
            "Phase-B drive span changed; update the synthesis replay")
    replay = source.replace(_PHASE_B_DRIVE_SPAN, "", 1)
    if _phase_b_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _compile_overlay(source_text: str, workdir: Path) -> Path:
    """Compile one ``WeakTrace.java`` overlay shadowing the built RTS."""
    srcdir = workdir / "src"
    srcdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "classes"
    outdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "WeakTrace.java"
    src.write_text(source_text, encoding="utf-8")
    proc = subprocess.run(
        [str(JAVAC), "-d", str(outdir),
         "-cp", str(RTS) + os.pathsep + str(BCPROV), str(src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


LABEL_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/WeakTracePhaseBLabelCheck.java"
LABEL_CHECK_MAIN = "ghcjvm.rts.WeakTracePhaseBLabelCheck"

# Exact Phase-B label fix spans; the replay restores the pre-fix
# unconditional label offers. Kept literal so reshaping the fix loudly
# updates the synthesis instead of silently testing the wrong delta.
_LABEL_CONTENTS_FIXED = """\
    // Aliased label (L1) is never traced here: Phase-B content tracing is
    // not marking, and the label is a conditional edge source, never a
    // pass root (ADR 0023 H3). It survives only via a genuine slot above
    // (the same object staged as a stack/register ref), genuine Phase-A
    // marking in markFiber, or a reached DONE/retired holder edge.
"""
_LABEL_CONTENTS_PREFIX = """\
    // Aliased label (L1): kept exactly when the fiber's contents are traced.
    traceStrong(fr.label, marked, ledger, ctx);
"""
_LABEL_ONTO_FIXED = """\
    // Aliased label (L1): kept exactly when the fiber is marked outside
    // Phase B. Under the freezeRetention latch a holder reached solely via
    // Phase-B tracing (a transitive chain with no census root) still marks
    // contents above, but must not root its label solely via Phase B
    // (ADR 0023 H3: conditional edge source, never a pass root).
    if (!ctx.freezeRetention) {
      offer(work, fr.label, marked, ledger);
    }
"""
_LABEL_ONTO_PREFIX = """\
    // Aliased label (L1): kept exactly when the fiber is marked.
    offer(work, fr.label, marked, ledger);
"""


def _phaseb_label_prefix(source: str) -> str:
    """Restore the pre-fix unconditional Phase-B label offers."""
    for fixed, prefix in ((_LABEL_CONTENTS_FIXED, _LABEL_CONTENTS_PREFIX),
                          (_LABEL_ONTO_FIXED, _LABEL_ONTO_PREFIX)):
        if fixed not in source:
            raise AssertionError(
                "Phase-B label fix span changed; update the synthesis replay")
        source = source.replace(fixed, prefix, 1)
    return source


def _compile_label_overlay(source_text: str, workdir: Path) -> Path:
    """Compile one WeakTrace overlay plus the Phase-B label check."""
    srcdir = workdir / "src"
    srcdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "classes"
    outdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "WeakTrace.java"
    src.write_text(source_text, encoding="utf-8")
    proc = subprocess.run(
        [str(JAVAC), "-d", str(outdir),
         "-cp", str(RTS) + os.pathsep + str(BCPROV),
         str(src), str(LABEL_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "label overlay javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


def _run_label_check(classpath: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(JAVA), "-Xmx1g", "-Xverify:all", "-cp", classpath,
         LABEL_CHECK_MAIN],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)


class PixelW180RtsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [p for p in (RTS, RTS_TEST, BCPROV) if not p.exists()]
        if missing or not JAVA.is_file() or not JAVAC.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                "rts-test-build-fast): %s" % missing)
        cls.source = WEAKTRACE.read_text(encoding="utf-8")

    def test_regression_prefixed_shape_fails_predicate(self):
        """Pre-fix replay fails the predicate; fixed source passes it."""
        replay = _pre_fix_synthesis(self.source)
        self.assertFalse(_phase_b_predicate(replay),
                         "predicate must fail on the pre-fix replay")
        self.assertTrue(_phase_b_predicate(self.source),
                        "predicate must pass on the fixed source")

    def test_regression_runtime_red_then_green(self):
        """Pre-fix overlay goes red with 2 deaths; fixed tree is green."""
        with tempfile.TemporaryDirectory(prefix="w180-prefix-") as tmp:
            overlay = _compile_overlay(
                _pre_fix_synthesis(self.source), Path(tmp))
            red = _run_java(str(overlay) + os.pathsep + str(RTS)
                            + os.pathsep + str(RTS_TEST))
        self.assertNotEqual(
            red.returncode, 0,
            "pre-fix overlay must fail:\n" + red.stdout + red.stderr)
        self.assertIn("NOT OK t7970.no-deaths", red.stdout)
        self.assertIn("deaths=2", red.stdout)
        self.assertIn("NOT OK t7970.reg-key-live", red.stdout)
        self.assertIn("NOT OK t7970.stack-key-live", red.stdout)
        green = _run_java(str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(
            green.returncode, 0,
            "fixed tree must pass:\n" + green.stdout + green.stderr)
        self.assertIn("weak-blocked-stack-root-cases ok", green.stdout)

    def test_positive_note_discipline(self):
        """Exactly one Note definition with See references at use sites."""
        defs, refs = lint.scan_notes(
            WEAKTRACE, "jvm/rts/src/ghcjvm/rts/WeakTrace.java", ".java")
        mine_defs = [d for d in defs if d["title"] == NOTE_TITLE]
        mine_refs = [r for r in refs if r["title"] == NOTE_TITLE]
        self.assertEqual(
            len(mine_defs), 1,
            "expected exactly one Note [%s], got %s" % (NOTE_TITLE, mine_defs))
        self.assertGreaterEqual(
            len(mine_refs), 3,
            "expected See references at latch/guard/drive/contents sites, "
            "got %s" % mine_refs)

    def test_positive_check_green(self):
        """WeakBlockedStackRootCheck passes all legs end to end."""
        proc = _run_java(str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("weak-blocked-stack-root-cases ok", proc.stdout)
        for leg in ("ok t7970.park-class",
                    "ok t7970.no-deaths",
                    "ok t7970.reg-key-live",
                    "ok t7970.stack-key-live",
                    "ok t7970.waiter-still-unretained",
                    "ok deadkeys.two-deaths",
                    "ok deadkeys.unrooted-dies",
                    "ok deadkeys.done-held-dies",
                    "ok gate.running-refuses"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_positive_boundary_shape(self):
        """Phase-B keeps DONE exclusion, budget guards, and entry gate."""
        self.assertIn("private static void traceFiberContents(", self.source)
        self.assertIn("snap.fibers().get(i).state != FiberState.DONE",
                      self.source)
        self.assertIn("ledger.beforeRound();", self.source)
        self.assertIn("REFUSED: WeakTrace entry requires a BLOCKED fiber",
                      self.source)
        self.assertIn("checkFiberTraceable(fr);", self.source)

    def test_negative_oracle_unchanged(self):
        """Deadlock oracle and fail-closed legs hold post-fix at runtime."""
        proc = _run_java(str(RTS) + os.pathsep + str(RTS_TEST))
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        # Dead keys still die (no over-retention from the extra roots).
        self.assertIn("ok deadkeys.two-deaths", proc.stdout)
        self.assertIn("ok deadkeys.unrooted-dies", proc.stdout)
        self.assertIn("ok deadkeys.done-held-dies", proc.stdout)
        # Deadlock delivery inputs are untouched by the liveness repair.
        self.assertIn("ok t7970.waiter-still-unretained", proc.stdout)
        # Fail-closed entry gate pins.
        self.assertIn("ok gate.running-refuses", proc.stdout)
        check_src = CHECK.read_text(encoding="utf-8")
        for leg in ("t7970.waiter-still-unretained",
                    "deadkeys.two-deaths",
                    "gate.running-refuses"):
            with self.subTest(leg=leg):
                self.assertIn('"%s"' % leg, check_src)

    def test_positive_phaseb_label_boundary_shape(self):
        """Labels: Phase-A/DONE/retired offers stay; Phase B offers none."""
        contents = self.source.split(
            "private static void traceFiberContents(")[1].split(
                "Shared traceability gate")[0]
        self.assertNotIn("fr.label", contents)
        mark_fiber = self.source.split(
            "private static void markFiber(")[1].split(
                "Phase-B contents trace")[0]
        self.assertIn("traceStrong(fr.label, marked, ledger, ctx);",
                      mark_fiber)
        mark_onto = self.source.split(
            "private static void markFiberOnto(")[1].split(
                "One round of key-conditioned weak activation")[0]
        self.assertIn("if (!ctx.freezeRetention) {", mark_onto)
        self.assertIn("offer(work, fr.label, marked, ledger);", mark_onto)
        # Exactly the markFiber, guarded markFiberOnto, and reached-DONE
        # holder offers remain; the authentic-retired terminal label is
        # preserved untouched.
        self.assertEqual(self.source.count("fr.label"), 3)
        self.assertIn("offer(work, t.terminalLabel, marked, ledger);",
                      self.source)

    def test_regression_phaseb_label_runtime_red_then_green(self):
        """Pre-fix label offers go red; fixed source passes every leg."""
        with tempfile.TemporaryDirectory(prefix="w180-label-") as tmp:
            green_overlay = _compile_label_overlay(
                self.source, Path(tmp) / "green")
            green = _run_label_check(
                str(green_overlay) + os.pathsep + str(RTS)
                + os.pathsep + str(RTS_TEST))
            red_overlay = _compile_label_overlay(
                _phaseb_label_prefix(self.source), Path(tmp) / "red")
            red = _run_label_check(
                str(red_overlay) + os.pathsep + str(RTS)
                + os.pathsep + str(RTS_TEST))
        self.assertEqual(
            green.returncode, 0,
            "fixed label overlay must pass:\n" + green.stdout + green.stderr)
        self.assertIn("weak-phaseb-label-cases ok", green.stdout)
        for leg in ("ok phaseb-label.alone-dies",
                    "ok phaseb-label.alone-census-false",
                    "ok phaseb-label.stack-key-survives",
                    "ok phaseb-label.stack-key-census-false",
                    "ok phaseb-label.rooted-holder-survives",
                    "ok phaseb-label.chain-labels-die",
                    "ok phaseb-label.neighbor-dies",
                    "ok phaseb-label.chain-census-false",
                    "ok phaseb-label.budget-aborts-zero",
                    "ok phaseb-label.budget-weak-live"):
            with self.subTest(leg=leg):
                self.assertIn(leg, green.stdout)
        self.assertNotEqual(
            red.returncode, 0,
            "pre-fix label overlay must fail:\n" + red.stdout + red.stderr)
        self.assertIn("NOT OK phaseb-label.alone-dies", red.stdout)
        self.assertIn("NOT OK phaseb-label.chain-labels-die", red.stdout)
        # Genuine Phase-A holder semantics are untouched by the replay.
        self.assertIn("ok phaseb-label.rooted-holder-survives", red.stdout)
        self.assertIn("ok phaseb-label.stack-key-survives", red.stdout)

    def test_lane_owns_only_its_files(self):
        """This lane's diff stays inside its three owned files."""
        allowed = {
            "jvm/rts/src/ghcjvm/rts/WeakTrace.java",
            "jvm/rts/test/ghcjvm/rts/WeakBlockedStackRootCheck.java",
            "tests/foundation/test_pixel_w180_rts_triad.py",
        }
        owned_dirty = subprocess.run(
            ["git", "status", "--short", "-uno", "--", *sorted(allowed)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(owned_dirty.returncode, 0, owned_dirty.stderr)
        if not owned_dirty.stdout.strip():
            # Already committed on history: verify the introducing commit scope.
            commit = subprocess.run(
                ["git", "log", "-n", "1", "--name-only", "--format=",
                 "-S", "Note [%s]" % NOTE_TITLE, "--",
                 "jvm/rts/src/ghcjvm/rts/WeakTrace.java"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(commit.returncode, 0, commit.stderr)
            lines = [p.strip() for p in commit.stdout.splitlines() if p.strip()]
            self.assertTrue(
                lines, "expected commit introducing Note [%s]" % NOTE_TITLE)
            for path in lines:
                self.assertIn(
                    path, allowed,
                    "lane w180 owns only its three files, found: %s" % path)
            return
        proc = subprocess.run(
            ["git", "status", "--short", "-uno"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            path = line.strip().split()[-1]
            self.assertIn(
                path, allowed,
                "lane w180 owns only its three files, found: %s" % line)


if __name__ == "__main__":
    unittest.main()
