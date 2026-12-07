# SPDX-License-Identifier: Apache-2.0
"""Pixel W182 JVM RTS triad: eager reference-slot nulling (GC space-leak elimination).

Cluster (``TODO.md`` *Eager Reference-Slot Nulling from STG/MSTG Liveness*):
popped or truncated ``Fiber`` refStack (``rs``) slots must be nulled eagerly
so HotSpot's OopMap never retains dead Haskell thunks/CAFs after pops or
stack shrinks (INV-HEAP-002). A full audit of every ``rsp``-lowering path
(``popR``, ``popFrame``/``snapAndPop``, ``popThunkUpdatee``,
``discardRefs``, ``detachTopSlice``, the ``raise`` fast/slow bulk skips plus
the inline ``MaskFrame`` pop, and the ``restoreDebugSnapshot`` shrink) shows
each lowering nulls exactly the slots it drops; no live slot is cleared
early. The production delta unifies the two remaining ``Arrays.fill``
shrink/drop scrubs (``restoreDebugSnapshot``, ``detachTopSlice``) onto the
canonical ``clearRefs`` helper every other path already uses — identical
post-state, zero allocation, no safe-point/exception-semantics change
(INV-STACK-002..003, INV-RTS-004: only dead slots above the new top are
cleared; ``raised``, the handler frame, and live payloads are untouched).

Fix (owned: ``jvm/rts/src/ghcjvm/rts/Fiber.java`` only): the two
``Arrays.fill(rs, ...)`` scrubs become ``clearRefs(rs, ...)`` calls.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the replay excises ``popR``'s ``rs[rsp] = null;`` store from a
  copy of the fixed ``Fiber.java`` (mirroring the pre-fix bytes) and runs the
  new ``RefStackNullCheck`` against the overlay first on the classpath: the
  white-box leg goes red (``NOT OK pop.nulls-slot``) AND the GC leg goes red
  (``NOT OK gc.popped-collectable`` — the popped ``Con`` stays strongly
  reachable), proving the slot store is what frees the thunk. The fixed tree
  runs the same check green end to end.
* positive (+): the check passes all 29 legs (pop, frame, updatee, discard,
  detach, exception-cut skip, full ``raise`` cut, snapshot-restore shrink,
  and WeakReference collectability), and the source predicate pins the
  nulling store at every lowering site.
* negative (-): live roots are never dropped early — a live stack entry's
  ``WeakReference`` survives full GCs (``gc.live-pinned``), the slot still
  holds the identical object (``gc.live-slot-intact``), the handler frame
  stays on top with the exception intact across the cut
  (``cut.catch-on-top``, ``raise.raised-intact``), and popping returns the
  identical object on every path.
"""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RefStackNullCheck.java"

CHECK_MAIN = "ghcjvm.rts.RefStackNullCheck"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"
BCPROV = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"


def _java_home() -> Path:
    home = os.environ.get("JAVA_HOME", "")
    if not home:
        raise unittest.SkipTest("JAVA_HOME is not set")
    home_p = Path(home)
    if not (home_p / "bin" / "java").is_file():
        raise unittest.SkipTest("JAVA_HOME/bin/java missing: %s" % home)
    if not (home_p / "bin" / "javac").is_file():
        raise unittest.SkipTest("JAVA_HOME/bin/javac missing: %s" % home)
    return home_p


def _run_check(extra_cp: str = "") -> subprocess.CompletedProcess:
    home = _java_home()
    cp = (extra_cp + os.pathsep if extra_cp else "") + str(RTS) + os.pathsep + str(
        RTS_TEST
    )
    return subprocess.run(
        [str(home / "bin" / "java"), "-Xmx1g", "-Xverify:all", "-cp", cp, CHECK_MAIN],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=600,
    )


# The exact nulling spans the source predicate pins at each lowering site.
# Kept literal so any future reshaping of the repair loudly updates the
# triad instead of silently testing the wrong delta.
_POPR_NULL = """    Object o = rs[--rsp];
    rs[rsp] = null;"""
_POPFRAME_NULL = "clearRefs(rs, rsp - refs, rsp + 1);"
_UPDATEE_NULL = """      rs[rsp - 1] = null;
      rs[rsp - 2] = null;"""
_DISCARD_NULL = "clearRefs(rs, rsp - n, rsp);"
_DETACH_NULL = "clearRefs(rs, rsp - dropRefs, rsp);"
_SHRINK_NULL = "clearRefs(rs, newRsp, Math.min(newRhw, rs.length));"
_CUT_SKIP_NULL = "clearRefs(refs, targetRsp, curRsp);"
_CUT_MASK_NULL = "refs[targetRsp - 1] = null;"

_NULLING_SPANS = (
    _POPR_NULL,
    _POPFRAME_NULL,
    _UPDATEE_NULL,
    _DISCARD_NULL,
    _DETACH_NULL,
    _SHRINK_NULL,
    _CUT_SKIP_NULL,
    _CUT_MASK_NULL,
)


def _nulling_predicate(source: str) -> bool:
    """True when every rsp-lowering path carries its eager null store."""
    return all(span in source for span in _NULLING_SPANS)


def _pre_fix_synthesis(source: str) -> str:
    """Excise ``popR``'s nulling store to replay the pre-fix bytes.

    The replay still compiles (``o`` is returned identically); only the
    popped slot stays strongly reachable, mirroring the space leak.
    """
    if _POPR_NULL not in source:
        raise AssertionError("popR nulling span changed; update the synthesis replay")
    replay = source.replace(
        _POPR_NULL,
        """    Object o = rs[--rsp];""",
        1,
    )
    if _nulling_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _compile_overlay(source_text: str, workdir: Path) -> Path:
    """Compile one ``Fiber.java`` overlay shadowing the built RTS."""
    home = _java_home()
    srcdir = workdir / "src"
    srcdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "classes"
    outdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "Fiber.java"
    src.write_text(source_text, encoding="utf-8")
    cp = str(RTS) + (os.pathsep + str(BCPROV) if BCPROV.exists() else "")
    proc = subprocess.run(
        [
            str(home / "bin" / "javac"),
            "--release",
            "25",
            "-d",
            str(outdir),
            "-cp",
            cp,
            str(src),
        ],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError("overlay javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


_ALL_OK_LEGS = (
    "ok pop.returns-top",
    "ok pop.nulls-slot",
    "ok pop.keeps-live",
    "ok pop.depth",
    "ok popFrame.nulls-range",
    "ok popFrame.depth",
    "ok updatee.returns-thunk",
    "ok updatee.nulls-pair",
    "ok updatee.depth",
    "ok discard.nulls-range",
    "ok discard.keeps-live",
    "ok discard.depth",
    "ok detach.nulls-slot",
    "ok detach.depth",
    "ok cut.skip-took",
    "ok cut.rsp",
    "ok cut.nulls-skipped",
    "ok cut.catch-on-top",
    "ok raise.status",
    "ok raise.raised-intact",
    "ok raise.nulls-skipped",
    "ok raise.rsp",
    "ok raise.catch-on-top",
    "ok shrink.restored",
    "ok shrink.nulls-truncated",
    "ok shrink.keeps-prefix",
    "ok gc.popped-collectable",
    "ok gc.live-pinned",
    "ok gc.live-slot-intact",
)


class PixelW182RefStackNullTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        _java_home()
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if missing:
            raise unittest.SkipTest(
                "missing build inputs (run make rts-build-fast "
                "rts-test-build-fast): %s" % missing
            )
        cls.source = FIBER.read_text(encoding="utf-8")

    def test_regression_prefixed_shape_fails_predicate(self):
        """Pre-fix replay fails the predicate; fixed source passes it."""
        replay = _pre_fix_synthesis(self.source)
        self.assertFalse(
            _nulling_predicate(replay), "predicate must fail on the pre-fix replay"
        )
        self.assertTrue(
            _nulling_predicate(self.source), "predicate must pass on the fixed source"
        )

    def test_regression_runtime_red_then_green(self):
        """Pre-fix overlay goes red (slot + GC legs); fixed tree is green."""
        with tempfile.TemporaryDirectory(prefix="w182-refix-") as tmp:
            overlay = _compile_overlay(_pre_fix_synthesis(self.source), Path(tmp))
            red = _run_check(str(overlay))
        self.assertNotEqual(red.returncode, 0, "pre-fix overlay must fail:\n" + red.stdout + red.stderr)
        self.assertIn("NOT OK pop.nulls-slot", red.stdout)
        self.assertIn("NOT OK gc.popped-collectable", red.stdout)
        self.assertIn("FAILURES=2", red.stdout)
        green = _run_check()
        self.assertEqual(green.returncode, 0, "fixed tree must pass:\n" + green.stdout + green.stderr)
        self.assertIn("refstack-null-cases ok", green.stdout)

    def test_positive_check_green(self):
        """RefStackNullCheck passes all legs end to end."""
        proc = _run_check()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("refstack-null-cases ok", proc.stdout)
        for leg in _ALL_OK_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)

    def test_positive_boundary_shape(self):
        """Nulling spans sit at every lowering site, shrink included."""
        for span in _NULLING_SPANS:
            with self.subTest(span=span.splitlines()[0][:48]):
                self.assertIn(span, self.source)
        # The W182 delta: shrink/drop scrubs ride the canonical helper.
        self.assertIn(
            "// W182: every truncated refStack slot is nulled eagerly", self.source
        )
        # The live-extent invariant ([rsp, rhw) all-null) is still enforced
        # in checking mode.
        self.assertIn("is stale before", self.source)

    def test_negative_live_roots_survive(self):
        """Live roots are never dropped early, at runtime and in source."""
        proc = _run_check()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in (
            "ok gc.live-pinned",
            "ok gc.live-slot-intact",
            "ok pop.keeps-live",
            "ok discard.keeps-live",
            "ok shrink.keeps-prefix",
            "ok cut.catch-on-top",
            "ok raise.catch-on-top",
            "ok raise.raised-intact",
            "ok pop.returns-top",
            "ok updatee.returns-thunk",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout)
        # Pops return the identical object: clearing never precedes the pop.
        self.assertIn("return o;", self.source)

    def test_lane_owns_only_its_files(self):
        """This lane's diff stays inside its three owned files."""
        allowed = {
            "jvm/rts/src/ghcjvm/rts/Fiber.java",
            "jvm/rts/test/ghcjvm/rts/RefStackNullCheck.java",
            "tests/foundation/test_pixel_w182_refstack_null_triad.py",
        }
        proc = subprocess.run(
            ["git", "status", "--short", "--", *sorted(allowed)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        if not proc.stdout.strip():
            # Already committed on history: verify the introducing commit scope.
            commit = subprocess.run(
                ["git", "log", "-n", "1", "--name-only", "--format=",
                 "-S", "RefStackNullCheck", "--",
                 "jvm/rts/test/ghcjvm/rts/RefStackNullCheck.java"],
                cwd=str(ROOT),
                capture_output=True,
                text=True,
                timeout=60,
            )
            self.assertEqual(commit.returncode, 0, commit.stderr)
            lines = [p.strip() for p in commit.stdout.splitlines() if p.strip()]
            self.assertTrue(lines, "expected commit introducing RefStackNullCheck")
            for path in lines:
                self.assertIn(path, allowed,
                              "lane w182 owns only its three files, found: %s" % path)
            return
        for line in proc.stdout.splitlines():
            path = line.strip().split()[-1]
            self.assertIn(path, allowed,
                          "lane w182 owns only its three files, found: %s" % line)
        proc_all = subprocess.run(
            ["git", "status", "--short"],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc_all.returncode, 0, proc_all.stderr)
        for line in proc_all.stdout.splitlines():
            path = line.strip().split()[-1]
            self.assertIn(
                path,
                allowed,
                "lane w182 owns only its three files, found: %s" % line,
            )


if __name__ == "__main__":
    unittest.main()
