# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-fiber-sched-audit.

Deep audit of ``jvm/rts/src/ghcjvm/rts/{Fiber,Scheduler,MaskFrame,
UnderflowFrame}.java`` against INV-STACK-001..005 (explicit stack frames,
underflow bounce), INV-RTS-001..002 (``throwTo`` safe-point delivery,
masking state, interruptibility, stale-wake safety), INV-RTS-004, and the
``See Note [...]`` consistency gate (``scripts/lint_ghc_quality.py --check
jvm/rts``).

Genuine defect repaired (fail-closed, no behavior widening):

* ``UnderflowFrame.unwind`` swallowed a corrupt ``SavedSegment`` link: it
  popped the frame pair and returned ``RAISE`` with no fault, so a torn
  spill / stale reuse kept raising with the segment chain broken
  (committed depths wrong, saved frames unreachable — observed pre-fix as
  a downstream ``ArrayIndexOutOfBoundsException`` escape). ``run`` already
  faulted on the same corruption. Both exits now fault identically
  (``UNDERFLOW without a SavedSegment``), pinning canonical
  ``Note [Underflow link fail-closed]`` with its ``See Note`` cross-link in
  ``Fiber.restoreSegment`` (INV-STACK-002).

Everything else audited clean (no change, pinned by the legs below):

* ``MaskFrame`` push/unwind symmetry (word under Info, ``popR``/``popW``
  order), ``finishInline``/``finishNestedInline`` pending-delivery bounce
  (fuel zero + dispatcher bounce at the exact unmask boundary,
  INV-RTS-002), in-flight result transparency through the opaque frame.
* ``Fiber.park``/``saveAndUnmount`` (WE-1 confinement, handoff slots,
  mount cache clear), carrier recycling (``isQuiescentForCarrierReuse`` +
  ``resetForCarrierReuse`` scrub every cross-fiber field, fresh id +
  canonical holder per checkout), poll-word hint discipline with the
  1024-tick backstop (INV-RTS-004), range-unwind side-stack completeness
  (every ``Code#unwind`` override carries non-normal ``unwindKind``; stale
  entries bail to the frame-by-frame loop).
* ``Scheduler.throwTo`` owner-gating (never sync-deliver then ready on an
  unbound cap), masked-slot LIFO (slot oldest, deque newer first, native
  RaiseAsync.c:523-524), death-drain release, stale-token refusal.

INV-QUAL-007 triad mapping (all legs live in this module plus the check):

* regression: source-shape pins (Note + See Note + identical fault
  strings on both exits) and the exact failing-first reproducer — the
  check compiled against the pre-change ``UnderflowFrame.java`` (parent
  commit resolved via pickaxe, never bare ``HEAD:`` once committed) FAILs
  ``regression unwind corrupt link faults`` (plus the null/wrong-type
  legs), while the current tree passes.
* positive (+): real one- and two-spill sync raises reach the catch
  handler with exact payloads and a restored single segment; mask restore
  survives a spill crossing; all six enqueue orderings of three opaque
  pending requests drain in exact LIFO order and the masked slot drains
  oldest-last; identical ok-sets in default and fastRuntime modes.
* negative (-): null / wrong-type / double-corrupt links fault (no NPE,
  no escape, no hang; end-to-end through the real dispatcher unwind
  loop); the return path still faults; the check refuses CLI args.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm" / "rts" / "src"
RTS_TEST = ROOT / "jvm" / "rts" / "test"
CHECK = RTS_TEST / "ghcjvm" / "rts" / "UnderflowUnwindLinkFailClosedCheck.java"
UNDERFLOW = RTS_SRC / "ghcjvm" / "rts" / "UnderflowFrame.java"
FIBER = RTS_SRC / "ghcjvm" / "rts" / "Fiber.java"
SCHEDULER = RTS_SRC / "ghcjvm" / "rts" / "Scheduler.java"
MASKFRAME = RTS_SRC / "ghcjvm" / "rts" / "MaskFrame.java"

MARKER = "Underflow link fail-closed"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 180

EXPECTED_PASS_LINES = (
    "PASS regression unwind corrupt link faults",
    "PASS positive spill raise reaches handler",
    "PASS positive two links installed",
    "PASS positive two-link raise reaches handler",
    "PASS positive two-link raise restores single segment",
    "PASS positive mask unwind across spill completes",
    "PASS positive mask unwind across spill restores mask",
    "PASS positive masked slot drains oldest-last",
    "PASS negative null link unwind faults",
    "PASS negative wrong-type link unwind faults",
    "PASS negative run corrupt link faults",
    "PASS negative double corrupt stops at first fault",
)

EXPECTED_LIFO_ORDERS = (
    "PASS positive async LIFO order 012",
    "PASS positive async LIFO order 021",
    "PASS positive async LIFO order 102",
    "PASS positive async LIFO order 120",
    "PASS positive async LIFO order 201",
    "PASS positive async LIFO order 210",
)


def _require_toolchain() -> tuple[str, str]:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        raise AssertionError("java/javac not on PATH (pinned Temurin 25 required)")
    return java, javac


def _build_check(tmp: Path, overlay: Path | None = None) -> Path:
    """Strict-javac the audit check against RTS sources (fail, not skip)."""
    _, javac = _require_toolchain()
    classes = tmp / ("overlay-classes" if overlay is not None else "classes")
    classes.mkdir(exist_ok=True)
    source_path = os.pathsep.join(
        ([str(overlay)] if overlay is not None else [])
        + [str(RTS_SRC), str(RTS_TEST)]
    )
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes), "--source-path", source_path, str(CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT,
    )
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, fast: bool, args: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    java, _ = _require_toolchain()
    cmd = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(classes), "ghcjvm.rts.UnderflowUnwindLinkFailClosedCheck"]
    cmd += args or []
    return subprocess.run(cmd, capture_output=True, text=True, timeout=RUN_TIMEOUT)


def _parent_commit() -> str:
    """Pre-change commit for the marker (never bare HEAD: once committed).

    Resolves the parent of the commit that introduced MARKER; falls back to
    HEAD while the fix is still uncommitted.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", MARKER, "--", str(UNDERFLOW.relative_to(ROOT))],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    parent = (proc.stdout or "").strip().split()
    if proc.returncode == 0 and parent and parent[0]:
        return parent[0]
    return "HEAD"


def _parent_underflow_overlay(tmp: Path, parent: str) -> Path:
    """Materialize the pre-change UnderflowFrame.java as a source overlay."""
    overlay = tmp / "overlay" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True)
    show = subprocess.run(
        ["git", "show", f"{parent}:jvm/rts/src/ghcjvm/rts/UnderflowFrame.java"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    assert show.returncode == 0, "cannot materialize pre-change UnderflowFrame"
    assert MARKER not in show.stdout, "parent still carries the marker"
    (overlay / "UnderflowFrame.java").write_text(show.stdout, encoding="utf-8")
    return tmp / "overlay"


class TestRtsFiberSchedAuditSourcePins(unittest.TestCase):
    """Regression source-shape pins: the defect stays fixed by construction."""

    def test_note_and_fail_closed_shape(self) -> None:
        underflow = UNDERFLOW.read_text(encoding="utf-8")
        self.assertIn("Note [Underflow link fail-closed]", underflow)
        # Both exits validate before trusting the link, with one shared text.
        self.assertEqual(underflow.count('f.fault("UNDERFLOW without a SavedSegment")'), 2)
        self.assertIn("if (!(raw instanceof Fiber.SavedSegment prev)) {", underflow)
        fiber = FIBER.read_text(encoding="utf-8")
        self.assertIn("See Note [Underflow link fail-closed]", fiber)

    def test_no_benchmark_symbol_special_casing(self) -> None:
        banned = ("nofib", "criterion", "Benchmark", "benchmark kernel",
                  "special-case", "fast path for test", "Thread.sleep")
        for path in (UNDERFLOW, FIBER, CHECK):
            text = path.read_text(encoding="utf-8")
            for token in banned:
                self.assertNotIn(token, text, msg=f"{path.name} carries {token!r}")

    def test_lane_scope_untouched(self) -> None:
        """This lane owns only Fiber/Scheduler/MaskFrame/UnderflowFrame +
        rts-test + its own triad: forbidden RTS files stay unmodified."""
        forbidden = ("MVar.java", "StmTxn.java", "Stm.java", "Thunk.java",
                     "Loader.java", "CatchFrame.java", "WeakTrace.java",
                     "StableTable.java", "RtsCounters.java",
                     "AtomicallyFrame.java")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts/"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0)
        changed = proc.stdout
        for name in forbidden:
            self.assertNotIn(name, changed, msg=f"lane touched forbidden {name}")
        for path in (UNDERFLOW, FIBER, SCHEDULER, MASKFRAME):
            self.assertTrue(path.is_file())


class TestRtsFiberSchedAuditRegression(unittest.TestCase):
    """Failing-first reproducer: pre-change tree FAILs, current tree passes."""

    def test_pre_change_tree_fails_regression(self) -> None:
        parent = _parent_commit()
        with tempfile.TemporaryDirectory(prefix="fiber-sched-audit-pre-") as td:
            tmp = Path(td)
            overlay = _parent_underflow_overlay(tmp, parent)
            classes = _build_check(tmp, overlay)
            proc = _run(classes, fast=False)
        out = proc.stdout + proc.stderr
        self.assertNotEqual(proc.returncode, 0, msg=out[-4000:])
        self.assertIn("FAIL regression unwind corrupt link faults", out)

    def test_current_tree_passes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fiber-sched-audit-cur-") as td:
            classes = _build_check(Path(td))
            for fast in (False, True):
                proc = _run(classes, fast=fast)
                out = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 0, msg=out[-4000:])
                for line in EXPECTED_PASS_LINES + EXPECTED_LIFO_ORDERS:
                    self.assertIn(line, out,
                                  msg=f"mode fast={fast} missing {line!r}:\n" + out[-2000:])
                self.assertIn("18 checks passed", out)


class TestRtsFiberSchedAuditPositive(unittest.TestCase):
    """Valid boundary / real-corpus behavior across the repaired path."""

    def test_spill_raise_mask_and_lifo_ok_sets(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fiber-sched-audit-pos-") as td:
            classes = _build_check(Path(td))
            for fast in (False, True):
                proc = _run(classes, fast=fast)
                out = proc.stdout + proc.stderr
                self.assertEqual(proc.returncode, 0, msg=out[-4000:])
                # One- and two-segment sync raises deliver exactly once.
                self.assertIn("PASS positive two-link raise reaches handler", out)
                self.assertIn("PASS positive mask unwind across spill restores mask", out)
                # Full schedule permutation: every ordering drains LIFO.
                lifo = [ln for ln in out.splitlines()
                        if ln.startswith("PASS positive async LIFO order")]
                self.assertEqual(len(lifo), 6, msg=out[-2000:])
                self.assertIn("PASS positive masked slot drains oldest-last", out)


class TestRtsFiberSchedAuditNegative(unittest.TestCase):
    """Corrupt / adversarial inputs fail closed deterministically."""

    def test_refusals_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fiber-sched-audit-neg-") as td:
            classes = _build_check(Path(td))
            proc = _run(classes, fast=False)
            out = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 0, msg=out[-4000:])
            for line in (
                "PASS negative null link unwind faults",
                "PASS negative wrong-type link unwind faults",
                "PASS negative run corrupt link faults",
                "PASS negative double corrupt stops at first fault",
            ):
                self.assertIn(line, out)
            # No escape, no hang: no stack trace, no uncaught discharge.
            self.assertNotRegex(out, r"(?i)exception in thread|at ghcjvm\.rts\..*\(.*\.java:\d+\)")

    def test_check_refuses_cli_args(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fiber-sched-audit-args-") as td:
            classes = _build_check(Path(td))
            proc = _run(classes, fast=False, args=["bogus"])
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("takes no arguments", proc.stderr + proc.stdout)


if __name__ == "__main__":
    unittest.main()
