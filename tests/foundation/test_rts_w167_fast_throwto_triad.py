# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the W167 fast-``throwTo`` D-014t divergence (Class M).

P0 RTS semantic divergence surfaced by ``w164-slot-05`` (``da73bd485``):
``ghcjvm.rts.ActiveInboxThrowToCheck`` case ``D-014t`` (self-post then DONE)
recorded a spurious ``'uncaught user'`` fault (``faultMessage != null``,
``exitStatus == EXIT_FAULT``) under ``-Dghcjvm.fastRuntime=true`` or
``-Dghcjvm.allowUserFfi=true`` while the default mode recorded none — with
otherwise identical outcomes (``first=true second=false bodyRuns=1``,
``state=DONE runq=0``).

Root cause: the ``Abi.DONE`` arm of ``Dispatcher.runInner`` drained the owner
inbox under the fast runtime only (retired D-102 intent). The body had
returned DONE, so the fiber was logically terminal, but the drain met a
still-``RUNNING`` fiber and delivered the self-posted ``throwTo``; with no
catch frame installed the unwind ended in ``Fiber.uncaught``. The default
mode never drained there: ``Scheduler.runOneFinishSlow`` publishes DONE
*before* its post-return drain, which meets the DONE guard in
``applyThrowToMessage`` and releases the sender as dead. The fix removes the
in-``Dispatcher`` DONE-arm drain (see Note [D-014t DONE-Terminal Drain] in
``Dispatcher.java``), so both modes share the single post-publish drain and
match 100%.

INV-QUAL-007 triad mapping (legs in this module; Java harness untouched):

* regression: ``D-014t`` green in ``fastRuntime`` / ``allowUserFfi`` modes
  (failing-first: failed there before the fix, passed in default), the
  ``Note [D-014t DONE-Terminal Drain]`` present in ``Dispatcher.java``,
  and the DONE arm structurally free of any inbox drain.
* positive (+): the full ``ActiveInboxThrowToCheck`` suite (29 cases) green
  in default, ``fastRuntime``, and ``allowUserFfi`` modes with byte-identical
  output, and ``W164CatchUnwindFastPathCheck`` (9 cases) green in both modes.
* negative (-): genuinely uncaught trajectories still fail closed in every
  mode — the ``D-014e`` body-exception fault (fiber faulted, exit retained,
  successor unaffected), the nested-entry refusals (``D-014r/n/p/x``), and
  the faulted-sibling legitimate path (``D-014g``).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm/rts/src"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ActiveInboxThrowToCheck.java"
W164_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/W164CatchUnwindFastPathCheck.java"
DISPATCHER = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"

# Modes under test: (label, extra java flags). The divergence was that the
# two fast flags faulted D-014t while default stayed clean.
MODES: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("default", ()),
    ("fastRuntime", ("-Dghcjvm.fastRuntime=true",)),
    ("allowUserFfi", ("-Dghcjvm.allowUserFfi=true",)),
)

TALLY_INBOX = "active-inbox-throwto-cases 29"
TALLY_W164 = "w164-catch-unwind-fastpath-cases 9"

# Exact D-014t leg: self-post then DONE stays terminal.
D014T_LEG = "ok D-014t: self-post then DONE stays terminal"

# Negative (-) markers that must stay green/fault-closed in every mode.
NEGATIVE_MARKERS = (
    # D-014e: a body exception still faults the fiber and retains the exit.
    "ok D-014e: body exception faults the fiber",
    "ok D-014e: successor runs exactly once, exit retained",
    "ok D-014r: body Error propagates to the caller",
    "ok D-014r: scheduler reusable after Error (marker cleared)",
    # Nested-entry refusals stay refused without effects.
    "ok D-014r: nested entry refused, sibling untouched",
    "ok D-014n: direct nested runOne refused, outer intact",
    "ok D-014p: nested step() refused, sibling untouched",
    "ok D-014x: cross-cap entry refused, outer cap never unbound",
    "ok D-014g: nested faulted/next-null entries refused without effects",
    "ok D-014g: faulted sibling settles through the legitimate path",
)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _compile(check: Path, classes: Path) -> None:
    build = subprocess.run(
        [shutil.which("javac"), "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC),
         str(check)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, \
        "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra_args: tuple[str, ...] = ()) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [shutil.which("java"), *extra_args, "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180)


class FastThrowToFiles(unittest.TestCase):
    """Regression source pins: the fix and its Note stay in place."""

    def test_dispatcher_note_present(self) -> None:
        src = DISPATCHER.read_text(encoding="utf-8")
        self.assertIn("Note [D-014t DONE-Terminal Drain]", src,
                      "missing fix Note in Dispatcher.java")

    def test_done_arm_has_no_inbox_drain(self) -> None:
        src = DISPATCHER.read_text(encoding="utf-8")
        m = re.search(r"case Abi\.DONE -> \{(.*?)\n        \}",
                      src, re.DOTALL)
        self.assertIsNotNone(m, "DONE arm not found in Dispatcher.java")
        arm = m.group(1)
        self.assertNotIn("drainAtSafePoint", arm,
                         "DONE arm must not drain the inbox (D-014t divergence)")
        self.assertNotIn("deliveringAsync", arm,
                         "DONE arm must not re-enter RAISE (D-014t divergence)")

    def test_checks_present(self) -> None:
        self.assertTrue(JAVA_CHECK.is_file(), "missing " + str(JAVA_CHECK))
        self.assertTrue(W164_CHECK.is_file(), "missing " + str(W164_CHECK))


class FastThrowToModes(unittest.TestCase):
    """Live legs: identical green outcomes in default and fast modes."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no java/javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w167-fast-throwto-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        _compile(JAVA_CHECK, cls.classes)
        _compile(W164_CHECK, cls.classes)
        cls.out: dict[str, subprocess.CompletedProcess[str]] = {}
        for label, flags in MODES:
            cls.out[label] = _run(
                cls.classes, "ghcjvm.rts.ActiveInboxThrowToCheck", flags)
        cls.w164: dict[str, subprocess.CompletedProcess[str]] = {}
        for label, flags in (MODES[0], MODES[1]):
            cls.w164[label] = _run(
                cls.classes, "ghcjvm.rts.W164CatchUnwindFastPathCheck", flags)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _assert_green(self, proc: subprocess.CompletedProcess[str], mode: str) -> None:
        self.assertEqual(proc.returncode, 0,
                         mode + " exit " + str(proc.returncode)
                         + "\n" + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertNotRegex(proc.stdout, r"(?m)^FAIL ",
                            mode + " has FAIL legs:\n" + proc.stdout[-2000:])
        self.assertIn(TALLY_INBOX, proc.stdout, mode + " tally missing")

    def test_regression_d014t_green_every_mode(self) -> None:
        """Failing-first pin: D-014t faulted under fast flags before the fix."""
        for label, _ in MODES:
            with self.subTest(mode=label):
                self.assertIn(D014T_LEG, self.out[label].stdout,
                              label + " D-014t leg missing:\n"
                              + self.out[label].stdout[-2000:])

    def test_positive_full_suite_green_every_mode(self) -> None:
        for label, _ in MODES:
            with self.subTest(mode=label):
                self._assert_green(self.out[label], label)

    def test_positive_modes_byte_identical(self) -> None:
        """100% mode match: default, fastRuntime, and allowUserFfi agree."""
        base_out, base_err = self.out["default"].stdout, self.out["default"].stderr
        for label in ("fastRuntime", "allowUserFfi"):
            with self.subTest(mode=label):
                self.assertEqual(self.out[label].stdout, base_out,
                                 label + " stdout diverges from default")
                self.assertEqual(self.out[label].stderr, base_err,
                                 label + " stderr diverges from default")

    def test_positive_w164_green_both_modes(self) -> None:
        for label in ("default", "fastRuntime"):
            with self.subTest(mode=label):
                proc = self.w164[label]
                self.assertEqual(proc.returncode, 0,
                                 label + " W164 exit "
                                 + str(proc.returncode))
                self.assertNotRegex(proc.stdout, r"(?m)^FAIL ", label + " W164 FAIL")
                self.assertIn(TALLY_W164, proc.stdout, label + " W164 tally")

    def test_negative_uncaught_paths_still_fault_closed(self) -> None:
        """Genuinely uncaught trajectories still fault (no over-correction)."""
        for label, _ in MODES:
            with self.subTest(mode=label):
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, self.out[label].stdout,
                                  label + " missing: " + marker)


if __name__ == "__main__":
    unittest.main()
