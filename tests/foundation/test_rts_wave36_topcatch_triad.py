# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane slot12 (Wave36 topCatchRsp senior RCA).

Senior RCA handoff on ``job-0028`` (``d5-w94o``): the ``darwin-5`` strict RTS
gate (``403/404``) caught a real regression right after ``09d400180`` /
``e8a540b5c`` landed::

    FAIL STRICT_RTS_GATE_POST_E8A540B5C ghcjvm.rts.Wave36RtsUnwindBigNatFastCheck rc=1:
    AssertionError: FAIL w36:masks-tracked: tc=2147483647

Root cause (retained author of ``09d400180`` ``Fiber.refreshTopCatchAfterPop``):
``09d400180`` added the O(1) ``topCatchRsp`` post-pop repair, so when the
final catch is consumed by a handler install the gate now parks at
``Integer.MAX_VALUE`` (zero catches live -- the exact post-pop invariant).
Before the repair the gate was push-only ("removals never touch it"), so the
stale depth of the dead catch survived and ``w36:masks-tracked`` (``!=
MAX_VALUE``) passed vacuously on garbage. The old assertion pinned the stale
bug, not a live catch. No ``Fiber.java`` semantic change was needed beyond
documenting the exact two-state invariant; the fix corrects and extends the
test pins:

* live: while a catch is live (including an outer catch surviving an inner
  catch's unwind) the gate names the newest live catch (``!= MAX_VALUE``);
* empty: when the final catch is popped and zero catches remain the gate is
  ``Integer.MAX_VALUE``.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: ``Wave36RtsUnwindBigNatFastCheck`` fails on the pre-fix gate
  (``FAIL w36:masks-tracked: tc=2147483647`` reproduced on ``1e16ec1ac``
  before the fix) and passes in BOTH default and ``-Dghcjvm.fastRuntime``
  modes post-fix, with the corrected ``w36:masks-tracked`` pin plus the new
  ``w36:top-drained`` / ``w36:masks-tracked-live`` / ``w36:nest-tracked-outer``
  / ``w36:comp-drained`` pins present in the test source.
* positive (+): valid general behavior passes end to end -- Wave36 in both
  modes, the ``SlotB66TopCatchProbe`` (both invariants over legacy, mask,
  nested, and compiled geometries) in both modes, plus Wave33D (catch-range
  budget + cold lazy link), Wave14, Wave20, and Wave34AJ green.
* negative (-): invalid inputs refuse deterministically -- a handler-less
  raise faults closed (``Abi.FAULT`` with an ``uncaught`` fault, no hang),
  and a stale-high gate (dead update entry above the catch) declines the
  O(1) fast leg (``unwindZeroUpdateFast == 0``) while still delivering to
  the handler; the Wave36 stale/overflow/async legs stay intact in source.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
WAVE36 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave36RtsUnwindBigNatFastCheck.java"

WAVE33D_BUDGET = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave33DCatchRangeUnwindAndCarryBudgetCheck.java"
)
WAVE33D_COLDLINK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave33DColdLazyLinkCheck.java"
WAVE14 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave14SlimThunkCheck.java"
WAVE20 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave20PapCoalesceAndCombinatorWidenCheck.java"
WAVE34AJ = ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AJCsdProxyUnwrapCheck.java"

WAVE36_TALLY = "PASS Wave36RtsUnwindBigNatFastCheck"
WAVE33D_BUDGET_TALLY = "WAVE33D-CATCH-RANGE-UNWIND-CARRY-BUDGET-CHECK: PASS ("
WAVE33D_COLDLINK_TALLY = "Wave33DColdLazyLinkCheck: "
WAVE14_TALLY = "slim-thunk cases passed"
WAVE20_TALLY = "wave20-pap-coalesce-and-combinator-widen "
WAVE34AJ_TALLY = "Wave34AJCsdProxyUnwrapCheck: 84 passed, 0 failed"

# Pins added by this fix; all must be present in the Wave36 test source.
REGRESSION_PINS = (
    "w36:top-drained",
    "w36:masks-tracked-live",
    "w36:nest-tracked-outer",
    "w36:comp-drained",
)

# Pre-existing negative legs that must stay intact in the Wave36 source.
NEGATIVE_LEGS = (
    "w36:stale-declined",
    "w36:ovf-reverted",
    "w36:async-still-queued",
    "w36:async-delivers",
)

# Live same-package probe: exercises both topCatchRsp invariants directly.
# A nested raise repairs the gate to the surviving outer catch (live state),
# every final-catch raise parks it at empty (empty state, legacy/mask/nested/
# compiled geometries), a handler-less raise faults closed, and a stale-high
# gate declines the O(1) leg while still delivering. Exits nonzero on mismatch.
PROBE_SRC = """\
package ghcjvm.rts;

public class SlotB66TopCatchProbe {
  static final class RecordingHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "b66-handler", 0, 0, 0, 0);
    Object got;

    @Override public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override public Info info(int label) { return self; }
  }

  static final class Raiser extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "b66-raiser", 0, 0, 0, 0);
    final Object payload;

    Raiser(Object payload) { this.payload = payload; }

    @Override public int run(int label, Fiber f) { return f.raiseUser(payload); }

    @Override public Info info(int label) { return self; }
  }

  static final class Filler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "b66-filler", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      return f.fault("b66 filler ran on the raise path");
    }

    @Override public Info info(int label) { return self; }
  }

  static final class ThunkBody extends Code {
    final Info self = Info.thunk(this, 0, "b66-thunk");

    @Override public int run(int label, Fiber f) {
      return f.fault("b66 thunk body ran");
    }

    @Override public Info info(int label) { return self; }
  }

  static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  static void expect(boolean ok, String name) {
    System.out.println((ok ? "ok b66:" : "FAIL b66:") + name);
    if (!ok) {
      System.exit(1);
    }
  }

  static void filler(Fiber f, int n) {
    for (int i = 0; i < n; i++) {
      f.pushInfo(new Filler().self);
    }
  }

  public static void main(String[] args) {
    // Live state, pre-unwind: the gate names the pushed catch exactly.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      if (!CatchFrame.push(f, h.self, Abi.UNMASKED)) {
        System.out.println("FAIL b66:live-push: reserve");
        System.exit(1);
      }
      int depth = f.rsp;
      expect(f.topCatchRsp == depth, "live-before");
    }
    // Live-outer state: inner unwind repairs the gate to the outer catch.
    {
      Object payload = new Object();
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler outer = new RecordingHandler();
      RecordingHandler inner = new RecordingHandler();
      if (!CatchFrame.push(f, outer.self, Abi.UNMASKED)) {
        System.out.println("FAIL b66:nested-push-outer: reserve");
        System.exit(1);
      }
      int outerDepth = f.rsp;
      if (!CatchFrame.push(f, inner.self, Abi.UNMASKED)) {
        System.out.println("FAIL b66:nested-push-inner: reserve");
        System.exit(1);
      }
      filler(f, 2);
      f.mask = Abi.UNMASKED;
      f.next = new Raiser(payload).self;
      int st = Dispatcher.run(f);
      expect(st == Abi.DONE && inner.got == payload && outer.got == null,
          "nested-inner-wins");
      expect(f.topCatchRsp == outerDepth, "nested-outer-live");
    }
    // Empty state, legacy + masks: final catch consumed, gate parks empty.
    {
      Object payload = new Object();
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      if (!CatchFrame.push(f, h.self, Abi.UNMASKED)) {
        System.out.println("FAIL b66:masks-push: reserve");
        System.exit(1);
      }
      if (!MaskFrame.push(f, Abi.UNMASKED)
          || !MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)
          || !MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE)) {
        System.out.println("FAIL b66:masks-push-m: reserve");
        System.exit(1);
      }
      filler(f, 3);
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      f.next = new Raiser(payload).self;
      int st = Dispatcher.run(f);
      expect(st == Abi.DONE && h.got == payload, "masks-done");
      expect(f.topCatchRsp == Integer.MAX_VALUE, "final-empty");
    }
    // Empty state, compiled geometry: fused catch consumed, gate empty.
    {
      Object payload = new Object();
      Object closure = new Object();
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      Filler popCatch = new Filler();
      if (!CatchFrame.pushCompiledWithPop(
          f, h.self, closure, Abi.UNMASKED, popCatch.self)) {
        System.out.println("FAIL b66:comp-push: reserve");
        System.exit(1);
      }
      filler(f, 2);
      f.mask = Abi.UNMASKED;
      f.next = new Raiser(payload).self;
      int st = Dispatcher.run(f);
      expect(st == Abi.DONE && h.got == payload, "comp-done");
      expect(f.topCatchRsp == Integer.MAX_VALUE, "comp-empty");
    }
    // Negative: handler-less raise faults closed (no hang, no silent DONE).
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      filler(f, 2);
      f.mask = Abi.UNMASKED;
      f.next = new Raiser(new Object()).self;
      int st = Dispatcher.run(f);
      expect(st == Abi.FAULT, "handlerless-fault");
      expect(f.faultMessage() != null && f.faultMessage().contains("uncaught"),
          "handlerless-uncaught");
    }
    // Negative: a stale-high gate declines the O(1) leg yet still delivers.
    {
      Object payload = new Object();
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      if (!CatchFrame.push(f, h.self, Abi.UNMASKED)) {
        System.out.println("FAIL b66:stale-push: reserve");
        System.exit(1);
      }
      Thunk t = new Thunk(new ThunkBody().self);
      if (!t.tryClaimForTest()) {
        System.out.println("FAIL b66:stale-claim");
        System.exit(1);
      }
      t.installUpdateFrameForTest(f);
      // Balanced pop decays the tracked top to MIN_VALUE once zero updates
      // remain, so re-stage the exact pre-decay stale-high value: with zero
      // live updates left, a stale-high tracked top must still decline the
      // O(1) fast leg (never misfire) while the exact scan + walk delivers.
      int staleHigh = f.topUpdateRsp;
      Object updatee = f.popThunkUpdatee();
      expect(updatee == (Object) t, "stale-pop");
      f.dropTopSpecialIf(ThunkUpdate.frame());
      f.topUpdateRsp = staleHigh;
      filler(f, 1);
      f.mask = Abi.UNMASKED;
      f.next = new Raiser(payload).self;
      int st = Dispatcher.run(f);
      expect(st == Abi.DONE && h.got == payload, "stale-done");
      expect(f.unwindZeroUpdateFast == 0L, "stale-declines");
    }
    System.out.println("slotb66-topcatch-probe ok");
  }
}
"""

PROBE_MARKERS = (
    "ok b66:live-before",
    "ok b66:nested-inner-wins",
    "ok b66:nested-outer-live",
    "ok b66:masks-done",
    "ok b66:final-empty",
    "ok b66:comp-done",
    "ok b66:comp-empty",
    "ok b66:handlerless-fault",
    "ok b66:handlerless-uncaught",
    "ok b66:stale-pop",
    "ok b66:stale-done",
    "ok b66:stale-declines",
    "slotb66-topcatch-probe ok",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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


class SlotB66Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for subject in (FIBER, WAVE36, WAVE33D_BUDGET, WAVE33D_COLDLINK,
                        WAVE14, WAVE20, WAVE34AJ):
            self.assertTrue(subject.is_file(), "missing subject: %s" % subject)

    def test_regression_pins_intact(self) -> None:
        """Corrected + new topCatchRsp pins present in the Wave36 source."""
        src = WAVE36.read_text(encoding="utf-8")
        for pin in REGRESSION_PINS:
            self.assertIn(pin, src, "missing regression pin: " + pin)
        # The stale assertion must be gone: post-pop empty state is `==`.
        stale = re.search(
            r'check\("w36:masks-tracked", f\.topCatchRsp !=', src)
        self.assertIsNone(stale, "stale w36:masks-tracked assertion survived")
        self.assertIn(
            'check("w36:masks-tracked", f.topCatchRsp == Integer.MAX_VALUE,',
            src, "corrected w36:masks-tracked pin missing")

    def test_negative_legs_intact(self) -> None:
        """Stale/overflow/async refusal legs stay intact in Wave36 source."""
        src = WAVE36.read_text(encoding="utf-8")
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, src, "missing negative leg: " + leg)

    def test_invariant_documented(self) -> None:
        """Both topCatchRsp states documented in Fiber.java."""
        src = FIBER.read_text(encoding="utf-8")
        self.assertIn("refreshTopCatchAfterPop", src, "repair hook undocumented")
        self.assertIn("zero catches are live", src, "empty state undocumented")
        self.assertIn("outer catch", src, "live-outer state undocumented")

    def test_touched_source_is_lint_clean(self) -> None:
        subjects = [FIBER, WAVE36]
        added: dict[str, set[int]] = {}
        for subject in subjects:
            diff = subprocess.run(
                ["git", "diff", "-U0", "--", str(subject)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            lines: set[int] = set()
            line = 0
            for row in diff.stdout.splitlines():
                m = re.match(r"@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@", row)
                if m:
                    line = int(m.group(1))
                    count = int(m.group(2)) if m.group(2) else 1
                    lines.update(range(line, line + count))
            added[subject.name] = lines
        findings, _ = lint.lint_roots(subjects)
        own = [f for f in findings
               if Path(f["path"]).name in added
               and int(f["line"]) in added[Path(f["path"]).name]]
        self.assertEqual(own, [], "lint findings on added lines: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "SlotB66TopCatchProbe.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + os.pathsep
         + str(ROOT / "jvm/rts/test") + os.pathsep
         + str(ROOT / "jvm/compiler/src"),
         str(probe), str(WAVE36), str(WAVE33D_BUDGET), str(WAVE33D_COLDLINK),
         str(WAVE14), str(WAVE20), str(WAVE34AJ)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = (),
         extra_args: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props,
           "-cp", str(classes), main, *extra_args]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


FAST = ("-Dghcjvm.fastRuntime=true",)
MODES = ((), FAST)


class JavaSlotB66Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="slotb66-topcatch-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    # -- regression: the fixed shape fails on the old gate ------------------

    def test_regression_wave36_both_modes(self) -> None:
        """Wave36 PASS in default and fastRuntime modes (failed pre-fix)."""
        for props in MODES:
            proc = _run(self.classes,
                        "ghcjvm.rts.Wave36RtsUnwindBigNatFastCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Wave36 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(WAVE36_TALLY, proc.stdout, "missing tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave36 leg failed:\n" + proc.stdout[-4000:])

    def test_regression_probe_both_modes(self) -> None:
        """Top-catch probe green in default and fastRuntime modes."""
        for props in MODES:
            proc = _run(self.classes, "ghcjvm.rts.SlotB66TopCatchProbe",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "probe failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in PROBE_MARKERS:
                self.assertIn(marker, proc.stdout,
                              "missing probe marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "probe leg failed:\n" + proc.stdout[-4000:])

    # -- positive (+): valid general behavior end to end --------------------

    def test_positive_wave33d_budget(self) -> None:
        """Wave33D catch-range budget PASS (unwind pre-pass intact)."""
        proc = _run(self.classes,
                    "ghcjvm.compiler.Wave33DCatchRangeUnwindAndCarryBudgetCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave33D budget failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(WAVE33D_BUDGET_TALLY, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave33D budget leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave33d_coldlink(self) -> None:
        """Wave33D cold lazy link green (no lazy-unwind regression)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave33DColdLazyLinkCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave33D coldlink failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(WAVE33D_COLDLINK_TALLY, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave33D coldlink leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave14(self) -> None:
        """Wave14 slim-thunk green (adjacent unwind-adjacent gate)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave14SlimThunkCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave14 failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(WAVE14_TALLY, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave14 leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave20(self) -> None:
        """Wave20 PAP coalesce green (adjacent unwind-adjacent gate)."""
        proc = _run(self.classes,
                    "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave20 failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(WAVE20_TALLY, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave20 leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave34aj(self) -> None:
        """Wave34AJ 84/84 (adjacent CSD fast-path gate)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave34AJ failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(WAVE34AJ_TALLY, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave34AJ leg failed:\n" + proc.stdout[-4000:])

    # -- negative (-): invalid inputs refuse deterministically -------------

    def test_negative_probe_refusals(self) -> None:
        """Handler-less faults closed; stale-high declines the O(1) leg."""
        proc = _run(self.classes, "ghcjvm.rts.SlotB66TopCatchProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        for marker in ("ok b66:handlerless-fault",
                       "ok b66:handlerless-uncaught",
                       "ok b66:stale-declines"):
            self.assertIn(marker, proc.stdout,
                          "missing (-) marker: " + marker)


if __name__ == "__main__":
    unittest.main()
