# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slot12 (RTS Wave33D pushInfo budget + Wave34AJ CSD proxy unwrap).

Repairs two strict-sweep findings on ``master`` without touching
``StmTxn``/``TVar``/``MVar``/``Tso`` (slot1), ``ByteArray``/``Ffi``/
``ForeignPtr``/``MutVar`` (slot5), or ``jvm/compiler/src`` (slot2):

1. ``Wave33DCatchRangeUnwindAndCarryBudgetCheck`` (2 failures, both in
   ``Fiber.pushInfo``): the W69 gate-top maintenance and the Wave 29AD
   catch-free skip added a second cold call (``ThunkUpdate.frame()`` plus
   ``noteSpecialPushSlow``), inflating ``pushInfo`` to 99 B with 2 invokes
   past the C2-leaf budget (<= 64 B, exactly 1 invoke). ``pushInfo`` is now
   the hot store sequence plus one unwind-kind check that funnels every
   special frame into the single cold outline ``pushInfoCold`` (gate tops +
   side-stack record, exact legacy semantics): 1 invoke, C2-leaf-sized.
2. ``Wave34AJCsdProxyUnwrapCheck`` (80 passed, 4 failed with default flags):
   the saturated-apply ``$direct`` speculation sat behind ``drainGateOpen``,
   hence behind ``FAST_RUNTIME``, so with default flags every
   proxy-unwrapped saturated apply fell to the register path (``CONTINUE``)
   instead of entering the real entry's compiled direct body (``RETURN``).
   The speculation gate is now split: ``Apply.directGateOpen`` keeps the
   full async/checking/alloc-limit discipline minus the packaging flag, and
   outside the fast configuration only entries the ``Linker`` recorded as a
   lazy-import proxy resolution target (``Info.markSlowDirectEligible``,
   set in ``LazyImportCode.noteResolved`` for both the patch and the
   first-enter funnels) may use the direct handle. Ordinary entries keep
   the legacy slow register path (``CONTINUE`` with ``f.next`` set) with
   identical lanes -- the ``w10-sat-direct`` default-mode legs pin that.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the fixed shapes fail on the old code -- Wave33D's two
  budget legs (99 B / 2 invokes pre-fix) and Wave34AJ's four direct
  legs (``w34aj-premat-upgrade``, ``w34aj-arity1/2/3-exact``) in default
  mode; both checks pass flagless post-fix.
* positive (+): valid general behavior passes end to end -- Wave33D full
  PASS (57 checks) flagless, Wave34AJ 84/84 in default and grant modes,
  Wave10 (ordinary slow-path preservation) and Wave34AH (predecessor)
  green in both modes.
* negative (-): invalid inputs refuse deterministically -- a checking
  fiber, an alloc-limited fiber, and an async-armed fiber each decline
  the slow-mode direct speculation for a marked entry and take the
  register path (``CONTINUE``); an unmarked entry keeps the register
  path even when fully gated-open; unresolved proxies keep proxy
  identity (``w34aj-premat-proxy-identity``).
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
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
INFO = ROOT / "jvm/rts/src/ghcjvm/rts/Info.java"
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"

WAVE33D = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave33DCatchRangeUnwindAndCarryBudgetCheck.java"
WAVE34AJ = ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AJCsdProxyUnwrapCheck.java"
WAVE10 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave10PapApplyCheck.java"
WAVE34AH = ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AHCsdAndFfiCheck.java"

# Benchmark family ids that must never appear in the touched RTS source
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "real/eff/csd",
    "real-eff-csd",
    "bracket_",
)

# Markers asserted live from the harnesses.
POSITIVE_TALLY_33D = "WAVE33D-CATCH-RANGE-UNWIND-CARRY-BUDGET-CHECK: PASS ("
POSITIVE_TALLY_34AJ = "Wave34AJCsdProxyUnwrapCheck: 84 passed, 0 failed"
POSITIVE_TALLY_34AH = "Wave34AHCsdAndFfiCheck: 21 passed, 0 failed"

# Wave34AJ legs that failed pre-fix in default mode (the regression pins).
REGRESSION_MARKERS_34AJ = (
    "ok w34aj-premat-upgrade",
    "ok w34aj-arity1-exact",
    "ok w34aj-arity2-exact",
    "ok w34aj-arity3-exact",
)

# Wave34AJ legs pinning negative behavior (proxy identity pre-materialization,
# register-path oversaturation with identical lanes).
NEGATIVE_MARKERS_34AJ = (
    "ok w34aj-premat-proxy-identity",
    "ok w34aj-premat-still-proxy",
    "ok w34aj-arity1-over",
    "ok w34aj-arity2-over",
    "ok w34aj-arity3-over",
)

# Live same-package probe: exercises the new slow-mode direct gate in both
# directions. A marked entry takes the direct body on a clean default fiber
# (RETURN, identical value) but declines -- register path (CONTINUE) -- on a
# checking fiber, an alloc-limited fiber, and an async-armed fiber; an
# unmarked entry keeps the register path on a clean fiber. All verdicts are
# asserted inside the probe; it exits nonzero on any mismatch.
PROBE_SRC = """\
package ghcjvm.rts;

public class Slot12SlowDirectProbe {
  public static final class Direct extends Code {
    final Info self;
    Direct() {
      self = Info.blockWithFormal(this, 1, Abi.FUNCTION,
          "slot12-slow-direct", 1, 0, 1, 0, 0);
    }

    public int b1$direct(Fiber f, long w) {
      f.w[0] = w + 1000;
      return Abi.RETURN;
    }

    @Override public int run(int label, Fiber f) {
      f.w[0] = f.w[0] + 1000;
      return Abi.RETURN;
    }

    @Override public int runDirectW1(int label, Fiber f, long w) {
      if (label == 1) {
        return b1$direct(f, w);
      }
      return super.runDirectW1(label, f, w);
    }

    @Override public Info info(int label) { return self; }
  }

  static Fiber fiber(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, checking);
  }

  static void expect(boolean ok, String name) {
    System.out.println((ok ? "ok slot12:" : "FAIL slot12:") + name);
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) {
    Direct code = new Direct();
    // Marked entry (as LazyImportCode.noteResolved would record it).
    Info marked = Info.blockWithFormal(code, 1, Abi.FUNCTION,
        "slot12-marked", 1, 0, 1, 0, 0);
    marked.markSlowDirectEligible();
    // Ordinary entry: never recorded, keeps the legacy slow path.
    Info plain = Info.blockWithFormal(code, 1, Abi.FUNCTION,
        "slot12-plain", 1, 0, 1, 0, 0);

    // Positive: marked entry takes the direct body on a clean fiber.
    Pap mp = Pap.ofFunction(marked);
    Fiber f = fiber(false);
    int st = Apply.apply1W(f, mp, 41L);
    expect(st == Abi.RETURN && f.w[0] == 1041L, "marked-takes-direct");

    // Negative: checking fiber declines (register path, lanes installed).
    Fiber c = fiber(true);
    int cst = Apply.apply1W(c, Pap.ofFunction(marked), 41L);
    expect(cst == Abi.CONTINUE && c.next != null && c.w[0] == 41L,
        "checking-declines");

    // Negative: alloc-limited fiber declines.
    Fiber a = fiber(false);
    a.allocLimitEnabled = true;
    int ast = Apply.apply1W(a, Pap.ofFunction(marked), 41L);
    expect(ast == Abi.CONTINUE && a.next != null, "alloclimit-declines");

    // Negative: async-armed fiber declines.
    Fiber d = fiber(false);
    d.skipAsyncPoll = true;
    int dst = Apply.apply1W(d, Pap.ofFunction(marked), 41L);
    expect(dst == Abi.CONTINUE && d.next != null, "async-declines");

    // Negative: unmarked entry keeps the register path on a clean fiber.
    Fiber p = fiber(false);
    int pst = Apply.apply1W(p, Pap.ofFunction(plain), 41L);
    expect(pst == Abi.CONTINUE && p.next == plain && p.w[0] == 41L,
        "unmarked-keeps-register-path");

    System.out.println("slot12-slow-direct-probe ok");
  }
}
"""

PROBE_MARKERS = (
    "ok slot12:marked-takes-direct",
    "ok slot12:checking-declines",
    "ok slot12:alloclimit-declines",
    "ok slot12:async-declines",
    "ok slot12:unmarked-keeps-register-path",
    "slot12-slow-direct-probe ok",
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


class Slot12Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The slot12 subjects are in place."""
        for path in (FIBER, APPLY, INFO, LINKER, WAVE33D, WAVE34AJ,
                     WAVE10, WAVE34AH):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark id shapes the touched RTS code."""
        for path in (FIBER, APPLY, INFO, LINKER):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_budget_pins_intact(self) -> None:
        """The w33d C2-leaf budget assertions are unchanged (INV-TEST-003)."""
        text = WAVE33D.read_text(encoding="utf-8")
        self.assertIn("size <= 64", text, "byte budget weakened or missing")
        self.assertIn("invokes == 1", text, "invoke budget weakened or missing")

    def test_unwrap_assertions_intact(self) -> None:
        """The w34aj unwrap assertions are unchanged (INV-TEST-003)."""
        text = WAVE34AJ.read_text(encoding="utf-8")
        self.assertIn("p.fun == entry && p.fun.code == real", text,
                      "premat upgrade assertion weakened or missing")
        self.assertIn("real.runsDirect > beforeDirect", text,
                      "direct-dispatch assertion weakened or missing")

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_source_is_lint_clean(self) -> None:
        # Only the added lines are mine; pre-existing notes elsewhere in
        # these files belong to other lanes.
        subjects = [FIBER, APPLY, INFO, LINKER]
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
    probe = tmp / "Slot12SlowDirectProbe.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + os.pathsep + str(ROOT / "jvm/compiler/src"),
         str(probe), str(WAVE34AJ), str(WAVE33D), str(WAVE10), str(WAVE34AH)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = (),
         extra_args: tuple = ()) -> subprocess.CompletedProcess:
    # No harness grant flag by default: Wave34AJ pins flag-free contracts
    # (the four direct legs must pass with default flags) and Wave10 pins
    # the default-mode register path for ordinary entries.
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props,
           "-cp", str(classes), main, *extra_args]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


GRANT = ("-Dghcjvm.allowUserFfi=true",)
FAST = ("-Dghcjvm.fastRuntime=true",)


class JavaSlot12Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="slot12-wave33d-wave34aj-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    # -- regression: the fixed shapes fail on the old code -----------------

    def test_regression_wave33d_budget_passes(self) -> None:
        """Wave33D PASS flagless (pushInfo 99 B / 2 invokes pre-fix)."""
        proc = _run(self.classes,
                    "ghcjvm.compiler.Wave33DCatchRangeUnwindAndCarryBudgetCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave33D failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_33D, proc.stdout, "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave33D leg failed:\n" + proc.stdout[-4000:])

    def test_regression_wave34aj_direct_legs_default(self) -> None:
        """Wave34AJ 84/84 flagless (4 direct legs failed pre-fix)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave34AJ failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_34AJ, proc.stdout, "missing tally")
        for marker in REGRESSION_MARKERS_34AJ:
            self.assertIn(marker, proc.stdout,
                          "missing regression marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave34AJ leg failed:\n" + proc.stdout[-4000:])

    def test_regression_probe_gates(self) -> None:
        """Slow-direct probe green: marked takes direct, guards decline."""
        proc = _run(self.classes, "ghcjvm.rts.Slot12SlowDirectProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        for marker in PROBE_MARKERS:
            self.assertIn(marker, proc.stdout,
                          "missing probe marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "probe leg failed:\n" + proc.stdout[-4000:])

    # -- positive (+): valid general behavior end to end -------------------

    def test_positive_wave34aj_grant_modes(self) -> None:
        """Wave34AJ 84/84 with the grant and with fastRuntime armed."""
        for props in (GRANT, GRANT + FAST):
            proc = _run(self.classes, "ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave34AJ failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_34AJ, proc.stdout, "missing tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave34AJ leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave10_slow_path_preserved(self) -> None:
        """Wave10 green: ordinary entries keep the slow register path."""
        for props in ((), GRANT):
            proc = _run(self.classes, "ghcjvm.rts.Wave10PapApplyCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Wave10 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave10 leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave34ah_predecessor(self) -> None:
        """Wave34AH predecessor green in both modes (no CSD regression)."""
        for props in ((), GRANT):
            proc = _run(self.classes, "ghcjvm.rts.Wave34AHCsdAndFfiCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave34AH failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_34AH, proc.stdout, "missing tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave34AH leg failed:\n" + proc.stdout[-4000:])

    # -- negative (-): invalid inputs refuse deterministically ------------

    def test_negative_proxy_identity_and_oversat(self) -> None:
        """Unresolved proxies keep identity; oversat keeps frame protocol."""
        proc = _run(self.classes, "ghcjvm.rts.Wave34AJCsdProxyUnwrapCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave34AJ failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in NEGATIVE_MARKERS_34AJ:
            self.assertIn(marker, proc.stdout,
                          "missing (-) marker: " + marker)


if __name__ == "__main__":
    unittest.main()
