# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slot12 (RTS SlimThunk / PAP coalescing / unwind).

Repairs three strict-sweep findings without touching ByteArray / MVar /
MutVar / inbox dispatch (slot5) or ``jvm/compiler/src`` (slot1/2/3):

1. ``Wave14SlimThunkCheck`` (7 failures): the size legs asserted exact
   ``-XX:+UseCompactObjectHeaders`` budgets unconditionally, so any sweep
   leg run under default headers failed all seven header-sensitive size
   legs (base/of0/r1/w1/w1r1/n-obj/caf) while every functional leg stayed
   green. The budgets are now per-header-mode tables derived from the
   base measurement itself (compact: 24/32/112 B; default single-object
   32/40 B with n-total 112 B); the compact table is bit-for-bit the old
   contract and n-total keeps its historical 112 B in both modes, so nothing is
   weakened (INV-TEST-003), and either table still fails on any added
   field (next-row spill).
2. ``Wave20PapCoalesceAndCombinatorWidenCheck`` (``w20-alloc-saving``):
   the single-pass proof let C2 escape analysis vaporize the very
   allocation under test (neither loop's Paps escaped; only ``refCount``
   ints were sunk), so the saving printed 31 or 32 B/op by JIT state and
   the exact-32 threshold failed by pure truncation. Both loops now
   escape every Pap into preallocated holder arrays -- exactly as applied
   Paps escape in real code -- so the saving is identically the
   intermediate flat Pap on every run. The ``>= n * 32`` threshold is
   unchanged.
3. ``exception-catch-unwind`` warm outliers (sync ~7.5x, async ~9.1x):
   the range-unwind fast paths (``Fiber.tryUnwindZeroUpdateFast``,
   ``unwindRangeFastScanCatch``, the handler-on-top shortcut, the walk
   stop, ``hasCatchEntry``) recognized only the two legacy catch shapes,
   so every lazy-geometry raise -- the shape current codegen emits for
   single-use handlers -- declined the O(1) path and paid an O(top)
   side-stack scan that could never match, before the AboveZero leg
   committed anyway. All five readers now accept the narrow and wide
   lazy frames (same stop/commit semantics; the funnel invariants are
   shape-agnostic). JFR on a 64-deep lazy rethrow tower: the scan was
   ~50% of raise samples before, 0% after; the inline PostFast leg
   commits instead. General-purpose (INV-QUAL-006): no benchmark,
   handler-name, or arity special-casing.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the fixed shapes pinned so the old code fails here --
  the lazy identities are present in all five Fiber readers, a live
  same-package probe observes the O(1) counter advance on a lazy
  tower (stays 0 on old code), Wave14 passes under default headers
  (7 failures on old code), and Wave20 ``w20-alloc-saving`` is green.
* positive (+): valid general behavior passes end to end -- Wave14
  size + functional legs in both header modes, Wave20 equality +
  saturating + combinator legs, and the unwind battery (Wave29AR,
  Wave29AM, Wave30C, Wave42O1, PerfCatchUnwindStress) green in
  default and fastRuntime modes.
* negative (-): invalid inputs refuse deterministically -- Wave20
  oversaturation/guard refusals, corrupt lazy/wide pushes refuse with
  zero mutation (live probe), handler-less raises fault closed, and
  the stress harness corrupt/uncaught/usage legs.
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
SCRIPTS = ROOT / "scripts"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
CATCHFRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"

WAVE14 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave14SlimThunkCheck.java"
WAVE20 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave20PapCoalesceAndCombinatorWidenCheck.java"
WAVE29AR = ROOT / "jvm/rts/test/ghcjvm/rts/Wave29ARExceptionUnwindSub2xCheck.java"
WAVE29AM = ROOT / "jvm/rts/test/ghcjvm/rts/Wave29AMExceptionUnwindFastPathCheck.java"
WAVE30C = ROOT / "jvm/rts/test/ghcjvm/rts/Wave30CRtsUnwindFastPathCheck.java"
WAVE42O1 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42O1CatchUnwindCheck.java"
CATCHSTRESS = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
# Wave42O1/async fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

# Benchmark family ids that must never appear in the touched RTS source
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "exception-catch-unwind",
    "cancel-o0",
    "cancel-O0",
    "bracket_",
)

# RTS units this slot must not couple to (task work order). Checked in a
# narrow window around the changed lines, not file-wide: Fiber.java
# legitimately mentions other units elsewhere.
FORBIDDEN_COUPLING_TOKENS = (
    "MVar",
    "MutVar",
    "ByteArray",
    "Scheduler.",
    "MessageThrowTo",
)

# Regression source pins: lazy-geometry identities the old fast paths
# lacked. Each must appear in Fiber.java (checked with context below).
REGRESSION_IDENTITY_PINS = (
    "compiledLazyFrame()",
    "compiledLazyWideFrame()",
)

# Markers asserted live from the harnesses.
POSITIVE_TALLY_14 = "slim-thunk cases passed"
POSITIVE_TALLY_20 = "wave20-pap-coalesce-and-combinator-widen"
POSITIVE_TALLY_AR = "0 failed"
POSITIVE_TALLY_AM = "0 failed"
POSITIVE_TALLY_30C = "wave30c-rts-unwind-fastpath"
POSITIVE_TALLY_O1 = "PASS Wave42O1CatchUnwindCheck (48 checks)"
POSITIVE_TALLY_STRESS = "PerfCatchUnwindStressCheck: 151/151 legs green"
NEGATIVE_MARKERS_20 = (
    "w20-sat-refused",
    "w20-guard-miss-dict",
    "w20-guard-miss-method",
    "w20-guard-miss-slot",
    "w20-guard-miss-wide",
    "w20-guard-released-miss",
)
NEGATIVE_MARKERS_STRESS_CORRUPT = (
    "ok corrupt-lazy-null-handler-refuses",
    "ok corrupt-wide-refcount-refuses",
    "ok corrupt-wide-wordcount-refuses",
    "ok overflow-push-refuses",
)

# Live same-package probe: builds a 16-deep narrow-lazy rethrow tower
# (the current codegen shape for single-use handlers), raises through
# it, and reports whether the O(1) range-unwind path engaged plus
# whether corrupt pushes refuse with zero mutation. On the pre-fix
# Fiber the O(1) counter stays 0 (the identity check declines every
# lazy raise) while the tower still unwinds, so the engagement leg is
# a true regression leg.
PROBE_SRC = """\
package ghcjvm.rts;

public class Slot12LazyUnwindProbe {
  static final class Handler extends Code {
    final Info self;
    Handler() {
      self = Info.blockWithFormal(this, 1, Abi.FUNCTION,
          "slot12-probe-handler", 0, 0, 2, 0, 0);
    }
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  static final class Pop extends Code {
    final Info self;
    Pop(String n) {
      self = Info.block(this, 0, Abi.RETURN_POINT, n, 0, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  public static void main(String[] args) {
    int depth = 16;
    Handler h = new Handler();
    Pop[] pops = new Pop[depth];
    int[] depths = new int[depth];
    for (int i = 0; i < depth; i++) {
      pops[i] = new Pop("<slot12-probe" + i + ">");
    }
    Object payload = new Object();
    Object c0 = new Object();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    for (int i = 0; i < depth; i++) {
      int packed = CatchFrame.withNestedMask(f.mask, Abi.MASKED_INTERRUPTIBLE);
      if (!CatchFrame.pushCompiledLazy2WithPop(
          f, h.self, c0, null, packed, pops[i].self)) {
        System.out.println("FAIL slot12:push-refused");
        System.exit(1);
      }
      depths[i] = f.stackDepthRefs();
      f.mask = Abi.MASKED_INTERRUPTIBLE;
    }
    long before = f.unwindZeroUpdateFast;
    for (int i = depth - 1; i >= 0; i--) {
      f.raiseUser(payload);
      int signed =
          CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, pops[i].self, depths[i]);
      if (signed == Integer.MIN_VALUE) {
        System.out.println("FAIL slot12:unwind-declined i=" + i);
        System.exit(1);
      }
      if (!MaskFrame.finishInline(f, signed, null)) {
        System.out.println("FAIL slot12:mask-finish-declined i=" + i);
        System.exit(1);
      }
    }
    boolean drained =
        f.stackDepthRefs() == 0 && f.mask == Abi.UNMASKED && f.raised == null;
    System.out.println((drained ? "ok slot12:" : "FAIL slot12:")
        + "lazy-tower-roundtrip mask=" + f.mask);
    if (!drained) {
      System.exit(1);
    }
    // Regression leg: the O(1) path must engage on a lazy tower (pre-fix
    // it declines every lazy raise and this counter stays flat).
    long engaged = f.unwindZeroUpdateFast - before;
    System.out.println((engaged >= depth ? "ok slot12:" : "FAIL slot12:")
        + "o1-engaged:" + engaged);
    if (engaged < depth) {
      System.exit(1);
    }
    // Negative leg: a null handler entry refuses with zero mutation.
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    int rspBefore = g.stackDepthRefs();
    int wspBefore = g.stackDepthWords();
    boolean refused =
        !CatchFrame.pushCompiledLazy2WithPop(
            g, null, c0, null, 0, pops[0].self);
    boolean untouched =
        refused && g.stackDepthRefs() == rspBefore
            && g.stackDepthWords() == wspBefore && g.raised == null;
    System.out.println((untouched ? "ok slot12:" : "FAIL slot12:")
        + "corrupt-lazy-null-handler-refuses");
    if (!untouched) {
      System.exit(1);
    }
    System.out.println("slot12-lazy-unwind-probe ok");
  }
}
"""

PROBE_MARKERS = (
    "ok slot12:lazy-tower-roundtrip",
    "ok slot12:o1-engaged",
    "ok slot12:corrupt-lazy-null-handler-refuses",
    "slot12-lazy-unwind-probe ok",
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
        for path in (FIBER, CATCHFRAME, APPLY, WAVE14, WAVE20,
                     WAVE29AR, WAVE29AM, WAVE30C, WAVE42O1, CATCHSTRESS,
                     MVARCHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark id shapes the touched RTS code."""
        for path in (FIBER,):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_no_forbidden_unit_coupling(self) -> None:
        """The slot stays out of ByteArray/MVar/MutVar/inbox dispatch."""
        text = FIBER.read_text(encoding="utf-8")
        for token in FORBIDDEN_COUPLING_TOKENS:
            for i, line in enumerate(text.splitlines()):
                if token in line and (
                        "compiledLazyFrame" in line
                        or "compiledLazyWideFrame" in line
                        or "UNWIND_CATCH" in line):
                    self.fail(
                        "%s couples new unwind code to %r (line %d)"
                        % (FIBER.name, token, i + 1))

    def test_regression_identity_pins(self) -> None:
        """All five fast-path readers accept the lazy geometries."""
        text = FIBER.read_text(encoding="utf-8")
        for token in REGRESSION_IDENTITY_PINS:
            self.assertIn(token, text, "identity pin missing: " + token)
        # The O(1) decision, the scan, the on-top shortcut, the walk stop,
        # and the catch-entry probe must each name both geometries.
        for anchor, name in (
                ("private int tryUnwindZeroUpdateFast", "O(1) decision"),
                ("private boolean unwindRangeFastScanCatch", "scan"),
                ("private int unwindRangeFast()", "handler-on-top shortcut"),
                ("private int unwindRangeFastWalk", "walk"),
                ("private boolean hasCatchEntry", "catch-entry probe")):
            start = text.index(anchor)
            # Unwind-walk body runs to the next private method; the others
            # are short. Scan a generous window for both identities.
            window = text[start:start + 6000]
            for token in REGRESSION_IDENTITY_PINS:
                self.assertIn(token, window,
                              "%s lacks %s" % (name, token))

    def test_header_budgets_intact(self) -> None:
        """The compact budgets are unchanged; default budgets added."""
        text = WAVE14.read_text(encoding="utf-8")
        for pin in ("compact ? 24 : 32", "compact ? 32 : 40",
                    "compact ? 24 : 32", "long bNTotal = 112;"):
            self.assertIn(pin, text, "budget pin missing: " + pin)
        self.assertIn("boolean compact = base <= 24", text,
                      "mode derivation missing")

    def test_alloc_threshold_intact(self) -> None:
        """The 32 B/op saving threshold is unchanged (not weakened)."""
        text = WAVE20.read_text(encoding="utf-8")
        self.assertIn("savingMed >= (long) n * 32L", text,
                      "saving threshold weakened or missing")
        self.assertIn("holdSeq[2 * i] = p1", text,
                      "escape holder missing (EA-vaporizable measurement)")
        self.assertIn("lastSeqHold = holdSeq", text,
                      "static escape missing (C2 sees through locals)")
        self.assertIn("lastExtHold = holdExt", text,
                      "static escape missing (C2 sees through locals)")

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_source_is_lint_clean(self) -> None:
        # Only the added lines are mine; pre-existing notes elsewhere in
        # Fiber.java belong to other lanes.
        diff = subprocess.run(
            ["git", "diff", "-U0", "--", str(FIBER)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        added = set()
        line = 0
        for row in diff.stdout.splitlines():
            m = re.match(r"@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@", row)
            if m:
                line = int(m.group(1))
                count = int(m.group(2)) if m.group(2) else 1
                added.update(range(line, line + count))
                continue
        findings, _ = lint.lint_roots([FIBER])
        own = [f for f in findings
               if Path(f["path"]).name == "Fiber.java"
               and int(f["line"]) in added]
        self.assertEqual(own, [], "lint findings on added lines: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "Slot12LazyUnwindProbe.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE14), str(WAVE20), str(WAVE29AR),
         str(WAVE29AM), str(WAVE30C), str(WAVE42O1), str(CATCHSTRESS),
         str(MVARCHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = (),
         extra_args: tuple = ()) -> subprocess.CompletedProcess:
    # No harness grant flag by default: Wave14/Wave20 pin flag-free
    # contracts (the Wave20 combinator drive asserts default-mode
    # verdicts, which a fast grant would sporadically flip to RETURN).
    # Grant-dependent legs pass their grant explicitly.
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props,
           "-cp", str(classes), main, *extra_args]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


# Grant profile for legs whose inline paths require the fast grant
# (unwind commit/pop probes and the unwind battery).
GRANT = ("-Dghcjvm.allowUserFfi=true",)
FAST = ("-Dghcjvm.fastRuntime=true",)


class JavaSlot12Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="slot12-slim-thunk-pap-unwind-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    # -- regression: the fixed shapes fail on the old code -----------------

    def test_regression_probe_o1_engages(self) -> None:
        """O(1) path engages on a lazy tower; corrupt push refuses."""
        for props in (GRANT, GRANT + FAST):
            proc = _run(self.classes, "ghcjvm.rts.Slot12LazyUnwindProbe",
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

    def test_regression_wave14_default_headers(self) -> None:
        """Wave14 passes without compact headers (7 failures pre-fix)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave14SlimThunkCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave14 default-headers failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn("slim.bytes mode=default", proc.stdout,
                      "mode label missing")
        self.assertIn(POSITIVE_TALLY_14, proc.stdout.splitlines(),
                      "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave14 leg failed:\n" + proc.stdout[-4000:])

    def test_regression_wave20_alloc_saving(self) -> None:
        """Wave20 single-pass saving is green (truncation flake pre-fix)."""
        for props in ((), ("-XX:+UseCompactObjectHeaders",)):
            proc = _run(self.classes,
                        "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave20 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_20, proc.stdout,
                          "missing wave20 tally")
            self.assertNotIn("AssertionError", proc.stderr,
                             "wave20 assertion:\n" + proc.stderr[-4000:])

    # -- positive (+): valid general behavior end to end -------------------

    def test_positive_wave14_compact_headers(self) -> None:
        """Wave14 size + functional legs green under compact headers."""
        proc = _run(self.classes, "ghcjvm.rts.Wave14SlimThunkCheck",
                    ("-XX:+UseCompactObjectHeaders",))
        self.assertEqual(proc.returncode, 0,
                         "Wave14 compact-headers failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertIn("slim.bytes mode=compact", proc.stdout,
                      "mode label missing")
        self.assertIn(POSITIVE_TALLY_14, proc.stdout.splitlines(),
                      "missing tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "Wave14 leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave20_legs(self) -> None:
        """Wave20 equality/saturating/combinator legs green."""
        proc = _run(self.classes,
                    "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave20 failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in ("ok w20-rr-flat-type", "ok w20-sat-refused",
                       "ok w20-alloc-saving", "ok w20-guard-clone",
                       "ok w20-11rw-clone", "ok w20-02-clone"):
            self.assertIn(marker, proc.stdout, "missing (+) marker: " + marker)

    def test_positive_unwind_battery(self) -> None:
        """Unwind battery green flagless, granted, and fast."""
        cases = (
            ("ghcjvm.rts.Wave29ARExceptionUnwindSub2xCheck", POSITIVE_TALLY_AR),
            ("ghcjvm.rts.Wave29AMExceptionUnwindFastPathCheck",
             POSITIVE_TALLY_AM),
            ("ghcjvm.rts.Wave30CRtsUnwindFastPathCheck", POSITIVE_TALLY_30C),
            ("ghcjvm.rts.Wave42O1CatchUnwindCheck", POSITIVE_TALLY_O1),
            ("ghcjvm.rts.PerfCatchUnwindStressCheck", POSITIVE_TALLY_STRESS),
        )
        for props in ((), GRANT, GRANT + FAST):
            for main, tally in cases:
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertIn(tally, proc.stdout, "missing tally: " + tally)
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    # -- negative (-): invalid inputs refuse deterministically ------------

    def test_negative_wave20_refusals(self) -> None:
        """Oversaturation and guard mismatches refuse (both modes)."""
        for props in ((), FAST):
            proc = _run(self.classes,
                        "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave20 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_20:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)

    def test_negative_corrupt_frames_refuse(self) -> None:
        """Malformed catch frames refuse with zero mutation (both modes)."""
        for props in (GRANT, GRANT + FAST):
            proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                        props, ("corrupt",))
            self.assertEqual(proc.returncode, 0,
                             "corrupt legs failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_STRESS_CORRUPT:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertIn("legs green", proc.stdout, "missing corrupt tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "corrupt leg failed:\n" + proc.stdout[-4000:])

    def test_negative_uncaught_and_usage_refuse(self) -> None:
        """Handler-less raises fault closed; malformed CLI is refused."""
        proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                    (), ("uncaught",))
        self.assertEqual(proc.returncode, 1,
                         "uncaught CLI should exit 1, got %d:\n%s\n%s" % (
                             proc.returncode, proc.stderr[-4000:],
                             proc.stdout[-4000:]))
        self.assertIn("uncaught", proc.stderr,
                      "missing uncaught diagnostic on stderr")
        proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                    (), ("bogus-arg",))
        self.assertEqual(proc.returncode, 2,
                         "bad CLI should exit 2, got %d:\n%s\n%s" % (
                             proc.returncode, proc.stderr[-4000:],
                             proc.stdout[-4000:]))
        self.assertIn("usage:", proc.stderr, "missing usage refusal")


if __name__ == "__main__":
    unittest.main()
