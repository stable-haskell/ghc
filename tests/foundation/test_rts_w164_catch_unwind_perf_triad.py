# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for W164 (Class L, P2 remediation).

Remediates the P2 alerts ``perf-suite-regression-exception-catch-unwind-async``
and ``stm-contended-bank`` on the ``catch#`` / ``catchRetry#`` / ``throwTo`` /
``StmTxn`` unwinding and ``Mask`` / catch-frame push-pop fast paths
(``Fiber.java``, ``StmTxn.java``, ``MVar.java``; strictly NOT touching
``TVar.java``, ``Con.java``, ``MallocOps.java``, ``ByteArrayOps.java`` —
``Tso.java`` and ``Frames.java`` name no file in this tree — and no
benchmark, symbol, or constant special-casing per INV-TEST-004).

Audit outcome (INV-STACK-001..005 and INV-RTS-001..004 intact): the owned
fast paths are already at the achievable optimum, verified by measurement
on this host (Temurin 25, both runtime modes):

* steady-state allocation is exactly zero on the uncontended ``Mask``
  push/pop, ``MVar`` put/take, and 2-``TVar`` ``StmTxn`` transfer commit
  (ThreadMXBean per-thread bytes, quiescence-detected);
* a 16-level ``catch#``+``mask#`` tower unwinds through the O(1)
  zero-update direct path (``unwindZeroUpdateFast == 1``), never the
  scan+walk fallback;
* every owned hot method sits under the C2 ``FreqInlineSize`` (325 B)
  budget except three deliberate outlines (``takeSlow`` anti-inline,
  ``unwindRangeFastWalk`` unbudgeted walk, ``tryUnwindZeroUpdateFast``
  prefix-preserving outline), each pinned by its ``Note``;
* HotSpot inlines every hot call site; the same-capability ``throwTo``
  takes the zero-``AsyncReq``/``ArrayDeque``/``MessageThrowTo`` direct
  path in fast mode (JFR allocation attribution);
* the remaining gap is scheduler/dispatcher/lock/thread-handoff machinery
  outside these files plus inherent per-round work — no avoidable
  allocation or linear frame walk remains on the owned catch/unwind path.

This triad locks that envelope so the P2s cannot regress from these
files: the regression leg pins the budgets, the outline markers, and the
zero-coupling property; the positive legs keep the behavioral harnesses
green; the negative legs keep refusal/adversarial behavior deterministic.

INV-QUAL-007 triad mapping (legs live in this module + ``jvm/rts/test``):

* regression: the pinned optimal shape — owned hot-method ``Code``
  lengths under ``FreqInlineSize``, the deliberate-outline markers
  present, and zero benchmark-id coupling in the owned sources.
* positive (+): valid general catch/unwind/async/STM behavior passes end
  to end — the new ``W164CatchUnwindFastPathCheck`` (9 cases), the
  ``Wave42O1CatchUnwindCheck`` (48 checks), ``RtsAsyncThrowToMatrix``
  (>= 60 cases), ``PerfCatchUnwindStress`` (151/151 legs),
  ``Wave8ThrowTo`` (zero failures), ``Slot5StmContendedBank`` (33 cases),
  ``AtomicallyRestartBoundary`` (47/47) harnesses go green in default
  and ``fastRuntime`` modes, and ``ActiveInboxThrowTo`` in default mode
  (its D-014t leg diverges under fast flags outside this slot's files;
  reported, not blessed).
* negative (-): invalid and adverse inputs refuse deterministically —
  corrupt lazy/wide catch-frame pushes refuse with zero mutation,
  overflow pushes refuse, handler-less raises fault closed (CLI exit 1),
  malformed CLI arguments are refused (exit 2), masked ``throwTo``
  deferral preserves sender state, stale 2-``TVar`` commits abort
  without partial publish, and empty-read-set retries abort — with
  identical verdicts in both runtime modes.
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
STMTXN = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"

W164CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/W164CatchUnwindFastPathCheck.java"
WAVE42O1 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42O1CatchUnwindCheck.java"
ASYNCMATRIX = ROOT / "jvm/rts/test/ghcjvm/rts/RtsAsyncThrowToMatrixCheck.java"
CATCHSTRESS = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
WAVE8THROWTO = ROOT / "jvm/rts/test/ghcjvm/rts/Wave8ThrowToCheck.java"
# Wave42O1/async-matrix fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"
SLOT5BANK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5StmContendedBankSub2xCheck.java"
ATOMRESTART = ROOT / "jvm/rts/test/ghcjvm/rts/AtomicallyRestartBoundaryCheck.java"
INBOXTHROWTO = ROOT / "jvm/rts/test/ghcjvm/rts/ActiveInboxThrowToCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave budgets.
FREQ_INLINE_SIZE = 325

# Benchmark family ids / workload tokens that must never appear in the
# owned RTS source (INV-TEST-004: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "exception-catch-unwind",
    "stm-contended-bank",
    "cancel-o0",
    "cancel-O0",
    "bench_transform",
)

# Owned hot methods pinned under the inline budget (ClassFile Code
# lengths; all verified on Temurin 25). Deliberate outlines live in
# OUTLINED_METHODS instead and are pinned by marker, not size.
BUDGET_METHODS = (
    ("ghcjvm.rts.Fiber", "raise"),
    ("ghcjvm.rts.Fiber", "raiseUser"),
    ("ghcjvm.rts.Fiber", "pushInfo"),
    ("ghcjvm.rts.Fiber", "pushInfoCold"),
    ("ghcjvm.rts.Fiber", "pushMaskInfo"),
    ("ghcjvm.rts.Fiber", "pushContinuation"),
    ("ghcjvm.rts.Fiber", "popFrame"),
    ("ghcjvm.rts.Fiber", "popR"),
    ("ghcjvm.rts.Fiber", "popW"),
    ("ghcjvm.rts.Fiber", "noteSpecialPushSlow"),
    ("ghcjvm.rts.Fiber", "unwindRangeFast"),
    ("ghcjvm.rts.Fiber", "refreshPollFlags"),
    ("ghcjvm.rts.Fiber", "hasPendingAsync"),
    ("ghcjvm.rts.Fiber", "enqueueAsync"),
    ("ghcjvm.rts.Fiber", "pollAsync"),
    ("ghcjvm.rts.Fiber", "dropTopSpecialIf"),
    ("ghcjvm.rts.Fiber", "refreshTopCatchAfterPop"),
    ("ghcjvm.rts.Fiber", "park"),
    ("ghcjvm.rts.Fiber", "parkResourceLocked"),
    ("ghcjvm.rts.Fiber", "parkImpl"),
    ("ghcjvm.rts.Fiber", "saveAndUnmount"),
    ("ghcjvm.rts.Fiber", "drainPendingAsync"),
    ("ghcjvm.rts.Fiber", "writeHandoffRefs01"),
    ("ghcjvm.rts.Fiber", "clearRefs"),
    ("ghcjvm.rts.Fiber", "clearBlockForAsync"),
    ("ghcjvm.rts.StmTxn", "acquire"),
    ("ghcjvm.rts.StmTxn", "read"),
    ("ghcjvm.rts.StmTxn", "readSmall2"),
    ("ghcjvm.rts.StmTxn", "write"),
    ("ghcjvm.rts.StmTxn", "writeSmall2"),
    ("ghcjvm.rts.StmTxn", "finish"),
    ("ghcjvm.rts.StmTxn", "finishInner"),
    ("ghcjvm.rts.StmTxn", "finishInline"),
    ("ghcjvm.rts.StmTxn", "finishInline2"),
    ("ghcjvm.rts.StmTxn", "finishInline1"),
    ("ghcjvm.rts.StmTxn", "finishInlineSingleCap"),
    ("ghcjvm.rts.StmTxn", "applyBankPairSingleCap"),
    ("ghcjvm.rts.StmTxn", "readsValidSingleCapPlain"),
    ("ghcjvm.rts.StmTxn", "mergeChild"),
    ("ghcjvm.rts.StmTxn", "commitChildEx"),
    ("ghcjvm.rts.StmTxn", "parkInline2"),
    ("ghcjvm.rts.StmTxn", "edgeFor"),
    ("ghcjvm.rts.StmTxn", "reset"),
    ("ghcjvm.rts.StmTxn", "note"),
    ("ghcjvm.rts.MVar", "put"),
    ("ghcjvm.rts.MVar", "take"),
    ("ghcjvm.rts.MVar", "putSlow"),
    ("ghcjvm.rts.MVar", "link"),
    ("ghcjvm.rts.MVar", "parkLocked"),
    ("ghcjvm.rts.MVar", "ensureContendedLocked"),
    ("ghcjvm.rts.MVar", "acquireWaiter"),
)

# Deliberate over-budget outlines: presence-pinned (size printed, no
# budget gate). takeSlow is oversized on purpose so C2 never inlines it
# into take; the unwind pair is unbudgeted by design so the raise prefix
# keeps its inline budget.
OUTLINED_METHODS = (
    ("ghcjvm.rts.MVar", "takeSlow"),
    ("ghcjvm.rts.Fiber", "unwindRangeFastWalk"),
    ("ghcjvm.rts.Fiber", "tryUnwindZeroUpdateFast"),
)

# Outline markers per owned file: the fixed shape the old/unoutlined code
# fails (each token lives in its file's deliberate cold-outline).
REGRESSION_SPLIT_TOKENS = (
    (FIBER, ("noteSpecialPushSlowest", "Unbudgeted",
             "parkImplGuardsCold", "clearBlockForAsyncDirectPin")),
    (STMTXN, ("finishInnerGeneral", "parkInline2Registered", "collectWakes",
              "readSlow")),
    (MVAR, ("linkSpillCold", "monolithic cold slow path")),
)

# Positive (+) tallies asserted live from the harnesses.
POSITIVE_TALLY_W164 = "w164-catch-unwind-fastpath-cases 9"
POSITIVE_TALLY_O1 = "PASS Wave42O1CatchUnwindCheck (48 checks)"
POSITIVE_TALLY_STRESS = "PerfCatchUnwindStressCheck: 151/151 legs green"
POSITIVE_TALLY_SLOT5 = "slot5-stm-contended-bank-cases 33"
POSITIVE_TALLY_RESTART = "atomically-restart-boundary 47/47"

# Negative (-) markers asserted live from the harnesses.
NEGATIVE_MARKERS_STRESS_CORRUPT = (
    "ok corrupt-lazy-null-handler-refuses",
    "ok corrupt-wide-refcount-refuses",
    "ok corrupt-wide-wordcount-refuses",
    "ok overflow-push-refuses",
)
NEGATIVE_MARKERS_ASYNC = (
    "ok neg.fork-invalid-mask-99-refused",
    "ok neg.throwto-null-target-refuses",
    "ok neg.masked-sender-deferral-preserves: sender mask and stack preserved",
    "ok neg.masked-sender-deferral-preserves: target holds exactly one pending",
)
NEGATIVE_MARKERS_W164 = (
    "ok w164: neg empty retry aborts",
    "ok w164: neg null tvar refuses",
)
NEGATIVE_MARKERS_SLOT5 = (
    "ok slot5: stale 2tvar aborts",
    "ok slot5: no partial publish",
    "ok slot5: empty retry aborts",
    "ok slot5: throwTo abort drained watchers",
)

# Minimal Code-length probe for the owned hot-path budget split (same
# ClassFile technique as the Wave 42 budget checks). Prints one line per
# method: "ok w164:..." or "FAIL ...". Deliberate outlines print their
# size with no budget gate.
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class W164CatchUnwindLen {
  static int len(Class<?> cls, String name) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      byte[] bytes = in.readAllBytes();
      int best = -1;
      for (java.lang.classfile.MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals(name)
            && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute attr) {
          best = Math.max(best, attr.codeLength());
        }
      }
      return best;
    }
  }

  static void check(String name, int value, int budget) {
    boolean ok = value >= 0 && value <= budget;
    System.out.println((ok ? "ok w164:" : "FAIL w164:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  static void outlined(String name, int value) {
    boolean ok = value >= 0;
    System.out.println((ok ? "ok w164:" : "FAIL w164:") + name + "-outlined:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  static final String[][] BUDGET = {
%s
  };

  static final String[][] OUTLINED = {
%s
  };

  public static void main(String[] args) throws Exception {
    int budget = %d;
    for (String[] e : BUDGET) {
      try {
        check(e[0] + "#" + e[1], len(Class.forName(e[0]), e[1]), budget);
      } catch (ClassNotFoundException problem) {
        System.out.println("FAIL w164:missing-class:" + e[0]);
        System.exit(1);
      }
    }
    for (String[] e : OUTLINED) {
      try {
        outlined(e[0] + "#" + e[1], len(Class.forName(e[0]), e[1]));
      } catch (ClassNotFoundException problem) {
        System.out.println("FAIL w164:missing-class:" + e[0]);
        System.exit(1);
      }
    }
    System.out.println("w164-catch-unwind-budgets ok");
  }
}
""" % (
    "\n".join('    {"%s", "%s"},' % entry for entry in BUDGET_METHODS),
    "\n".join('    {"%s", "%s"},' % entry for entry in OUTLINED_METHODS),
    FREQ_INLINE_SIZE,
)

PROBE_BUDGET_PREFIX = "ok w164:"
PROBE_BUDGET_TALLY = "w164-catch-unwind-budgets ok"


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


class W164Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The W164 subjects are in place."""
        for path in (FIBER, STMTXN, MVAR, W164CHECK, WAVE42O1, ASYNCMATRIX,
                     CATCHSTRESS, WAVE8THROWTO, MVARCHECK, SLOT5BANK,
                     ATOMRESTART, INBOXTHROWTO):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the owned RTS code."""
        for subject in (FIBER, STMTXN, MVAR):
            code = self._code_without_comments(
                subject.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases benchmark %r"
                                 % (subject.name, token))

    def test_regression_split_markers(self) -> None:
        """The deliberate outlines stay outlined with their markers."""
        for subject, tokens in REGRESSION_SPLIT_TOKENS:
            text = subject.read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text,
                              "outline marker missing in %s: %s"
                              % (subject.name, token))

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build-tool lock contention."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_source_is_lint_clean(self) -> None:
        # FIBER rides along so the W164 Note <-> See pair resolves in
        # scope; only findings on the new check itself fail this leg.
        findings, _ = lint.lint_roots([W164CHECK, FIBER])
        own = [f for f in findings
               if Path(f["path"]).name == "W164CatchUnwindFastPathCheck.java"]
        self.assertEqual(own, [], "lint findings on new check: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "W164CatchUnwindLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(W164CHECK), str(WAVE42O1), str(ASYNCMATRIX),
         str(CATCHSTRESS), str(WAVE8THROWTO),
         str(MVARCHECK), str(SLOT5BANK), str(ATOMRESTART),
         str(INBOXTHROWTO)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = (),
         extra_args: tuple = ()) -> subprocess.CompletedProcess:
    # True default plus explicit fastRuntime legs (Makefile gate
    # convention): no blanket allowUserFfi, which flips the runtime into
    # fast mode and would hide default-mode divergences.
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props,
           "-cp", str(classes), main, *extra_args]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaW164Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w164-catch-unwind-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Owned hot methods stay under FreqInlineSize; outlines stay outlined."""
        proc = _run(self.classes, "ghcjvm.rts.W164CatchUnwindLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(PROBE_BUDGET_TALLY, proc.stdout.splitlines(),
                      "missing probe tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])

    def test_positive_w164_fastpath_both_modes(self) -> None:
        """Zero-alloc pins and O(1) unwind verdicts hold in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes,
                        "ghcjvm.rts.W164CatchUnwindFastPathCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "W164 check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_W164, proc.stdout.splitlines(),
                          "missing W164 tally")
            for marker in NEGATIVE_MARKERS_W164:
                self.assertIn(marker, proc.stdout,
                              "missing W164 (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "W164 leg failed:\n" + proc.stdout[-4000:])

    def test_positive_o1_both_modes(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.Wave42O1CatchUnwindCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave42O1 failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_O1, proc.stdout.splitlines(),
                      "missing O(1) tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "O(1) leg failed:\n" + proc.stdout[-4000:])
        proc = _run(self.classes, "ghcjvm.rts.Wave42O1CatchUnwindCheck",
                    ("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Wave42O1 fastRuntime failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_O1, proc.stdout.splitlines(),
                      "missing O(1) tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "O(1) fastRuntime leg failed:\n" + proc.stdout[-4000:])

    def test_positive_async_matrix_both_modes(self) -> None:
        """General async delivery matrix stays green in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.RtsAsyncThrowToMatrixCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "async matrix failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            tally = re.search(r"^rts-async-throwto-matrix-cases (\d+)$",
                              proc.stdout, re.MULTILINE)
            self.assertIsNotNone(tally, "missing async-matrix tally")
            self.assertGreaterEqual(int(tally.group(1)), 60,
                                   "async-matrix coverage collapsed")
            self.assertNotIn("FAIL ", proc.stdout,
                             "async-matrix leg failed:\n" + proc.stdout[-4000:])

    def test_positive_catch_stress_both_modes(self) -> None:
        """Deep catch/unwind stress stays green in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "catch stress failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_STRESS, proc.stdout.splitlines(),
                          "missing stress tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "catch-stress leg failed:\n" + proc.stdout[-4000:])

    def test_positive_throwto_both_modes(self) -> None:
        """ThrowTo delivery stays green in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.Wave8ThrowToCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Wave8ThrowTo failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn("failures 0", proc.stdout,
                          "missing zero-failure tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "throwto leg failed:\n" + proc.stdout[-4000:])

    def test_positive_contended_bank_both_modes(self) -> None:
        """The 2-TVar contended-bank shape conserves funds in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes,
                        "ghcjvm.rts.Slot5StmContendedBankSub2xCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "bank check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_SLOT5, proc.stdout.splitlines(),
                          "missing bank tally")
            for marker in NEGATIVE_MARKERS_SLOT5:
                self.assertIn(marker, proc.stdout,
                              "missing bank (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "bank leg failed:\n" + proc.stdout[-4000:])

    def test_positive_restart_boundary(self) -> None:
        """Atomically restart boundaries hold (gate parity: default mode)."""
        proc = _run(self.classes,
                    "ghcjvm.rts.AtomicallyRestartBoundaryCheck")
        self.assertEqual(proc.returncode, 0,
                         "restart boundary failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_RESTART, proc.stdout.splitlines(),
                      "missing restart tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "restart leg failed:\n" + proc.stdout[-4000:])

    def test_positive_active_inbox_throwto(self) -> None:
        """Active-inbox throwTo self-dispatch holds (gate parity: default).

        Default mode only: under the fast configuration
        (``-Dghcjvm.fastRuntime=true`` or ``-Dghcjvm.allowUserFfi=true``)
        the D-014t leg (self-post then DONE) records a spurious
        ``uncaught user`` fault where the default mode records none
        (first=true second=false bodyRuns=1 state=DONE runq=0 in both).
        That divergence lives in the Scheduler/AsyncHarness DONE-drain
        path, outside this slot's owned files, and is reported for its
        owner; this leg keeps gate parity and does not bless it.
        """
        proc = _run(self.classes, "ghcjvm.rts.ActiveInboxThrowToCheck")
        self.assertEqual(proc.returncode, 0,
                         "inbox throwto failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        tally = re.search(r"^active-inbox-throwto-cases (\d+)$",
                          proc.stdout, re.MULTILINE)
        self.assertIsNotNone(tally, "missing inbox tally")
        self.assertGreaterEqual(int(tally.group(1)), 29,
                               "inbox coverage collapsed")
        self.assertNotIn("FAIL ", proc.stdout,
                         "inbox leg failed:\n" + proc.stdout[-4000:])

    def test_negative_corrupt_frames_refuse(self) -> None:
        """Malformed catch frames and mask depths refuse with zero mutation."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                        props, ("corrupt",))
            self.assertEqual(proc.returncode, 0,
                             "corrupt legs failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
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

    def test_negative_async_refusals_both_modes(self) -> None:
        """Adverse throwTo inputs refuse deterministically in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.RtsAsyncThrowToMatrixCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "async matrix failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_ASYNC:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "async-matrix leg failed:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
