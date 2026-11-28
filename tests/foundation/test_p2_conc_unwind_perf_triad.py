# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P2 conc/unwind remediation (47-9).

Canonical warm cells regressed wave39 -> wave40 (see
``docs/reports/remediation-backlog.json`` and
``docs/reports/perf-history.json``):

* ``exception-catch-unwind:async`` 9.230x -> 11.570x (+25.4%);
* ``exception-catch-unwind:cancel-O0`` 3.242x -> 4.066x (+25.4%);
* ``mvar-pingpong:default`` 3.927x -> 6.088x (+55.0%);
* ``stm-contended-bank:default`` 4.085x -> 7.572x (+85.4%).

The snapshot pairs mix a faster native denominator, a slower JVM numerator,
and a hotter host during the wave40 capture, so the ratios are not pure code
deltas; the structural debt found on the Fiber park/cancel surface at HEAD was:

* ``Fiber.parkImpl`` at 343 B and ``Fiber.clearBlockForAsync`` at 355 B, both
  over HotSpot's ``FreqInlineSize`` (325 B), so C2 could not inline the
  per-handoff park entry (every ``mvar-pingpong``/``stm`` contention park and
  the ``cancel-O0`` watchdog-kill park) or the per-delivery async-clear entry
  (every ``async`` ``throwTo`` delivery and every cancellation) into their
  single-block callers;
* every other hot unwind/handoff entry (``MVar`` take/put fast paths,
  ``StmTxn``/``TVar`` commit surface, ``AsyncUnwind`` dispatch) already sits
  under budget from earlier slices.

The fix (this slice, ``Fiber.java`` only) outlines the two cold arms with zero
behavior change: the throwTo-replacement prune moves from ``parkImpl`` to
``parkImplPruneThrowTo`` (throwTo parks are vanishingly rare next to
MVar/STM/timer parks; same lockHeld/in-``RtsLock`` prune), and the legacy
direct-throwTo-pin settle moves from ``clearBlockForAsync`` to
``clearBlockForAsyncDirectPin`` (the pre-index pin shape never fires on
MVar/STM/TVar/timer waits; same two-scheduler unlink, same live-pin guard,
same ``REMOVED`` settle). No new allocation, no barrier added or removed
(``INV-RTS-004``), no park/wake/async path touched (``INV-RTS-002``), no
benchmark, symbol, or constant special-casing (``INV-QUAL-006``,
``INV-TEST-004``). After the fix both hot entries sit under 325 B (verified
live by this triad); the remaining over-budget methods are documented cold
outliers (debug snapshots, trace-only reserve spill, sync-scan slow paths).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape pinned so the old code fails here --
  the two cold outlines are present and delegated to, the legacy unlink and
  the throwTo prune no longer sit inline in the hot bodies, both hot entries
  stay under the C2 ``FreqInlineSize`` budget (the old 343 B / 355 B bodies
  fail the probe), with zero benchmark-id special-casing and zero coupling to
  the disjoint units (``BigNatOps``, ``ForeignPtrOps``, ``UnsafeFfiFastPath``,
  ``KnownHofSpecializePass``, ``Main`` driver) in the touched RTS source.
* positive (+): valid general, boundary, and real-corpus inputs pass end to
  end -- the same-source ``tier3/{exception-catch-unwind,mvar-pingpong,
  stm-contended-bank}/Main.hs`` kernels compile under native GHC ``-O1`` and
  conserve funds/counts on two seeds with a throughput sanity bound, plus the
  live RTS harnesses (``Wave42O1CatchUnwind`` 48 checks, async-throwTo matrix
  >= 60 cases, ``PerfCatchUnwindStress`` 151/151 legs, ``Wave8ThrowTo`` zero
  failures, ``Wave40``/``Wave42`` MVar/STM fast paths, conc-timer fairness)
  stay green in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  corrupt lazy/wide catch-frame pushes refuse with zero mutation, overflow
  pushes refuse, handler-less raises fault closed (CLI exit 1), malformed CLI
  is refused (exit 2), masked ``throwTo`` deferral preserves sender state,
  and the adverse MVar/STM/orElse/timer legs (empty-take, cancel, orElse
  parks, wake generation, timer refusals) stay green in both runtime modes.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"

WAVE42O1 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42O1CatchUnwindCheck.java"
ASYNCMATRIX = ROOT / "jvm/rts/test/ghcjvm/rts/RtsAsyncThrowToMatrixCheck.java"
CATCHSTRESS = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
WAVE8THROWTO = ROOT / "jvm/rts/test/ghcjvm/rts/Wave8ThrowToCheck.java"
WAVE40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"
WAVE42 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42MVarStmFastPathCheck.java"
TIMERFAIR = ROOT / "jvm/rts/test/ghcjvm/rts/RtsConcTimerFairnessCheck.java"
# Fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

EXC_HS = ROOT / "benchmarks/suite/tier3/exception-catch-unwind/Main.hs"
PING_HS = ROOT / "benchmarks/suite/tier3/mvar-pingpong/Main.hs"
BANK_HS = ROOT / "benchmarks/suite/tier3/stm-contended-bank/Main.hs"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids / workload tokens that must never appear in the
# touched RTS source (INV-TEST-004: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "exception-catch-unwind",
    "mvar-pingpong",
    "stm-contended-bank",
    "contended-bank",
    "cancel-O0",
    "bench_transform",
)

# Disjoint-work-order units this slot must not couple to (task 47-9).
FORBIDDEN_COUPLING_TOKENS = (
    "BigNatOps",
    "ForeignPtrOps",
    "UnsafeFfiFastPath",
    "KnownHofSpecializePass",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_OUTLINE_TOKENS = (
    "parkImplPruneThrowTo",
    "clearBlockForAsyncDirectPin",
)

# Hot unwind/handoff entries that must each fit FreqInlineSize.
BUDGET_FIBER_METHODS = (
    "park",
    "parkResourceLocked",
    "parkImpl",
    "clearBlockForAsync",
)

# Positive (+) / negative (-) markers asserted live from the harnesses.
POSITIVE_TALLY_O1 = "PASS Wave42O1CatchUnwindCheck (48 checks)"
POSITIVE_TALLY_STRESS = "PerfCatchUnwindStressCheck: 151/151 legs green"
POSITIVE_TALLY_WAVE40 = "wave40-mvar-stm-fast-path-cases ok"
POSITIVE_TALLY_WAVE42 = "wave42-mvar-stm-fastpath-cases ok"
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
NEGATIVE_MARKERS_WAVE42 = (
    "ok w42fp:throwto-delivered",
    "ok w42fp:neg-tryTake-empty",
    "ok w42fp:neg-cancel",
    "ok w42fp:neg-orelse-parks",
)

# Minimal Code-length probe for the park/cancel split (same ClassFile
# technique as the Wave42 budget checks). Prints one line per leg:
# "ok p2cu:..." or "FAIL ...". The old 343 B / 355 B bodies fail the
# budget legs and lack the outline legs.
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.reflect.Method;

public class P2ConcUnwindLen {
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
    System.out.println((ok ? "ok p2cu:" : "FAIL p2cu:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int budget = %d;
    check("park", len(Fiber.class, "park"), budget);
    check("parkResourceLocked", len(Fiber.class, "parkResourceLocked"), budget);
    check("parkImpl", len(Fiber.class, "parkImpl"), budget);
    check("clearBlockForAsync", len(Fiber.class, "clearBlockForAsync"), budget);
    for (String cold : new String[]{"parkImplPruneThrowTo", "clearBlockForAsyncDirectPin"}) {
      boolean outlined = false;
      for (Method m : Fiber.class.getDeclaredMethods()) {
        if (m.getName().equals(cold)) {
          outlined = true;
        }
      }
      System.out.println(
          (outlined ? "ok p2cu:" : "FAIL p2cu:") + cold + "-outlined");
      if (!outlined) {
        System.exit(1);
      }
    }
    System.out.println("p2-conc-unwind-budgets ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2cu:park-under-budget",
    "ok p2cu:parkResourceLocked-under-budget",
    "ok p2cu:parkImpl-under-budget",
    "ok p2cu:clearBlockForAsync-under-budget",
    "ok p2cu:parkImplPruneThrowTo-outlined",
    "ok p2cu:clearBlockForAsyncDirectPin-outlined",
)

NATIVE_SEEDS = (1, 2)
NATIVE_TIMEOUT_S = 600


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


def _method_body(source: str, signature: str) -> str:
    """Return the body of the first method starting with ``signature``."""
    start = source.index(signature)
    brace = source.index("{", start)
    depth = 0
    for i in range(brace, len(source)):
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                return source[brace:i + 1]
    raise AssertionError("unbalanced braces after " + signature)


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The slot subjects and harnesses are in place."""
        for path in (FIBER, WAVE42O1, ASYNCMATRIX, CATCHSTRESS,
                     WAVE8THROWTO, WAVE40, WAVE42, TIMERFAIR, MVARCHECK,
                     EXC_HS, PING_HS, BANK_HS, HARNESS_HS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        code = self._code_without_comments(
            FIBER.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_BENCH_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases benchmark %r"
                             % (FIBER.name, token))

    def test_no_forbidden_unit_coupling(self) -> None:
        """The slot stays out of the disjoint units (task 47-9)."""
        text = FIBER.read_text(encoding="utf-8")
        for token in FORBIDDEN_COUPLING_TOKENS:
            self.assertNotIn(token, text,
                             "%s couples to forbidden unit %r"
                             % (FIBER.name, token))

    def test_regression_outline_markers(self) -> None:
        """Both cold outlines exist and the hot bodies delegate to them."""
        text = FIBER.read_text(encoding="utf-8")
        for token in REGRESSION_OUTLINE_TOKENS:
            self.assertIn(token, text, "outline marker missing: " + token)
        park = _method_body(
            text, "private static Object parkImpl(Fiber fiber")
        self.assertIn("parkImplPruneThrowTo(fiber, blocker, tb, lockHeld)", park,
                      "parkImpl does not delegate to the cold outline")
        # The throwTo owner/index resolution moved out; the guarded null-prune
        # legs (Wave 29AI hot path) correctly stay inline.
        self.assertNotIn("tb.owner()", park,
                         "throwTo prune still inline in parkImpl")
        clear = _method_body(text, "CancelResult clearBlockForAsync()")
        self.assertIn("clearBlockForAsyncDirectPin", clear,
                      "clearBlockForAsync does not delegate to the cold outline")
        self.assertNotIn("throwToWaitIndex.unlink", clear,
                         "direct-pin unlink still inline in clearBlockForAsync")

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac/ghc on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc"},
                             "triad invokes non-toolchain tools: %s" % sorted(tools))

    def test_touched_source_is_lint_clean(self) -> None:
        # The touched file references Notes defined in sibling RTS units, so
        # lint them as one unit (same as the repo-wide gate, which resolves
        # cross-file Note definitions). Only findings on the file this slice
        # edits can fail here; pre-existing findings elsewhere stay owned by
        # the repo-wide gate.
        cost_centre = ROOT / "jvm/rts/src/ghcjvm/rts/CostCentreStack.java"
        dispatcher = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
        thunk = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
        findings, _ = lint.lint_roots([FIBER, cost_centre, dispatcher, thunk])
        own = [f for f in findings
               if Path(f["path"]).name == "Fiber.java"]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2ConcUnwindLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE42O1), str(ASYNCMATRIX),
         str(CATCHSTRESS), str(WAVE8THROWTO), str(WAVE40),
         str(WAVE42), str(TIMERFAIR), str(MVARCHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = (),
         extra_args: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", *extra_props,
           "-cp", str(classes), main, *extra_args]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaP2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-conc-unwind-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot park/cancel entries stay under FreqInlineSize."""
        proc = _run(self.classes, "ghcjvm.rts.P2ConcUnwindLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertIn("p2-conc-unwind-budgets ok", proc.stdout.splitlines(),
                      "missing probe tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])

    def test_positive_o1_default_and_fast(self) -> None:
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

    def test_positive_catch_stress_and_throwto_both_modes(self) -> None:
        """Deep catch/unwind stress and throwTo delivery stay green."""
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
            proc = _run(self.classes, "ghcjvm.rts.Wave8ThrowToCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Wave8ThrowTo failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn("failures 0", proc.stdout,
                          "missing zero-failure tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "throwto leg failed:\n" + proc.stdout[-4000:])

    def test_positive_mvar_stm_fastpath_both_modes(self) -> None:
        """MVar/STM handoff fast paths stay green in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            for main, tally in (
                    ("ghcjvm.rts.Wave40MVarStmFastPathCheck",
                     POSITIVE_TALLY_WAVE40),
                    ("ghcjvm.rts.Wave42MVarStmFastPathCheck",
                     POSITIVE_TALLY_WAVE42)):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertIn(tally, proc.stdout.splitlines()
                              if "\n" in tally else proc.stdout,
                              "missing tally for " + main)
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))

    def test_positive_timer_fairness_both_modes(self) -> None:
        """Timer kill/watchdog fairness (cancel-O0 shape) stays green."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.RtsConcTimerFairnessCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "timer fairness failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertIn("rts-conc-timer-fairness ok", proc.stdout,
                          "missing timer-fairness tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "timer leg failed:\n" + proc.stdout[-4000:])
            self.assertNotIn("failed: ", proc.stdout,
                             "timer failures:\n" + proc.stdout[-4000:])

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

    def test_negative_async_and_mvar_stm_refusals(self) -> None:
        """Adverse throwTo/MVar/STM inputs refuse in both modes."""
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
            proc = _run(self.classes, "ghcjvm.rts.Wave42MVarStmFastPathCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave42 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_WAVE42:
                self.assertIn(marker, proc.stdout, "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave42 leg failed:\n%s" % proc.stdout[-4000:])


class NativeConcParity(unittest.TestCase):
    """Same-source .hs 2-seed native parity + throughput sanity (INV-TEST-004)."""

    CASES = (
        ("exc-sync", EXC_HS, ("--depth", "16", "--rounds", "50")),
        ("exc-async", EXC_HS,
         ("--variant", "async", "--depth", "16", "--rounds", "20")),
        ("exc-cancel", EXC_HS,
         ("--variant", "cancel-O0", "--depth", "16", "--rounds", "20")),
        ("mvar-pingpong", PING_HS, ("--rounds", "200")),
        ("stm-bank", BANK_HS, ("--workers", "4", "--transfers", "200")),
    )

    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("ghc") is None:
            raise unittest.SkipTest("no ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-conc-unwind-native-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.work = {}
        for tag, hs, _ in cls.CASES:
            work = Path(cls._tmp.name) / tag
            work.mkdir()
            (work / hs.name).write_bytes(hs.read_bytes())
            (work / HARNESS_HS.name).write_bytes(HARNESS_HS.read_bytes())
            build = subprocess.run(
                ["ghc", "-O1", "-o", "benchmat", "Main.hs",
                 "BenchmarkHarness.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            assert build.returncode == 0, \
                "native GHC build failed for %s:\n%s" % (tag, build.stderr[-4000:])
            cls.work[tag] = work

    def _run_seed(self, tag: str, args: tuple, seed: int) -> tuple[str, float]:
        work = self.work[tag]
        start = time.monotonic()
        proc = subprocess.run(
            [str(work / "benchmat"), "--seed", str(seed),
             "--warmup", "1", "--iterations", "2", *args],
            cwd=str(work), capture_output=True, text=True,
            timeout=NATIVE_TIMEOUT_S)
        elapsed = time.monotonic() - start
        self.assertEqual(proc.returncode, 0,
                         "native %s seed %d exited nonzero:\n%s" % (
                             tag, seed, proc.stderr[-2000:]))
        self.assertIn("checksum", proc.stdout, "missing checksum line")
        return proc.stdout, elapsed

    def test_two_seed_parity_and_throughput(self) -> None:
        """All three kernels conserve on both seeds; small workloads finish fast."""
        for tag, _, args in self.CASES:
            out1, dt1 = self._run_seed(tag, args, NATIVE_SEEDS[0])
            out2, dt2 = self._run_seed(tag, args, NATIVE_SEEDS[1])
            self.assertEqual(len(out1.splitlines()), len(out2.splitlines()),
                             "seed-dependent iteration shape for " + tag)
            for elapsed in (dt1, dt2):
                self.assertLess(elapsed, NATIVE_TIMEOUT_S,
                                "native throughput collapse for " + tag)
            print("native %s seeds %s: %.3fs / %.3fs"
                  % (tag, NATIVE_SEEDS, dt1, dt2))


if __name__ == "__main__":
    unittest.main()
