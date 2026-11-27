# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 39 Slot 6B (Class M, P2 remediation).

Remediates the P2 alerts ``perf-suite-regression-exception-catch-unwind-async``
(``+25.4%``) and ``cancel-o0`` (``+25.4%``) on the catch/mask frame
push/pop/unwind paths (``AsyncUnwind`` dispatch; strictly NOT touching
``Apply.java``, ``Addr.java``, ``BigNat*``, ``IntegerFastOps``,
``MVar.java`` or ``MallocOps.java``).

Finding: every async/cancel delivery funnels through
``Dispatcher.unwindRaise`` -> ``AsyncUnwind.run``, but ``run`` carried the
full capturing walk inline (458 B, far over the C2 ``FreqInlineSize``
325 B budget), so C2 could never inline the per-delivery dispatch into
the tight RAISE loop on either the ``async`` (per-round ``throwTo``
delivery) or the ``cancel-O0`` (watchdog-kill delivery) path. The fix is
one clean general outlining: the cold capturing walk moves verbatim into
``runWithCapture``, leaving ``run`` a 17 B dispatch whose
zero-allocation ``unwindWithoutCapture`` arm (318 B, still under budget)
stays directly inlinable under it. Pure code motion: verdicts, capture
bookkeeping, and delivery order are exactly the previously inline
sequence.

The change is fully general (no benchmark, symbol, or constant
special-casing per INV-TEST-004) and touches only
``jvm/rts/src/ghcjvm/rts/AsyncUnwind.java``.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape pinned so the old code fails
  here -- the ``runWithCapture`` outline marker is present, ``run``
  delegates to it, and the hot async-dispatch methods stay under the C2
  ``FreqInlineSize`` budget (the old 458 B ``run`` fails the probe),
  with zero benchmark-id special-casing in the touched RTS source.
* positive (+): valid general catch/unwind/async behavior passes end to
  end -- the ``Wave42O1CatchUnwindCheck`` (48 checks),
  ``RtsAsyncThrowToMatrix`` (>= 60 cases), ``PerfCatchUnwindStress``
  (151/151 legs), and ``Wave8ThrowTo`` (zero failures) harnesses go
  green live in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  corrupt lazy/wide catch-frame pushes refuse with zero mutation,
  overflow pushes refuse, handler-less raises fault closed (CLI exit 1),
  malformed CLI arguments are refused (exit 2), and masked
  ``throwTo`` deferral preserves sender state -- with identical verdicts
  in both runtime modes.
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
ASYNCUNWIND = ROOT / "jvm/rts/src/ghcjvm/rts/AsyncUnwind.java"

WAVE42O1 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42O1CatchUnwindCheck.java"
ASYNCMATRIX = ROOT / "jvm/rts/test/ghcjvm/rts/RtsAsyncThrowToMatrixCheck.java"
CATCHSTRESS = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
WAVE8THROWTO = ROOT / "jvm/rts/test/ghcjvm/rts/Wave8ThrowToCheck.java"
# Wave42O1/async-matrix fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids / workload tokens that must never appear in the
# touched RTS source (INV-TEST-004: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "exception-catch-unwind",
    "cancel-o0",
    "cancel-O0",
    "bench_transform",
)

# RTS units this slot must not couple to (task work order). Substring
# markers with a trailing dot/identifier guard where the token is a
# common prefix (Apply/Addr).
FORBIDDEN_COUPLING_TOKENS = (
    "MVar",
    "MallocOps",
    "BigNat",
    "IntegerFastOps",
    "Apply.",
    "Addr.",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_SPLIT_TOKENS = (
    "runWithCapture",
    "FreqInlineSize",
)

# Positive (+) / negative (-) markers asserted live from the harnesses.
POSITIVE_TALLY_O1 = "PASS Wave42O1CatchUnwindCheck (48 checks)"
POSITIVE_TALLY_STRESS = "PerfCatchUnwindStressCheck: 151/151 legs green"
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

# Minimal Code-length probe for the async-dispatch split (same ClassFile
# technique as the Wave42 budget checks). Prints one line per leg:
# "ok p2:..." or "FAIL ...". The old 458 B run fails the budget leg and
# lacks the outline marker leg.
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class P2CatchUnwindLen {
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
    System.out.println((ok ? "ok p2:" : "FAIL p2:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int budget = %d;
    check("run", len(AsyncUnwind.class, "run"), budget);
    check("unwindWithoutCapture", len(AsyncUnwind.class, "unwindWithoutCapture"), budget);
    check("needsApStackCapture", len(AsyncUnwind.class, "needsApStackCapture"), budget);
    int cold = len(AsyncUnwind.class, "runWithCapture");
    boolean outlined = cold >= 0;
    System.out.println(
        (outlined ? "ok p2:" : "FAIL p2:") + "runWithCapture-outlined:" + cold + "B");
    if (!outlined) {
      System.exit(1);
    }
    System.out.println("p2-catch-unwind-budgets ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2:run-under-budget",
    "ok p2:unwindWithoutCapture-under-budget",
    "ok p2:needsApStackCapture-under-budget",
    "ok p2:runWithCapture-outlined",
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


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Slot 6B subjects are in place."""
        for path in (ASYNCUNWIND, WAVE42O1, ASYNCMATRIX,
                     CATCHSTRESS, WAVE8THROWTO, MVARCHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        code = self._code_without_comments(
            ASYNCUNWIND.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_BENCH_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases benchmark %r"
                             % (ASYNCUNWIND.name, token))

    def test_no_forbidden_unit_coupling(self) -> None:
        """The slot stays out of Apply/Addr/BigNat/IntegerFastOps/MVar."""
        text = ASYNCUNWIND.read_text(encoding="utf-8")
        for token in FORBIDDEN_COUPLING_TOKENS:
            self.assertNotIn(token, text,
                             "%s couples to forbidden unit %r"
                             % (ASYNCUNWIND.name, token))

    def test_regression_split_markers(self) -> None:
        """The run/runWithCapture outline is present; run delegates."""
        text = ASYNCUNWIND.read_text(encoding="utf-8")
        for token in REGRESSION_SPLIT_TOKENS:
            self.assertIn(token, text, "split marker missing: " + token)
        self.assertIn("private static int runWithCapture(Fiber f)",
                      text, "cold outline signature missing")
        body_start = text.index("public static int run(Fiber f)")
        body = text[body_start:body_start + 1200]
        self.assertIn("return runWithCapture(f)", body,
                      "run does not delegate to the cold outline")

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_source_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([ASYNCUNWIND])
        own = [f for f in findings
               if Path(f["path"]).name == "AsyncUnwind.java"]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2CatchUnwindLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE42O1), str(ASYNCMATRIX),
         str(CATCHSTRESS), str(WAVE8THROWTO),
         str(MVARCHECK)],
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-catch-unwind-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot async-dispatch entries stay under FreqInlineSize."""
        proc = _run(self.classes, "ghcjvm.rts.P2CatchUnwindLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertIn("p2-catch-unwind-budgets ok", proc.stdout.splitlines(),
                      "missing probe tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])

    def test_positive_o1_default(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.Wave42O1CatchUnwindCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave42O1 failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_O1, proc.stdout.splitlines(),
                      "missing O(1) tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "O(1) leg failed:\n" + proc.stdout[-4000:])

    def test_positive_o1_fast_runtime(self) -> None:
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
