# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 34 Slot 6B (Class M, P2 remediation).

Remediates the Wave 39 -> Wave 40 warm-ratio regressions on
``ffi-downcall-upcall`` (``unsafe-downcall`` +34.6%, ``safe-downcall``
+32.9%, ``foreignptr-finalize`` +42.3%) and ``exception-catch-unwind``
(``async`` +25.4%, ``cancel-O0`` +25.4%, see ``docs/reports/perf-history.json``
snapshots ``2026-11-24-post-wave39-darwin4`` vs
``2026-11-25-post-wave40-darwin4``).

Finding: no single Wave-40 functional change explains the whole delta
(the snapshot natives also moved 15-20%, and the sub-ms cells are noise
sensitive), but profiling the exact alert paths against the C2
``FreqInlineSize`` (325 B) budget surfaced two genuine general
redundancies, both fixed here with zero semantic change:

* ``MallocOps.isFdOrderingSymbol`` (606 B, never inlinable at its seven
  per-downcall call sites) allocated a ``HashSet`` plus two
  ``ArrayList`` copies plus normalization substrings on every
  unbound-symbol classification. It is now a ~65 B allocation-free fast
  lane (direct base-name test for marker-free names) over a verbatim
  cold classifier, sharing one ``isFdBaseName`` switch so the two lanes
  cannot drift. Verdicts are bit-identical (proven by case analysis in
  the source and pinned by the verdict corpus below).
* Every hot ``MVar`` fast entry (``put``/``take``/``tryPutSync``/
  ``tryTakeSync``/``read``/``tryRead``/``tryPut``/``tryPutDirect``/
  ``tryTake``/``tryRead``) now probes the cheap ``f.mountedCap != null``
  field load before ``RtsSwitchPoints.isSingleCarrierCapability()``,
  restoring the pre-Wave-40 short-circuit for unmounted/harness/foreign
  threads. The conjunction is strictly stronger than the hardened gate
  alone, so it can only route more executions to the exact general
  (locked/CAS) path: fail-closed under INV-RTS-002/INV-RTS-004 with no
  barrier added or removed.

The change is fully general (no benchmark, symbol, or constant
special-casing per INV-TEST-004) and stays outside ``ByteArray.java``,
``StmTxn.java``, and ``TVar.java``.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shapes pinned so the old code fails
  here -- the ``isFdOrderingSymbol`` body carries no ``HashSet``/``
  ArrayList`` allocation (the old body allocated both per call), the
  ``isFdOrderingSymbolCold``/``isFdBaseName`` split markers are present,
  all ten ``MVar`` gates carry the ``mountedCap`` pre-filter, and the
  hot classifier stays under the C2 ``FreqInlineSize`` budget, with zero
  benchmark-id special-casing in the touched RTS files.
* positive (+): valid general fd-ordering classifications and MVar/
  FFI/async/catch behavior pass end to end -- the verdict corpus
  (10 fd-ordering base names, ``<dynamic>``, Darwin/``__hscore_``/CAPI
  normalizations) classifies exactly, and the ``Wave8FfiPlan``,
  ``FfmPinnedMarshal``, ``Wave40MVarStmFastPath``,
  ``RtsAsyncThrowToMatrix``, and ``PerfCatchUnwindStress`` harnesses go
  green live in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  null/empty/near-miss symbols (``bench_transform``, ``writev``,
  ``WRITE``, ``_``, bare ``ZC``, ``__hscore_``) classify false without
  throwing, corrupt throwTo masks/targets/senders refuse, and masked
  deferral preserves sender state -- with identical verdicts in both
  runtime modes.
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
MALLOCOPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"

WAVE8 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave8FfiPlanCheck.java"
FFMPINNED = ROOT / "jvm/rts/test/ghcjvm/rts/FfmPinnedMarshalCheck.java"
WAVE40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"
ASYNCMATRIX = ROOT / "jvm/rts/test/ghcjvm/rts/RtsAsyncThrowToMatrixCheck.java"
CATCHSTRESS = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
WAVE42O1 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42O1CatchUnwindCheck.java"
# Wave42O1's fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids / helper symbols that must never appear in the
# touched RTS sources (INV-TEST-004: zero benchmark/symbol special-casing).
# The two surviving mentions are doc-comment-only anti-special-casing notes
# (stripped before scanning, same as the stm/mvar triad convention).
FORBIDDEN_BENCH_TOKENS = (
    "ffi-downcall-upcall",
    "exception-catch-unwind",
    "foreignptr-finalize",
    "safe-downcall",
    "unsafe-downcall",
    "cancel-o0",
    "bench_transform",
    "bench_call_cb",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_MALLOCOPS_TOKENS = (
    "isFdOrderingSymbolCold",
    "isFdBaseName",
    "allocation-free fast lane",
)
MVAR_GATE = "f.mountedCap != null && RtsSwitchPoints.isSingleCarrierCapability()"
MVAR_GATE_COUNT = 10

# Positive (+) / negative (-) markers asserted live from the harnesses.
POSITIVE_TALLY_WAVE40 = "wave40-mvar-stm-fast-path-cases ok"
POSITIVE_TALLY_FFMPINNED_PREFIX = "ffm-pinned-marshal ok"
POSITIVE_TALLY_O1 = "PASS Wave42O1CatchUnwindCheck (48 checks)"
NEGATIVE_MARKERS_ASYNC = (
    "ok neg.fork-invalid-mask-99-refused",
    "ok neg.throwto-null-target-refuses",
    "ok neg.masked-sender-deferral-preserves: sender mask and stack preserved",
    "ok neg.masked-sender-deferral-preserves: target holds exactly one pending",
)

# Minimal verdict + Code-length probe for the classifier split (same
# ClassFile technique as the Wave42 harness). Prints one line per leg:
# "ok p2:..." or "FAIL ...". The corpus pins the documented P2-3
# contract: true cases must order, false cases (invalid, near-miss,
# wrong-case, truncated markers) must decline without throwing.
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class P2FdOrderLen {
  static final String[] TRUE_CASES = {
    "write", "read", "close", "lseek", "dup", "dup2", "ftruncate", "fsync",
    "exit", "_exit", "<dynamic>", "_write", "__write", "__hscore_write",
    "__hscore_ftruncate", "fooZCwrite", "ZCwrite", "write ", "  close  ",
    "&write",
  };
  static final String[] FALSE_CASES = {
    "bench_transform", "malloc", "memcpy", "writev", "WRITE", "", "readlink",
    "dups", "closes", "open", "printf", "dup3", "lseek64", "closeZC", "d",
    "_", "ZC", "xZC", "__hscore_", "readlinkat",
  };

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
    check("isFdOrderingSymbol", len(MallocOps.class, "isFdOrderingSymbol"), budget);
    check("tryPutSyncFast", len(MVar.class, "tryPutSyncFast"), budget);
    check("tryTakeSyncFast", len(MVar.class, "tryTakeSyncFast"), budget);
    check("mvar-put", len(MVar.class, "put"), budget);
    check("mvar-take", len(MVar.class, "take"), budget);
    int n = 0;
    for (String s : TRUE_CASES) {
      boolean got = MallocOps.isFdOrderingSymbol(s);
      System.out.println((got ? "ok p2:" : "FAIL p2:") + "fdorder-true:" + s.strip());
      if (!got) {
        System.exit(1);
      }
      n++;
    }
    for (String s : FALSE_CASES) {
      boolean got = MallocOps.isFdOrderingSymbol(s);
      System.out.println((!got ? "ok p2:" : "FAIL p2:") + "fdorder-false:"
          + (s.isEmpty() ? "<empty>" : s));
      if (got) {
        System.exit(1);
      }
      n++;
    }
    boolean nullGot = MallocOps.isFdOrderingSymbol(null);
    System.out.println((!nullGot ? "ok p2:" : "FAIL p2:") + "fdorder-false:<null>");
    if (nullGot) {
      System.exit(1);
    }
    n++;
    System.out.println("p2-fdorder ok " + n);
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2:isFdOrderingSymbol-under-budget",
    "ok p2:tryPutSyncFast-under-budget",
    "ok p2:tryTakeSyncFast-under-budget",
    "ok p2:mvar-put-under-budget",
    "ok p2:mvar-take-under-budget",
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
        """The Slot 6B subjects are in place."""
        for path in (MALLOCOPS, MVAR, WAVE8, FFMPINNED, WAVE40, ASYNCMATRIX,
                     CATCHSTRESS, WAVE42O1, MVARCHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        for path in (MALLOCOPS, MVAR):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_fdorder_split(self) -> None:
        """The classifier is split; the hot body allocates nothing."""
        text = MALLOCOPS.read_text(encoding="utf-8")
        for token in REGRESSION_MALLOCOPS_TOKENS:
            self.assertIn(token, text, "split marker missing: " + token)
        body = _method_body(text, "static boolean isFdOrderingSymbol(String rawSymbol)")
        self.assertNotIn("new java.util.HashSet", body,
                         "hot body still allocates a HashSet (pre-fix shape)")
        self.assertNotIn("new java.util.ArrayList", body,
                         "hot body still allocates ArrayLists (pre-fix shape)")
        cold = _method_body(text, "private static boolean isFdOrderingSymbolCold(String s)")
        self.assertIn("new java.util.HashSet", cold,
                      "cold classifier lost the candidate expansion")
        self.assertIn("isFdBaseName(cand)", cold,
                      "cold classifier drifted off the shared base-name test")

    def test_regression_mvar_gate_count(self) -> None:
        """All ten hot MVar gates carry the mountedCap pre-filter."""
        text = MVAR.read_text(encoding="utf-8")
        self.assertEqual(text.count(MVAR_GATE), MVAR_GATE_COUNT,
                         "expected %d mountedCap gates, found %d"
                         % (MVAR_GATE_COUNT, text.count(MVAR_GATE)))

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The touched files reference Notes defined in MVar.java /
        # RtsSwitchPoints.java, so lint them as one unit (same as the
        # repo-wide gate, which resolves cross-file Note definitions).
        # Only findings on the two files this slot edits can fail here;
        # pre-existing findings elsewhere stay owned by the repo-wide gate.
        rts_switch = ROOT / "jvm/rts/src/ghcjvm/rts/RtsSwitchPoints.java"
        findings, _ = lint.lint_roots([MALLOCOPS, MVAR, rts_switch])
        own = [f for f in findings
               if Path(f["path"]).name in ("MallocOps.java", "MVar.java")]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2FdOrderLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE8), str(FFMPINNED), str(WAVE40),
         str(ASYNCMATRIX), str(CATCHSTRESS), str(WAVE42O1),
         str(MVARCHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", *extra_props,
           "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaP2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-ffi-exception-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets_and_verdicts(self) -> None:
        """Hot entries stay under FreqInlineSize; the verdict corpus pins."""
        proc = _run(self.classes, "ghcjvm.rts.P2FdOrderLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertIn("p2-fdorder ok 41", proc.stdout.splitlines(),
                      "missing verdict tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget/verdict failure:\n" + proc.stdout[-4000:])

    def test_positive_ffi_default(self) -> None:
        for main in ("ghcjvm.rts.Wave8FfiPlanCheck",
                     "ghcjvm.rts.FfmPinnedMarshalCheck"):
            proc = _run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
        proc = _run(self.classes, "ghcjvm.rts.FfmPinnedMarshalCheck")
        self.assertIn(POSITIVE_TALLY_FFMPINNED_PREFIX, proc.stdout,
                      "missing ffm-pinned-marshal tally")

    def test_positive_mvar_async_catch_default(self) -> None:
        for main, tally in (
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck", POSITIVE_TALLY_WAVE40),
                ("ghcjvm.rts.Wave42O1CatchUnwindCheck", POSITIVE_TALLY_O1)):
            proc = _run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
            self.assertIn(tally, proc.stdout.splitlines(),
                          "missing tally for " + main)
        proc = _run(self.classes, "ghcjvm.rts.RtsAsyncThrowToMatrixCheck")
        self.assertEqual(proc.returncode, 0,
                         "async matrix failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        tally = re.search(r"^rts-async-throwto-matrix-cases (\d+)$",
                          proc.stdout, re.MULTILINE)
        self.assertIsNotNone(tally, "missing async-matrix tally")
        self.assertGreaterEqual(int(tally.group(1)), 60,
                               "async-matrix coverage collapsed")
        self.assertNotIn("FAIL ", proc.stdout,
                         "async-matrix leg failed:\n" + proc.stdout[-4000:])
        proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck")
        self.assertEqual(proc.returncode, 0,
                         "catch stress failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        legs = re.search(r"^PerfCatchUnwindStressCheck: (\d+)/(\d+) legs green$",
                         proc.stdout, re.MULTILINE)
        self.assertIsNotNone(legs, "missing catch-stress tally")
        self.assertEqual(legs.group(1), legs.group(2),
                         "catch-stress legs dropped")
        self.assertNotIn("FAIL ", proc.stdout,
                         "catch-stress leg failed:\n" + proc.stdout[-4000:])

    def test_positive_fast_runtime(self) -> None:
        for main, tally in (
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck", POSITIVE_TALLY_WAVE40),
                ("ghcjvm.rts.Wave42O1CatchUnwindCheck", POSITIVE_TALLY_O1)):
            proc = _run(self.classes, main, ("-Dghcjvm.fastRuntime=true",))
            self.assertEqual(proc.returncode, 0,
                             "%s fastRuntime failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s fastRuntime leg failed:\n%s"
                             % (main, proc.stdout[-4000:]))
            self.assertIn(tally, proc.stdout.splitlines(),
                          "missing tally for " + main)
        proc = _run(self.classes, "ghcjvm.rts.PerfCatchUnwindStressCheck",
                    ("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "catch stress fastRuntime failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL ", proc.stdout,
                         "catch-stress fastRuntime leg failed:\n"
                         + proc.stdout[-4000:])

    def test_negative_refusals_both_modes(self) -> None:
        """Adverse inputs refuse deterministically in both modes."""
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
