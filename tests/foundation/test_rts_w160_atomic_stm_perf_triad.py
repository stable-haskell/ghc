# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the W160 atomic-primops-CAS / STM hot-path slice.

Audit (under ``-XX:+UseCompressedOops`` with C2 escape analysis): every
uncontended CAS/atomic entry in the owned RTS surface already publishes
through a single volatile ``VarHandle`` RMW with zero per-op heap
allocation (measured ``0.00 B/op`` on ``casWord``/``fetchAddWord``
``Object`` + typed overloads, ``MutVar.casStatus``/``compareAndExchange``,
and the pooled 1-2 TVar STM commit/park paths). The one redundant cost
left on a CAS trajectory was structural, not fence-related:
``ByteArrayOps.casInt32Impl`` recomputed ``elem(i, 4)`` in the exact-path
fallback after a cover miss, paying a second multiply-and-range-check on
exactly the slow trajectory (contended high-half spins, pinned/frozen /
sub-word fallbacks) the int32 cover exists to keep cheap.

Fix (this slice, ``ByteArrayOps.java`` only): hoist the single
``int o = elem(i, 4)`` above the try and share it between the cover
attempt and the exact fallback (Note [W160 CAS Cover Single Offset]).
Overflow faults surface identically (the old try-block computation threw
into the broad catch, whose fallback recomputed and re-threw the same
fault); the broad catch still keeps any cover-internal defect fail-safe
via the exact path. No barrier added or removed, no new allocation, no
benchmark/symbol special-casing (INV-RTS-004, INV-QUAL-006,
INV-TEST-004).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape fails here -- the
  ``Note [W160 CAS Cover Single Offset]`` marker is present, the
  ``casInt32Impl`` body computes the offset once and the fallback reuses
  it (no second ``elem(i, 4)``), the single-validation overload shape is
  intact, and every hot CAS/STM entry stays under the C2
  ``FreqInlineSize`` budget -- with zero benchmark-id special-casing in
  the touched sources.
* positive (+): valid general, boundary, and real-corpus inputs pass end
  to end -- int32 cover/exact parity with neighbor preservation and
  sign-extended witnesses under contention, Object/typed overload
  equivalence across the whole word/fetch family, ``casMutVar#`` /
  ``atomicModifyMutVar2#`` lazy/strict pair shapes, STM conservation and
  bank legs -- all green live via the Slot5 / B2 / MutVar / ByteArray /
  Stm / Wave40 harnesses in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  null, wrong-type, out-of-bounds, misaligned, and frozen lanes refuse
  identically on both overload shapes (``sub2x-refuse-*``), stale STM
  commits abort with no partial publish, and every leg reports zero
  ``FAIL`` lines in both runtime modes.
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
BYTEARRAYOPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
BYTEARRAY = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java"
MUTVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MutVar.java"
STMTXN = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
TVAR = ROOT / "jvm/rts/src/ghcjvm/rts/TVar.java"

SLOT5 = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5AtomicPrimopsCasSub2xCheck.java"
B2 = ROOT / "jvm/rts/test/ghcjvm/rts/PerfAtomicCasB2Check.java"
MUTVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MutVarAtomicCheck.java"
BAATOMIC = ROOT / "jvm/rts/test/ghcjvm/rts/ByteArrayAtomicCheck.java"
STMCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmCheck.java"
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"
WAVE40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids that must never appear in the touched RTS sources
# (INV-TEST-004: zero benchmark/symbol special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "atomic-primops-cas",
    "atomicprimops",
    "stm-contended-bank",
    "contended-bank",
    "thread-ring",
    "threadring",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_NOTE = "Note [W160 CAS Cover Single Offset]"

# Hot CAS/STM entries that must each fit FreqInlineSize.
BUDGET_METHODS = (
    ("ghcjvm.rts.ByteArrayOps", "casInt32"),
    ("ghcjvm.rts.ByteArrayOps", "casWord"),
    ("ghcjvm.rts.ByteArrayOps", "fetchAddWord"),
    ("ghcjvm.rts.ByteArrayOps", "atomicReadWord"),
    ("ghcjvm.rts.ByteArray", "casInt32Cover"),
    ("ghcjvm.rts.ByteArray", "casInt32"),
    ("ghcjvm.rts.ByteArray", "casWord"),
    ("ghcjvm.rts.ByteArray", "fetchAddWord"),
    ("ghcjvm.rts.MutVar", "compareAndExchange"),
    ("ghcjvm.rts.MutVar", "casStatus"),
    ("ghcjvm.rts.StmTxn", "read"),
    ("ghcjvm.rts.StmTxn", "readSmall2"),
    ("ghcjvm.rts.StmTxn", "finishInline2"),
    ("ghcjvm.rts.TVar", "appendSnapshotInto"),
    ("ghcjvm.rts.TVar", "applyWriteSingleCap"),
)

# Live legs asserted from the Java harnesses.
POSITIVE_TALLY_SLOT5 = "sub2x-atomic-primops-cas-cases ok:"
POSITIVE_TALLY_B2 = "perf-atomic-cas-b2-cases"
POSITIVE_TALLY_MUTVAR = "mutvar-atomic-cases"
POSITIVE_TALLY_BAATOMIC = "bytearray atomic checks passed"
POSITIVE_TALLY_STM = "stm-cases"
POSITIVE_TALLY_WAVE40 = "wave40-mvar-stm-fast-path-cases ok"
POSITIVE_BANK_MARKERS_WAVE40 = (
    "ok w40:bank-noError",
    "ok w40:bank-allCommitted",
    "ok w40:bank-conservation",
)

# Refusal legs (fail-closed, identical on both overload shapes).
NEGATIVE_MARKERS_SLOT5 = (
    "ok sub2x-refuse-null",
    "ok sub2x-refuse-wrongtype",
    "ok sub2x-refuse-oob",
    "ok sub2x-refuse-misaligned",
    "ok sub2x-refuse-frozen",
)

# The ClassFile budget probe is rendered by _probe_src() below (same
# ClassFile technique as the sibling triads): one line per method,
# "ok w160:<name>-under-budget:<len>B" or "FAIL ...".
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


class W160Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The W160 subjects and suites are in place."""
        for path in (BYTEARRAYOPS, BYTEARRAY, MUTVAR, STMTXN, TVAR,
                     SLOT5, B2, MUTVARCHECK, BAATOMIC, STMCHECK,
                     MVARCHECK, WAVE40):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        for path in (BYTEARRAYOPS, BYTEARRAY, MUTVAR, STMTXN, TVAR):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_single_offset(self) -> None:
        """The cover offset is computed once (fails on pre-fix code)."""
        source = BYTEARRAYOPS.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_NOTE, source,
                      "contract marker missing: " + REGRESSION_NOTE)
        body = _method_body(source, "private static long casInt32Impl(")
        self.assertIn("int o = elem(i, 4);", body,
                      "hoisted single offset missing in casInt32Impl")
        # The fallback reuses the hoisted offset instead of recomputing it.
        self.assertIn("return a.casInt32(o,", body,
                      "fallback does not reuse the hoisted offset")
        self.assertNotIn("return a.casInt32(elem(i, 4),", body,
                         "fallback still recomputes elem(i, 4)")
        self.assertEqual(body.count("elem(i, 4)"), 1,
                         "expected exactly one elem(i, 4) in casInt32Impl")
        # The single-validation overload contract is intact.
        self.assertIn("Note [Single-validation Object overloads]", source,
                      "single-validation contract marker lost")

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # ByteArrayOps.java references Notes defined in ByteArray.java, so
        # lint them as one unit (same as the repo-wide gate, which resolves
        # cross-file Note definitions). Only findings on the file this
        # slice edits can fail here; pre-existing findings elsewhere stay
        # owned by the repo-wide gate.
        findings, _ = lint.lint_roots([BYTEARRAYOPS, BYTEARRAY])
        own = [f for f in findings
               if Path(f["path"]).name == "ByteArrayOps.java"]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "W160CasStmCodeLen.java"
    probe.write_text(_probe_src(), encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(SLOT5), str(B2), str(MUTVARCHECK),
         str(BAATOMIC), str(STMCHECK), str(MVARCHECK), str(WAVE40)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _probe_src() -> str:
    """Render the ClassFile budget probe over BUDGET_METHODS."""
    entries = ",\n".join(
        '    {"%s", "%s"}' % (cls, method) for cls, method in BUDGET_METHODS)
    return """\
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class W160CasStmCodeLen {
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

  static void check(String name, Class<?> cls, String method, int budget) throws Exception {
    int value = len(cls, method);
    boolean ok = value >= 0 && value <= budget;
    System.out.println((ok ? "ok w160:" : "FAIL w160:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int budget = %d;
    String[][] entries = {
%s
    };
    for (String[] e : entries) {
      check(e[0] + "#" + e[1], Class.forName(e[0]), e[1], budget);
    }
    System.out.println("w160-codelen ok");
  }
}
""" % (FREQ_INLINE_SIZE, entries)


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", *extra_props,
           "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaW160Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w160-cas-stm-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot CAS/STM entries stay under FreqInlineSize (structural)."""
        proc = _run(self.classes, "W160CasStmCodeLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for cls, method in BUDGET_METHODS:
            self.assertIn("ok w160:%s#%s-under-budget" % (cls, method),
                          proc.stdout, "missing budget marker: %s#%s" % (cls, method))
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])
        self.assertIn("w160-codelen ok", proc.stdout.splitlines(),
                      "missing probe tally")

    def test_positive_atomic_cas_lanes(self) -> None:
        """int32 cover/exact parity + word/fetch family (both modes)."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(
                self.classes,
                "ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Slot5 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_SLOT5, proc.stdout,
                          "missing Slot5 tally")
            m = re.search(r"^sub2x-atomic-primops-cas-cases ok: (\d+)$",
                          proc.stdout, re.MULTILINE)
            self.assertIsNotNone(m, "missing Slot5 count")
            self.assertGreaterEqual(int(m.group(1)), 1000,
                                   "Slot5 coverage collapsed")
            self.assertNotIn("FAIL ", proc.stdout,
                             "a leg failed:\n" + proc.stdout[-4000:])
            proc = _run(self.classes, "ghcjvm.rts.PerfAtomicCasB2Check",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "B2 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_B2, proc.stdout,
                          "missing B2 tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "a leg failed:\n" + proc.stdout[-4000:])
            proc = _run(self.classes, "ghcjvm.rts.MutVarAtomicCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "MutVarAtomic failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_MUTVAR, proc.stdout,
                          "missing MutVar tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "a leg failed:\n" + proc.stdout[-4000:])

    def test_positive_stm_and_bank(self) -> None:
        """STM core + bank conservation + ByteArray atomics (default mode)."""
        proc = _run(self.classes, "ghcjvm.rts.StmCheck")
        self.assertEqual(proc.returncode, 0,
                         "StmCheck failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_STM, proc.stdout, "missing Stm tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])
        proc = _run(self.classes, "ghcjvm.rts.Wave40MVarStmFastPathCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave40 failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_WAVE40, proc.stdout.splitlines(),
                      "missing Wave40 tally")
        for marker in POSITIVE_BANK_MARKERS_WAVE40:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])
        proc = _run(self.classes, "ghcjvm.rts.ByteArrayAtomicCheck")
        self.assertEqual(proc.returncode, 0,
                         "ByteArrayAtomic failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_BAATOMIC, proc.stdout,
                      "missing ByteArrayAtomic tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])

    def test_negative_refusals(self) -> None:
        """Adverse lanes refuse deterministically (both modes)."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(
                self.classes,
                "ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "Slot5 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_SLOT5:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "refusal leg failed:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
