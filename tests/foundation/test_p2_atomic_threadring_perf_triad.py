# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 35 Slot 6B (Class M, P2 remediation).

Remediates the Wave 39 -> Wave 40 warm-ratio regressions on
``atomic-primops-cas`` (+38.9%) and ``thread-ring`` (+22.1%, see
``docs/reports/perf-history.json`` snapshots
``2026-11-24-post-wave39-darwin4`` vs ``2026-11-25-post-wave40-darwin4`` and
``docs/reports/PERF-DASHBOARD-AUDIT.md`` section A5).

Finding: the Wave-40 carrier-identity hardening (WO-NOFIB-D single-carrier
``Thunk`` claim/update plus REM-P9 non-CAS ``MVar``/``StmTxn``/``TVar``
stores) added a ``Thread.currentThread()`` plus volatile-acquire probe to
every per-operation carrier gate. Static profiling (``javap -c`` sizes vs
the 325 B ``FreqInlineSize`` budget) shows every hot entry on both shapes
is size-healthy -- ``MVar.put``/``take``/``tryPutSyncFast``/
``tryTakeSyncFast`` (43-70 instr), ``Scheduler.postHandoffWakeLocked``
(123 instr), ``tryChainNextLocked`` (98 instr), ``ByteArray`` word lanes
(66-75 instr), ``RtsSwitchPoints`` gates (6-11 instr) -- and live
/Java-level A/B shows the RTS handoff path (park/wake/bypass) and the
``ByteArray`` word-CAS loop at parity with wave39. The remaining tax is the
per-probe acquire fence itself, paid on every gate evaluation (MVar flat
gates, Thunk slot read/claim/publish, STM flat commits, scheduler
wake/chain gates).

Fix (general, zero benchmark/symbol special-casing per INV-TEST-004):
read the carrier identity with ``VarHandle.getOpaque`` (a plain load, no
fence) instead of a volatile acquire in
``RtsSwitchPoints.isSingleCarrierCapability`` /
``isSingleCarrierFast`` and in the scheduler ring gates
(``postHandoffWakeLocked``, ``tryDirectWakeLocked``,
``tryChainNextLocked``) via ``Capability.carrierOpaque``; replace the
``Capability`` ``AtomicReferenceFieldUpdater`` with the same direct
``VarHandle`` (identical volatile-CAS bind/unbind semantics,
intrinsified). The ``singleCarrierThread``/``carrier`` fields stay
``volatile`` and every blind store stays inside the same verified branch,
so INV-RTS-004 JMM ordering and INV-RTS-002 ``throwTo`` semantics are
preserved exactly -- the opaque read is verdict-identical to the volatile
read for self-equality (See Note [Single-Carrier Opaque Identity Read] in
``RtsSwitchPoints.java``).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape fails here -- both gates read the
  registration with ``getOpaque`` through ``SINGLE_CARRIER_VH``,
  ``Capability`` carries ``carrierOpaque`` over a direct ``VarHandle``
  (no ``AtomicReferenceFieldUpdater``), the three scheduler ring gates
  call it, and the hot entries stay under the C2 ``FreqInlineSize``
  budget -- with zero benchmark-id special-casing in the touched files.
* positive (+): valid general, boundary, and real-corpus inputs pass
  end to end -- single-carrier claim/update exactness, invalidation-then
  -stress conservation, MVar ping-pong/ring value parity (single +
  multi-cap), contended ``modifyMVar_``, ``tryTake``/``tryPut``/
  ``readMVar`` flags, ``ByteArray`` word-CAS/fetchAdd parity under
  contention, and async ``throwTo`` delivery into blocked waiters -- all
  green live via the ZeroCas / 29AK / Litmus41 / ByteArrayAtomic
  harnesses in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  invalidation drops the gate (``b.gate-off``), racing invalidations
  publish nothing twice (``b.stress-*``), the foreign-OS-thread racer is
  routed to CAS (``w41:racer-not-carrier``) with exact conservation
  (``w41:carrier-exactlyOnce``), empty takes miss, full puts miss,
  cancels unlink with zero stranded waiters, lost-wakeup ``throwTo``
  races deliver exactly once -- with identical verdicts in both modes.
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
RTSW = ROOT / "jvm/rts/src/ghcjvm/rts/RtsSwitchPoints.java"
CAP = ROOT / "jvm/rts/src/ghcjvm/rts/Capability.java"
SCHED = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
BYTEARRAY = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java"
BYTEARRAYOPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
MUTVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MutVar.java"

ZC40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40ZeroCasSingleCapThunkCheck.java"
W29AK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave29AKSingleCapConcurrencySub2xCheck.java"
LITMUS41 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave41MVarStmLitmusCheck.java"
BAATOMIC = ROOT / "jvm/rts/test/ghcjvm/rts/ByteArrayAtomicCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids that must never appear in the touched RTS sources
# (INV-TEST-004: zero benchmark/symbol special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "atomic-primops-cas",
    "thread-ring",
    "threadring",
    "atomicprimops",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_RTSW_TOKENS = (
    "SINGLE_CARRIER_VH",
    "getOpaque",
    "Note [Single-Carrier Opaque Identity Read]",
)
REGRESSION_CAP_TOKENS = (
    "carrierOpaque",
    "findVarHandle",
)

# Positive (+) legs asserted live from the Java harnesses.
POSITIVE_MARKERS_ZC40 = (
    "ok zc40.a.gate-on",
    "ok zc40.a.claim-update-once",
    "ok zc40.a.sched-owner-done",
    "ok zc40.a.contend-published",
    "ok zc40.b.stress-single-eval",
    "ok zc40.b.stress-no-overwrite",
    "ok zc40.b.wakeup-none-lost",
)
POSITIVE_TALLY_ZC40 = "zero-cas-single-cap cases passed"
POSITIVE_MARKERS_29AK = (
    "ok w29ak-pingpong-bypass-value",
    "ok w29ak-pingpong-single-multi-agree",
    "ok w29ak-ring-agree",
    "ok w29ak-modify-single",
    "ok w29ak-trytake-empty-flag",
    "ok w29ak-cancel-drained",
)
POSITIVE_TALLY_29AK = "wave29ak-singlecap-concurrency-sub2x"
POSITIVE_TALLY_LITMUS41 = "wave41-mvar-stm-litmus-cases ok"
POSITIVE_TALLY_BAATOMIC = "bytearray atomic checks passed"

# Negative (-) legs asserted live from the Java harnesses.
NEGATIVE_MARKERS_ZC40 = (
    "ok zc40.b.gate-off",
    "ok zc40.b.stress-uninterrupted",
    "ok zc40.b.wakeup-uninterrupted",
)
NEGATIVE_MARKERS_LITMUS41 = (
    "w41:racer-not-carrier",
    "w41:carrier-exactlyOnce",
    "w41:carrier-quiescent",
    "w41:lost-unlinked",
    "w41:lost-throwto-first",
)

# Minimal Code-length probe compiled against the RTS sources (same
# ClassFile technique as the sibling triad). Prints one line per method:
# "ok p2:<name>-under-budget:<len>B" or "FAIL ...".
PROBE_SRC = """\
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Capability;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class P2AtomicRingCodeLen {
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
    check("isSingleCarrierCapability", len(RtsSwitchPoints.class, "isSingleCarrierCapability"), budget);
    check("isSingleCarrierFast", len(RtsSwitchPoints.class, "isSingleCarrierFast"), budget);
    check("postHandoffWakeLocked", len(Scheduler.class, "postHandoffWakeLocked"), budget);
    check("tryChainNextLocked", len(Scheduler.class, "tryChainNextLocked"), budget);
    check("tryBeginFastDispatch", len(Scheduler.class, "tryBeginFastDispatch"), budget);
    check("MVar-put", len(MVar.class, "put"), budget);
    check("MVar-take", len(MVar.class, "take"), budget);
    check("tryPutSyncFast", len(MVar.class, "tryPutSyncFast"), budget);
    check("tryTakeSyncFast", len(MVar.class, "tryTakeSyncFast"), budget);
    check("casWord", len(ByteArrayOps.class, "casWord"), budget);
    check("atomicReadWord", len(ByteArrayOps.class, "atomicReadWord"), budget);
    check("fetchAddWord", len(ByteArrayOps.class, "fetchAddWord"), budget);
    check("compareAndExchange", len(MutVar.class, "compareAndExchange"), budget);
    check("casStatus", len(MutVar.class, "casStatus"), budget);
    System.out.println("p2-codelen ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2:isSingleCarrierCapability-under-budget",
    "ok p2:isSingleCarrierFast-under-budget",
    "ok p2:postHandoffWakeLocked-under-budget",
    "ok p2:tryChainNextLocked-under-budget",
    "ok p2:tryBeginFastDispatch-under-budget",
    "ok p2:MVar-put-under-budget",
    "ok p2:MVar-take-under-budget",
    "ok p2:tryPutSyncFast-under-budget",
    "ok p2:tryTakeSyncFast-under-budget",
    "ok p2:casWord-under-budget",
    "ok p2:atomicReadWord-under-budget",
    "ok p2:fetchAddWord-under-budget",
    "ok p2:compareAndExchange-under-budget",
    "ok p2:casStatus-under-budget",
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
        for path in (RTSW, CAP, SCHED, MVAR, BYTEARRAY, BYTEARRAYOPS,
                     MUTVAR, ZC40, W29AK, LITMUS41, BAATOMIC):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code.

        Shape mentions in doc comments are descriptive; what must not
        exist is a benchmark-keyed branch or constant in live code.
        """
        for path in (RTSW, CAP, SCHED, MVAR, BYTEARRAY, BYTEARRAYOPS,
                     MUTVAR):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_shape_opaque_identity(self) -> None:
        """The acquire-fence probe is gone (fails on pre-fix code)."""
        rtsw = RTSW.read_text(encoding="utf-8")
        for token in REGRESSION_RTSW_TOKENS:
            self.assertIn(token, rtsw, "contract marker missing: " + token)
        for gate in ("public static boolean isSingleCarrierCapability()",
                     "static boolean isSingleCarrierFast()"):
            body = _method_body(rtsw, gate)
            self.assertIn("getOpaque", body,
                          "opaque read missing in " + gate)
            self.assertNotIn("== singleCarrierThread &&", body,
                             "volatile read still present in " + gate)
        cap = CAP.read_text(encoding="utf-8")
        for token in REGRESSION_CAP_TOKENS:
            self.assertIn(token, cap, "contract marker missing: " + token)
        self.assertNotIn("AtomicReferenceFieldUpdater.newUpdater", cap,
                         "updater still present in Capability.java")
        self.assertNotIn(
            "import java.util.concurrent.atomic.AtomicReferenceFieldUpdater",
            cap, "updater import still present in Capability.java")
        sched = SCHED.read_text(encoding="utf-8")
        self.assertEqual(sched.count("carrierOpaque()"), 3,
                         "expected exactly the three ring-gate carrierOpaque "
                         "reads, found %d" % sched.count("carrierOpaque()"))

    def test_jmm_and_throwto_paths_untouched(self) -> None:
        """The fix adds/removes no barrier and touches no park/wake path."""
        # Blind stores, lock nesting, and waiter protocols are untouched:
        # the gates keep their full conjuncts and the updaters' volatile
        # CAS stays the bind/unbind commit.
        for path, gates in (
                (RTSW, ("isSingleCapability()", "isNoPinOrShrink()")),
                (SCHED, ("postHandoffWakeLocked", "tryDirectWakeLocked",
                         "tryChainNextLocked"))):
            text = path.read_text(encoding="utf-8")
            for gate in gates:
                self.assertIn(gate, text, "gate missing: " + gate)
        cap = CAP.read_text(encoding="utf-8")
        self.assertIn("volatile Thread carrier", cap,
                      "carrier field must stay volatile")
        for token in ("compareAndSet(this, null, self)",
                      "compareAndSet(this, prev, self)",
                      "compareAndSet(this, self, null)"):
            self.assertIn(token, cap,
                          "bind/unbind CAS shape changed: " + token)

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The touched files reference Notes defined in Dispatcher.java
        # (spill window) and CostCentreStack.java (profiling), so lint
        # them as one unit (same as the repo-wide gate, which resolves
        # cross-file Note definitions). Only findings on the two files
        # this slot edits can fail here; pre-existing findings elsewhere
        # stay owned by the repo-wide gate.
        disp = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
        ccs = ROOT / "jvm/rts/src/ghcjvm/rts/CostCentreStack.java"
        findings, _ = lint.lint_roots([RTSW, CAP, SCHED, disp, ccs])
        own = [f for f in findings
               if Path(f["path"]).name in ("RtsSwitchPoints.java",
                                           "Capability.java")]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2AtomicRingCodeLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(ZC40), str(W29AK), str(LITMUS41), str(BAATOMIC)],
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-atomic-ring-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot entries stay under FreqInlineSize (structural, no timing)."""
        proc = _run(self.classes, "P2AtomicRingCodeLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])
        self.assertIn("p2-codelen ok", proc.stdout.splitlines(),
                      "missing probe tally")

    def test_positive_carrier_gates_default(self) -> None:
        """ZeroCas exactness + invalidation legs (default mode)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck")
        self.assertEqual(proc.returncode, 0,
                         "ZeroCas failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS_ZC40 + NEGATIVE_MARKERS_ZC40:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])
        tally = re.search(r"^zero-cas-single-cap cases passed: (\d+)$",
                          proc.stdout, re.MULTILINE)
        self.assertIsNotNone(tally, "missing ZeroCas tally")
        self.assertGreaterEqual(int(tally.group(1)), 55,
                               "ZeroCas coverage collapsed")

    def test_positive_carrier_gates_fast_runtime(self) -> None:
        """ZeroCas exactness + invalidation legs (fastRuntime mode)."""
        proc = _run(self.classes, "ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck",
                    ("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "ZeroCas fastRuntime failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS_ZC40 + NEGATIVE_MARKERS_ZC40:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])

    def test_positive_ring_and_cas_shapes(self) -> None:
        """MVar ring/CAS parity + ByteArray atomics (both modes)."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(
                self.classes,
                "ghcjvm.rts.Wave29AKSingleCapConcurrencySub2xCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "29AK failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in POSITIVE_MARKERS_29AK:
                self.assertIn(marker, proc.stdout,
                              "missing (+) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "a leg failed:\n" + proc.stdout[-4000:])
            m = re.search(r"^wave29ak-singlecap-concurrency-sub2x (\d+) "
                          r"checks failures (\d+)$",
                          proc.stdout, re.MULTILINE)
            self.assertIsNotNone(m, "missing 29AK tally")
            self.assertEqual(int(m.group(2)), 0, "29AK failures nonzero")
            proc = _run(self.classes, "ghcjvm.rts.ByteArrayAtomicCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "ByteArrayAtomic failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(POSITIVE_TALLY_BAATOMIC, proc.stdout,
                          "missing ByteArrayAtomic tally")
            self.assertNotIn("FAIL ", proc.stdout,
                             "a leg failed:\n" + proc.stdout[-4000:])

    def test_negative_foreign_racer_and_cancel(self) -> None:
        """Adverse schedules refuse deterministically (both modes)."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.Wave41MVarStmLitmusCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "litmus failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_LITMUS41:
                self.assertIn("ok " + marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "litmus leg failed:\n" + proc.stdout[-4000:])
            self.assertIn(POSITIVE_TALLY_LITMUS41, proc.stdout.splitlines(),
                          "missing litmus tally")


if __name__ == "__main__":
    unittest.main()
