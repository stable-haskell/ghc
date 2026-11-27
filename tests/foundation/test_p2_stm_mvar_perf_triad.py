# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 33 Slot 6B (Class M, P2 remediation).

Investigates and fixes the Wave 39 -> Wave 40 warm-ratio regressions on
``stm-contended-bank`` (+85.4%) and ``mvar-pingpong`` (+55.0%, see
``docs/reports/perf-history.json`` snapshots
``2026-11-24-post-wave39-darwin4`` vs ``2026-11-25-post-wave40-darwin4``).

Finding: ``MVar.java`` / ``StmTxn.java`` / ``TVar.java`` are logic-identical
across that range (the only RTS delta on those paths is the ``Scheduler``
throwTo death-drain, which runs on fiber-death paths, never per op). The
Wave 40 overhead on these shapes is redundant per-operation carrier-identity
re-probing: ``StmTxn.read`` / ``StmTxn.write`` verify
``singleCapMounted && isSingleCarrierCapability()`` and then
``TVar.appendSnapshotIntoSingleCap`` probed the same carrier identity a
second time on every inline-slot miss (two misses per contended-bank
commit). The fix converts that callee into a caller-verified contract --
same plain loads/stores, same order, no VarHandle barrier added or removed
-- which is exactly as safe: between the caller gate and the stores there
is one virtual dispatch with no safepoint poll, lock, blocking call, or
allocation, so a racing invalidation cannot complete mid-branch. ``MVar``
``put`` / ``take`` / ``tryPutSyncFast`` / ``tryTakeSyncFast`` keep their
single first probe (the gate establishes no carrier verdict there), and no
park/wake/async/cancel path is touched, so ``INV-RTS-004`` JMM ordering and
``INV-RTS-002`` ``throwTo`` interruptibility are preserved. The change is
fully general (no benchmark, symbol, or constant special-casing per
``INV-TEST-004``) and stays outside ``ByteArray.java``.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape pinned so the old code fails here --
  the ``appendSnapshotIntoSingleCap`` body carries no
  ``isSingleCarrierCapability`` re-probe (the old body probed), both
  ``StmTxn`` inline call sites keep the caller-verified gate plus the
  verified-handoff comment, and the hot entries stay under the C2
  ``FreqInlineSize`` budget (``TVar#appendSnapshotIntoSingleCap``
  26 B -> 14 B; ``StmTxn#read`` / ``#write`` unchanged) with zero
  benchmark-id special-casing in the touched RTS files.
* positive (+): valid general, boundary, and real-corpus inputs pass
  end to end -- single/multi-capability uncontended MVar round trips
  (including null payloads), 2-thread strict-alternation ping-pong with
  exact ordering and zero waiter growth, 2-TVar and 6-TVar STM commits
  with pooled-root reuse, ``orElse`` left-retry fallthrough, ``retry``
  park/wake identity, conflict-rollback publishing nothing, and
  ``throwTo`` delivery into a blocked ``takeMVar`` -- all green live via
  the Wave42 / Wave40 / StmCheck / StmOrElseRetryLitmus harnesses in
  default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  ``tryTake`` on empty fails closed (flag 0, no park), ``tryPutDirect``
  on full misses without publishing, blocking ``take`` on empty parks
  then cancels with zero stranded waiters, empty-read-set ``retry``
  aborts instead of parking forever, both-branches-``retry`` ``orElse``
  parks, stale readers validate false and abort, masked-uninterruptible
  ``throwTo`` defers with the park intact, and corrupt/double-cancel
  inputs refuse -- with identical verdicts in both runtime modes.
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
TVAR = ROOT / "jvm/rts/src/ghcjvm/rts/TVar.java"
STMTXN = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
SCHED = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"

WAVE42 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42MVarStmFastPathCheck.java"
WAVE40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"
STMCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmCheck.java"
SORCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmOrElseRetryLitmusCheck.java"
# StmCheck's fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids that must never appear in the touched RTS sources
# (INV-TEST-004: zero benchmark/symbol special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "stm-contended-bank",
    "mvar-pingpong",
    "contended-bank",
    "pingpong",
    "ping-pong",
)

# Regression markers: the fixed shape the old code fails (TVar carries the
# contract headline; StmTxn carries the verified-handoff rationale).
REGRESSION_TVAR_TOKENS = (
    "Caller-verified",
    "the former re-probe",
)
REGRESSION_STMTXN_TOKENS = (
    "without a redundant carrier re-probe",
)

# Positive (+) legs asserted live from the Java harnesses.
POSITIVE_MARKERS_WAVE42 = (
    "ok w42fp:put-under-budget",
    "ok w42fp:take-under-budget",
    "ok w42fp:pool-same-instance",
    "ok w42fp:pool-clean",
    "ok w42fp:pong-ordered",
    "ok w42fp:pong-empty",
    "ok w42fp:orelse-commit",
    "ok w42fp:retry-commit",
    "ok w42fp:rollback-abort",
    "ok w42fp:throwto-delivered",
)
POSITIVE_TALLY_WAVE42 = "wave42-mvar-stm-fastpath-cases ok"
POSITIVE_TALLY_WAVE40 = "wave40-mvar-stm-fast-path-cases ok"
POSITIVE_TALLY_SOR = "stm-orelse-retry-litmus-cases ok"

# Negative (-) legs asserted live from the Java harnesses.
NEGATIVE_MARKERS_WAVE42 = (
    "ok w42fp:neg-tryTake-empty",
    "ok w42fp:neg-tryPutDirect-full",
    "ok w42fp:neg-cancel",
    "ok w42fp:neg-cancel-unlinked",
    "ok w42fp:neg-orelse-parks",
)
NEGATIVE_MARKERS_SOR = (
    "sor:neg-abort-publishes-nothing",
    "sor:neg-cancel-stale-refuses",
)

# Minimal Code-length probe compiled against the RTS sources (same
# ClassFile technique as the Wave42 harness). Prints one line per method:
# "ok p2:<name>-under-budget:<len>B" or "FAIL ...".
PROBE_SRC = """\
import ghcjvm.rts.MVar;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.TVar;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class P2CodeLen {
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
    check("read", len(StmTxn.class, "read"), budget);
    check("write", len(StmTxn.class, "write"), budget);
    check("finishInline", len(StmTxn.class, "finishInline"), budget);
    check("appendSnapshotIntoSingleCap", len(TVar.class, "appendSnapshotIntoSingleCap"), budget);
    check("tryPutSyncFast", len(MVar.class, "tryPutSyncFast"), budget);
    check("tryTakeSyncFast", len(MVar.class, "tryTakeSyncFast"), budget);
    System.out.println("p2-codelen ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2:read-under-budget",
    "ok p2:write-under-budget",
    "ok p2:finishInline-under-budget",
    "ok p2:appendSnapshotIntoSingleCap-under-budget",
    "ok p2:tryPutSyncFast-under-budget",
    "ok p2:tryTakeSyncFast-under-budget",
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
        for path in (TVAR, STMTXN, MVAR, SCHED, WAVE42, WAVE40, STMCHECK,
                     SORCHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code.

        Shape mentions in doc comments (pre-existing, e.g. the 2-TVar
        from/to shape) are descriptive; what must not exist is a
        benchmark-keyed branch or constant in live code.
        """
        for path in (TVAR, STMTXN, MVAR, SCHED):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_shape_caller_verified(self) -> None:
        """The redundant carrier re-probe is gone (fails on pre-fix code)."""
        body = _method_body(TVAR.read_text(encoding="utf-8"),
                            "void appendSnapshotIntoSingleCap(StmTxn txn)")
        self.assertNotIn("isSingleCarrierCapability", body,
                         "re-probe still present in appendSnapshotIntoSingleCap")
        self.assertNotIn("appendSnapshotInto(txn)", body,
                         "fallback still present in appendSnapshotIntoSingleCap")
        tvar = TVAR.read_text(encoding="utf-8")
        for token in REGRESSION_TVAR_TOKENS:
            self.assertIn(token, tvar, "contract marker missing: " + token)
        stmtxn = STMTXN.read_text(encoding="utf-8")
        for token in REGRESSION_STMTXN_TOKENS:
            self.assertIn(token, stmtxn, "contract marker missing: " + token)

    def test_regression_call_sites_keep_gate(self) -> None:
        """Both inline call sites verify the gate before the verified call."""
        text = STMTXN.read_text(encoding="utf-8")
        gate = "singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()"
        # read, write, and finishInline each gate their own fast lane.
        self.assertEqual(text.count(gate), 3,
                         "expected the read/write/finishInline gates, found %d"
                         % text.count(gate))
        self.assertEqual(text.count("tv.appendSnapshotIntoSingleCap(this)"), 2,
                         "expected exactly the read/write verified calls")

    def test_jmm_and_throwto_paths_untouched(self) -> None:
        """The fix adds/removes no barrier and touches no park/wake path."""
        tvar = TVAR.read_text(encoding="utf-8")
        body = _method_body(tvar, "void appendSnapshotIntoSingleCap(StmTxn txn)")
        for token in ("setRelease", "getAcquire", "compareAndSet",
                      "synchronized", "RtsLock", "WaitEdge", "park",
                      "ThrowTo", "throwTo"):
            self.assertNotIn(token, body,
                             "fix body must not touch ordering/async: " + token)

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
        findings, _ = lint.lint_roots([TVAR, STMTXN, MVAR, rts_switch])
        own = [f for f in findings
               if Path(f["path"]).name in ("TVar.java", "StmTxn.java")]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2CodeLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE42), str(WAVE40), str(STMCHECK), str(SORCHECK),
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-stm-mvar-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot entries stay under FreqInlineSize (structural, no timing)."""
        proc = _run(self.classes, "P2CodeLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])
        self.assertIn("p2-codelen ok", proc.stdout.splitlines(),
                      "missing probe tally")

    def test_positive_wave42_default(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.Wave42MVarStmFastPathCheck")
        self.assertEqual(proc.returncode, 0,
                         "Wave42 failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS_WAVE42:
            self.assertIn(marker, proc.stdout, "missing (+) marker: " + marker)
        for marker in NEGATIVE_MARKERS_WAVE42:
            self.assertIn(marker, proc.stdout, "missing (-) marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])
        self.assertIn(POSITIVE_TALLY_WAVE42, proc.stdout.splitlines(),
                      "missing final tally")

    def test_positive_wave42_fast_runtime(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.Wave42MVarStmFastPathCheck",
                    ("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Wave42 fastRuntime failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS_WAVE42 + NEGATIVE_MARKERS_WAVE42:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed:\n" + proc.stdout[-4000:])

    def test_positive_wave40_and_stm_default(self) -> None:
        for main, tally in (
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck", POSITIVE_TALLY_WAVE40),
                ("ghcjvm.rts.StmOrElseRetryLitmusCheck", POSITIVE_TALLY_SOR)):
            proc = _run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
            self.assertIn(tally, proc.stdout.splitlines(),
                          "missing tally for " + main)
        proc = _run(self.classes, "ghcjvm.rts.StmCheck")
        self.assertEqual(proc.returncode, 0,
                         "StmCheck failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        tally = re.search(r"^stm-cases (\d+)$", proc.stdout, re.MULTILINE)
        self.assertIsNotNone(tally, "missing stm-cases tally")
        self.assertGreaterEqual(int(tally.group(1)), 200,
                               "STM coverage collapsed")
        self.assertNotIn("FAIL ", proc.stdout,
                         "STM leg failed:\n" + proc.stdout[-4000:])

    def test_negative_throwto_and_retry_refusals(self) -> None:
        """Adverse schedules refuse deterministically in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "litmus failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_SOR:
                self.assertIn("ok " + marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "litmus leg failed:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
