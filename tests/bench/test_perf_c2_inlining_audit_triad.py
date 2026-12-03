# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane wt-perf-c2-inlining-audit (Alpha.1 Perf Lever 2).

Systematic HotSpot C2 ``-XX:+PrintInlining`` audit of the owned RTS hot
paths plus general cold-tail outlining so every hot-called method sits
strictly under ``FreqInlineSize`` (325 bytes).

What changed (only lane-owned files):

* ``jvm/rts/src/ghcjvm/rts/CatchFrame.java``: the three synchronous-raise
  scan-slow tails (576 B / 455 B / 476 B, refused by C2 with ``hot method
  too big`` at the hot call sites) share one read-only verify split into
  ``checkCatchGeometry`` (105 B) and ``scanAboveRun`` (297 B); the
  compiled tail delegates its commit loop to the shared
  ``unwindAboveCatchFramesSlow``. Shells are 90/102/123 B; zero verdict
  change (verify is read-only, commit effects byte-identical).
* ``jvm/rts/src/ghcjvm/rts/Dispatcher.java``: ``runInner`` (1411 B,
  exhausting C2's inline budget so small hot callees were refused) moves
  its five slow-path outer arms into ``runReturnArm``/``runYieldArm``/
  ``runEnterArm``/``runBlockParkSlow``/``runContinueSlowPath`` under the
  documented exit-bit convention; 1054 B residue is the irreducible hot
  fast loop plus dispatch.
* ``jvm/rts/src/ghcjvm/rts/Scheduler.java``: ``postHandoffWakeLocked``
  (318 B, 7 B under the ceiling) outlines its cold throw, inbox-fallback,
  and traced-emit tails (244 B).
* ``jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java`` (new):
  bytecode budgets, improvement pins, deep-raise parity across all three
  geometries, decline/zero-mutation legs, and ``codeBytes`` refusal legs.
* This triad module.

100% general-purpose: verify-then-commit splits, arm extractions, and
budget pins with zero benchmark, symbol, or workload special-casing
(INV-QUAL-006), preserving INV-STACK-001..005, INV-RTS-001..004, JMM
ordering, and the ``-Dghcjvm.allowUserFfi``/``-Dghcjvm.rts.counters``
invariants. ``Thunk`` hot forcers and the compiler outliners were audited
clean and are pinned, not churned.

Measurement (pinned Temurin 25
``/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3``):

* before: scan-slow tails 576/455/476 B; ``runInner`` 1411 B;
  ``postHandoffWakeLocked`` 318 B; live C2 log shows
  ``CatchFrame::tryUnwindSyncRaiseScanSlow (576 bytes) failed to inline:
  hot method too big`` at the hot call site.
* after: tails 90/102/123 B (halves 105/297/146 B); ``runInner`` 1054 B
  with all five arms <= 215 B; hand-off 244 B; live C2 log shows the
  scan-slow family ``inline (hot)`` and zero ``hot method too big`` for
  owned classes (only pre-existing ``Info::computeUnwindSpecial``,
  outside this lane, remains).

INV-QUAL-007 triad mapping (legs live in ``C2FreqInlineAuditCheck``,
asserted by this module):

* regression: budget table (hot-called ``< 325`` B, repaired tails under
  pre-fix sizes, residuals pinned no-worse so the check is non-vacuous);
  lane-scope freeze (only the five files above change;
  ``benchmarks/suite/**`` untouched per INV-TEST-004; no touched
  assertions); no new flags; no benchmark/symbol special-casing.
* positive (+): strict-javac build of the check plus deep-raise commit
  legs across all three geometries in default AND
  ``allowUserFfi+counters`` modes; live C2 hot-loop probe showing the
  scan-slow family ``inline (hot)`` with zero owned ``hot method too
  big``.
* negative (-): retry/overflow/null-raised/checking/drained-fuel/alien/
  over-bound declines with zero mutation; ``codeBytes`` unknown/codeless
  refusals; CLI misuse exits 2; scope/freeze/special-casing violations
  fail closed.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
COMPILER_SRC = ROOT / "jvm/compiler/src"
COMPILER_TEST = ROOT / "jvm/compiler/test"

NEW_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java"
STRESS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600
C2_TIMEOUT = 280

# Only these files may change in this lane.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
    "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
    "jvm/rts/src/ghcjvm/rts/Scheduler.java",
    "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java",
    "tests/bench/test_perf_c2_inlining_audit_triad.py",
)

# Owned-class filter for the live-C2 log gate.
OWNED_RE = re.compile(r"ghcjvm\.rts\.(CatchFrame|Thunk|Dispatcher|Scheduler)"
                      r"|ghcjvm\.compiler\.(ColdArmOutlining|HotMethodOutliner)")

# Benchmark/workload names that must never appear in lane product diffs.
BENCH_RE = re.compile(
    r"bernoulli|wheel-sieve1|bignum-arith-show|stm-contended-bank|thunk-sieve"
    r"|exception-catch-unwind|mvar-ping-pong|thread-ring|nqueens|primops",
    re.IGNORECASE)


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; PATH works)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _git_ok() -> bool:
    """True when .git comparisons can run; the lane skips them otherwise."""
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _touched_java_files() -> list[str] | None:
    """Worktree java edits under jvm/, or None when .git is absent."""
    if not _git_ok():
        return None
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "jvm"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, "git status failed"
    touched = [ln for ln in (proc.stdout or "").splitlines()
               if ln.strip() and not ln.startswith("??")]
    return [ln for ln in touched if ln.strip().endswith(".java")]


def _build_checks(tmp: Path) -> Path:
    """Strict-javac the audit check plus the unwind stress workload."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    source_path = os.pathsep.join(
        (str(RTS_SRC), str(RTS_TEST), str(COMPILER_SRC), str(COMPILER_TEST)))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", source_path,
         str(NEW_CHECK),
         str(STRESS_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, args: list[str],
         extra_flags: list[str] | None = None) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders"]
    cmd += extra_flags or []
    cmd += ["-cp", str(classes), main]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True, timeout=RUN_TIMEOUT)


FAST_FLAGS = ["-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]

C2_PROBE = r"""
package ghcjvm.rts;

public final class C2Probe {
  static final class Spin extends Code {
    final Info self;
    int remaining;
    Spin(int n) {
      self = Info.block(this, 0, Abi.FUNCTION, "spin", 0, 0, 0, 0);
      remaining = n;
    }
    @Override public int run(int label, Fiber f) {
      if (remaining-- > 0) {
        f.next = self;
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }
    @Override public Info info(int label) { return self; }
  }

  static final class Pop extends Code {
    final Info self;
    Pop() { self = Info.block(this, 0, Abi.RETURN_POINT, "ppop", 0, 0, 0, 0); }
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  static void spinPhase(int iters) {
    for (int k = 0; k < 20; k++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.fuel = Long.MAX_VALUE / 4;
      f.pushInfo(Stop.frame(0, 0));
      f.next = new Spin(iters).self;
      int st = Dispatcher.run(f);
      while (st == Abi.YIELD) st = Dispatcher.run(f);
      if (st != Abi.DONE) throw new IllegalStateException("spin st=" + st);
    }
    System.out.println("spin done");
  }

  static void popPhase(int iters) {
    Pop pop = new Pop();
    Info tramp = CatchFrame.standardTrampoline();
    Object closure = new Object();
    long ok = 0;
    for (int i = 0; i < iters; i++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(0, 0));
      int depth = f.stackDepthRefs();
      if (!CatchFrame.pushCompiledWithPop(f, tramp, closure,
          Abi.MASKED_INTERRUPTIBLE, pop.self))
        throw new IllegalStateException("push");
      if (CatchFrame.popCompiledInline(f, pop.self, depth + 4)) ok++;
    }
    if (ok != iters) throw new IllegalStateException("catchPop ok=" + ok);
    System.out.println("catchPop ok=" + ok);
  }

  static void raisePhase(int iters, int masksAbove) {
    Pop pop = new Pop();
    Info tramp = CatchFrame.standardTrampoline();
    Object closure = new Object();
    long ok = 0;
    for (int i = 0; i < iters; i++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(0, 0));
      int depth = f.stackDepthRefs();
      if (!CatchFrame.pushCompiledWithPop(f, tramp, closure,
          Abi.MASKED_INTERRUPTIBLE, pop.self))
        throw new IllegalStateException("push");
      for (int m = 0; m < masksAbove; m++) {
        if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE))
          throw new IllegalStateException("maskpush");
      }
      f.raised = new HsException(HsException.USER, closure);
      if (CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth + 4)
          != Integer.MIN_VALUE) ok++;
    }
    if (ok != iters) throw new IllegalStateException("catchRaise ok=" + ok);
    System.out.println("catchRaise masks=" + masksAbove + " ok=" + ok);
  }

  static void thunkPhase(int iters) {
    Con con = Con.of0(1);
    Info thunkInfo = Info.thunk(new Spin(0), 0, "probeThunk");
    long ok = 0;
    for (int i = 0; i < iters; i++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(0, 0));
      Thunk t = Thunk.ofRef1(thunkInfo, con);
      t.publish(con);
      if (t.enter(f) == Abi.RETURN && f.r[0] == con) ok++;
    }
    if (ok != iters) throw new IllegalStateException("thunkEnter ok=" + ok);
    System.out.println("thunkEnter ok=" + ok);
  }

  public static void main(String[] args) {
    int iters = args.length > 0 ? Integer.parseInt(args[0]) : 30000;
    spinPhase(iters / 20);
    popPhase(iters);
    raisePhase(iters, 0);
    raisePhase(iters, 2);
    thunkPhase(iters);
    System.out.println("probe done iters=" + iters);
  }
}
"""


def _build_probe(tmp: Path, classes: Path) -> None:
    """Compile the embedded live-C2 hot-loop probe against built classes."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    src = tmp / "C2Probe.java"
    src.write_text(C2_PROBE)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(classes), "-d", str(classes), str(src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "probe javac failed:\n" + build.stderr[-4000:]


def _run_c2(classes: Path, iters: int) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = [java, "-Xverify:all", "-Xmx1g", "-Xms1g", "-XX:ActiveProcessorCount=4",
           "-Dghcjvm.fastRuntime=true",
           "-XX:+UnlockDiagnosticVMOptions", "-XX:+PrintInlining",
           "-cp", str(classes), "ghcjvm.rts.C2Probe", str(iters)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=C2_TIMEOUT)


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        java = _resolve_tool("java")
        javac = _resolve_tool("javac")
        self.assertIsNotNone(java, msg="java is required")
        self.assertIsNotNone(javac, msg="javac is required")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(NEW_CHECK.is_file(), msg="missing C2FreqInlineAuditCheck.java")
        self.assertTrue(STRESS_CHECK.is_file(),
                        msg="missing PerfCatchUnwindStressCheck.java")


class RegressionTests(unittest.TestCase):
    def test_lane_scope_freeze(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git; scope-freeze comparison skipped")
            return
        assert touched is not None
        names = sorted(t.split()[-1] for t in touched)
        print("touched: " + str(names))
        for name in names:
            self.assertIn(
                name, LANE_FILES,
                msg=f"out-of-lane edit {name}; lane owns exactly {LANE_FILES}")

    def test_benchmarks_suite_untouched(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; benchmark freeze comparison skipped")
            return
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines() if ln.strip()]
        self.assertEqual(touched, [], msg=f"benchmarks/suite touched: {touched}")

    def test_no_new_flags_in_lane(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; flag comparison skipped")
            return
        proc = subprocess.run(
            ["git", "diff", "--",
             "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
             "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git diff failed")
        added = [ln for ln in (proc.stdout or "").splitlines() if ln.startswith("+")]
        for ln in added:
            self.assertNotIn("getProperty", ln,
                             msg=f"new flag read in lane diff: {ln[:160]}")

    def test_no_benchmark_special_casing(self) -> None:
        if not _git_ok():
            self.skipTest("no .git; special-case comparison skipped")
            return
        proc = subprocess.run(
            ["git", "diff", "--",
             "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
             "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java",
             "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git diff failed")
        for ln in (proc.stdout or "").splitlines():
            if not ln.startswith("+"):
                continue
            self.assertIsNone(
                BENCH_RE.search(ln),
                msg=f"benchmark-named content in lane diff: {ln[:160]}")

    def test_no_weakened_existing_assertions(self) -> None:
        touched = _touched_java_files()
        if touched is None:
            self.skipTest("no .git; assertion comparison skipped")
            return
        assert touched is not None
        for t in touched:
            name = t.split()[-1]
            if name == "jvm/compiler/test/ghcjvm/compiler/C2FreqInlineAuditCheck.java":
                continue
            self.assertFalse(
                name.startswith("jvm/rts/test/") or name.startswith("jvm/compiler/test/"),
                msg=f"existing test edited {name}; only the new check may be added")


class PositiveTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="c2inlineaudit")
        cls.classes = _build_checks(Path(cls._tmp.name))

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_audit_check_default_mode(self) -> None:
        proc = _run(self.classes, "ghcjvm.compiler.C2FreqInlineAuditCheck", [])
        print("audit-default tail: " + (proc.stdout or "")[-600:])
        self.assertEqual(proc.returncode, 0,
                         msg="audit check failed (default):\n" + (proc.stdout or "")[-2000:]
                         + (proc.stderr or "")[-2000:])

    def test_audit_check_counters_mode(self) -> None:
        proc = _run(self.classes, "ghcjvm.compiler.C2FreqInlineAuditCheck", [],
                    FAST_FLAGS)
        print("audit-counters tail: " + (proc.stdout or "")[-600:])
        self.assertEqual(proc.returncode, 0,
                         msg="audit check failed (counters):\n" + (proc.stdout or "")[-2000:]
                         + (proc.stderr or "")[-2000:])

    def test_audit_check_cli_misuse(self) -> None:
        proc = _run(self.classes, "ghcjvm.compiler.C2FreqInlineAuditCheck", ["bogus"])
        self.assertEqual(proc.returncode, 2, msg="CLI misuse must exit 2")

    def test_live_c2_no_owned_hot_method_too_big(self) -> None:
        tmp = Path(self._tmp.name)
        _build_probe(tmp, self.classes)
        proc = _run_c2(self.classes, 30000)
        out = (proc.stdout or "") + (proc.stderr or "")
        self.assertEqual(proc.returncode, 0, msg="C2 probe failed:\n" + out[-2000:])
        for marker in ("spin done", "catchPop ok=30000",
                       "catchRaise masks=0 ok=30000",
                       "catchRaise masks=2 ok=30000",
                       "thunkEnter ok=30000", "probe done iters=30000"):
            self.assertIn(marker, out, msg=f"missing probe marker {marker}")
        owned_hot = [ln for ln in out.splitlines()
                     if "hot method too big" in ln and OWNED_RE.search(ln)]
        self.assertEqual(owned_hot, [],
                         msg=f"owned hot-method-too-big remains:\n" + "\n".join(owned_hot[:10]))
        pre_fix = [ln for ln in out.splitlines()
                   if ("576 bytes" in ln or "455 bytes" in ln or "476 bytes" in ln)
                   and "ScanSlow" in ln and "failed to inline" in ln]
        self.assertEqual(pre_fix, [],
                         msg="pre-fix scan-slow refusal remains:\n" + "\n".join(pre_fix[:10]))
        inlined = [ln for ln in out.splitlines()
                   if "inline (hot)" in ln
                   and ("ScanSlow" in ln or "checkCatchGeometry" in ln
                        or "scanAboveRun" in ln or "unwindAboveCatchFramesSlow" in ln)]
        self.assertTrue(inlined,
                        msg="scan-slow family never inlined hot; log tail:\n" + out[-2000:])


if __name__ == "__main__":
    unittest.main()
