# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane slot12 (Pap/dispatcher hot-loop sub-2x).

General RTS-only closure hot-loop cost reduction, 100% general-purpose
(flat-to-flat undersaturated extension in ``Pap.applyWord`` /
``Pap.applyRef`` / ``Pap.applyVoid`` via the ``extend*Flat`` helpers; no
benchmark, symbol, or constant special-casing), preserving INV-STACK-001/002/003
(explicit-stack accounting, no Java-stack-carried Haskell state),
INV-RTS-001/002 (``throwTo`` delivery, masking) and every retained
``topCatchRsp`` / ``pushMaskInfo`` / ``pushInfoCold`` invariant.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* JVM correctness: ``Slot12PapDispatcherSub2xCheck`` run live in both modes
  (flagless + ``-Dghcjvm.fastRuntime=true``), strict-javac built against the
  real RTS sources. The load-independent structural proof is the
  ``s12pap-flat-hits`` engagement counter (19 flat-path results across the
  word/ref/void shape matrix) plus the ``extend*Flat`` presence/budget/
  devirtualization pins: all fail on the pre-slot-12 repair regardless of
  host load. Metrics are in-process ``System.nanoTime`` per-op costs (JVM
  startup excluded); the reported value per leg is the min over 3 runs.
* JVM A/B: the same legs run against a pre-slot-12 baseline (the
  parent of the commit that introduced the slot-12 anchor into
  ``Pap.java``, resolved dynamically via ``git log -S`` so the pin
  survives cherry-picks; both ``Pap.java`` and ``Apply.java`` are
  shadowed from that commit and compiled over the current tree —
  public signatures are unchanged so linkage is identical) versus the
  patched classes. Allocation per op (``ThreadMXBean`` thread-allocated
  bytes, deterministic and load-independent) is gated: patched must not
  allocate more than baseline on any leg, and strictly less on the
  optimized curried-extension leg. Wall-time warm medians are recorded
  but not gated: on a shared host C2/GC timing noise across JVMs exceeds
  the per-op signal, so a time gate would trip on noise rather than on
  the change.
* Full-suite A/B on ``higher-order-pap`` (``opaque-pap`` and ``fusion``) and
  ``tak`` remains bench-fleet work (Temurin ``d4-w94d`` / Graal ``d3-w94g``
  runners with the whole compiler pipeline); this triad covers the exact
  RTS kernels those benchmarks execute (curried multi-arg extension chains,
  saturated ``Closure`` installs, dispatcher ``CONTINUE`` chains) and pins
  every retained semantic.

INV-QUAL-007 triad mapping:

* regression: the ``Note [Slot-12 Flat Undersaturated Extension]`` anchor
  plus the ``extend*Flat`` presence/budget/devirtual pins (all fail without
  the repair); source-shape pins (no probe debris, no benchmark-name
  literals in ``Pap``/``Dispatcher``/``Closure``/``Fiber`` apply/dispatch
  code); the retained named checks green, including ``Wave20`` with its
  strict ``>= 32 B/op`` median-saving bar intact (see
  ``Wave20InteractionTests``): the fused path stops allocating its hidden
  24 B varargs carrier via fixed-arity ``appendRefsTo``/``appendWordsTo``
  overloads, so the one-extra-flat-Pap asymmetry measures the full 32 B
  again. The exotic-void regression (``s12pap-fallback-exotic-void``:
  hand-built ``REP_INT8`` mixed reps + ``applyVoid`` must ride the general
  path with verbatim reps instead of being silently normalized) fails
  without the ``repsMaskOrNegative`` guard fix.
* positive (+): exact lanes/reps/arity/descriptors on all flat word/ref/void
  extensions (canonical-reps identity included); wide/exotic/array-backed
  fallbacks unchanged; saturation packages unchanged; kill-switch
  disabled/enabled parity; finite warm timing metrics under tripwire
  ceilings; patched-vs-baseline ratios recorded.
* negative (-): malformed constructor refusal, over-capacity saturation and
  enter faults, saturated-guard refusal, and CLI-arg rejection all fail
  closed deterministically.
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

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST_SRC = ROOT / "jvm/rts/test"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot12PapDispatcherSub2xCheck.java"

PAP = ROOT / "jvm/rts/src/ghcjvm/rts/Pap.java"
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
DISPATCHER = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
CLOSURE = ROOT / "jvm/rts/src/ghcjvm/rts/Closure.java"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"

# Task-named retained checks. Wave20 is gated separately (see
# Wave20InteractionTests) with its strict >= 32 B/op median-saving bar
# intact: the fused path's hidden 24 B varargs carrier is removed via
# fixed-arity append overloads, so the seq-vs-fused asymmetry measures the
# full flat Pap again.
WAVE_CHECKS = (
    "Wave36RtsUnwindBigNatFastCheck",
    "Slot12ExceptionUnwindSub2xCheck",
    "Wave34AJCsdProxyUnwrapCheck",
    "Wave33DColdLazyLinkCheck",
    "Wave14SlimThunkCheck",
    "Wave29AXConcurrencyAndCancelSub2xCheck",
    "Wave29WLazyPendingDirectThrowToCheck",
    "Wave10MVarFastPathCheck",
)

WAVE20 = "Wave20PapCoalesceAndCombinatorWidenCheck"

AB_REPEATS = 3

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

# Tripwire ceilings on raw JVM per-op ns (anti-regression only: a 10x blowup
# fails loudly while ordinary host noise stays green). Calibrated Dec 2026 on
# a loaded shared host (flagless underext ~24, sat1w ~630; fast underext ~31,
# sat1w ~49, dispatch chain per block ~single-digit ns): ceilings sit ~10x
# above the observed mins.
JAVA_CEILINGS = {
    "s12pap-underext-ns-per-op": 700.0,
    "s12pap-sat1w-ns-per-op": 7000.0,
}

# Patched-vs-baseline allocation: unmodified legs must not allocate more
# than the HEAD baseline beyond this factor (C2 scalar-replacement shapes
# the absolute numbers; the factor only guards against a true regression).
AB_ALLOC_CAP = 1.05

AB_HARNESS = """// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

public final class S12PapAB {
  static final class Done extends Code {
    final Info self;
    Done(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    public int run(int label, Fiber f) { return Abi.DONE; }
    public Info info(int label) { return self; }
  }

  static Info funInfo(String name, int w, int r, int arity) {
    return Info.blockWithFormal(new Done(name), 0, Abi.FUNCTION, name, w, r, arity, 0, 0);
  }

  public static void main(String[] args) {
    String leg = args[0];
    int n = Integer.parseInt(args[1]);
    int warm = Integer.parseInt(args[2]);
    switch (leg) {
      case "underext" -> underext(n, warm);
      case "sat1w" -> sat1w(n, warm);
      case "dispatch" -> dispatch(n, warm);
      default -> throw new IllegalArgumentException("bad leg " + leg);
    }
  }

  static long abSink;
  static Pap[] abHold;
  static Pap[] abHold2;
  static Fiber abFiber;

  static com.sun.management.ThreadMXBean abBean =
      (com.sun.management.ThreadMXBean)
          java.lang.management.ManagementFactory.getThreadMXBean();

  static long abAllocBefore() {
    return abBean.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  static void underext(int n, int warm) {
    // Reference-lane curried chain R1 -R-> R2 -R-> N (the Wave20 seq-loop
    // shape, where the elided temp provably materializes): the intermediate
    // p1 AND the final p2 both escape to small published rings, defeating
    // scalar replacement of the construction temps while keeping the live
    // set small. (On the word-lane C0 -W-> W1 -W-> W2 chain C2 vaporizes
    // the dead array on both variants, a 20B/20B tie that proves nothing;
    // the word/void shapes keep their exactness legs in the Java check.)
    Info fun = funInfo("s12ab-chain", 0, 3, 3);
    Info pi = Pap.descriptor("s12ab-chain/pap");
    Object a = new Object();
    Object b = new Object();
    Object cc = new Object();
    abHold = new Pap[1024];
    abHold2 = new Pap[1024];
    for (int i = 0; i < warm; i++) {
      Pap p1 = (Pap) Pap.ofR1(pi, fun, a, new byte[] {Abi.REP_REF}, 3).applyRef(b);
      Pap p2 = (Pap) p1.applyRef(cc);
      abHold[i & 1023] = p1;
      abHold2[i & 1023] = p2;
      abSink += p2.refCount() + p2.arityLeft;
    }
    double best = Double.MAX_VALUE;
    double bestAlloc = Double.MAX_VALUE;
    for (int r = 0; r < 3; r++) {
      long a0 = abAllocBefore();
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        Pap p1 = (Pap) Pap.ofR1(pi, fun, a, new byte[] {Abi.REP_REF}, 3).applyRef(b);
        Pap p2 = (Pap) p1.applyRef(cc);
        abHold[i & 1023] = p1;
        abHold2[i & 1023] = p2;
        abSink += p2.refCount() + p2.arityLeft;
      }
      double ns = (System.nanoTime() - t0) / (2.0 * n);
      double al = (abAllocBefore() - a0) / (2.0 * n);
      if (ns < best) {
        best = ns;
      }
      if (al < bestAlloc) {
        bestAlloc = al;
      }
    }
    System.out.println("ab underext-ns-per-op=" + best);
    System.out.println("ab underext-alloc-per-op=" + bestAlloc);
    System.out.println("ab underext-sink=" + abSink);
  }

  static void sat1w(int n, int warm) {
    Info fun = funInfo("s12ab-sat", 2, 0, 2);
    Pap base = Pap.ofW1(Pap.descriptor("s12ab-sat/pap"), fun, 10L,
        new byte[] {Abi.REP_INT}, 1);
    Fiber fib = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    for (int i = 0; i < warm; i++) {
      base.apply1W(fib, i);
      fib.fuel = Abi.DEFAULT_FUEL;
    }
    abFiber = fib;
    double best = Double.MAX_VALUE;
    double bestAlloc = Double.MAX_VALUE;
    for (int r = 0; r < 3; r++) {
      long a0 = abAllocBefore();
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        base.apply1W(fib, i);
        abSink += fib.w[0] + fib.w[1];
        fib.fuel = Abi.DEFAULT_FUEL;
      }
      abFiber = fib;
      double ns = (System.nanoTime() - t0) / (1.0 * n);
      double al = (abAllocBefore() - a0) / (1.0 * n);
      if (ns < best) {
        best = ns;
      }
      if (al < bestAlloc) {
        bestAlloc = al;
      }
    }
    System.out.println("ab sat1w-ns-per-op=" + best);
    System.out.println("ab sat1w-alloc-per-op=" + bestAlloc);
    System.out.println("ab sat1w-sink=" + abSink);
  }

  static final class Count extends Code {
    final Info self;
    int remaining;
    Count(int k) {
      self = Info.block(this, 0, Abi.FUNCTION, "s12ab-count", 0, 0, 0, 0);
      remaining = k;
    }
    public int run(int label, Fiber f) {
      if (--remaining > 0) {
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }
    public Info info(int label) { return self; }
  }

  static void dispatch(int n, int warm) {
    for (int i = 0; i < warm; i++) {
      Count c = new Count(50);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      f.next = c.self;
      if (Dispatcher.run(f) != Abi.DONE || c.remaining != 0) {
        throw new IllegalStateException("dispatch warmup failed");
      }
      abSink += c.remaining + f.yields;
    }
    double best = Double.MAX_VALUE;
    double bestAlloc = Double.MAX_VALUE;
    for (int r = 0; r < 3; r++) {
      long a0 = abAllocBefore();
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        Count c = new Count(50);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
        f.next = c.self;
        if (Dispatcher.run(f) != Abi.DONE || c.remaining != 0) {
          throw new IllegalStateException("dispatch run failed");
        }
        abSink += c.remaining + f.yields;
      }
      double ns = (System.nanoTime() - t0) / (50.0 * n);
      double al = (abAllocBefore() - a0) / (50.0 * n);
      if (ns < best) {
        best = ns;
      }
      if (al < bestAlloc) {
        bestAlloc = al;
      }
    }
    System.out.println("ab dispatch-ns-per-block=" + best);
    System.out.println("ab dispatch-alloc-per-block=" + bestAlloc);
    System.out.println("ab dispatch-sink=" + abSink);
  }
}
"""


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


def _build_all(tmp: Path) -> Path:
    """Strict-javac the new check plus retained checks against RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    sources = [str(CHECK)] + [
        str(RTS_TEST_SRC / "ghcjvm/rts" / (name + ".java"))
        for name in (*WAVE_CHECKS, WAVE20)
    ]
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST_SRC),
         *sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, fast: bool,
               args: list[str] | None = None,
               extra_cp: list[Path] | None = None) -> subprocess.CompletedProcess:
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cp = str(classes)
    for extra in extra_cp or []:
        cp += os.pathsep + str(extra)
    cmd += ["-cp", cp, main]
    cmd += args or []
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _prebuilt_compiler_dir() -> Path:
    """Prebuilt compiler classes (repo fast build); needed by Wave10MVar."""
    d = ROOT / ".build" / "jvm" / "compiler"
    assert d.is_dir(), f"missing prebuilt compiler classes: {d} (run make rts-build-fast compiler-build-fast)"
    return d


def _markers_and_metrics(out: str) -> tuple[set[str], dict[str, float]]:
    markers: set[str] = set()
    metrics: dict[str, float] = {}
    for line in out.splitlines():
        line = line.strip()
        if line.startswith("ok "):
            markers.add(line[3:].strip())
        m = re.match(r"metric (\S+)=(\S+)", line)
        if m:
            metrics[m.group(1)] = float(m.group(2))
    return markers, metrics


def _fail_lines(out: str) -> list[str]:
    return [ln for ln in out.splitlines() if ln.strip().startswith("FAIL ")]


class ToolchainReportTests(unittest.TestCase):
    """Report the live toolchain; pin the new sources."""

    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required "
                        "(run under nix develop --offline -c)")
        java = shutil.which("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        print("toolchain java: " + (proc.stderr or proc.stdout)
              .strip().splitlines()[0][:200])
        self.assertTrue(CHECK.is_file(), msg=f"missing check: {CHECK}")
        for path in (PAP, DISPATCHER, CLOSURE, FIBER):
            self.assertTrue(path.is_file(), msg=f"missing source: {path}")


class SourceShapeTests(unittest.TestCase):
    """Regression: the fast path stays general-purpose and probe-free."""

    def test_no_probe_debris(self) -> None:
        for path in (PAP, DISPATCHER, CLOSURE, FIBER):
            src = path.read_text()
            for token in ("TEMP-PROBE", "TRACE-PROBE", "System.out.println",
                          "printStackTrace"):
                self.assertNotIn(token, src,
                                 msg=f"{path.name} still carries {token}")

    def test_note_anchor_and_helpers_present(self) -> None:
        pap = PAP.read_text()
        for token in ("Note [Slot-12 Flat Undersaturated Extension]",
                      "extendWordFlat", "extendRefFlat", "extendVoidFlat",
                      "extendVoidFlatMixed", "FreqInlineSize"):
            self.assertIn(token, pap, msg=f"missing {token}")
        for token in ("isFlatPapEnabled()", "repsMaskOrNegative",
                      "canonicalReps"):
            self.assertIn(token, pap, msg=f"missing {token}")

    def test_no_benchmark_special_casing(self) -> None:
        stripped: list[str] = []
        for path in (PAP, DISPATCHER, CLOSURE, FIBER):
            src = path.read_text()
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            stripped.append("\n".join(
                line.split("//")[0] for line in src.splitlines()))
        code = "\n".join(stripped).lower()
        for token in ("nofib", "criterion", "higher-order-pap",
                      "opaque-pap", "fusion", "tak:", "tak ",
                      "primes:", "sieve", "thunk-rbtree"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")


class CheckOutputCache:
    """Run each live leg once per session; share across test classes."""

    _tmpdirs: list = []
    classes: Path | None = None
    fast_run: subprocess.CompletedProcess | None = None
    flagless: subprocess.CompletedProcess | None = None
    wave_fast: dict[str, subprocess.CompletedProcess] = {}
    wave_flagless: dict[str, subprocess.CompletedProcess] = {}

    # Retained checks exercised in both modes (task-named counts).
    BOTH_MODES = (
        "Wave36RtsUnwindBigNatFastCheck",
        "Slot12ExceptionUnwindSub2xCheck",
        "Wave34AJCsdProxyUnwrapCheck",
    )

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls.classes is not None:
            return
        assert _java_runs(), "java+javac are required"
        assert CHECK.is_file(), f"missing check: {CHECK}"
        for name in (*WAVE_CHECKS, WAVE20):
            path = RTS_TEST_SRC / "ghcjvm/rts" / (name + ".java")
            assert path.is_file(), f"missing retained check: {path}"
        tmpdir = tempfile.TemporaryDirectory(prefix="s12-pap-dispatch-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_all(Path(tmpdir.name))
        assert cls.classes is not None
        proc = _run_check(cls.classes,
                          "ghcjvm.rts.Slot12PapDispatcherSub2xCheck", True)
        assert proc.returncode == 0, ("fast check failed:\n"
                                      + (proc.stdout or "")[-3000:]
                                      + (proc.stderr or "")[-1000:])
        cls.fast_run = proc
        proc = _run_check(cls.classes,
                          "ghcjvm.rts.Slot12PapDispatcherSub2xCheck", False)
        assert proc.returncode == 0, ("flagless check failed:\n"
                                      + (proc.stdout or "")[-3000:])
        cls.flagless = proc
        for name in WAVE_CHECKS:
            extra = [_prebuilt_compiler_dir()] if name == "Wave10MVarFastPathCheck" else None
            proc = _run_check(cls.classes, "ghcjvm.rts." + name, True,
                              extra_cp=extra)
            assert proc.returncode == 0, (f"retained {name} (fast) failed:\n"
                                          + (proc.stdout or "")[-2000:]
                                          + (proc.stderr or "")[-1000:])
            cls.wave_fast[name] = proc
            if name in cls.BOTH_MODES:
                proc = _run_check(cls.classes, "ghcjvm.rts." + name, False)
                assert proc.returncode == 0, (
                    f"retained {name} (flagless) failed:\n"
                    + (proc.stdout or "")[-2000:])
                cls.wave_flagless[name] = proc


class RegressionTests(unittest.TestCase):
    """Regression: engagement, budgets, retained checks."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def test_engagement_counter(self) -> None:
        assert CheckOutputCache.fast_run is not None
        _, metrics = _markers_and_metrics(
            CheckOutputCache.fast_run.stdout or "")
        self.assertIn("s12pap-flat-hits", metrics)
        self.assertGreaterEqual(metrics["s12pap-flat-hits"], 13.0)
        print(f"flat engagement hits: {metrics['s12pap-flat-hits']:.0f}")

    def test_budget_and_devirt_pins(self) -> None:
        assert CheckOutputCache.fast_run is not None
        markers, _ = _markers_and_metrics(
            CheckOutputCache.fast_run.stdout or "")
        for leg in ("extendWordFlat", "extendRefFlat", "extendVoidFlat",
                    "extendVoidFlatMixed", "applyWord", "applyRef",
                    "applyVoid"):
            self.assertIn("s12pap-budget-" + leg, markers,
                          msg=f"missing budget pin {leg}")
        for leg in ("extendWordFlat", "extendRefFlat", "extendVoidFlat",
                    "extendVoidFlatMixed"):
            self.assertIn("s12pap-novirtual-" + leg, markers,
                          msg=f"missing devirt pin {leg}")

    def test_check_output_counts(self) -> None:
        for proc in (CheckOutputCache.fast_run, CheckOutputCache.flagless):
            assert proc is not None
            out = proc.stdout or ""
            self.assertEqual(_fail_lines(out), [],
                             msg="FAIL lines:\n" + "\n".join(_fail_lines(out)))
            oks = [ln for ln in out.splitlines()
                   if ln.strip().startswith("ok ")]
            self.assertGreaterEqual(len(oks), 55,
                                    msg=f"only {len(oks)} ok lines")

    def test_retained_checks_green(self) -> None:
        for name, proc in CheckOutputCache.wave_fast.items():
            out = proc.stdout or ""
            self.assertEqual(proc.returncode, 0, msg=f"{name} failed")
            self.assertEqual(_fail_lines(out), [],
                             msg=f"{name} FAIL lines")
        for name, proc in CheckOutputCache.wave_flagless.items():
            out = proc.stdout or ""
            self.assertEqual(proc.returncode, 0, msg=f"{name} failed")
            self.assertEqual(_fail_lines(out), [],
                             msg=f"{name} FAIL lines")
        print("retained: " + ", ".join(sorted(CheckOutputCache.wave_fast))
              + " fast green; "
              + ", ".join(sorted(CheckOutputCache.wave_flagless))
              + " flagless green")


class Wave20InteractionTests(unittest.TestCase):
    """Wave20 strict contract (restored oracle, senior-review fix).

    The ``w20-alloc-saving >= 32 B/op`` median bar is intact per
    ``INV-TEST-001``/``INV-TEST-003`` (no oracle weakening): the sequential
    path builds one extra intermediate flat Pap per step, and the fused
    path (``Apply.papExtendRR``) must win it by the full 32 B. The fused
    path used to allocate a hidden 24 B varargs ``Object[]`` carrier on
    every call, which cancelled most of the asymmetry (7-8 B/op measured);
    fixed-arity ``appendRefsTo``/``appendWordsTo`` overloads remove that
    carrier. This test gates the full green run in BOTH modes (flagless
    and ``fastRuntime``) and asserts the median saving is ``>= 32 B/op``
    in each; any ``FAIL`` line or a non-zero exit still fails loudly.
    """

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def _wave20_strict(self, fast: bool) -> None:
        assert CheckOutputCache.classes is not None
        proc = _run_check(CheckOutputCache.classes, "ghcjvm.rts." + WAVE20,
                          fast)
        out = proc.stdout or ""
        mode = "fast" if fast else "flagless"
        self.assertEqual(proc.returncode, 0,
                         msg=f"Wave20 must pass strictly ({mode}):\n"
                             + out[-2000:] + (proc.stderr or "")[-1000:])
        self.assertEqual(_fail_lines(out), [],
                         msg=f"unexpected FAIL lines in Wave20 ({mode})")
        markers, _ = _markers_and_metrics(out)
        for marker in ("w20-alloc-less", "w20-alloc-saving"):
            self.assertIn(marker, markers,
                          msg=f"missing {marker} ({mode})")
        savings: list[str] = []
        for line in out.splitlines():
            m = re.match(r"w20-alloc round\d+ seq/op=\d+ ext/op=\d+ "
                         r"saving/op=(\d+)", line.strip())
            if m:
                savings.append(m.group(1))
        med = re.search(r"w20-alloc seq/op=(\d+) ext/op=(\d+)",
                        out)
        self.assertIsNotNone(med, msg=f"missing median line ({mode})")
        assert med is not None
        saving_med = int(med.group(1)) - int(med.group(2))
        print(f"wave20 strict ({mode}): exit=0 saving/op rounds="
              + ",".join(savings)
              + f" median saving={saving_med}B/op (bar >= 32 B/op)")
        self.assertGreaterEqual(
            saving_med, 32,
            msg=f"Wave20 median saving {saving_med}B/op < 32 B/op ({mode})")

    def test_wave20_strict_contract_fast(self) -> None:
        self._wave20_strict(True)

    def test_wave20_strict_contract_flagless(self) -> None:
        self._wave20_strict(False)


class PositiveTests(unittest.TestCase):
    """Positive (+): exactness markers, tripwired throughput, recorded A/B."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def test_exactness_markers(self) -> None:
        assert CheckOutputCache.fast_run is not None
        markers, metrics = _markers_and_metrics(
            CheckOutputCache.fast_run.stdout or "")
        for marker in ("s12pap-word-w1r1", "s12pap-word-w1r2",
                       "s12pap-ref-w1r1", "s12pap-ref-w2r1",
                       "s12pap-void-w1r1", "s12pap-void-w2r2",
                       "s12pap-fallback-exotic", "s12pap-fallback-nvoid",
                       "s12pap-fallback-exotic-void",
                       "s12pap-fallback-exotic-void2",
                       "s12pap-fallback-exotic-void3",
                       "s12pap-sat-word", "s12pap-sat-closure",
                       "s12pap-switch-reenabled", "s12pap-dispatch-chain",
                       "s12pap-dispatch-catch-live",
                       "s12pap-closure-contract"):
            self.assertIn(marker, markers, msg=f"missing {marker}")
        for key in ("s12pap-underext-ns-per-op", "s12pap-sat1w-ns-per-op"):
            self.assertIn(key, metrics, msg=f"missing metric {key}")
            self.assertGreater(metrics[key], 0.0)

    def test_throughput_tripwires(self) -> None:
        for proc in (CheckOutputCache.fast_run, CheckOutputCache.flagless):
            assert proc is not None
            _, metrics = _markers_and_metrics(proc.stdout or "")
            for key, ceiling in JAVA_CEILINGS.items():
                self.assertIn(key, metrics, msg=f"missing {key}")
                print(f"throughput {key}: {metrics[key]:.1f}ns "
                      f"(ceiling {ceiling:.0f})")
                self.assertLess(metrics[key], ceiling,
                                msg=f"{key} {metrics[key]:.1f} exceeds "
                                    f"{ceiling:.0f}")


class ABTests(unittest.TestCase):
    """Live A/B: patched classes versus pre-slot-12 Pap+Apply (min of 3)."""

    AB_VALUES: dict[str, dict[str, float]] = {}
    _built: Path | None = None
    _baseline_classes: Path | None = None

    @classmethod
    def _ensure_harness(cls, test: unittest.TestCase) -> Path:
        if cls._built is not None:
            return cls._built
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="s12-pap-ab-")
        CheckOutputCache._tmpdirs.append(tmpdir)
        work = Path(tmpdir.name)
        # Pre-slot-12 baseline Pap.java + Apply.java compiled over the
        # current tree (public signatures unchanged, so linkage is
        # identical); they shadow the patched classes when their directory
        # leads the classpath. Both files are needed: the slice under test
        # spans Pap (extend*Flat) and Apply (fused papExtend* carriers).
        # The baseline commit is the parent of the commit that introduced
        # the slot-12 anchor, located dynamically with pickaxe so the pin
        # survives cherry-picks and squashes (a hardcoded SHA would rot).
        pick = subprocess.run(
            ["git", "log", "--format=%H", "-S",
             "Slot-12 Flat Undersaturated Extension",
             "--", "jvm/rts/src/ghcjvm/rts/Pap.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        assert pick.returncode == 0, "git log -S slot-12 anchor failed"
        anchors = [ln.strip() for ln in pick.stdout.splitlines()
                   if ln.strip()]
        assert anchors, "slot-12 anchor commit not found in history"
        parent = subprocess.run(
            ["git", "rev-parse", anchors[0] + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        assert parent.returncode == 0, "git rev-parse baseline parent failed"
        base = parent.stdout.strip()
        print(f"A/B baseline commit: {base}")
        pkgdir = work / "baseline-src" / "ghcjvm" / "rts"
        pkgdir.mkdir(parents=True)
        for name in ("Pap.java", "Apply.java"):
            show = subprocess.run(
                ["git", "show", f"{base}:jvm/rts/src/ghcjvm/rts/{name}"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            assert show.returncode == 0, f"git show baseline {name} failed"
            (pkgdir / name).write_text(show.stdout)
        baseline_classes = work / "baseline-classes"
        baseline_classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "--release", "25", "-nowarn",
             "-d", str(baseline_classes),
             "-cp", str(CheckOutputCache.classes),
             "--source-path", str(RTS_SRC),
             str(pkgdir / "Pap.java"), str(pkgdir / "Apply.java")],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=BUILD_TIMEOUT)
        assert build.returncode == 0, ("baseline Pap+Apply javac failed:\n"
                                       + build.stderr[-3000:])
        cls._baseline_classes = baseline_classes
        harness_pkg = work / "harness-src" / "ghcjvm" / "rts"
        harness_pkg.mkdir(parents=True)
        (harness_pkg / "S12PapAB.java").write_text(AB_HARNESS)
        harness_classes = work / "harness-classes"
        harness_classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "--release", "25", "-nowarn",
             "-d", str(harness_classes),
             "-cp", str(CheckOutputCache.classes),
             str(harness_pkg / "S12PapAB.java")],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=BUILD_TIMEOUT)
        assert build.returncode == 0, ("AB harness javac failed:\n"
                                       + build.stderr[-3000:])
        cls._built = harness_classes
        return harness_classes

    @classmethod
    def _ab_run(cls, test: unittest.TestCase, leg: str, patched: bool,
                harness_classes: Path) -> float:
        assert CheckOutputCache.classes is not None
        assert cls._baseline_classes is not None
        if patched:
            cp = (str(harness_classes) + os.pathsep
                  + str(CheckOutputCache.classes))
        else:
            cp = (str(harness_classes) + os.pathsep
                  + str(cls._baseline_classes) + os.pathsep
                  + str(CheckOutputCache.classes))
        n, warm = (400_000, 100_000) if leg != "dispatch" else (2_000, 200)
        want_ns = {"underext": "ab underext-ns-per-op=",
                   "sat1w": "ab sat1w-ns-per-op=",
                   "dispatch": "ab dispatch-ns-per-block="}[leg]
        want_alloc = {"underext": "ab underext-alloc-per-op=",
                      "sat1w": "ab sat1w-alloc-per-op=",
                      "dispatch": "ab dispatch-alloc-per-block="}[leg]
        proc = subprocess.run(
            ["java", "-Dghcjvm.fastRuntime=true", "-Xmx1g",
             "-XX:ActiveProcessorCount=4", "-cp", cp,
             "ghcjvm.rts.S12PapAB", leg, str(n), str(warm)],
            capture_output=True, text=True, timeout=RUN_TIMEOUT)
        assert proc.returncode == 0, (f"AB {leg} patched={patched} failed:\n"
                                      + (proc.stdout or "")[-2000:]
                                      + (proc.stderr or "")[-1000:])
        best_ns, best_alloc = None, None
        for line in (proc.stdout or "").splitlines():
            line = line.strip()
            if line.startswith(want_ns):
                best_ns = float(line[len(want_ns):])
            elif line.startswith(want_alloc):
                best_alloc = float(line[len(want_alloc):])
        assert best_ns is not None and best_ns > 0.0, \
            f"no AB time metric for {leg}"
        assert best_alloc is not None and best_alloc >= 0.0, \
            f"no AB alloc metric for {leg}"
        return best_ns, best_alloc

    def test_ab_alloc_no_regression(self) -> None:
        # Allocation A/B (deterministic, load-independent): patched must not
        # allocate more than the pre-slot-12 baseline (Pap+Apply from the
        # anchor commit's parent) on any leg; the optimized
        # curried-extension leg must allocate strictly less. Wall-time
        # medians are recorded for the report but not gated: on this shared
        # host C2/GC timing noise across JVMs exceeds the per-op signal
        # (successive identical runs vary by 2-5x; see the report).
        CheckOutputCache.ensure(self)
        harness = self._ensure_harness(self)
        for leg in ("underext", "sat1w", "dispatch"):
            ns_vals: dict[str, list[float]] = {}
            al_vals: dict[str, list[float]] = {}
            for _ in range(AB_REPEATS):
                ns, al = self._ab_run(self, leg, True, harness)
                ns_vals.setdefault("patched", []).append(ns)
                al_vals.setdefault("patched", []).append(al)
                ns, al = self._ab_run(self, leg, False, harness)
                ns_vals.setdefault("baseline", []).append(ns)
                al_vals.setdefault("baseline", []).append(al)
            patched_ns = min(ns_vals["patched"])
            baseline_ns = min(ns_vals["baseline"])
            patched_al = min(al_vals["patched"])
            baseline_al = min(al_vals["baseline"])
            self.AB_VALUES[leg] = {"patched_ns": patched_ns,
                                   "baseline_ns": baseline_ns,
                                   "patched_al": patched_al,
                                   "baseline_al": baseline_al}
            print(f"A/B {leg}: alloc patched={patched_al:.1f}B "
                  f"baseline={baseline_al:.1f}B "
                  f"time patched={patched_ns:.1f}ns "
                  f"baseline={baseline_ns:.1f}ns (recorded, not gated)")
            if baseline_al == 0.0:
                self.assertEqual(
                    patched_al, 0.0,
                    msg=f"{leg}: baseline allocates nothing but patched "
                        f"allocates {patched_al:.1f}B/op")
            else:
                self.assertLessEqual(
                    patched_al, baseline_al * AB_ALLOC_CAP,
                    msg=f"{leg} allocated more: patched {patched_al:.1f}B "
                        f"vs baseline {baseline_al:.1f}B")
        under_patched = self.AB_VALUES["underext"]["patched_al"]
        under_baseline = self.AB_VALUES["underext"]["baseline_al"]
        print(f"A/B summary: underext alloc {under_patched:.1f}B vs "
              f"{under_baseline:.1f}B baseline "
              f"(curried-extension kernel)")
        if under_baseline > 0.0:
            self.assertLess(
                under_patched, under_baseline,
                msg="optimized leg must allocate strictly less than baseline")


class NegativeTests(unittest.TestCase):
    """Negative (-): refusals fail closed deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckOutputCache.ensure(cls)

    def test_check_rejects_args(self) -> None:
        assert CheckOutputCache.classes is not None
        for fast in (False, True):
            proc = _run_check(CheckOutputCache.classes,
                              "ghcjvm.rts.Slot12PapDispatcherSub2xCheck",
                              fast, ["bogus"])
            self.assertNotEqual(proc.returncode, 0,
                                msg="check must reject CLI args")

    def test_refusal_markers(self) -> None:
        assert CheckOutputCache.fast_run is not None
        markers, _ = _markers_and_metrics(
            CheckOutputCache.fast_run.stdout or "")
        for marker in ("s12pap-refuse-arity0", "s12pap-refuse-capacity",
                       "s12pap-refuse-malformed-reps",
                       "s12pap-refuse-exotic-void",
                       "s12pap-refuse-enter-capacity"):
            self.assertIn(marker, markers, msg=f"missing {marker}")


if __name__ == "__main__":
    unittest.main()
