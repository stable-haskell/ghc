# SPDX-License-Identifier: Apache-2.0
"""NoFib runtime correctness triad: Post-Wave-44 ``118/118`` parity repairs.

INV-QUAL-007 triad for the four remaining runtime failure groups plus the
``real/maillist`` norm-cost diagnosis. Every group carries regression
(exact failing shape, fails before / passes after), positive (valid
boundary/real-corpus), and negative (refusal/adversarial, fail-closed)
coverage. All legs are hermetic (fixture trees under ``tmp_path``-style
temporary directories, no repo writes, no network); heavy legs touching
the real toolchain are gated on its presence and skipped otherwise.

* ``shootout/fasta`` norm ``output cap``: both sides emit the genuine
  ~76 MB workload (byte-identical prefixes) against the fixed 64 MiB
  per-stream ceiling. Fixed generally (no benchmark names, no sizes
  read from any Makefile): any timed fork ending with
  ``ended == 'output cap'`` doubles the ceiling (bounded by
  ``ADAPTIVE_OUTPUT_CAP_MAX``) and reruns the timed forks, so the
  byte-identity and golden verdicts compare complete outputs.
* ``real/maillist`` norm 120 s timeout vs fast pass: timeout-ended runs
  never trigger cap escalation (guarded by the negative leg below); the
  diagnosis (general file-IO path cost vs input size) is recorded with
  the repair.
* ``real/scs`` JVM ``status=1`` (``Ratio has zero denominator``),
  ``spectral/exact-reals`` and ``shootout/fannkuch-redux`` JVM
  ``status=4`` (``Con$C0`` vs ``Con$R3`` / ``copyAddrToAddr#`` span):
  general compiler/RTS/primop root-cause repairs with real-corpus
  regression coverage (extended below as each repair lands). Group B
  below lands the first scs-class repair (Ratio worker fast-path
  zero-denominator admission); Group C pins the fannkuch-redux
  span-refusal classification (fail-closed by design, Wave5-pinned at
  the RTS layer); the CCE root causes follow.
"""
from __future__ import annotations

import hashlib
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402
import jvm_sandbox  # noqa: E402


def make_cap_bench(directory: Path,
                   fast_opts: list[str] | None = None) -> "nofib.NofibBenchmark":
    """Minimal benchmark fixture: one ``Main.hs``, no stdin, no prog args."""
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "Main.hs").write_text(
        "module Main where\nmain :: IO ()\nmain = putStrLn \"cap-probe\"\n",
        encoding="utf-8")
    (directory / "Makefile").write_text(
        "PROG = cap-probe\n"
        "SRCS = Main.hs\n"
        f"FAST_OPTS = {' '.join(fast_opts or ['hello'])}\n"
        "NORM_OPTS = hello\n"
        "SLOW_OPTS = hello\n",
        encoding="utf-8")
    make = {"fast_opts": list(fast_opts or ["hello"]),
            "norm_opts": ["hello"], "slow_opts": ["hello"], "prog_args": [],
            "srcs": None, "excluded_srcs": [], "hc_opts": [],
            "stdin_file": None, "text": ""}
    return nofib.NofibBenchmark(
        category="imaginary", name="cap-probe", directory=directory,
        make=make)


def launch_record(status: int, stdout: bytes,
                  ended: str | None,
                  stderr: bytes = b"") -> jvm_sandbox.Record:
    return jvm_sandbox.Record(
        status=status, stdout=stdout, stderr=stderr, ended=ended,
        fatal_error_report=None)


class LaunchScript:
    """Ordered ``launch_program`` double capturing per-call ceilings.

    ``steps`` is a list of ``(status, stdout_fn, ended)`` triples (each
    call consumes the next step; the last step repeats) or
    ``(status, stdout_fn, ended, stderr)`` quadruples when the leg
    needs to pin stderr content. ``stdout_fn`` receives the call's
    ``cap`` so cap-hit payloads can be cap-sized.
    """

    def __init__(self, steps: list[tuple]):
        self._steps = list(steps)
        self.calls: list[dict] = []

    def __call__(self, argv, *, readable, stdin_path, run_cwd, timeout,
                 cpu_seconds, jdk, home, cap, sandbox_extra,
                 extra_env=None):
        self.calls.append({"cap": cap, "argv": list(argv)})
        index = min(len(self.calls) - 1, len(self._steps) - 1)
        step = self._steps[index]
        status, stdout_fn, ended = step[0], step[1], step[2]
        stderr = step[3] if len(step) > 3 else b""
        stdout = stdout_fn(cap) if callable(stdout_fn) else stdout_fn
        return launch_record(status, stdout, ended, stderr), 1.0


def run_fixture_bench(bench_dir: Path, work_root: Path,
                      launcher: LaunchScript) -> dict:
    """Run ``run_benchmark`` on the fixture with compiled sides mocked in."""
    bench = make_cap_bench(bench_dir)
    home = work_root / "home"
    home.mkdir(parents=True, exist_ok=True)

    def _ok_native(ghc, plan, extra_flags, hc_opts, out_bin, obj_dir,
                   timeout):
        out_bin.parent.mkdir(parents=True, exist_ok=True)
        out_bin.write_bytes(b"native")
        return {"status": "ok", "wall_ns": 1}

    def _ok_jvm(driver, bench_id, plan, extra_flags, build_dir, out_jar,
                timeout, hc_opts, frontend_cotune=None):
        build_dir.mkdir(parents=True, exist_ok=True)
        out_jar.write_bytes(b"jvm")
        return {"status": "ok", "wall_ns": 1}

    with (mock.patch.object(nofib, "compile_native",
                            side_effect=_ok_native),
          mock.patch.object(nofib, "compile_jvm", side_effect=_ok_jvm),
          mock.patch.object(nofib, "native_readable",
                            side_effect=lambda binary: [Path(binary)]),
          mock.patch.object(nofib, "launch_program",
                            side_effect=launcher)):
        return nofib.run_benchmark(
            bench, speed="fast", forks=1, ghc="ghc", java="java",
            jdk=None, driver=None, work_root=work_root, home=home,
            run_timeout=120.0, compile_timeout=600.0, jvm_extra_flags=None,
            frontend_cotune=None, aot=None, keep_work=False,
            canary_state={"passed": True})


# ---------------------------------------------------------------------------
# Group A — fasta norm ``output cap``: adaptive ceiling escalation
# ---------------------------------------------------------------------------

def _cap_hit_payload(cap: int) -> bytes:
    """Cap-sized truncated prefix, mirroring the sandbox reader."""
    return b"f" * cap


class AdaptiveCapTests(unittest.TestCase):
    """Regression: genuine large outputs rerun under a doubled ceiling."""

    def test_both_sides_cap_hit_escalates_once_then_parity(self) -> None:
        """Exact Post-Wave-44 ``fasta`` norm shape (both sides truncated
        at 64 MiB with identical prefixes): the campaign reruns once at
        128 MiB and reaches byte-identical parity instead of blocking.
        """
        cap = nofib.NOFIB_OUTPUT_CAP
        full = b"g" * (cap + 1024)
        full_sha = hashlib.sha256(full).hexdigest()
        launcher = LaunchScript([
            (-9, _cap_hit_payload, "output cap"),
            (-9, _cap_hit_payload, "output cap"),
            (0, full, None),
            (0, full, None),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertTrue(record["ok"], record.get("blocker"))
        self.assertTrue(record["byte_identical"])
        self.assertEqual(record["output_cap_bytes"], 2 * cap)
        self.assertEqual(record["output_cap_escalations"], 1)
        # Two first-pass launches at the default ceiling, two reruns at
        # the doubled ceiling (canary skipped: non-numeric args).
        self.assertEqual(len(launcher.calls), 4)
        self.assertEqual([call["cap"] for call in launcher.calls],
                         [cap, cap, 2 * cap, 2 * cap])
        self.assertEqual(record["jvm_runs"][0]["stdout_sha256"], full_sha)

    def test_fitting_workload_never_reruns(self) -> None:
        """Positive: outputs under the ceiling run exactly once with the
        ceiling and record shape of a single pass."""
        full = b"h" * 1024
        launcher = LaunchScript([(0, full, None)])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertTrue(record["ok"], record.get("blocker"))
        self.assertEqual(record["output_cap_bytes"], nofib.NOFIB_OUTPUT_CAP)
        self.assertEqual(record["output_cap_escalations"], 0)
        self.assertEqual(len(launcher.calls), 2)

    def test_one_sided_cap_hit_still_repairs(self) -> None:
        """Positive: a one-sided genuine-large output (native emits past
        the ceiling, JVM fits) reruns and verifies byte-identically."""
        cap = nofib.NOFIB_OUTPUT_CAP
        small = b"s" * 512
        launcher = LaunchScript([
            (-9, _cap_hit_payload, "output cap"),
            (0, small, None),
            (0, small, None),
            (0, small, None),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertTrue(record["ok"], record.get("blocker"))
        self.assertEqual(record["output_cap_bytes"], 2 * cap)
        self.assertEqual(record["output_cap_escalations"], 1)
        self.assertEqual(len(launcher.calls), 4)

    def test_perpetual_emitter_fails_closed_bounded(self) -> None:
        """Negative (-): an unbounded emitter (cap-hit on every rerun)
        terminates at ``ADAPTIVE_OUTPUT_CAP_MAX`` and stays blocked:
        escalation can neither loop forever nor admit a verdict."""
        cap = nofib.NOFIB_OUTPUT_CAP
        cap_max = nofib.ADAPTIVE_OUTPUT_CAP_MAX
        launcher = LaunchScript([(-9, _cap_hit_payload, "output cap")])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertFalse(record["ok"])
        self.assertEqual(record["output_cap_bytes"], cap_max)
        doublings = 0
        probe = cap
        while probe < cap_max:
            probe *= 2
            doublings += 1
        self.assertEqual(record["output_cap_escalations"], doublings)
        # One initial pass plus one rerun per doubling, two sides each.
        self.assertEqual(len(launcher.calls), 2 * (doublings + 1))
        self.assertEqual(launcher.calls[-1]["cap"], cap_max)

    def test_timeout_never_escalates(self) -> None:
        """Negative (-): the ``maillist`` norm shape (reader-ended
        ``timeout`` with a large partial stdout) must not trigger a cap
        rerun: timeouts are genuine cost signals, not ceiling artifacts."""
        launcher = LaunchScript([(-9, b"t" * 4096, "timeout")])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertFalse(record["ok"])
        self.assertEqual(record["output_cap_bytes"], nofib.NOFIB_OUTPUT_CAP)
        self.assertEqual(record["output_cap_escalations"], 0)
        self.assertEqual(len(launcher.calls), 2)


# ---------------------------------------------------------------------------
# Group B — scs-class ``Ratio has zero denominator``: Ratio worker
# fast-path zero-denominator admission
# ---------------------------------------------------------------------------
#
# The ``$w$sreduce`` pair fast path (``RealFastOps.reducePairToScratch``,
# Batch 75 Slot 2) admitted a zero denominator ``(x /= 0, 0)`` and
# manufactured a corrupt ``n :% 0`` Ratio instead of declining to the
# raising slow path. GHC's contract (``GHC.Internal.Real`` source, pinned
# ``$w$sreduce`` unfolding, native-oracle differential): ``reduce _ 0``
# raises ``ratioZeroDenominatorError``; only ``(0, 0)`` takes the
# ``gcd == 0`` decline (and ``reduce`` itself never sign-normalizes —
# that is ``%``'s job via ``reduce (x * signum y) (abs y)``, which is why
# the oracle below expects raw ``quot`` pairs). The committed triad's
# live driver covered ``(0, 0)``-declines and ``%`` but never a direct
# ``reduce`` with nonzero numerator and zero denominator, so the hole
# escaped. The repair peeks the denominator first (forcing-order
# preserving: no evaluation, thunks decline) and declines on zero.
#
# The driver below is hermetic (fixed integer grid, BigInteger oracles,
# temporary dirs only) and runs against the built RTS classes, skipping
# when the JVM toolchain is unavailable.

_RATIO_DRIVER_JAVA = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/** Slot 9e Group B driver: Ratio worker zero-denominator triad. */
public final class Slot9eRatioDriver {
  private Slot9eRatioDriver() {}

  static int failures;

  static void check(String name, boolean ok, String detail) {
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "slot9e-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Slot9eRatioDriver: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Slot9eRatioDriver: thunk info read");
    }
  }

  static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    Info info = Info.constructor(name, tag, reps, sems);
    int ptrs = 0;
    for (String s : sems) {
      if (s.equals("lifted") || s.equals("unlifted") || s.equals("boxed")) {
        ptrs++;
      }
    }
    int sizeWords = HeapClosureOps.constructorSizeWords(info);
    int nonptrWords = sizeWords - HeapClosureOps.HEADER_WORDS - ptrs;
    info.attachHeapInfo(new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(),
        Info.constrNativeType(ptrs, nonptrWords), tag - 1, ptrs, nonptrWords,
        HeapClosureOps.fieldOffsets(info)));
    return info;
  }

  static final Info INFO_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  static final Info INFO_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  static final Info INFO_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    ByteArray ba = (ByteArray) r.r0;
    BigInteger mag = BigNatOps.toBigInteger(ba);
    return k.info == INFO_IN ? mag.negate() : mag;
  }

  public static void main(String[] args) {
    BigInteger big = BigInteger.TWO.pow(100).add(BigInteger.ONE);
    BigInteger[] denoms = {BigInteger.ZERO};
    BigInteger[] nums = {BigInteger.valueOf(6), BigInteger.valueOf(-6),
        BigInteger.ONE, BigInteger.valueOf(Long.MIN_VALUE), big};
    // Regression: every nonzero numerator over a zero denominator must
    // decline (pre-fix: admitted with a corrupt zero denominator).
    for (BigInteger n : nums) {
      for (BigInteger d : denoms) {
        Fiber f = fiber();
        boolean ok = RealFastOps.reducePairToScratch(
            f, conInteger(n), conInteger(d), INFO_IS, INFO_IP, INFO_IN);
        check("reduce-decline(" + n + "," + d + ")", !ok, "admitted");
      }
    }
    // Positive: valid pairs admit with exact quot pairs (worker contract:
    // raw quotients, no sign normalization); bignum shapes included.
    BigInteger[][] pairs = {
        {BigInteger.valueOf(6), BigInteger.valueOf(8),
         BigInteger.valueOf(3), BigInteger.valueOf(4)},
        {BigInteger.ZERO, BigInteger.valueOf(5),
         BigInteger.ZERO, BigInteger.ONE},
        {BigInteger.ONE, BigInteger.valueOf(-2),
         BigInteger.ONE, BigInteger.valueOf(-2)},
        {big, BigInteger.TWO.pow(100), big, BigInteger.TWO.pow(100)},
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(2),
         BigInteger.valueOf(-(1L << 62)), BigInteger.ONE},
    };
    for (BigInteger[] p : pairs) {
      Fiber f = fiber();
      boolean ok = RealFastOps.reducePairToScratch(
          f, conInteger(p[0]), conInteger(p[1]), INFO_IS, INFO_IP, INFO_IN);
      check("reduce-admit(" + p[0] + "," + p[1] + ")", ok, "declined valid");
      if (ok) {
        try {
          check("reduce-n(" + p[0] + "," + p[1] + ")",
              integerOf(f.r[0]).equals(p[2]), "got " + integerOf(f.r[0]));
          check("reduce-d(" + p[0] + "," + p[1] + ")",
              integerOf(f.r[1]).equals(p[3]), "got " + integerOf(f.r[1]));
        } catch (Throwable t) {
          check("reduce-shape(" + p[0] + "," + p[1] + ")", false, "" + t);
        }
      }
    }
    // Positive: % keeps its sign/abs contract (unaffected by the repair).
    {
      Fiber f = fiber();
      boolean ok = RealFastOps.percentPairToScratch(f,
          conInteger(BigInteger.valueOf(-6)), conInteger(BigInteger.valueOf(8)),
          INFO_IS, INFO_IP, INFO_IN);
      check("percent-admit", ok, "declined valid");
      if (ok) {
        check("percent-n", integerOf(f.r[0]).equals(BigInteger.valueOf(-3)), "n");
        check("percent-d", integerOf(f.r[1]).equals(BigInteger.valueOf(4)), "d");
      }
    }
    // Negative: % over zero still declines via the (0, 0) collapse.
    {
      Fiber f = fiber();
      check("percent-zero-declines",
          !RealFastOps.percentPairToScratch(f, conInteger(BigInteger.valueOf(6)),
              conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN),
          "admitted");
    }
    // Negative: thunks decline without forcing (never entered), and
    // malformed carriers decline instead of throwing.
    {
      Object eight = conInteger(BigInteger.valueOf(8));
      Thunk t = new Thunk(new NeverRun().entry());
      check("reduce-thunk-x",
          !RealFastOps.reducePairToScratch(fiber(), t, eight,
              INFO_IS, INFO_IP, INFO_IN), "forced or admitted");
      check("reduce-thunk-y",
          !RealFastOps.reducePairToScratch(fiber(), eight, t,
              INFO_IS, INFO_IP, INFO_IN), "forced or admitted");
      Object bad = new Object();
      check("reduce-malformed-x",
          !RealFastOps.reducePairToScratch(fiber(), bad, eight,
              INFO_IS, INFO_IP, INFO_IN), "admitted");
      check("reduce-malformed-y",
          !RealFastOps.reducePairToScratch(fiber(), eight, bad,
              INFO_IS, INFO_IP, INFO_IN), "admitted");
    }
    if (failures > 0) {
      System.out.println("SLOT9E-RATIO-FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("SLOT9E-RATIO-OK");
  }
}
"""


def _java_available() -> tuple[bool, str]:
    import shutil as _shutil
    import subprocess as _subprocess
    java = _shutil.which("java")
    javac = _shutil.which("javac")
    if java is None or javac is None:
        return False, "no java/javac on PATH"
    rts = ROOT / ".build" / "jvm" / "rts"
    if not (rts / "ghcjvm" / "rts" / "RealFastOps.class").is_file():
        return False, "RTS classes not built (.build/jvm/rts)"
    try:
        probe = _subprocess.run([java, "-version"], capture_output=True,
                                text=True, timeout=60)
        if probe.returncode != 0:
            return False, "java -version failed"
    except Exception as exc:  # noqa: BLE001
        return False, f"java probe failed: {exc}"
    return True, java


class RatioZeroDenominatorTests(unittest.TestCase):
    """Group B: Ratio worker fast-path zero-denominator triad."""

    def test_reduce_zero_denominator_triad(self) -> None:
        """Regression (+/-): direct ``reduce`` over a zero denominator
        declines (pre-fix: admitted with a corrupt ``n :% 0``); valid
        pairs — including negative denominators per the worker contract
        and bignums — still admit with exact quotients; ``%`` keeps its
        sign/abs contract; thunks and malformed inputs decline."""
        import shutil as _shutil
        import subprocess as _subprocess
        ok, java_or_reason = _java_available()
        if not ok:
            self.skipTest(f"live JVM leg unavailable: {java_or_reason}")
        with tempfile.TemporaryDirectory(prefix="slot9e-ratio-") as tmp:
            tmp_p = Path(tmp)
            src_dir = tmp_p / "ghcjvm" / "rts"
            src_dir.mkdir(parents=True)
            (src_dir / "Slot9eRatioDriver.java").write_text(
                _RATIO_DRIVER_JAVA, encoding="utf-8")
            classes = tmp_p / "classes"
            classes.mkdir()
            build = _subprocess.run(
                [_shutil.which("javac"), "--release", "25", "-Xlint:all",
                 "-Werror", "-d", str(classes), "-cp",
                 str(ROOT / ".build" / "jvm" / "rts"),
                 str(src_dir / "Slot9eRatioDriver.java")],
                capture_output=True, text=True, timeout=280, cwd=str(ROOT))
            self.assertEqual(build.returncode, 0,
                             "strict javac failed:\n" + build.stderr[-4000:])
            run = _subprocess.run(
                [java_or_reason, "-Xmx2g", "-cp",
                 str(classes) + ":" + str(ROOT / ".build" / "jvm" / "rts"),
                 "ghcjvm.rts.Slot9eRatioDriver"],
                capture_output=True, text=True, timeout=280, cwd=str(ROOT))
            self.assertEqual(run.returncode, 0,
                             "ratio driver failed:\n" + run.stdout[-3000:]
                             + run.stderr[-2000:])
            self.assertIn("SLOT9E-RATIO-OK", run.stdout)


# ---------------------------------------------------------------------------
# Group C - shootout/fannkuch-redux ``copyAddrToAddr#`` span refusal
# ---------------------------------------------------------------------------
#
# The benchmark's terminal cascade copies one byte past a 10-byte
# ``allocaArray`` (``moveArray p (p + 1) 10`` reads ``[1, 11)``); native
# tolerates this via allocator slack, which is genuine out-of-bounds
# undefined behavior. The RTS fails closed by design
# (Wave5AddrCopyNofibCheck pins the refusal, lawful copies, and
# closed-destination refusal at the RTS layer), so the campaign must
# record the benchmark as blocked with the verbatim RTS diagnosis and
# must never escalate or retry it: a refusal is target-defined
# behavior, not a ceiling artifact. All legs below are mock-level
# (fixture trees, no toolchain); the RTS behavior itself is covered
# by the pinned Wave5 check, which this group references but does not
# duplicate.

_FANNKUCH_REFUSAL = (
    "ghc-jvm: fault: java.lang.IndexOutOfBoundsException: "
    "copyAddrToAddr# src range overruns span"
)


class FannkuchRefusalTests(unittest.TestCase):
    """Group C: fannkuch-redux span-refusal classification triad."""

    def test_span_refusal_blocked_verbatim_no_retry(self) -> None:
        """Regression: the exact RTS span-refusal shape (status 4 fault,
        zero stdout, refusal on stderr) records blocked with the
        verbatim diagnosis in ``stderr_tail``, zero cap escalations,
        and exactly one launch per side."""
        refusal = _FANNKUCH_REFUSAL.encode("utf-8")
        launcher = LaunchScript([
            (0, b"Done\n", None),
            (4, b"", None, refusal),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertFalse(record["ok"])
        self.assertEqual(record["status"], "blocked: jvm-run-failed")
        self.assertIn("copyAddrToAddr# src range overruns span",
                      record["jvm_runs"][0]["stderr_tail"])
        self.assertEqual(record["output_cap_bytes"], nofib.NOFIB_OUTPUT_CAP)
        self.assertEqual(record["output_cap_escalations"], 0)
        self.assertEqual(len(launcher.calls), 2)

    def test_lawful_run_still_passes(self) -> None:
        """Positive (+): a lawful run with the expected output on both
        sides still verifies byte-identical with no escalation: the
        refusal classification must not swallow genuine passes."""
        launcher = LaunchScript([
            (0, b"Done\n", None),
            (0, b"Done\n", None),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertTrue(record["ok"], record.get("blocker"))
        self.assertEqual(record["output_cap_bytes"], nofib.NOFIB_OUTPUT_CAP)
        self.assertEqual(record["output_cap_escalations"], 0)
        self.assertEqual(len(launcher.calls), 2)

    def test_huge_stderr_refusal_never_escalates(self) -> None:
        """Negative (-): a refusal accompanied by a large stderr (repeated
        fault lines) must not trigger cap escalation: the ceiling is a
        stdout bound, and stderr volume is diagnostic evidence, not a
        workload signal."""
        big_stderr = ((_FANNKUCH_REFUSAL + "\n") * 4096).encode("utf-8")
        launcher = LaunchScript([
            (0, b"Done\n", None),
            (4, b"", None, big_stderr),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record = run_fixture_bench(tmpdir / "bench", tmpdir / "work",
                                       launcher)
        self.assertFalse(record["ok"])
        self.assertEqual(record["output_cap_bytes"], nofib.NOFIB_OUTPUT_CAP)
        self.assertEqual(record["output_cap_escalations"], 0)
        self.assertEqual(len(launcher.calls), 2)


# ---------------------------------------------------------------------------
# Group D - ``--driver-timeout`` campaign plumbing + refusal
# ---------------------------------------------------------------------------
#
# The campaign's warm batch-driver JVM start bounds its READY-line wait by
# ``--driver-timeout`` (default 300 s) instead of forking this script on
# loaded hosts. Non-positive/non-finite values refuse fail-fast (exit 2)
# before any toolchain or filesystem work. All legs below are
# mock-level (argument parsing plus a ``FullBackendDriver`` double, no
# JVM, no NoFib tree).


class DriverTimeoutTests(unittest.TestCase):
    """Group D: ``--driver-timeout`` default/plumbing/refusal triad."""

    def test_default_timeout_is_300s(self) -> None:
        """Regression: the flag exists and defaults to 300 s."""
        args = nofib.build_parser().parse_args([])
        self.assertEqual(float(args.driver_timeout), 300.0)

    def test_custom_timeout_parses_and_plumbs_to_driver(self) -> None:
        """Positive (+): a valid custom timeout parses and reaches
        ``driver.start`` through ``_start_fresh_driver`` unchanged."""
        args = nofib.build_parser().parse_args(["--driver-timeout", "600"])
        self.assertEqual(float(args.driver_timeout), 600.0)
        seen: dict = {}

        class FakeDriver:
            def __init__(self, *, java, compiler_java_opts=()):
                seen["java"] = java
                seen["opts"] = list(compiler_java_opts)

            def start(self, timeout: float = 300.0):
                seen["timeout"] = timeout
                return {}

        with mock.patch.object(nofib, "FullBackendDriver", FakeDriver):
            nofib._start_fresh_driver("java-bin", ["-Xmx1g"], timeout=600.0)
        self.assertEqual(seen["java"], "java-bin")
        self.assertEqual(seen["opts"], ["-Xmx1g"])
        self.assertEqual(seen["timeout"], 600.0)

    def test_zero_and_negative_timeouts_refuse(self) -> None:
        """Negative (-): zero/negative timeouts refuse with exit 2
        before any toolchain or filesystem work."""
        import contextlib
        import io
        for bad in ("0", "-5", "nan", "inf"):
            args = nofib.build_parser().parse_args(
                ["--driver-timeout", bad])
            buf = io.StringIO()
            with contextlib.redirect_stderr(buf):
                rc = nofib.run_campaign(args)
            self.assertEqual(rc, 2, f"--driver-timeout {bad} must refuse")
            self.assertIn("--driver-timeout", buf.getvalue())

    def test_non_numeric_timeout_refuses(self) -> None:
        """Negative (-): a non-numeric timeout never reaches the
        campaign: ``argparse`` rejects it at parse time."""
        with self.assertRaises(SystemExit):
            nofib.build_parser().parse_args(["--driver-timeout", "abc"])


if __name__ == "__main__":
    unittest.main()
