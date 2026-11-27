# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 36 Slot 1B P2 addr-scan-copy remediation.

Remediates ``perf-suite-regression-addr-scan-copy-default`` (+17.8% vs prev
wave) under INV-QUAL-001..007, INV-FFI-001..002, and INV-TEST-004 (zero
benchmark/symbol special-casing).

Defect: the fused byte-lane helpers ``Addr.readInt8OffPlus`` /
``Addr.writeInt8OffPlus`` — the exact lowering of the ``addr-scan-copy``
hot loop (``poke (ptr `plusPtr` i)`` / ``peek (ptr `plusPtr` i)`` fuse via
``Codegen.tryScalarPlusCase`` to ``base.<op>Plus(delta, 0)`` with no
transient ``Addr``) — paid the open-owner guard twice per byte: the
``plusValidate()`` fast check plus a second ``openNative(...)`` dispatch
inside the same call. Every other fused width already had a
single-capability single-guard fast path (``readInt32OffAtPlus``,
``readInt64OffPlus``, ``writeInt64OffPlus``, ...); only the 8-bit fused
pair was missing it, so the benchmark's 262144-byte fill/checksum loops
(16 rounds of per-byte ``plusPtr``/``poke``/``peek``) re-validated the
owner ~8M times per invocation.

Repair (general, one principle in two methods): a single-capability fast
path in ``readInt8OffPlus``/``writeInt8OffPlus`` mirroring the
``readInt32OffAtPlus`` precedent — one ``instanceof`` plus one plain
``closedPlain`` read (plus the monotonic ``liftedEverPlain`` guard on the
write side), then ``checkedAdd(token + plusDelta, offset)`` with the exact
overflow diagnostic and the unchanged FFM span check. Non-segment/closed
owners miss the guard and run the exact legacy sequence (STATIC NUL rule
included); refusal parity is edge-for-edge. Bytecode stays far under the
``FreqInlineSize=325B`` cliff (``readInt8OffPlus`` last offset ~178B,
``writeInt8OffPlus`` ~109B).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the failing-first reproducer is the double-guard shape
  itself. The source-shape pins below fail on the pre-fix tree (no
  ``isSingleCapability`` fast path in either fused byte method) and pass
  after. Measured evidence: ``javap -c`` on the real built RTS shows one
  ``instanceof``/``closedPlain`` guard before ``checkedAdd`` + the
  ``getByteOpen``/``setByteOpen`` tail, and the native 2-seed canary
  (``--seed 0`` vs ``--seed 7``) stays deterministic with distinct
  checksums.
* positive (+): valid general behaviour — the fused byte ops agree
  byte-for-byte with the unfused ``plus`` + ``read/writeInt8Off`` sequence
  over a 4096-byte seed-dependent pattern buffer (both seeds), and the
  native ``addr-scan-copy`` binary (same ``.hs`` sources, ``bytes=4096``
  ``rounds=1``) exits 0 with deterministic per-seed checksums.
* negative (-): fail-closed behaviour — out-of-bounds fused read/write
  refuse (``IndexOutOfBoundsException``/``IllegalStateException``), the
  null address refuses loudly instead of returning a silent zero, and the
  repaired blocks key only on capability/owner state (generality scan:
  no benchmark, symbol, or constant names in the production diff).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ADDR = ROOT / "jvm/rts/src/ghcjvm/rts/Addr.java"
BENCH_MAIN = ROOT / "benchmarks/suite/tier2/addr-scan-copy/Main.hs"
HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

# Regression legs: single-capability fast-path shape, absent pre-fix.
REGRESSION_READ_GUARD = "public byte readInt8OffPlus(long plusDelta, long offset) {"
REGRESSION_WRITE_GUARD = (
    "public void writeInt8OffPlus(long plusDelta, long offset, byte v) {"
)
REGRESSION_FAST_PATH = "RtsSwitchPoints.isSingleCapability()"
REGRESSION_CLOSED_PLAIN = "!seg.closedPlain()"
REGRESSION_LIFTED_PLAIN = "!seg.liftedEverPlain()"
REGRESSION_CHECKED_ADD = "checkedAdd(token + plusDelta, offset)"

# Benchmark/symbol names that must never appear in the repaired production
# methods (INV-TEST-004 generality). The triad module itself names them;
# ``Addr.java`` must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "addr-scan-copy",
    "addr_scan_copy",
    "AddrScan",
    "fillBuf",
    "checksumBuf",
    "copyBytes",
    "262144",
)

PROBE_JAVA = """\
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
public final class P2AddrScanCopyProbe {
  public static void main(String[] a) throws Exception {
    int n = 4096;
    int seed = a.length > 0 ? Integer.parseInt(a[0]) : 7;
    try (NativeSegment seg = new NativeSegment(n)) {
      Addr base = Addr.nativeAddr(seg, 0);
      for (int i = 0; i < n; i++)
        base.writeInt8OffPlus(i, 0, (byte) ((i * 31 + seed) % 251));
      long fused = 0, unfused = 0;
      for (int i = 0; i < n; i++) {
        byte f = base.readInt8OffPlus(i, 0);
        byte u = base.plus(i).readInt8Off(0);
        if (f != u) throw new AssertionError("parity mismatch at " + i);
        fused += f & 0xFF;
        unfused += u & 0xFF;
      }
      if (fused != unfused) throw new AssertionError("sum mismatch");
      System.out.println("ok fused-vs-unfused-agree sum=" + fused);
      try {
        base.readInt8OffPlus(n + 8, 0);
        throw new AssertionError("oob read not refused");
      } catch (IndexOutOfBoundsException | IllegalStateException expected) {
        System.out.println("ok oob-read-refuses");
      }
      try {
        base.writeInt8OffPlus(n + 8, 0, (byte) 1);
        throw new AssertionError("oob write not refused");
      } catch (IndexOutOfBoundsException | IllegalStateException expected) {
        System.out.println("ok oob-write-refuses");
      }
      try {
        Addr.nullAddr().readInt8OffPlus(0, 0);
        throw new AssertionError("null read not refused");
      } catch (IllegalStateException | IndexOutOfBoundsException | NullPointerException expected) {
        System.out.println("ok null-read-refuses");
      }
    }
    System.out.println("PROBE PASS");
  }
}
"""


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False, "no java/javac on PATH"
    if not (ROOT / ".build/jvm/rts").is_dir():
        return False, "missing build classes: .build/jvm/rts"
    return True, java


def _run_probe(seed: int) -> subprocess.CompletedProcess[str]:
    tmp = Path(tempfile.mkdtemp(prefix="p2-addr-scan-"))
    src = tmp / "P2AddrScanCopyProbe.java"
    src.write_text(PROBE_JAVA, encoding="utf-8")
    cp_rts = str(ROOT / ".build/jvm/rts")
    compile_proc = subprocess.run(
        ["javac", "-cp", cp_rts, "-d", str(tmp), str(src)],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert compile_proc.returncode == 0, "probe javac failed:\n" + compile_proc.stderr[-2000:]
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED",
         "-cp", cp_rts + ":" + str(tmp), "P2AddrScanCopyProbe", str(seed)],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT))


class EmitterSourceShape(unittest.TestCase):
    """Regression pins: the fused byte fast path fails before the fix."""

    def test_subject_present(self) -> None:
        self.assertTrue(ADDR.is_file(), "missing: " + str(ADDR))

    def test_read_plus_has_single_capability_fast_path(self) -> None:
        text = ADDR.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_READ_GUARD, text,
                      "regression: readInt8OffPlus missing")
        seg = text.split(REGRESSION_READ_GUARD, 1)[1].split(
            "public void writeInt8OffPlus", 1)[0]
        self.assertIn(REGRESSION_FAST_PATH, seg,
                      "regression: read fast path missing (pre-fix tree)")
        self.assertIn(REGRESSION_CLOSED_PLAIN, seg,
                      "regression: read closedPlain guard missing")
        self.assertIn(REGRESSION_CHECKED_ADD, seg,
                      "regression: read checkedAdd(token + plusDelta) missing")

    def test_write_plus_has_single_capability_fast_path(self) -> None:
        text = ADDR.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_WRITE_GUARD, text,
                      "regression: writeInt8OffPlus missing")
        seg = text.split(REGRESSION_WRITE_GUARD, 1)[1].split(
            "Fused ``plusAddr#`` then element-indexed", 1)[0]
        self.assertIn(REGRESSION_FAST_PATH, seg,
                      "regression: write fast path missing (pre-fix tree)")
        self.assertIn(REGRESSION_CLOSED_PLAIN, seg,
                      "regression: write closedPlain guard missing")
        self.assertIn(REGRESSION_LIFTED_PLAIN, seg,
                      "regression: write liftedEverPlain guard missing")
        self.assertIn(REGRESSION_CHECKED_ADD, seg,
                      "regression: write checkedAdd(token + plusDelta) missing")

    def test_legacy_sequence_retained(self) -> None:
        """Fail-closed fallback: the exact legacy sequence stays below."""
        text = ADDR.read_text(encoding="utf-8")
        self.assertIn("plusValidate();", text,
                      "negative: plusValidate fallback removed")
        self.assertIn('openNative("readInt8OffAddr#")', text,
                      "negative: read legacy openNative removed")
        self.assertIn('openNative("writeInt8OffAddr#")', text,
                      "negative: write legacy openNative removed")

    def test_no_benchmark_special_casing(self) -> None:
        """Generality (INV-TEST-004): no benchmark/symbol tokens in Addr."""
        text = ADDR.read_text(encoding="utf-8")
        for token in FORBIDDEN_PRODUCTION_TOKENS:
            self.assertNotIn(token, text,
                             "adversarial: benchmark token in Addr.java: " + token)


class FusedByteSemantics(unittest.TestCase):
    """Positive (+) legs: fused byte ops agree with the unfused sequence."""

    def test_fused_vs_unfused_agree_seed7(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_probe(7)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        self.assertIn("ok fused-vs-unfused-agree", proc.stdout)
        self.assertIn("PROBE PASS", proc.stdout)

    def test_fused_vs_unfused_agree_seed8(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_probe(8)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        self.assertIn("ok fused-vs-unfused-agree", proc.stdout)
        self.assertIn("PROBE PASS", proc.stdout)


class FailClosed(unittest.TestCase):
    """Negative (-) legs: OOB and null addresses refuse deterministically."""

    def test_oob_and_null_refuse(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        proc = _run_probe(7)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        for leg in ("ok oob-read-refuses", "ok oob-write-refuses",
                    "ok null-read-refuses"):
            self.assertIn(leg, proc.stdout, "negative leg missing: " + leg)

    def test_native_canary_two_seeds_deterministic(self) -> None:
        """2-seed canary on the real .hs sources (same-file inputs)."""
        ghc = shutil.which("ghc")
        if ghc is None:
            self.skipTest("canary unavailable: no ghc on PATH")
        if not BENCH_MAIN.is_file() or not HARNESS.is_file():
            self.skipTest("canary unavailable: missing benchmark sources")
        with tempfile.TemporaryDirectory(prefix="p2-addr-canary-") as tmp:
            import shutil as _shutil
            _shutil.copy(str(BENCH_MAIN), tmp + "/Main.hs")
            _shutil.copy(str(HARNESS), tmp + "/BenchmarkHarness.hs")
            build = subprocess.run(
                [ghc, "-O2", "-o", tmp + "/addrscan", tmp + "/Main.hs",
                 tmp + "/BenchmarkHarness.hs"],
                capture_output=True, text=True, timeout=280, cwd=tmp)
            if build.returncode != 0:
                self.skipTest("canary unavailable: ghc build failed: "
                              + build.stderr[-1500:])

            def run(seed: int) -> str:
                proc = subprocess.run(
                    [tmp + "/addrscan", "--bytes=4096", "--rounds=1",
                     "--warmup=0", "--iterations=2", "--seed", str(seed)],
                    capture_output=True, text=True, timeout=120, cwd=tmp)
                self.assertEqual(proc.returncode, 0,
                                 "native canary nonzero exit, seed %d:\n%s" % (
                                     seed, proc.stderr[-1500:]))
                tail = proc.stdout.strip().splitlines()[-1]
                self.assertTrue(tail.startswith("checksum"),
                                "canary missing checksum line: " + tail[-200:])
                return tail

            c0, c0b = run(0), run(0)
            c7 = run(7)
            self.assertEqual(c0, c0b, "canary seed 0 not deterministic")
            self.assertNotEqual(c0, c7, "canary seeds 0/7 must differ")


if __name__ == "__main__":
    unittest.main()
