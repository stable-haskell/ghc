# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w309): RTS atomics/float/memory edges.

Regression: NarrowAddrCasOps.casWord64 delegated to Addr.casWord, whose
relative-token alignment check refused absolutely-aligned lanes on sliced
owners (token 7 on a base==1 (mod 8) slice) under the wrong primop name,
while casWord8/16/32 succeeded. Fix: own gated 64-bit CX under the
absolute contract; lifted guards for 32/64 moved inside the storage gate.
Positive: Word8/16/32 witnesses zero-extend, Int8/16 ByteArray witnesses
sign-extend, NAND returns OLD, classify/decode/encode/rint cover -0.0,
subnormals, NaN payloads, Inf, INT64_MIN wrap. Negative: null/misaligned
CAS, negative/overflow fill spans, over-cap malloc all fail closed with
state intact.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "AtomicFloatMemW309Check.java"
def _run(cls: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
                         "-cp", f"{cls}{os.pathsep}{RTS_CLASSES}",
                         "ghcjvm.rts.AtomicFloatMemW309Check"],
                        cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W309RtsAtomicFloatTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "NarrowAddrCasOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); w = Path(cls._tmp.name)
    cls.dir = cached_javac([SRC], classpath=[RTS_CLASSES], cache_root=w / "cache")
    p = _run(cls.dir)
    if p.returncode != 0:
      raise AssertionError(p.stdout + p.stderr)
    cls.out = p.stdout
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_regression_sliced_cas64_absolute(self):
    for leg in ("reg-slice-fixture", "reg-cas64-abs-aligned-win",
                "reg-cas64-abs-aligned-store", "reg-cas64-abs-aligned-loss-witness",
                "pos-cas32-abs-aligned", "neg-cas64-no-store"):
      self.assertIn(f"ok w309: {leg}", self.out)
  def test_positive_masking_float_fill(self):
    for leg in ("pos-word8-witness-unsigned", "pos-word16-witness-unsigned",
                "pos-word32-witness-unsigned", "pos-word32-witness-ones",
                "pos-int8-witness-sign-extended", "pos-int16-witness-sign-extended",
                "pos-nand-addr-witness", "pos-nand-array-witness",
                "pos-f-negzero", "pos-f-subnormal", "pos-f-nan-inf",
                "pos-d-negzero", "pos-d-subnormal-nan", "pos-decode-negzero",
                "pos-decode-min-subnormal-d", "pos-decode-min-subnormal-f",
                "pos-decode-one", "pos-encode-intmin-d", "pos-encode-intmin-f",
                "pos-encode-neg-underflow-negzero", "pos-rint-half-to-poszero",
                "pos-rint-nan-payload", "pos-fill-negzero-collapses",
                "pos-fill-nan-payload", "pos-fill-float-negzero",
                "pos-mem-at-cap-ok", "pos-mem-block-sizes"):
      self.assertIn(f"ok w309: {leg}", self.out)
  def test_negative_fail_closed(self):
    for leg in ("neg-cas64-abs-misaligned", "neg-cas32-abs-misaligned",
                "neg-cas64-null", "neg-nand-null", "neg-ba8-negative-index",
                "neg-ba16-overflow-index", "neg-fill-negative-count",
                "neg-fill-negative-off-ba", "neg-fill-overflow-off",
                "neg-fill-past-end", "neg-fill-null-dst", "neg-fill-state-intact",
                "neg-mem-negative", "neg-mem-over-cap", "neg-mem-mblocks-zero"):
      self.assertIn(f"ok w309: {leg}", self.out)
    self.assertIn("atomic-float-mem-w309-checks", self.out)
if __name__ == "__main__": unittest.main()
