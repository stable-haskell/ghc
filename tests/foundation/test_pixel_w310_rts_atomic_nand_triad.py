# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w310-10): RTS AtomicNand/Subword/float-classify edges.

Regression: IntegerFastOps wide-division shortcut answered quot/rem 0/a for
IS(10)/IP(5) (assumed every IP divisor >= 2^63); SubwordAddrCasOps had no
32-bit lane while NarrowAddrCasOps.casWord32 exists. Fix: gate the shortcut
on the actual IP magnitude (single-limb divisors fall to evalDivShort) and
delegate SubwordAddrCasOps.casWord32 to the single gated implementation.
Positive: unsigned Word8/16/32 witnesses zero-extend, Int8/16 byte-array
witnesses sign-extend, NAND returns the old word on win and stores nothing
on loss, -0.0/Inf/NaN/denormal classify and encode bit edges. Negative:
negative/overflow indices, odd 16-bit tokens, pure addrs, null, and
div-by-zero decline fail closed; rint keeps NaN payloads.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "AtomicNandFloatW310Check.java"

def _run(cp: str, cls: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = dict(os.environ); env.pop("GHCRTS", None); env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, cls],
                        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)

class W310RtsAtomicNandTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "IntegerFastOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); w = Path(cls._tmp.name)
    cls.check_dir = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES], cache_root=w / "cache")

  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()

  def _check(self) -> subprocess.CompletedProcess:
    return _run(f"{self.check_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.AtomicNandFloatW310Check")

  def test_positive_and_regression(self):
    p = self._check()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w310-check PASS", p.stdout)
    for leg in ("reg-intfast-quot-ip5", "reg-intfast-rem-ip5", "reg-intfast-div-ip5",
                "reg-intfast-mod-ip5", "reg-subword32-loss-unsigned",
                "reg-subword32-win-truncate", "pos-intfast-quot-ip2pow63",
                "pos-casint8-win-truncate", "pos-casint16-unit-index",
                "pos-subword8-win-truncate", "pos-subword16-loss-unsigned",
                "pos-nand-array-win", "pos-dclass-denormal", "pos-fclass-inf-nan-denorm",
                "pos-encode-negzero-underflow", "pos-encode-uint64f-no-doubleround"):
      self.assertIn(f"ok {leg}", p.stdout)

  def test_negative_fail_closed(self):
    p = self._check()
    for leg in ("neg-intfast-divzero-declines", "neg-casint8-neg-index",
                "neg-casint16-overflow-index", "neg-casint8-null",
                "neg-subword16-odd-token", "neg-subword8-pure", "neg-subword32-pure",
                "neg-nand-array-loss-nostore", "neg-nand-null-addr",
                "neg-rint-nan-payload-kept"):
      self.assertIn(f"ok {leg}", p.stdout)

if __name__ == "__main__":
  unittest.main()
