# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w302-05): traceEvent/traceBinaryEvent/CPUTime001.

Regression: zero-length traceBinaryEvent faulted on null/PURE Addr
(no-contact empty post is native parity); cpuTimePicos wrapped
negative on overflow and Duration.toNanos overflow demoted the
reading; the CPU-time fallback measured the current Java thread
instead of process CPU time, corrupting getCPUTime differences
(CPUTime001 fragile inversion). Positive (+): "%s" payloads post
verbatim (#3874), maxSize+1=65536 string/binary payloads reject
crash-free, cap-exact 65535 posts whole, CPU picos monotonic
cross-thread and advancing under load, precision =
round-half-even(1e12/clk_tck). Negative (-): nonzero-length emits
on null/PURE refuse, negative binary lengths reject, disabled sink
stays silent.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
sys_path = Path(__file__).resolve().parent
import sys
sys.path.insert(0, str(sys_path))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CpuTraceW302Check.java"
REG = ("reg-binary-zero-no-contact", "reg-binary-zero-no-reject",
       "reg-picos-saturates-max", "reg-picos-saturates-boundary",
       "reg-picos-sentinel", "reg-duration-saturates")
POS = ("pos-format-verbatim", "pos-oversize-no-event-crash-free",
       "pos-oversize-rejects", "pos-string-cap-exact",
       "pos-cpu-monotonic-advance", "pos-cpu-cross-thread-monotonic",
       "pos-thread-sum-nonnegative", "pos-precision-half-even",
       "pos-clockgettime-realtime", "pos-clockgetres-realtime",
       "pos-clocks-per-sec")
NEG = ("neg-binary-null-len3-refused", "neg-binary-pure-len3-refused",
       "neg-event-pure-refused", "neg-binary-negative-rejects",
       "neg-disabled-zero-silent", "neg-clockgettime-null-refused")

def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run(
      [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp,
       "ghcjvm.rts.CpuTraceW302Check"],
      cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env)

class W302CpuTraceTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "CpuTimeOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()
  def _assert_legs(self, legs):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("CpuTraceW302Check:", self.out.stdout)
    for leg in legs:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_positive(self):
    self._assert_legs(POS)
  def test_negative(self):
    self._assert_legs(NEG)
  def test_regression(self):
    self._assert_legs(REG)
  def test_regression_sources(self):
    cpu = (SRC / "CpuTimeOps.java").read_text(encoding="utf-8")
    for sig in ("nanosToPicos", "durationToNanosSaturating",
                "sumThreadCpuNanos", "cpuTimePrecisionPicos",
                "getThreadCpuTime(id)"):
      self.assertIn(sig, cpu)
    self.assertNotIn("getCurrentThreadCpuTime", cpu)
    tr = (SRC / "TraceSink.java").read_text(encoding="utf-8")
    self.assertIn("len == 0L", tr)
    self.assertIn("post(cap, Kind.BINARY, new byte[0])", tr)

if __name__ == "__main__":
  unittest.main()
