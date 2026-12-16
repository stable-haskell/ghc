# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w307 slot 07): RTS signals / DevicePoll / Delay.
Regression: FdRouteWait.route consulted the dup table for fd 0 and
negative fds, so a corrupt admission table keyed by 0/-3 admitted a
write the contract rejects EBADF; DevicePoll.pollDeadlineNanos wrapped
(a positive 2^62 ns wait) on millisecond-to-nanosecond overflow instead
of saturating.
Positive (+): std/dup lanes, closed-dup isolation, clamped poll
deadlines (exact/negative-origin/add-saturated), write-poll ready,
siginfo sizes, sharedCAF winner, worker slice write, terminal
exclusions.
Negative (-): fd 0/negative EBADF via route and DevicePoll, loud bad
dup target, dup-map validation, signal-install 32-bit narrowing and
mask refusals, unbound drain, worker null/slice refusals, sharedCAF
null, unknown-platform siginfo.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SignalDeviceW307Check.java"
REG = ("reg-fd0-corrupt-dup", "reg-negfd-corrupt-dup", "reg-deadline-overflow-saturates")
POS = ("pos-std-out", "pos-std-err", "pos-dup-out", "pos-dup-err",
       "pos-closed-dup-isolated", "pos-route-errno-preserved",
       "pos-clamp-poll-millis", "pos-deadline-exact", "pos-deadline-neg-origin",
       "pos-deadline-add-saturates", "pos-write-poll-ready", "pos-siginfo-sizes",
       "pos-revents-fail-closed", "pos-sharedcaf-winner", "pos-worker-slice-write",
       "pos-terminal-exclusions")
NEG = ("neg-fd0-ebadf", "neg-negfd-ebadf", "neg-poll-negfd", "neg-poll-negfd-write",
       "neg-bad-dup-target-loud", "neg-dupmap-validation", "neg-install-narrowing",
       "neg-install-java-null-mask", "neg-drain-unbound", "neg-worker-refusals",
       "neg-sharedcaf-null", "neg-siginfo-platform")
def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM")}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.SignalDeviceW307Check"], cwd=str(ROOT), capture_output=True,
    text=True, timeout=180, env=env)
class W307RtsSignalDeviceTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "FdRouteWait.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w307-signal-device PASS", self.out.stdout)
    for leg in REG + POS:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in NEG:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression_sources(self):
    route = (SRC / "FdRouteWait.java").read_text(encoding="utf-8")
    self.assertIn("if (fd <= 0L)", route)
    poll = (SRC / "DevicePoll.java").read_text(encoding="utf-8")
    self.assertIn("Math.multiplyExact(clampedMillis, NANOS_PER_MILLI)", poll)
    delay = (SRC / "Delay.java").read_text(encoding="utf-8")
    self.assertIn("Math.multiplyExact(us, 1_000L)", delay)
    self.assertIn("us <= 0 ? 0", delay)
    drain = (SRC / "SignalIngressDrain.java").read_text(encoding="utf-8")
    self.assertIn("MAX_DRAIN_BYTES = 4096", drain)
    self.assertIn("signo < 1 || signo >= bound", drain)
    install = (SRC / "SignalInstallOps.java").read_text(encoding="utf-8")
    self.assertIn("outside signed 32-bit C-int range; refusing to narrow", install)
if __name__ == "__main__": unittest.main()
