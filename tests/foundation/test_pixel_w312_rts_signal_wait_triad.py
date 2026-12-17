# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w312 slot 09): RTS signals/delay/wait/semaphore.

Regression: SignalInstallOps narrowed any int32 signo (0, negatives,
Integer.MAX_VALUE, at/above nsig) into the delegate and accepted the
non-catchable SIGKILL/SIGSTOP for installation; out-of-int32 waitpid
options risked narrowing. Positive (+): valid signi incl. the max
boundary reach the pure-profile delegate, delay us->ns is exact and
saturates without wrapping, canonical WIFEXITED/WEXITSTATUS/
WIFSIGNALED/WTERMSIG/WIFSTOPPED/WCOREDUMP decode per both profiles,
interruptible semaphore cancel REMOVED / safe NOT_INTERRUPTIBLE.
Negative (-): out-of-bound and non-catchable signi, bad SPI/mask,
overflow pid/options, unknown wait options, null/unknown os.name,
and settled-semaphore cancel LOST all fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SignalDelayWaitW312Check.java"

POS_LEGS = ("pos-valid-sig-1", "pos-valid-sig-2", "pos-delay-1500us",
            "pos-darwin-exited3", "pos-linux-signaled9-core",
            "pos-stopped20", "pos-continued-diverges",
            "pos-sem-interruptible-kind", "pos-sem-safe-kind",
            "pos-sem-afterwake-unlinks")
REG_LEGS = ("reg-sig-bound-0", "reg-sig-bound--1", "reg-delay-neg1-due",
            "reg-delay-overflow-saturates", "reg-waitpid-opt-overflow",
            "reg-sem-interruptible-cancel-removed")
NEG_LEGS = ("neg-noncatchable-9", "neg-spi-range", "neg-mask-shape",
            "neg-delay-minvalue-due", "neg-delay-maxus-saturates",
            "neg-waitstatus-null-os", "neg-waitstatus-unknown-os",
            "neg-waitpid-pid0", "neg-waitpid-badoptbit",
            "neg-waitpid-pid-overflow", "neg-waitforprocess-handle0",
            "neg-sem-safe-cancel-refused", "neg-sem-settled-cancel-lost")


def _run(cp):
  java = shutil.which("java")
  env = dict(os.environ)
  env.pop("GHCRTS", None)
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.SignalDelayWaitW312Check"], cwd=str(ROOT),
    capture_output=True, text=True, timeout=180, env=env)


class W312RtsSignalWaitTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "SignalInstallOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")

  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()

  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("SignalDelayWaitW312Check PASS", self.out.stdout)
    for leg in POS_LEGS:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_regression(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    for leg in REG_LEGS:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_negative(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    for leg in NEG_LEGS:
      self.assertIn(f"ok {leg}", self.out.stdout)

  def test_regression_sources(self):
    sig = (SRC / "SignalInstallOps.java").read_text(encoding="utf-8")
    for needle in ("valid signo range", "non-catchable (SIGKILL/SIGSTOP)",
                   "SignalHandlerStore.nsig()"):
      self.assertIn(needle, sig)
    delay = (SRC / "Delay.java").read_text(encoding="utf-8")
    self.assertIn("multiplyExact", delay)
    self.assertIn("us <= 0 ? 0", delay)
    wait = (SRC / "WaitStatusOps.java").read_text(encoding="utf-8")
    for needle in ("wifExitedOn", "wifSignaledOn", "wTermSigOn", "wCoreDumpOn"):
      self.assertIn(needle, wait)
    sem = (SRC / "SemaphoreWaitOps.java").read_text(encoding="utf-8")
    for needle in ("CancelResult.NOT_INTERRUPTIBLE", "CancelResult.REMOVED",
                   "postOnce"):
      self.assertIn(needle, sem)


if __name__ == "__main__":
  unittest.main()
