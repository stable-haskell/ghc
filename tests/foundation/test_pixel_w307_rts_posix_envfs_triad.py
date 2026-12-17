# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w307): RTS POSIX TermOps scalar/span discipline.

Regression: fstat/tcgetattr/tcsetattr/sigaddset/sigprocmask bare-cast the
long lane to CInt, so fd 2^32 truncated to fd 0 and fstat succeeded on
stdin; openpty's name was trimmed to its first NUL as an input C string,
although libc writes the slave name unbounded into that buffer, past a
short guest segment end. Fix: checkedCInt refusal outside the int32 lane
before any downcall, EINVAL placeholder (never 0) on an empty errno
capture, and name as a writable whole-remaining OUTPUT span with a
1024-byte floor. Positive: 1024-byte name buffer receives "/dev/...",
fstat/tcgetattr on the slave succeed, success preserves errno.
Negative: truncated scalars, tiny/read-only/offset name buffers refuse
REFUSED with errno untouched and no fds allocated; fstat(-1) = -1/EBADF.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixEnvFsW307Check.java"
def _run(cp: str, cls: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
                         "-cp", cp, cls], cwd=str(ROOT), capture_output=True,
                        text=True, timeout=120, env=env)
class W307RtsPosixEnvFsTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "PosixTermOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); w = Path(cls._tmp.name)
    cls.check_dir = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES], cache_root=w / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _check(self): return _run(f"{self.check_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.PosixEnvFsW307Check")
  def test_positive_and_regression(self):
    p = self._check(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("posix-envfs-w307-cases", p.stdout)
    for leg in ("reg-fstat-fd-truncation", "reg-tcgetattr-fd-truncation",
                "reg-openpty-tiny-name", "pos-openpty-name", "pos-fstat-slave",
                "pos-tcgetattr-slave", "pos-errno-preserved"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_negative_fail_closed(self):
    p = self._check()
    for leg in ("neg-tcsetattr-action-truncation", "neg-sigaddset-signo-truncation",
                "neg-sigprocmask-how-truncation", "neg-fstat-negative-truncation",
                "neg-openpty-readonly-name", "neg-openpty-offset-name",
                "neg-fstat-badfd-ebadf"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_no_truncated_success(self):
    p = self._check()
    self.assertNotIn("FAIL reg-", p.stdout)
    self.assertNotIn("FAIL pos-", p.stdout)
if __name__ == "__main__": unittest.main()
