# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w309): RTS PosixCwd/Groups/Readlink, WaitStatus,
ProcessWait validation, and DlOps null/closed guards.

Regression: readlink bufsiz above the int32 CInt return lane wrapped
the kernel count; dlsym NULL symbol threw instead of the C ordinary
NULL failure. Positives: readlink truncation without NUL write,
getcwd exact-fit and ERANGE-on-short, getgroups sizing+fill,
exited/signaled/stopped/continued wait macros. Negatives: overspan,
hot-bit sizes, negative/intmax getgroups, misaligned/read-only/closed
spans, selector/bad-option waitpid, forged/closed dl handles.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixCredWaitW309Check.java"

def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run(
      [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp,
       "ghcjvm.rts.PosixCredWaitW309Check"],
      cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)

class W309RtsPosixCredWaitTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "PosixReadlinkOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    cls.dir = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                           cache_root=Path(cls._tmp.name) / "cache")

  @classmethod
  def tearDownClass(cls):
    cls._tmp.cleanup()

  def _check(self) -> subprocess.CompletedProcess:
    return _run(f"{self.dir}{os.pathsep}{RTS_CLASSES}")

  def test_regression_and_positive(self):
    p = self._check()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("PosixCredWaitW309Check: ok", p.stdout)
    for leg in ("reg-readlink-bufsize-int32-lane", "reg-dlsym-null-symbol-ordinary-null",
                "reg-dlsym-java-null-symbol", "reg-getcwd-erange-nulladdr",
                "pos-readlink-full", "pos-readlink-truncates-at-bufsize",
                "pos-getcwd-fit", "pos-getgroups-sizing", "pos-getgroups-fill",
                "pos-wait-darwin-exited", "pos-wait-linux-signaled-core",
                "pos-wait-linux-stopped20", "pos-dlsym-null-symbol-dlerror"):
      self.assertIn(f"ok {leg}", p.stdout)

  def test_negative_fail_closed(self):
    p = self._check()
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    for leg in ("neg-readlink-negative-bufsize", "neg-readlink-short-span",
                "neg-readlink-null-path", "neg-readlink-unterminated-path",
                "neg-readlink-readonly-buf", "neg-getcwd-overspan",
                "neg-getcwd-hotbit-size", "neg-getcwd-zero-size",
                "neg-getcwd-readonly-buf", "neg-getgroups-negative-size",
                "neg-getgroups-intmax-span", "neg-getgroups-misaligned",
                "neg-getgroups-closed-owner", "neg-wait-unknown-os",
                "neg-waitpid-selector-einval", "neg-waitpid-badopt-einval",
                "neg-waitpid-pid-lane-einval", "neg-waitforprocess-handle-ebadf",
                "neg-dlsym-forged-handle", "neg-dlsym-closed-handle",
                "neg-dlclose-null-fault"):
      self.assertIn(f"ok {leg}", p.stdout)
    self.assertNotIn("FAIL ", p.stdout)

if __name__ == "__main__":
  unittest.main()
