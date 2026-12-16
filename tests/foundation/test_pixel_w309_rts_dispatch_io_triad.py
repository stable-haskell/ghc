# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w309): RTS Dispatcher/FdReadySafe/HsHandle/LibcStdio.
Regression: FdReadySafe.submitPoll hopped the lane for a recorded-closed
stdio fd, where the POLLNVAL-only probe is never ready -- a false 0 at
timeout 0 and an unbounded lane park at msecs<0 (hWaitForInput on closed
stdin via the split seam); HsHandle invoke fetched its root unsynchronized
against the close claim. Positive (+): EXIT_REQUEST/FAULT/DONE pass through
Dispatcher.run, negative/closed fds answer -1/EBADF on every FdReadySafe
entry, HsHandle close is idempotent, global stores first-winner + quiescent
close. Negative (-): unknown dispatch status faults, putchar range/no-profile
refusals preserve errno, below-sentinel fds and foreign carriers refuse.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "DispatchFdIoW309Check.java"
POSITIVE = ("pos-dispatch-exit-request", "pos-dispatch-fault", "pos-dispatch-done",
  "pos-fdready-negative-call", "pos-fdready-negative-ready",
  "pos-fdready-negative-submitpoll", "pos-fdready-write-ready-errno-preserved",
  "pos-hshandle-close-idempotent-invoke-refused", "pos-hshandle-pending-survives-close",
  "pos-eventmanager-fd-record", "pos-eventmanager-get-empty",
  "pos-eventmanager-first-winner", "pos-iomanager-first-winner-cleanup",
  "pos-globalstores-close-empties")
NEGATIVE = ("neg-dispatch-unknown-status", "neg-dispatch-unknown-fault-message",
  "neg-hshandle-buffer-after-close", "neg-libc-putchar-range",
  "neg-libc-putchar-no-profile", "neg-eventmanager-fd-below-sentinel",
  "neg-eventmanager-foreign-carrier")
REGRESSION = ("reg-fdready-submitpoll-closed-stdio-ebadf",
  "reg-fdready-call-closed-stdio-ebadf", "reg-fdready-submitpoll-closed-stdin-infinite")
def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.DispatchFdIoW309Check"], cwd=str(ROOT),
    capture_output=True, text=True, timeout=180, env=env)
class W309RtsDispatchIoTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "Dispatcher.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    with tempfile.TemporaryDirectory() as tmp:
      cls.probe_dir = cached_javac([CHECK], classpath=[RTS],
          cache_root=Path(tmp) / "cache")
      cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("DispatchFdIoW309Check PASS", self.out.stdout)
    for leg in POSITIVE:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in NEGATIVE:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression(self):
    for leg in REGRESSION:
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression_sources(self):
    fd = (SRC / "FdReadySafe.java").read_text(encoding="utf-8")
    self.assertIn("isKnownClosedStd(fd)", fd)
    self.assertIn("w309: a recorded-closed stdio fd fails closed here too", fd)
    hs = (SRC / "HsHandle.java").read_text(encoding="utf-8")
    self.assertIn("check-and-fetch under the close claim", hs)
    self.assertIn("ROOTS.remove(rootId);", hs)
if __name__ == "__main__":
  unittest.main()
