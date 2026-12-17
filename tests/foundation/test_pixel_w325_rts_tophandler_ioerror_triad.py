# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w325): TopHandler IOError rendering restored from
W303 (72edb19ac), IO legs only; no process-signal legs are restored.
Regression: an uncaught IOError rendered as the bare type name only
(message lost, bad stdout).
Positive (+): pinned IOError Show shape (filename/loc/type/description)
and the materialized ErrorCall message.
Negative (-): an unmaterialized IOError falls back to the bare type
name, never a guessed partial message.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "TopHandlerIoW325Check.java"
LEGS = ("regression.ioerror-show", "positive.ioerror-filename",
        "positive.errorcall-materialized", "negative.ioerror-unmaterialized-bare")

def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
    "-Xmx512m", "-cp", cp,
    "ghcjvm.rts.TopHandlerIoW325Check"], cwd=str(ROOT), capture_output=True,
    text=True, timeout=180, env=env)

class W325TopHandlerIoErrorTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "TopHandler.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive_and_regression(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w325 PASS", self.out.stdout)
    for leg in LEGS:
      if not leg.startswith("negative"):
        self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    for leg in LEGS:
      if leg.startswith("negative"):
        self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression_sources(self):
    top = (SRC / "TopHandler.java").read_text(encoding="utf-8")
    self.assertIn("ioErrorDisplay", top); self.assertIn("does not exist", top)
    check = CHECK.read_text(encoding="utf-8")
    self.assertNotIn("PosixExecOps", check); self.assertNotIn("SignalHandlerStore", check)

if __name__ == "__main__":
  unittest.main()
