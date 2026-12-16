# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w303-05): topHandler01 + exec_signals.
Regression: uncaught IOError rendered as the bare type name only (message
lost, bad stdout), and PosixExecOps execve legs leaked the executing
thread's blocked mask plus RTS-recorded SIG_IGN dispositions into the new
image (exec_signals child saw blocked/ignored signals; a failed exec also
had no restore discipline to preserve parent state).
Positive (+): IOError Show shape (filename/loc/type/description), ErrorCall
materialized message, exec reset clears mask+RTS-IGN for the new image,
failed execve preserves parent mask/IGN and publishes ENOENT.
Negative (-): unmaterialized IOError falls back to the bare type name,
bad SPI refused by SignalHandlerStore, invalid waitpid/waitForProcess
lanes fail closed EINVAL/EBADF inline with no park.
"""
from __future__ import annotations
import os, platform, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "TopHandlerSigW303Check.java"
LEGS = ("regression.ioerror-show", "positive.ioerror-filename",
        "positive.errorcall-materialized", "negative.ioerror-unmaterialized-bare",
        "negative.store-bad-spi", "negative.waitpid-invalid-lanes",
        "regression.exec-signal-reset", "positive.failed-exec-preserves-state")

def _build_posi_lib(work: Path) -> Path:
  cc = shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
  if cc is None:
    raise unittest.SkipTest("no C compiler for libposixsignal build")
  system, machine = platform.system(), platform.machine()
  if system == "Darwin" and machine in ("arm64", "aarch64", "x86_64", "amd64"):
    libname, cmd = "libposixsignal.dylib", ["-dynamiclib", "-install_name", "libposixsignal.dylib"]
  elif system == "Linux" and machine in ("x86_64", "amd64", "aarch64", "arm64"):
    libname, cmd = "libposixsignal.so", ["-shared", "-fPIC", "-Wl,-soname,libposixsignal.so"]
  else:
    raise unittest.SkipTest("unsupported OS/arch for libposixsignal build")
  lib = work / libname
  proc = subprocess.run([cc, "-std=c11", "-O2", "-Wall", "-Wextra", "-Werror", *cmd,
                         "-o", str(lib), str(ROOT / "jvm" / "rts" / "native" / "posix_signal.c")],
                        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
  if proc.returncode != 0 or not lib.is_file():
    raise unittest.SkipTest("libposixsignal build failed: " + proc.stderr[-1000:])
  return lib

def _run(cp: str, lib: Path) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
    f"-Dghcjvm.posi.lib={lib}", "-Xmx512m", "-cp", cp,
    "ghcjvm.rts.TopHandlerSigW303Check"], cwd=str(ROOT), capture_output=True,
    text=True, timeout=180, env=env)

class W303TopHandlerSigTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "TopHandler.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}", _build_posi_lib(work))
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive_and_regression(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w303 PASS", self.out.stdout)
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
    store = (SRC / "SignalHandlerStore.java").read_text(encoding="utf-8")
    self.assertIn("signiWithSpi", store)
    execsrc = (SRC / "PosixExecOps.java").read_text(encoding="utf-8")
    for sig in ("prepareSignalsForExec", "ExecSignalReset", "STG_SIG_IGN"):
      self.assertIn(sig, execsrc)

if __name__ == "__main__":
  unittest.main()
