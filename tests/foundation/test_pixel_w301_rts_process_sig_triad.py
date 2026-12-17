# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w301): RTS process/signal cluster.

Regression: executablePath answered the java launcher binary, so the
upstream test died bad-exit-1 and still succeeded after deletion;
guestExecutablePath now answers the packaged program JAR and
null+ENOENT once deleted. Positives: spawn child gets DFL
dispositions + empty mask (exec_signals), cwd/env replacement, fd
inheritance vs close_fds, chained cats (process005), SIGHUP -1
decode + poll cache (process009), SIGTERM terminate, killpg probe,
RST self-pipe byte (topHandler01 shape; SIGINT child below).
Negatives: unknown flag, bad fd, spawn/execvpe ENOENT, empty
execvpe path/argv, bad install spi/signo, bad cwd -- fail closed.
"""
from __future__ import annotations
import os, platform, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ProcessSignalW301Check.java"
LEGS = ("reg-executablePath-guest", "pos-executablePath-buffer",
  "pos-sigdef-sigmask-child", "pos-install-prior-chain", "pos-cwd",
  "pos-env-replace", "pos-fd-inherit", "pos-closefds", "pos-chain-cats",
  "pos-sighup-decode", "pos-exit3", "pos-terminate-sigterm",
  "pos-killpg-probe", "pos-tophandler-rst-pipe")
NEGS = ("neg-sigdef-sigmask-predicate", "neg-spawn-enoent", "neg-unknown-flag", "neg-bad-fd",
  "neg-execvpe-enoent", "neg-execvpe-empty-path", "neg-execvpe-empty-argv",
  "neg-install-badspi", "neg-install-badsig", "neg-badcwd",
  "reg-executablePath-deleted")
def _env():
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return env
def _build_posi_lib(tmp: Path) -> Path:
  system, machine = platform.system(), platform.machine()
  if system == "Darwin" and machine in ("arm64", "aarch64", "x86_64", "amd64"):
    libname, cmd = "libposixsignal.dylib", ["-dynamiclib"]
  elif system == "Linux" and machine in ("x86_64", "amd64", "aarch64", "arm64"):
    libname, cmd = "libposixsignal.so", ["-shared", "-fPIC"]
  else:
    raise unittest.SkipTest("unsupported OS/arch for libposixsignal build")
  cc = shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
  if cc is None:
    raise unittest.SkipTest("no C compiler for libposixsignal build")
  lib = tmp / libname
  proc = subprocess.run([cc, "-std=c11", "-O2", "-Wall", "-Wextra", "-Werror"] + cmd
    + ["-o", str(lib), str(ROOT / "jvm" / "rts" / "native" / "posix_signal.c")],
    cwd=str(ROOT), env=_env(), capture_output=True, text=True, timeout=300)
  if proc.returncode != 0 or not lib.is_file() or lib.stat().st_size == 0:
    raise unittest.SkipTest(f"libposixsignal build rc={proc.returncode}: {proc.stderr[-800:]}")
  return lib
def _run(cp, posi, stub, *args):
  java = shutil.which("java")
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
    f"-Dghcjvm.posi.lib={posi}", f"-Dghcjvm.app.jar={stub}", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.ProcessSignalW301Check", *args],
    cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=_env())
class W301RtsProcessSigTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "DirectoryAndProcessOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory()
    work = Path(cls._tmp.name)
    cls.posi = _build_posi_lib(work)
    cls.stub = work / "executablePath.jar"
    cls.check_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.cp = f"{cls.check_dir}{os.pathsep}{RTS}"
    cls.stub.touch()
    cls.out = _run(cls.cp, cls.posi, cls.stub)
    cls.sigint = _run(cls.cp, cls.posi, cls.stub, "--sigint-child")
    cls.stub.touch()
    cls.twice = _run(cls.cp, cls.posi, cls.stub, "--sigint-child", "--twice")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w301-check PASS", self.out.stdout)
    for leg in LEGS:
      self.assertIn(f"ok {leg}", self.out.stdout)
    self.assertEqual(self.sigint.returncode, 0, self.sigint.stdout + self.sigint.stderr)
    self.assertIn("sigint-ok", self.sigint.stdout)
  def test_negative(self):
    for leg in NEGS:
      self.assertIn(f"ok {leg}", self.out.stdout)
    # Second SIGINT after the one-shot RST reset dies by the signal.
    self.assertIn("sigint-ok", self.twice.stdout)
    self.assertNotIn("STILL-ALIVE", self.twice.stdout)
    self.assertIn(self.twice.returncode, (-2, 130),
        f"rc={self.twice.returncode} out={self.twice.stdout} err={self.twice.stderr}")
  def test_regression_sources(self):
    src = (SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
    for sig in ("guestExecutablePath", "writeExecutablePath",
                "Note [Guest executable path]", "APP_JAR_PROPERTY"):
      self.assertIn(sig, src)
    chk = CHECK.read_text(encoding="utf-8")
    for sig in ("--sigint-child", "STILL-ALIVE", "reg-executablePath-deleted"):
      self.assertIn(sig, chk)
if __name__ == "__main__": unittest.main()
