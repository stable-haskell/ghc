# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w303): RTS errno/strerror + POSIX fs cluster.

Regression (mkdirExists golden): second createDirectory must publish
errno EEXIST (17) and strerror(17) must render "File exists" so the
IOError reads "foo: createDirectory: already exists (File exists)".
DeviceErrno carried no filesystem errno pins at all, Linux
stat layouts claimed a 4-byte dev_t against the documented u64, and
PosixAtOps published a raw (possibly empty/stale) capture on -1.
Positive (+): symlink EEXIST, readlink, fstatat NOFOLLOW, cwd,
open-flag predicates, platform ENOTEMPTY/ELOOP/ENAMETOOLONG.
Negative (-): readlink dir EINVAL, rename/rmdir/opendir/truncate/
fstatat bad-flag refusals, null/pure Addr spans refuse closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixFsW303Check.java"
def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.PosixFsW303Check"], cwd=str(ROOT), capture_output=True,
    text=True, timeout=180, env=env)
class W303RtsPosixFsTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "PosixPathOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w303-posixfs PASS", self.out.stdout)
    for leg in ("pos-symlink", "pos-symlink-exists", "pos-readlink", "pos-fstatat-nofollow",
                "pos-openflags-host", "pos-stat-linux-devwidth", "pos-errno-platform",
                "pos-cwd"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in ("neg-readlink-dir", "neg-rename-missing", "neg-rmdir-nonempty",
                "neg-fstatat-badflag", "neg-truncate-negative", "neg-opendir-missing",
                "neg-mkdir-null-refused", "neg-readlink-ptr-refused"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression(self):
    for leg in ("reg-mkdir-first", "reg-mkdir-exists-errno", "reg-mkdir-exists-stderr"):
      self.assertIn(f"ok {leg}", self.out.stdout)
    self.assertIn("already exists (File exists)", self.out.stdout)
  def test_regression_sources(self):
    for name, sigs in (("DeviceErrno.java", ("EEXIST = 17", "ENOTEMPTY", "ELOOP", "ENAMETOOLONG")),
                       ("StrerrorOps.java", ("EEXIST check", "File exists", "DeviceErrno.ERANGE")),
                       ("PosixStatFieldsOps.java", ('new Layout("linux-x86_64", 0, 8, 8, 8)',
                                                    'new Layout("linux-aarch64", 0, 8, 8, 8)')),
                       ("PosixAtOps.java", ("captured != 0 ? captured : DeviceErrno.EINVAL",))):
      src = (SRC / name).read_text(encoding="utf-8")
      for sig in sigs: self.assertIn(sig, src, name)
if __name__ == "__main__": unittest.main()
