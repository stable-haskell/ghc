#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w303-04): RTS handle I/O — hReady001/002 EOF,
hWaitForInput timeout accuracy, T4889 large-pipe writes.

Regression: WithFileIoOps had no timed hWaitForInput primitive (ready()
is a prompt poll with a fixed ~50 ms grace, so a 400 ms wait could answer
False at ~50 ms), a regular file at EOF answered plain False instead of
throwing the GHC EOF error (<path>: hWaitForInput: end of file), the
stdout coalescer dropped the accepted-prefix count when a flush failed
mid-buffer (a retry then resends buffered bytes: duplication on large
pipes), and FdWrite turned a host broken-pipe into a loud fault with no
EPIPE errno for GHC's silent-exit rule.
Positive (+): FIFO 400 ms wait answers False only at/after deadline,
data arriving mid-wait answers True without consuming the byte, negative
timeout waits indefinitely, 20 000 lines cross a FIFO intact.
Negative (-): seek-to-end and FIFO-writer-close EOF throw
hWaitForInput/end-of-file (errno 0), write-only wait is EBADF, early
reader close makes a large writeAll fail EPIPE. ready() keeps its w273
prompt-False poll contract.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "HandleIoW303Check.java"

def _env():
    java_home = os.environ.get("JAVA_HOME", "")
    path = os.environ.get("PATH", "")
    if java_home:
        path = f"{java_home}/bin:{path}"
    return {**os.environ, "PATH": path}

class W303RtsHandleIoTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "WithFileIoOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
        cls.probe_dir = cached_javac([CHECK], classpath=[RTS], cache_root=work / "cache")
        java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "/usr")) / "bin" / "java")
        cp = f"{cls.probe_dir}{os.pathsep}{RTS}"
        cls.out = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", cp,
            "ghcjvm.rts.HandleIoW303Check"], cwd=str(ROOT), capture_output=True,
            text=True, timeout=300, env=_env())

    @classmethod
    def tearDownClass(cls): cls._tmp.cleanup()

    def _need(self, *names):
        out = self.out.stdout
        for n in names:
            self.assertIn(f"ok {n}", out, n + "\n" + out + self.out.stderr)

    def test_regression(self):
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
        self._need("reg-wait-file-eof-throws", "reg-ready-file-eof-false",
                   "pos-wait-fifo-accurate-timeout")

    def test_positive(self):
        self._need("pos-wait-file-data", "pos-wait-fifo-data-arrives",
                   "pos-wait-fifo-not-consumed", "pos-wait-negative-infinite",
                   "pos-large-pipe-20000-lines", "pos-writeall-large-file")

    def test_negative(self):
        self._need("neg-wait-writeonly-ebadf", "neg-wait-fifo-eof-throws",
                   "neg-writeall-broken-pipe-epipe")

    def test_source_pins(self):
        w = (SRC / "WithFileIoOps.java").read_text(encoding="utf-8")
        for sig in ("waitForInput", '"hWaitForInput"', '"end of file"',
                    "deadlineNanos", "eofError("):
            self.assertIn(sig, w)
        d = (SRC / "DeviceWrite.java").read_text(encoding="utf-8")
        self.assertIn("acceptedPrefix", d)
        f = (SRC / "FdWrite.java").read_text(encoding="utf-8")
        for sig in ("errnoFor", "EPIPE", "accepted"):
            self.assertIn(sig, f)
        self.assertTrue(glob.glob(str(ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "HandleIoW303Check.java")))

if __name__ == "__main__":
    unittest.main()
