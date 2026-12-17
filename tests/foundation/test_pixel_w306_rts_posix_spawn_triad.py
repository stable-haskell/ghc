# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w306): RTS PosixFd/Spawn/Wait.
Regression: dup2(fd,fd) is a kernel no-op, yet PosixFdOps unconditionally
called ofdReleaseLocked(inew), silently dropping a live OFD hold so a
second fd could lock the file outright. Positive (+): dup alias shares
the description, distinct dup2 replaces the target, closed-fd reuse
reads live, spawn cwd+explicit/empty env reach the child, WIFEXITED/
WEXITSTATUS/WIFSIGNALED/WTERMSIG/WCOREDUMP decode, WNOHANG waitpid
answers 0 inline on a running child. Negative (-): negative fds fail
EBADF, out-of-int32 dup2 target refuses REFUSED, nonblocking OFD
conflict answers -1/EAGAIN, waitpid selector pid answers -1/EINVAL.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixFdSpawnW306Check.java"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
POS = ("pos-open-two", "pos-ofd-lock-fd1", "pos-dup-alias", "pos-dup2-newtarget",
       "pos-ofd-unlock", "pos-ofd-relock-alias", "pos-close-alias", "pos-reuse-open",
       "pos-spawn-cwd-env", "pos-spawn-empty-env", "pos-wait-exited",
       "pos-wait-signaled", "pos-wait-core", "pos-sleeper-spawn",
       "pos-waitpid-nohang-running", "pos-sleeper-terminated")
NEG = ("neg-dup-negfd", "neg-dup2-negnew", "neg-close-negfd",
       "neg-dup2-lane-refused", "neg-ofd-nonblocking-eagain",
       "neg-waitpid-selector-einval")


class W306RtsPosixSpawnTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "PosixFdOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls.out_dir = cached_javac([CHECK], classpath=[RTS])
        env = {k: v for k, v in os.environ.items() if not k.startswith("GHCRTS")}
        env.pop("JAVA_TOOL_OPTIONS", None)
        java = shutil.which("java") or "/usr/bin/java"
        cls.out = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp",
             f"{cls.out_dir}{os.pathsep}{RTS}", "ghcjvm.rts.PosixFdSpawnW306Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)

    def test_regression(self):
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
        self.assertIn("PosixFdSpawnW306Check: PASS", self.out.stdout)
        for leg in ("reg-self-dup2-ret", "reg-self-dup2-keeps-ofd"):
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_positive(self):
        for leg in POS:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_negative(self):
        for leg in NEG:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_regression_sources(self):
        src = (SRC / "PosixFdOps.java").read_text(encoding="utf-8")
        self.assertIn("if (iold != inew)", src)
        self.assertIn("PosixFdTable.noteAlias(inew, iold)", src)
        ws = (SRC / "WaitStatusOps.java").read_text(encoding="utf-8")
        for sig in ("wifExitedOn", "wifSignaledOn", "wTermSigOn", "wCoreDumpOn"):
            self.assertIn(sig, ws)


if __name__ == "__main__":
    unittest.main()
