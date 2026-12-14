#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (annotbody280): scheduled Haskell rendering triad.

Regression: an uncaught ``SomeException (ErrorCall ...)`` through a
safe-dynamic callback renders the linked Haskell
``displayExceptionWithInfo`` text verbatim once under the existing
``prog: Uncaught exception`` prefix (pre-fix the outer
``SomeException`` was unwrapped away and only the inner type line /
bare message printed, dropping Haskell exception context such as a
``HasCallStack`` backtrace).

Positive (+): a lazy rendered ``String`` spine is forced cell-by-cell
by the terminal handler and published verbatim at exit 1;
``ExitFailure 9`` inside ``SomeException`` keeps silent exit-code
precedence and the renderer is never entered.

Negative (-): missing program linker and missing renderer fail
closed to the pre-existing ``TopHandler.report`` output at exit 1; a
renderer that raises publishes the raising payload once with the
renderer entered exactly once; a cyclic rendered string fails closed
bounded to the retained inner payload. No Java-synthesized context,
no sub-scheduler, no nested drive.

Behavioural: the real AdjRender280Test runs from an empty directory.
"""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEST_DIR = ROOT / "jvm/rts/test/ghcjvm/rts"
CHECKS = [TEST_DIR / name for name in (
    "AdjRender280Test.java", "AdjWake129Codes.java", "AdjWake129Support.java")]
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600


def find_tool(name: str) -> str:
    cands: list[str] = []
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cands.append(os.path.join(java_home, "bin", name))
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        policy = ("(version 1)(allow default)(deny network*)(deny file-write*)"
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd),
                          timeout=TIMEOUT)


class AdjRender280Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="adjrender280-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    *[str(c) for c in CHECKS]], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2", "-Xmx512m",
                        "-Xverify:all", "-cp", str(cls.classes),
                        "ghcjvm.rts.AdjRender280Test"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_rendered_verbatim_once(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.rendered-verbatim-once", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_lazy_and_exitcode_precedence(self) -> None:
        for label in ("ok positive.lazy-rendered-string-forced",
                      "ok positive.exitcode-precedence-renderer-not-entered",
                      "ok positive.pendingfailure-rooted-without-outer"):
            self.assertIn(label, self.out)
        self.assertIn("adjrender280 passed=11 failed=0", self.out)

    def test_secondary_ioerror_uses_disaster_handler(self):
        self.assertIn("ok regression.ioerror-during-report", self.out)

    def test_negative_all_refusals_fail_closed(self) -> None:
        for label in ("ok regression.rooted-slots-at-renderer-enter",
                      "ok negative.missing-linker-fallback",
                      "ok negative.missing-renderer-fallback",
                      "ok negative.renderer-raises-bounded-fallback",
                      "ok negative.cyclic-rendered-string-bounded",
                      "ok negative.raise-supersedes-retained-outer"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
