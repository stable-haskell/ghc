#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (annotweak282): terminal-render GC classification triad.

Regression: a ``WeakTrace`` pass touching the genuine
``MallocOps.AdjustorTerminalCode`` during terminal settlement aborted
fail-closed (the code's own ``Info`` fields are not safe leaves), so a
GC during lazy terminal-message forcing could never complete.

Positive (+): the genuine terminal message and every other guest
capture (``retainedOuter``, ``pendingFailure``, ``pendingMessageCon``,
``pendingHeadCons``, ``pendingRenderFallback``) survive via live stack
slots pushed for the terminal ENTER, with zero aborts and zero deaths.

Negative (-): field-only roots die without masking (the ``Code`` leaf
confers no retention); a malformed unknown ``Code`` capture and a
same-shaped impostor terminal class both refuse fail-closed
(aborted, zero deaths, nothing cleared). Generic ``Info`` fields are
never exempt; ``pendingMessageSeen`` stays an administrative index.

Behavioural: the real TerminalTrace282Test runs from an empty directory.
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
CHECKS = [TEST_DIR / "TerminalTrace282Test.java"]
SRC = ROOT / "jvm/rts/src"
WEAKTRACE = SRC / "ghcjvm/rts/WeakTrace.java"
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


class TerminalTrace282Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="tt282-")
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
                        "ghcjvm.rts.TerminalTrace282Test"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_zero_abort_terminal_settlement(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.zero-abort-terminal-settlement", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_genuine_terminal_message_stack_rooted(self) -> None:
        self.assertIn("ok positive.genuine-terminal-message-stack-rooted", self.out)
        self.assertIn("terminaltrace282 passed=5 failed=0", self.out)

    def test_negative_all_refusals_fail_closed(self) -> None:
        for label in ("ok negative.field-only-root-not-masked",
                      "ok negative.unknown-code-capture-refused",
                      "ok negative.impostor-terminal-shape-refused"):
            self.assertIn(label, self.out)

    def test_source_exact_closed_classification(self) -> None:
        src = WEAKTRACE.read_text(encoding="utf-8")
        self.assertIn("klass == MallocOps.AdjustorTerminalCode.class", src)
        self.assertIn("validateAdjustorTerminalCodeLeaf", src)
        self.assertIn("info.code != c", src)
        self.assertIn('"pendingMessageSeen"', src)
        # Guest fields are never offered from the Code leaf.
        self.assertIn("retention rides live stack slots only", src)


if __name__ == "__main__":
    unittest.main()
