#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (adj256): exact-shape safe "dynamic" adjustor triad.

Regression: the pre-existing ``int,...->int`` lane still parks, runs
READY on the caller's Scheduler and settles its W1 result.

Positive (+): ``->void`` against descriptor ``v`` settles only the
actual unit constructor (both verified spellings); ``int64->int64``
against ``LL`` and ``word64->word64`` against ``ll`` box arguments with
the exact ``I64#``/``W64#`` prim constructors and settle only exact
wide results (41+1, -6+1 with errno restored, 4+2, all-ones bits with
errno restored); on the erased int lane the exact ``True``/``False``
constructors settle as 1/0 (ffi011).

Negative (-): forged/mismatched descriptors refuse as incompatible;
cross combinations (``word64->int``, ``int64->word64``, ``int->void``,
multi-arg int64, ``->word64``) refuse as unsupported; malformed settled
results (W1 on the void lane, non-I64# on the int64 lane, arbitrary or
tag-forged C0 on the Bool lane) fault the caller; non-Long and
wrong-count arguments refuse before park. No native fallback.

Behavioural: the real Adj256Check runs from an empty directory.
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
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Adj256Check.java"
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


class Adj256Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="adj256-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    str(CHECK)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2", "-Xmx512m",
                        "-Xverify:all", "-cp", str(cls.classes),
                        "ghcjvm.rts.Adj256Check"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_int_lane_preserved(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.int-lane-preserved", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_exact_shapes(self) -> None:
        for label in ("ok positive.void-unit",
                      "ok positive.int64-add-one",
                      "ok positive.int64-negative-errno",
                      "ok positive.word64-add-two",
                      "ok positive.word64-maxbound-bits-errno",
                      "ok positive.bool-true-false"):
            self.assertIn(label, self.out)
        self.assertIn("adj256 passed=11 failed=0", self.out)

    def test_negative_all_refusals_fail_closed(self) -> None:
        for label in ("ok negative.forged-descriptor-refused",
                      "ok negative.unsupported-combinations-refused",
                      "ok negative.malformed-result-refused",
                      "ok negative.bad-arguments-refused"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
