#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (addr13ret88): lane.lowering production-contract triad.

Regression: the old leg passed on a reflective probe of the removed
ghcjvm.compiler.AddrAbiLowering, else on existence of a CWD-relative
source file, so it failed (or passed vacuously) depending on the
working directory and guaranteed nothing about emitted code. Running
the real Wave13SlimAddrCheck from an empty temporary directory is the
exact reproducer: no jvm/compiler tree exists there.
Positive: the production emitter's RTS calls (Addr.pure for int2Addr#,
getfield token for addr2Int#, Addr.box 2-lane reboxing) round-trip for
every profile. Negative: closed native and unknown owners fail closed
inside Addr.box, asserted by the Java check itself."""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave13SlimAddrCheck.java"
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
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd),
                          timeout=TIMEOUT)


class Addr13Ret88Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="addr13ret88-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    str(CHECK)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        # Empty CWD: no repository-relative tree is reachable from here.
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-XX:+UseCompactObjectHeaders", "-Xmx1g",
                        "-Xverify:all", "-cp", str(cls.classes),
                        "ghcjvm.rts.Wave13SlimAddrCheck"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_cwd_independent_lowering(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok lane.lowering", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_production_contract(self) -> None:
        for label in ("ok prod.int2addr-addr2int", "ok prod.box-roundtrip",
                      "ok prod.addr2int", "ok lane.box", "ok lane.tramp-addrw1"):
            self.assertIn(label, self.out)
        self.assertIn("wave13-slim-addr-cases ", self.out)

    def test_negative_fail_closed(self) -> None:
        for label in ("ok prod.box-closed-refused", "ok prod.box-unknown-refused",
                      "ok refuse.native-closed", "ok managed.read-refuses"):
            self.assertIn(label, self.out)
        self.assertNotIn("FAIL prod.", self.out)
        self.assertNotIn("FAIL lane.lowering", self.out)


if __name__ == "__main__":
    unittest.main()
