#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (addr302): minusAddr# against nullPtr.

Regression: T2917a refused NATIVE vs PURE for an alloca pointer minus
nullPtr. T4442 must subtract a live StablePtr from nullPtr as its signed
id, with no ClassCastException. Positive: object, fused-after-plus, and
two-lane words, both orders, allowUserFfi on and off, D-136 borrow kept.
Negative: nonzero, inert, bogus, released, Java null, managed, static,
and closed owners fail closed. Behavior is NullMinus302Check's main.
"""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/NullMinus302Check.java"
SRC = ROOT / "jvm/rts/src"
ADDR = SRC / "ghcjvm/rts/Addr.java"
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


class Addr302Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="addr302-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    str(CHECK)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-Xmx1g", "-cp", str(cls.classes),
                        "ghcjvm.rts.NullMinus302Check"], cls.work)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_t2917a_t4442(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok regression-t2917a-object",
                      "ok regression-t2917a-object-rev",
                      "ok regression-t2917a-fused-plus",
                      "ok regression-t2917a-fused-by",
                      "ok regression-t2917a-fused-carrier",
                      "ok regression-t2917a-lane",
                      "ok regression-t4442-stable-minus-null",
                      "ok regression-t4442-null-minus-stable",
                      "ok regression-t4442-lane",
                      "ok regression-t4442-fused-carrier"):
            self.assertIn(label, self.out)
        self.assertNotIn("ClassCastException", self.out)
        self.assertIn("nullminus302-checks ", self.out)

    def test_positive_null_and_borrow(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok positive-same-owner", "ok positive-pure-null",
                      "ok positive-ffi-native-null", "ok positive-signed-high",
                      "ok positive-d136-borrow", "ok positive-external-minus-null",
                      "ok positive-managed-same", "ok positive-stable-not-addr",
                      "ok positive-ffi-stable-word", "ok positive-ffi-stable-pair"):
            self.assertIn(label, self.out)
        text = ADDR.read_text()
        self.assertIn(
            "public static long minusCarrier(Object left, Object right)", text)
        self.assertNotIn("new Addr(sp.id", text)

    def test_negative_refusals(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok negative-nonzero", "ok negative-nonzero-rev",
                      "ok negative-nonzero-lane", "ok negative-fused-nonzero",
                      "ok negative-fused-nonzero-rev",
                      "ok negative-unrelated-native",
                      "ok negative-unrelated-external",
                      "ok negative-ffi-off-borrow", "ok negative-inert-zero",
                      "ok negative-inert-zero-rev", "ok negative-inert-lane",
                      "ok negative-inert-fused", "ok negative-inert-bits",
                      "ok negative-static", "ok negative-static-rev",
                      "ok negative-static-lane", "ok negative-managed",
                      "ok negative-managed-rev", "ok negative-managed-lane",
                      "ok negative-js-null", "ok negative-js-null-right",
                      "ok negative-js-null-minus", "ok negative-closed",
                      "ok negative-closed-rev", "ok negative-closed-fused",
                      "ok negative-closed-lane", "ok negative-bogus",
                      "ok negative-bogus-rev", "ok negative-bogus-lane",
                      "ok negative-bogus-coincident",
                      "ok negative-noffi-stable-word",
                      "ok negative-noffi-stable-pair", "ok negative-released",
                      "ok negative-released-rev", "ok negative-released-lane",
                      "ok negative-released-ffi-word",
                      "ok negative-stable-fused-delta",
                      "ok negative-stable-plus-carrier",
                      "ok negative-stable-lane-offset"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
