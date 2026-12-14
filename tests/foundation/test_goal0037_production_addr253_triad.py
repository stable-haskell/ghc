#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (addr253): pure inert Addr# word-copy triad.

Regression: CheckBoundsOK's 0x7b-filled mutable unpinned array read at 0
(and frozen-unpinned index at arbitrary byte offsets) refused with
``readAddrOffAddr# unregistered pointer cell at 0``. The Java check runs
the exact upstream shape (read unpinned, write pinned, index frozen,
write back unpinned) over sizes 0..32 at element and byte granularity.
Positive: byte-exact copies over the full logical span, zero-to-null,
registered pinned provenance stays exact native, 2-lane reboxing keeps
inertness. Negative: inert bits colliding with a live handle grant no
deref/numeric/FFI/OffAddr authority; pinned unregistered/stale/closed,
shape, span and static/managed/closed values fail closed. All
assertions are behavioral, in AddrWord253Check's main."""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AddrWord253Check.java"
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


class Addr253Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="addr253-")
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
                        "-Xmx1g", "-cp", str(cls.classes),
                        "ghcjvm.rts.AddrWord253Check"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_checkbounds_0x7b_unpinned(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok regression-at0-0x7b", "ok regression-elem-read-32-3",
                      "ok regression-byte-read-32-24",
                      "ok regression-byte-index-32-17",
                      "ok regression-no-pin-side-effect-32"):
            self.assertIn(label, self.out)

    def test_positive_inert_copies_and_registered_exact(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok positive-byte-copy-exact", "ok positive-last-element",
                      "ok positive-zero-elem-null", "ok positive-rebox-preserves",
                      "ok positive-plus-preserves", "ok positive-registered-exact",
                      "ok positive-registered-deref"):
            self.assertIn(label, self.out)
        self.assertIn("addrword253-checks ", self.out)

    def test_negative_forgery_and_refusals(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok negative-forged-is-inert", "ok negative-forged-not-target",
                      "ok negative-forged-offaddr-lane", "ok negative-forged-lt",
                      "ok negative-pinned-unregistered-elem",
                      "ok negative-pinned-stale", "ok negative-closed-target",
                      "ok negative-pinned-overlap-unaligned",
                      "ok negative-span-overflow", "ok negative-static-value-pure",
                      "ok negative-managed-value-pure"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
