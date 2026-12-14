#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (ptrtests253): inert ByteArray pointer-word triad.

Regression: ByteArrayPointerCheck/StablePtrCellCheck pinned the obsolete
D-110 refusals (unregistered/unaligned/unpinned loads refusing) that the
addr253/stable253 production lanes replaced with inert words. Positive:
unpinned and disjoint-unregistered Addr# loads are inert Addr words
(isInertWord, exact token, distinct from Addr.pure; zero is canonical
null) and StablePtr# loads are private opaque objects whose bits
re-store byte-exactly onto a fresh plain array; genuine-carrier writes
still register. Negative: inert deref/free refuse, registered/stale,
partial-overlap, cross-kind, and mutable-index/frozen-read/write shape
refusals (and every direct OffAddr refusal) fail closed. All assertions
are behavioral, in the two Java checks' mains."""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src"
CHECKS = [ROOT / "jvm/rts/test/ghcjvm/rts/ByteArrayPointerCheck.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/StablePtrCellCheck.java"]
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
    return subprocess.run(cmd, cwd=str(cwd), capture_output=True,
                          text=True, timeout=TIMEOUT)


class PtrTests253Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="ptrtests253-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath",
                    str(SRC), *[str(c) for c in CHECKS]], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.outs: dict[str, str] = {}
        cls.rcs: dict[str, int] = {}
        for main in ("ByteArrayPointerCheck", "StablePtrCellCheck"):
            proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-Xmx1g", "-cp", str(cls.classes),
                        f"ghcjvm.rts.{main}"], cls.empty_cwd)
            self_out = proc.stdout + proc.stderr
            cls.outs[main], cls.rcs[main] = self_out, proc.returncode

    def assertLabels(self, main: str, labels: tuple[str, ...]) -> None:
        self.assertEqual(self.rcs[main], 0, self.outs[main][-3000:])
        for label in labels:
            self.assertIn(label, self.outs[main])

    def test_regression_addr_inert_loads(self) -> None:
        self.assertLabels("ByteArrayPointerCheck", (
            "ok elem-written-unregistered-inert",
            "ok elem-written-unregistered-inert-deref",
            "ok pure-written-unregistered-inert",
            "ok index-written-unregistered-inert",
            "ok unknown-cell-elem-inert",
            "ok scale-unaligned-disjoint-inert",
            "ok migrate-unpinned-inert",
            "bytearraypointer-checks 139"))

    def test_regression_stable_inert_loads(self) -> None:
        self.assertLabels("StablePtrCellCheck", (
            "ok carrier-heap-read-inert",
            "ok carrier-heap-read-inert-deref",
            "ok carrier-heap-read-inert-free",
            "ok untouched-zero-inert",
            "ok ba-unregistered-elem-inert",
            "ok ba-index-unregistered-inert",
            "ok migrate-unregistered-inert",
            "ok shape-inert-nested-only"))

    def test_positive_exact_bytes_and_registered(self) -> None:
        self.assertLabels("ByteArrayPointerCheck", (
            "ok index-heap-inert-null",
            "ok read-heap-inert-null",
            "ok write-heap-inert-bytes",
            "ok scale-elem8-cell64-inert",
            "ok scale-unaligned-zero-inert-null",
            "ok registered-elem-profile",
            "ok elem-null-roundtrip",
            "ok migrate-reregistered"))
        self.assertLabels("StablePtrCellCheck", (
            "ok carrier-heap-write-registers",
            "ok carrier-heap-writeAt-registers",
            "ok ba-elem-identical",
            "ok ba-write-elem-roundtrip",
            "ok fp1-ba-read-inert",
            "ok migrate-reregistered"))

    def test_negative_refusals_stay_guarded(self) -> None:
        self.assertLabels("ByteArrayPointerCheck", (
            "ok index-mutable-carrier",
            "ok read-frozen-carrier",
            "ok write-frozen-carrier",
            "ok stale-word-elem",
            "ok scale-unaligned-1",
            "ok span-max-unaligned",
            "ok closed-target-elem"))
        self.assertLabels("StablePtrCellCheck", (
            "ok carrier-mutable-index",
            "ok carrier-frozen-read",
            "ok carrier-frozen-write",
            "ok ba-indexAt-unregistered",
            "ok fp1-off-index-unreg",
            "ok cross-ba-lifted-over-fa2",
            "ok stale-ba-read"))


if __name__ == "__main__":
    unittest.main()
