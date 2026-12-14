#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (auth253): inert Addr# words never promote through FFI.

Regression: an inert copy (pure ByteArray load, sentinel owner, PURE
profile) of a live registered wrapper stub's raw address invoked the
real callback through ``<dynamic>`` and freed the real registration
through the raw ``freeHaskellFunctionPtr`` leg by bit coincidence; bits
of a live C string likewise crossed as a pure raw token. The Java check
runs the exact coincidence shapes for dynamic invocation, both free
legs and ``requestAdjustor``. Positive: pure null, pure raw tokens,
native and static carriers keep their established conversions, the
real stub still returns 42 through ``<dynamic>`` and frees, and
strlen/memchr/realloc/free round-trips stay exact. Negative: both
``toNativeAddress`` overloads, plan/generic downcalls, memcpy/memchr
spans, C-finalizer invocation, CString descriptor reads, wrapper
classification and Weak attach all refuse inert words (including a
zero-token inert and a zero-reboxed-then-restored inert) deterministically
with live targets untouched; raw zero loads stay canonical null;
``ghcjvm.allowUserFfi`` is never set. All assertions are behavioral,
in InertFfi254Check's main."""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/InertFfi254Check.java"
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


class Auth253Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="auth253-")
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
                        "ghcjvm.rts.InertFfi254Check"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_bit_coincidence_cannot_invoke_or_free(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok regression-inert-shape", "ok regression-rebox-stays-inert",
                      "ok regression-zero-rebox-shape", "ok regression-zero-rebox-eq-plus",
                      "ok regression-zero-rebox-restored-shape",
                      "ok regression-zero-restored-bits",
                      "ok regression-zero-boxed-tonative-refused",
                      "ok regression-zero-restored-tonative-refused",
                      "ok regression-zero-restored-dynamic-refused",
                      "ok regression-dynamic-inert-refused",
                      "ok regression-freefn-inert-refused",
                      "ok regression-free-inert-refused",
                      "ok regression-requestadjustor-inert-fault",
                      "ok regression-stub-still-live",
                      "ok regression-double-free-refused"):
            self.assertIn(label, self.out)

    def test_positive_legitimate_conversions_unchanged(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok positive-raw-zero-load-null", "ok positive-ordinary-zero-box-null",
                      "ok positive-noncolliding-zero-rebox-restores",
                      "ok positive-java-null-segment", "ok positive-pure-null-segment",
                      "ok positive-native-conversion",
                      "ok positive-pure-token-conversion",
                      "ok positive-static-conversion", "ok positive-strlen-native",
                      "ok positive-strlen-pure", "ok positive-memchr-pure",
                      "ok positive-critical-pure", "ok positive-cfinalizer-null-noop",
                      "ok positive-realloc-legit", "ok positive-free-nullline"):
            self.assertIn(label, self.out)
        self.assertIn("inertffi254-checks ", self.out)

    def test_negative_inert_refusals_every_ingress(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok negative-tonative1-inert", "ok negative-tonative3-inert",
                      "ok negative-tonative-zero-inert", "ok negative-zero-rebox-restored-inert",
                      "ok negative-zero-rebox-tonative-refused",
                      "ok negative-zero-rebox-memchr-refused",
                      "ok negative-free-inert",
                      "ok negative-realloc-inert", "ok negative-strlen-inert",
                      "ok negative-plan-strlen-inert", "ok negative-memcpy-inert",
                      "ok negative-memcpy-dst-untouched", "ok negative-memchr-inert",
                      "ok negative-critical-inert-miss",
                      "ok negative-createadjustor-inert-typestr",
                      "ok negative-pinnedfree-inert-false",
                      "ok negative-wrappercfinalizer-inert-null",
                      "ok negative-cfinalizer-inert-fp",
                      "ok negative-weak-attach-inert-faults",
                      "ok negative-target-untouched"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
