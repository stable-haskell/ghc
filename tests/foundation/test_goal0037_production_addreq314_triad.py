#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (addreq314): Haskell eqAddr#/neAddr# numerical Addr equality.

Regression: pinned primops/should_run/T4442.hs Addr# cell -- nullPtr
plusPtr 1234567890123 written into a ByteArray at byte offsets 0..16
reads/indexes back as an inert word, and eqCarrier (the entry
JvmProductionLower emits for eqAddr#/neAddr#) answered false against
the owner-null pure original. Positive: inert/owner-null pure words
match numerically at every signed bound, both orders, through the
fused eqPlusCarrier effective offset (wrapping deltas included);
managed/static/native/StablePtr carrier semantics unchanged.
Negative: inert never equals native/static/managed (no provenance --
deref/numeric authority still refuses), word mismatches stay unequal,
null carriers, foreign/closed/unknown fused bases and unknown owners
refuse loudly. Internal strict lanes (eq, eqPlus, raw-owner eqAddr)
stay unchanged. All assertions are behavioral, in AddrEq314Check."""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AddrEq314Check.java"
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600


def find_tool(name: str) -> str:
    cands: list[str] = []
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cands.append(os.path.join(java_home, "bin", name))
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/" + name))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd),
                          timeout=TIMEOUT)


class AddrEq314Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="addreq314-")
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
                        "ghcjvm.rts.AddrEq314Check"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_t4442_offsets_0_to_16(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok regression-t4442-offset-0",
                      "ok regression-t4442-offset-1",
                      "ok regression-t4442-offset-8",
                      "ok regression-t4442-offset-16",
                      "ok regression-strict-lanes-offset-0",
                      "ok regression-strict-lanes-offset-16"):
            self.assertIn(label, self.out)

    def test_positive_signed_bounds_and_fused_offsets(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok positive-signed-bound--9223372036854775808",
                      "ok positive-signed-bound-0",
                      "ok positive-signed-bound-1234567890123",
                      "ok positive-signed-bound-9223372036854775807",
                      "ok positive-inert-zero-null",
                      "ok positive-eqplus-null-base",
                      "ok positive-eqplus-exact-offset",
                      "ok positive-eqplus-wrap-bounds",
                      "ok positive-managed-carrier",
                      "ok positive-static-carrier",
                      "ok positive-native-segment-carrier",
                      "ok positive-mixed-stableptr-carrier"):
            self.assertIn(label, self.out)
        self.assertIn("addreq314-checks ", self.out)

    def test_negative_cross_provenance_and_refusals(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("ok negative-numeric-mismatch",
                      "ok negative-inert-not-native",
                      "ok negative-strict-lanes-forged",
                      "ok negative-forged-read-refuses",
                      "ok negative-forged-numeric-refuses",
                      "ok negative-inert-not-static",
                      "ok negative-inert-not-managed",
                      "ok negative-eqcarrier-null-left",
                      "ok negative-eqcarrier-null-right",
                      "ok negative-eqplus-null-base",
                      "ok negative-eqplus-foreign-base",
                      "ok negative-eqplus-stableptr-base",
                      "ok negative-eqplus-null-other",
                      "ok negative-closed-eqcarrier",
                      "ok negative-closed-eqplus-base",
                      "ok negative-closed-eqplus-before-null",
                      "ok negative-unknown-eqcarrier-left",
                      "ok negative-unknown-eqcarrier-right",
                      "ok negative-unknown-eqplus-base"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
