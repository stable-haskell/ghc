# SPDX-License-Identifier: Apache-2.0
"""OffAddr64 30-op emitter check (Goal 0024 P6, BUILD policy).

Family mode compiles the candidate OffAddr64Family + OffAddr64Check from
source on every run against the fixed parent jars (/tmp/w3-parent-jars),
plus the frozen Luna Addr/NativeSegment build-reference sources (the
parent jars predate the readInt64Off/readInt64OffAt seam, so the
reference sources are compiled into the run classes dir, shadowing the
parent RTS classes), and runs the production emitters through local Specs
(frozen shapes, not live registration) with relocated slots,
LE/unaligned/element-vs-byte positives, signed/unsigned and double
bit-pattern coverage, and fail-closed negatives. Registered mode proves
live Primops shapes (post-coordinator wiring; fails pre-wiring with the
admission refusal, which is the failing-first red).

Run in the P6 worktree: `python3 tests/primops/test_offaddr64_emitrun.py`.
Uses timeout 120 and -Xmx1g per slice contract. No GHC/native/heavy gates.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddr64Family.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/OffAddr64Check.java"
CLAIM = ROOT / "primops/families/offaddr64.json"
REF_ADDR = ROOT / "jvm/rts/src/ghcjvm/rts/Addr.java"
REF_SEG = ROOT / "jvm/rts/src/ghcjvm/rts/NativeSegment.java"

PARENT_DIR = Path("/tmp/w3-parent-jars")
PARENT_COMPILER = PARENT_DIR / "ghc-jvm-compiler.jar"
PARENT_RTS = PARENT_DIR / "ghc-jvm-rts.jar"

EXPECTED_HASHES = {
    "ghc-jvm-compiler.jar": "a0857de4051df8f4f7a00d88b62b69b3e63b76ed3f198d65fbab2a29cb1a0dff",
    "ghc-jvm-compiler-test.jar": "a26c562049dd1a5966f8c72c8af932c0e7c5d4c0f8b0e4a8d99825e963f6d212",
    "ghc-jvm-rts.jar": "5feb952a57905d11610104803c985c90b03729357e010531f5cf5781a73c97b5",
}


def _tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        p = Path(home) / "bin" / name
        if p.is_file():
            return str(p)
    found = shutil.which(name)
    if found is None:
        raise AssertionError(f"{name} not found (no JAVA_HOME, none on PATH)")
    return found


def _sha256(path: Path) -> str:
    import hashlib

    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


class OffAddr64EmitRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for p in (FAMILY, CHECK, CLAIM, REF_ADDR, REF_SEG):
            if not p.is_file():
                raise AssertionError(f"missing slice input: {p}")
        for jar in (PARENT_COMPILER, PARENT_RTS):
            if not jar.is_file():
                # Environmental precondition (Root R16 review): the
                # historical pre-wiring RED proof needs the pinned parent
                # jars; absent them the class skips with reason instead of
                # erroring a clean checkout. The integrated
                # registered-GREEN proof is the reg_suite registered leg.
                # Present-but-wrong jars still fail below (hash skew).
                raise unittest.SkipTest(f"pinned parent jar absent: {jar}")
        for name, want in EXPECTED_HASHES.items():
            p = PARENT_DIR / name
            if p.is_file():
                got = _sha256(p)
                if got != want:
                    raise AssertionError(f"parent hash skew {name}: {got} != {want}")
        cls.tmp = tempfile.TemporaryDirectory(prefix="offaddr64-emitrun-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.classes = Path(cls.tmp.name) / "classes"
        cls.classes.mkdir()
        javac = _tool("javac")
        cp = os.pathsep.join((str(PARENT_COMPILER), str(PARENT_RTS)))
        build = subprocess.run(
            [javac, "-Xlint:all", "-Werror", "-cp", cp, "-d", str(cls.classes),
             str(REF_ADDR), str(REF_SEG), str(FAMILY), str(CHECK)],
            cwd=ROOT, capture_output=True, text=True, timeout=180,
        )
        if build.returncode != 0:
            raise AssertionError("narrow compile failed:\n" + build.stderr[-6000:])
        cls.run_cp = os.pathsep.join(
            (str(cls.classes), str(PARENT_COMPILER), str(PARENT_RTS)))

    def _run(self, mode: str):
        java = _tool("java")
        return subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", self.run_cp, "ghcjvm.compiler.OffAddr64Check", mode],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )

    def test_family_mode_green(self) -> None:
        r = self._run("family")
        self.assertEqual(r.returncode, 0, r.stderr[-4000:] + r.stdout[-4000:])
        for needle in (
            "ok family-30-emitters",
            "ok int64-scaled-index",
            "ok lanes-alias-int",
            "ok word-ffff-unsigned",
            "ok as64-byte-offset",
            "ok double-bitexact-3ff0000000000000",
            "ok double-oracle-roundtrip-0",
            "ok evb-distinct",
            "ok neg-past-end-read-x20",
            "ok neg-past-end-write-x10",
            "ok neg-short-span-read-x20",
            "ok neg-mul-overflow-element-x10",
            "ok neg-pure-element-read",
            "ok neg-closed-element-write",
            "ok neg-refused-writes-unchanged",
            "offaddr64-checks ",
        ):
            self.assertIn(needle, r.stdout)

    def test_registered_mode_red_pre_wiring(self) -> None:
        r = self._run("registered")
        self.assertNotEqual(r.returncode, 0, r.stdout[-2000:])
        combined = r.stdout + r.stderr
        self.assertIn("unsupported primop", combined)


if __name__ == "__main__":
    unittest.main()
