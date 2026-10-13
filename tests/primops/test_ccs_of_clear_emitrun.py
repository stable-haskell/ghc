# SPDX-License-Identifier: Apache-2.0
"""CCS getCCSOf#/clearCCS# emitter/handler checks (Goal 0024 P5, C6).

Family modes compile the candidate CcsFamily + CcsOfCheck/CcsClearCheck
from source on every run against the fixed parent jars
(/tmp/w3-parent-jars) and run the production lowerings through local
Specs (frozen C6 section 5 shapes, not live registration): null-token
nonforcing (would-fault dummy, unevaluated thunk, unlifted) for
getCCSOf#, plus transparent-apply guards and value/exception/block/yield
exec for clearCCS#. Registered modes prove live Primops shapes and
admission/handler wiring (post-coordinator; fail pre-wiring with the
admission refusal, which is the failing-first red).

Run in the P5 worktree: `python3 tests/primops/test_ccs_of_clear_emitrun.py`.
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
FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java"
CHECK_OF = ROOT / "jvm/compiler/test/ghcjvm/compiler/CcsOfCheck.java"
CHECK_CLEAR = ROOT / "jvm/compiler/test/ghcjvm/compiler/CcsClearCheck.java"
CLAIM = ROOT / "primops/families/ccs.json"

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


class CcsOfClearEmitRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for p in (FAMILY, CHECK_OF, CHECK_CLEAR, CLAIM):
            if not p.is_file():
                raise AssertionError(f"missing slice input: {p}")
        for jar in (PARENT_COMPILER, PARENT_RTS):
            if not jar.is_file():
                raise AssertionError(f"missing fixed parent jar: {jar}")
        for name, want in EXPECTED_HASHES.items():
            p = PARENT_DIR / name
            if p.is_file():
                got = _sha256(p)
                if got != want:
                    raise AssertionError(f"parent hash skew {name}: {got} != {want}")
        cls.tmp = tempfile.TemporaryDirectory(prefix="ccs-emitrun-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.classes = Path(cls.tmp.name) / "classes"
        cls.classes.mkdir()
        javac = _tool("javac")
        cp = os.pathsep.join((str(PARENT_COMPILER), str(PARENT_RTS)))
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", cp, "-d", str(cls.classes),
             str(FAMILY), str(CHECK_OF), str(CHECK_CLEAR)],
            cwd=ROOT, capture_output=True, text=True, timeout=180,
        )
        if build.returncode != 0:
            raise AssertionError("narrow compile failed:\n" + build.stderr[-6000:])
        cls.run_cp = os.pathsep.join(
            (str(cls.classes), str(PARENT_COMPILER), str(PARENT_RTS)))

    def _run(self, main: str, mode: str):
        java = _tool("java")
        return subprocess.run(
            [java, "-Xmx1g", "-cp", self.run_cp, main, mode],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )

    def test_of_family_green(self) -> None:
        r = self._run("ghcjvm.compiler.CcsOfCheck", "family")
        self.assertEqual(r.returncode, 0, r.stderr[-4000:] + r.stdout[-4000:])
        for needle in (
            "ok family-emitters",
            "ok shape-getCCSOf",
            "ok exec-forced-null",
            "ok exec-forced-never",
            "ok exec-thunk-null",
            "ok exec-thunk-never",
            "ok exec-unlifted-null",
            "ccsof-checks ",
        ):
            self.assertIn(needle, r.stdout)

    def test_of_registered_red_pre_wiring(self) -> None:
        r = self._run("ghcjvm.compiler.CcsOfCheck", "registered")
        self.assertNotEqual(r.returncode, 0, r.stdout[-2000:])
        combined = r.stdout + r.stderr
        self.assertIn("unsupported primop", combined)

    def test_clear_family_green(self) -> None:
        r = self._run("ghcjvm.compiler.CcsClearCheck", "family")
        self.assertEqual(r.returncode, 0, r.stderr[-4000:] + r.stdout[-4000:])
        for needle in (
            "ok local-handler-registration",
            "ok ordinary-emitter-refusal",
            "ok arity-one",
            "ok result-word",
            "ok action-word-lane",
            "ok tail-value-identity",
            "ok non-tail-value-outer",
            "ok tail-raise-identity",
            "ok tail-block-propagates",
            "ok tail-yield-propagates",
            "ok bottom-entered",
            "ccsclear-checks ",
        ):
            self.assertIn(needle, r.stdout)

    def test_clear_registered_red_pre_wiring(self) -> None:
        r = self._run("ghcjvm.compiler.CcsClearCheck", "registered")
        self.assertNotEqual(r.returncode, 0, r.stdout[-2000:])
        combined = r.stdout + r.stderr
        self.assertIn("unsupported primop", combined)


if __name__ == "__main__":
    unittest.main()
