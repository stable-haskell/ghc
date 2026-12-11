#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s6c: -O2 preserves thunk sharing (force counts).

Regression: MstgCheck compared only final values across -O0/-O1/-O2, so
an optimizer duplicating an expensive thunk across MCase arms (or per
use) stayed green while recomputing shared work. Fix: SharingParity /
sharingParity / sharingPreserved in MstgEval (value + thunk-update
count equality; identical fail-closed errors preserve, one-sided or
count-changing candidates do not) and checkSharingParity in MstgCheck.
Positive (+): diamond, case-arm-scrutinee and global-CAF thunks each
force exactly once at -O0/-O1/-O2. Negative (-): duplicated-thunk and
one-sided candidates are refused, and a recursive blackhole thunk
(x = x+1) fails closed identically at raw and -O2.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
EVAL = ROOT / "native-hs/mstg/MstgEval.hs"; CHECK = ROOT / "native-hs/mstg/MstgCheck.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PASS_LINES = [f"PASS sharingParity {n} [{t}] forces preserved" for n in ("diamond", "caseArm", "cafCase")
              for t in ("-O0", "-O1", "-O2")]
PASS_LINES += ["PASS sharingParity blackhole raw fails closed (blackhole)",
               "PASS sharingParity blackhole [-O2] identical failure (0 forces)",
               "PASS sharingParity rejects duplicated thunk (1 vs 2 forces)",
               "PASS sharingParity rejects one-sided failure"]
_cache = None
def _run():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w280-s6c-") as td:
        w = Path(td)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm",
                              "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"],
                             cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0, arc.stderr.decode(errors="replace")[-2000:]
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}"
                for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O1", *STRICT, "-threaded", "-rtsopts",
                            "-hide-all-packages", "-package", "base", "-package", "bytestring",
                            "-package", "containers", "-package", "directory", "-package",
                            "filepath", "-package", "process", *incs, "-main-is", "Main",
                            str(ROOT / "native-hs/mstg/MstgCheck.hs"), "-outputdir", str(w / "o"),
                            "-o", str(w / "mstg-check")], cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "mstg-check"), "--limit", "25", "+RTS", "-M512m", "-RTS"],
                           cwd=str(w), capture_output=True, text=True, timeout=600)
    _cache = p.stdout; return _cache
class SourcePin(unittest.TestCase):
    def test_wiring_and_loc(self):
        e, c = EVAL.read_text(encoding="utf-8"), CHECK.read_text(encoding="utf-8")
        for n in ("SharingParity", "sharingParity", "sharingPreserved", "spPreserved", "spRawForces", "spOptForces"):
            self.assertGreaterEqual(e.count(n), 2, n)
        for n in ("checkSharingParity", "caseArmModule", "cafCaseModule", "blackholeModule", "dupDiamondModule"):
            self.assertGreaterEqual(c.count(n), 2, n)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.out = _run()
    def test_positive_forces_preserved_all_tiers(self):
        for line in PASS_LINES: self.assertIn(line, self.out, line)
        for n in ("diamond", "caseArm", "cafCase"):
            self.assertIn(f"PASS sharingParity {n} raw value+1 force", self.out)
    def test_negative_blackhole_and_duplication_refused(self):
        self.assertNotIn("FAIL sharingParity", self.out)
        fails = [l for l in self.out.splitlines() if l.startswith("FAIL ")]
        # Only pre-existing environmental failure may appear: boot corpus absent.
        self.assertTrue(all("boot modules listed" in l for l in fails), fails)
if __name__ == "__main__": unittest.main()
