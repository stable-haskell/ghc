#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w282-s8c: bit-exact .bmstg/.mstg pipe round-trips.

Regression: ResumableIrCheck pinned only DualWireCodec (BCOR/BSTG/…)
round-trips; the MSTG stdin->stdout pipe contract (canonical bytes
re-emitted bit-exact, malformed magic/version refused fail-closed)
had no dedicated triad in either Haskell check or the pipe.
Positive: canonical BMSTG and .mstg streams survive ghc-ir-pipe
--phase=mstg (and opt-mstg -O0) stdin->stdout byte-identically,
including cross-format and double-hop re-emission.
Negative: empty, bad/truncated magic, wrong major/minor version,
truncated or trailing payloads, and wrong text version/tag all exit
nonzero with empty stdout. No Java is compiled (cached_javac n/a).
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
CHECK_SRC = ROOT / "native-hs/mstg/ResumableIrCheck.hs"
BIN = ROOT / ".build/w282-s8c/bin/ghc-ir-pipe"
OBJ = ROOT / ".build/w282-s8c/obj"
MAGIC = b"BMSTG\x03\x00\x00"
SEED = (
    '(mstg 3 (module "probe" "Probe" "jvm25" "3.0") (header) (advisory)'
    ' (datacons) (tycons) (externals) (items (bind-group f (binds'
    ' (bind (binder (ident "probe" "Probe" "v" "f" - -) (reps) t)'
    ' (thunk (lit (number "int" "42"))))))))\n'
).encode()
WALL = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
        "-Wincomplete-record-updates"]
INCS = [f"-i{ROOT/'native-hs'/d}" for d in
        ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
PKGS = ["-package", "ghc", "-package", "ghc-boot", "-package", "base",
        "-package", "bytestring", "-package", "containers", "-package",
        "directory", "-package", "filepath", "-package", "process",
        "-package", "unix", "-package", "array"]


def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True,
                          timeout=timeout, cwd=str(ROOT))


def build(ghc, src, out):
    stale = (not out.is_file() or out.stat().st_mtime <
             max(src.stat().st_mtime, PIPE_SRC.stat().st_mtime))
    if stale:
        OBJ.mkdir(parents=True, exist_ok=True)
        out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O0", *WALL, "-threaded", "-rtsopts",
                 *PKGS, *INCS, "-main-is", "Main", str(src),
                 "-outputdir", str(OBJ), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]


class ResumableIrRoundTripTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc")
        assert ghc, "ghc not found (use the pinned fast PATH)"
        build(ghc, PIPE_SRC, BIN)
        # Compile-only proof for the Haskell check suite (-Wall -Werror
        # on ResumableIrCheck.hs); running it needs a boot corpus.
        build(ghc, CHECK_SRC, ROOT / ".build/w282-s8c/bin/resumable-ir-check")
        r = run([str(BIN), "--phase=mstg"], data=SEED)
        assert r.returncode == 0, r.stderr[-500:]
        cls.bmstg = r.stdout
        r = run([str(BIN), "--phase=mstg", "--out-fmt=sexpr"],
                data=cls.bmstg)
        assert r.returncode == 0, r.stderr[-500:]
        cls.mstg = r.stdout

    def pipe(self, args, data):
        r = run([str(BIN), *args], data=data, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(r.stderr, b"")
        return r.stdout

    def test_positive_bin_bit_exact(self):
        self.assertTrue(self.bmstg.startswith(MAGIC))
        self.assertEqual(self.pipe(["--phase=mstg"], self.bmstg), self.bmstg)
        self.assertEqual(
            self.pipe(["--phase=mstg"],
                      self.pipe(["--phase=mstg"], self.bmstg)), self.bmstg)
        self.assertEqual(
            self.pipe(["--phase=opt-mstg", "-O0"], self.bmstg), self.bmstg)

    def test_positive_text_bit_exact_and_cross_format(self):
        self.assertTrue(self.mstg.startswith(b"(mstg"))
        self.assertEqual(
            self.pipe(["--phase=mstg", "--out-fmt=sexpr"], self.mstg),
            self.mstg)
        self.assertEqual(
            self.pipe(["--phase=mstg", "--out-fmt=sexpr"], self.bmstg),
            self.mstg)
        self.assertEqual(self.pipe(["--phase=mstg"], self.mstg), self.bmstg)

    def test_regression_sources_pin_contract(self):
        self.assertLessEqual(
            len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        check = CHECK_SRC.read_text(encoding="utf-8")
        for needle in ("mstg/bin-bit-exact", "mstg/txt-bit-exact",
                       "mstgPipeChecks", "thawAny"):
            self.assertIn(needle, check)
        pipe = PIPE_SRC.read_text(encoding="utf-8")
        for needle in ("checkBmstgHeader", "roundTripBinaryBytes",
                       "Note [W282 bit-exact pipe]"):
            self.assertIn(needle, pipe)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_negative_malformed_magic_and_version(self):
        good, txt = self.bmstg, self.mstg
        def mut(i, v):
            b = bytearray(good); b[i] = v; return bytes(b)
        txt_bad_ver = txt.replace(b"(mstg", b"(mstg", 1)
        i = txt.index(b"3", txt.index(b"mstg"))
        txt_bad_ver = txt[:i] + b"4" + txt[i + 1:]
        txt_bad_tag = b"(bmstg" + txt[6:]
        cases = {
            "empty": b"", "garbage": b"hello\n",
            "magic-flip": b"X" + good[1:], "magic-5th": mut(4, 0x58),
            "version-2": mut(5, 2), "version-4": mut(5, 4),
            "minor-1": mut(7, 1), "prefix-B": b"B", "prefix-BMST": b"BMST",
            "trunc-header5": good[:5], "trunc-header7": good[:7],
            "trunc-payload": good[:-3], "trailing": good + b"\x00",
            "txt-version-4": txt_bad_ver, "txt-tag": txt_bad_tag,
            "txt-trailing": txt + b"x",
        }
        for name, data in cases.items():
            for phase in ("mstg", "opt-mstg"):
                r = run([str(BIN), f"--phase={phase}"], data=data,
                        timeout=120)
                self.assertNotEqual(r.returncode, 0, (name, phase))
                self.assertEqual(r.stdout, b"", (name, phase))


if __name__ == "__main__":
    unittest.main()
