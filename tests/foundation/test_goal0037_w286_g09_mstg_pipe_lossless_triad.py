#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w286-g09: lossless .bmstg/.mstg pipe + corrupt refusal.

Regression: the text leg had no canonical round-trip gate (binary leg
had roundTripBinaryBytes since w282), so the identity pipe leg
silently normalized non-canonical .mstg; the text parser had no
nesting bound (binary thaw caps at 4096); MstgLint never checked
datacon arity vs field reps nor duplicate datacon/tycon/external/
header entries, so drifted tables reached backends.
Positive (+): canonical .bmstg/.mstg survive identity legs (mstg,
opt-mstg -O0) bit-exact incl. double hops; cross-format conversion
and --lint on a well-formed module pass.
Negative (-): non-canonical text on identity legs, >4096-deep text,
arity/layout drift and duplicate table entries under --lint, and
truncated/trailing/bad-version streams all refuse rc!=0, empty
stdout. No Java compiled (cached_javac n/a, pure Haskell)."""
from __future__ import annotations
import glob, shutil, subprocess, sys, hashlib, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
CODEC_SRC = ROOT / "native-hs/mstg/MstgCodec.hs"
LINT_SRC = ROOT / "native-hs/mstg/MstgLint.hs"
BASE = ROOT / ".build/w286-g09"; BIN = BASE / "bin/ghc-ir-pipe"; OBJ = BASE / "obj"
MAGIC = b"BMSTG\x03\x00\x00"
MK = '(ident "probe" "Probe" "v" "Mk" - -)'
TC = '(ident "probe" "Probe" "v" "T" - -)'
def seed(arity=1, dup=False, body='(con %s (args (lit (number "int64" "42"))))' % MK):
    dc = f'(datacon {MK} {TC} 1 {arity} (fields "int64"))'
    return ('(mstg 3 (module "probe" "Probe" "jvm25" "3.0") (header) (advisory) '
            f'(datacons {dc}{dc if dup else ""}) (tycons (tycon {TC} (ctor {MK} 1))) (externals) '
            '(items (bind-group f (binds (bind (binder (ident "probe" "Probe" "v" "f" - -) (reps) t) '
            f'(thunk {body}))))))\n').encode()
WALL = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
PKGS = ["-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package",
        "bytestring", "-package", "containers", "-package", "directory",
        "-package", "filepath", "-package", "process", "-package", "unix", "-package", "array"]
def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc):
    dig = hashlib.sha256(b"".join(p.read_bytes() for p in
        (PIPE_SRC, CODEC_SRC, LINT_SRC))).hexdigest()
    stamp = BASE / "stamp"
    if BIN.is_file() and stamp.is_file() and stamp.read_text().strip() == dig:
        return
    OBJ.mkdir(parents=True, exist_ok=True); BIN.parent.mkdir(parents=True, exist_ok=True)
    ic = next((str(Path(p).parent) for p in sorted(glob.glob("/nix/store/*libiconv*/lib/libiconv.dylib"))), None)
    extra = ["-L" + ic] if ic else []
    r = run([ghc, "--make", "-O0", *WALL, "-threaded", "-rtsopts", *PKGS, *INCS, *extra,
             "-main-is", "Main", str(PIPE_SRC), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1500)
    assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
    stamp.write_text(dig + "\n", encoding="utf-8")
class W286G09Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = None
        for c in [shutil.which("ghc")] + sorted(glob.glob("/nix/store/*9.14*/bin/ghc")):
            if c and Path(c).is_file() and "9.14" in run([c, "--version"], timeout=60).stdout.decode():
                ghc = c; break
        assert ghc, "no GHC 9.14 found"
        build(ghc)
        r = run([str(BIN), "--phase=mstg"], data=seed()); assert r.returncode == 0, r.stderr[-500:]
        cls.bmstg = r.stdout
        r = run([str(BIN), "--phase=mstg", "--out-fmt=sexpr"], data=cls.bmstg)
        assert r.returncode == 0, r.stderr[-500:]
        cls.mstg = r.stdout
    def pipe(self, args, data):
        r = run([str(BIN), *args], data=data, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(r.stderr, b""); return r.stdout
    def refuse(self, args, data, needle=b""):
        r = run([str(BIN), *args], data=data, timeout=120)
        self.assertNotEqual(r.returncode, 0, args)
        self.assertEqual(r.stdout, b"", args)
        if needle: self.assertIn(needle, r.stderr)
        return r
    def test_positive_identity_bit_exact(self):
        self.assertTrue(self.bmstg.startswith(MAGIC)); self.assertTrue(self.mstg.startswith(b"(mstg"))
        self.assertEqual(self.pipe(["--phase=mstg"], self.bmstg), self.bmstg)
        self.assertEqual(self.pipe(["--phase=mstg", "--out-fmt=sexpr"], self.mstg), self.mstg)
        twice = self.pipe(["--phase=mstg"], self.pipe(["--phase=mstg"], self.bmstg))
        self.assertEqual(twice, self.bmstg)
        self.assertEqual(self.pipe(["--phase=opt-mstg", "-O0"], self.bmstg), self.bmstg)
        self.assertEqual(self.pipe(["--phase=mstg", "--out-fmt=sexpr"], self.bmstg), self.mstg)
        self.assertEqual(self.pipe(["--phase=mstg"], self.mstg), self.bmstg)
    def test_positive_lint_clean_module(self):
        self.assertEqual(self.pipe(["--phase=mstg", "--lint"], self.bmstg), self.bmstg)
    def test_regression_noncanonical_text_identity_refused(self):
        self.refuse(["--phase=mstg", "--out-fmt=sexpr"], seed())
        spaced = self.mstg.replace(b"(mstg", b"( mstg", 1)
        self.refuse(["--phase=mstg", "--out-fmt=sexpr"], spaced)
        self.refuse(["--phase=opt-mstg", "-O0", "--out-fmt=sexpr"], seed())
    def test_regression_deep_text_refused_bounded(self):
        deep_body = '(tick "prof" ' * 6000 + '(lit (number "int" "42"))' + ")" * 6000
        data = seed(body=deep_body)
        self.refuse(["--phase=mstg", "--out-fmt=sexpr"], data, b"nesting too deep")
        self.refuse(["--phase=opt-mstg", "-O0"], data, b"nesting too deep")
    def test_regression_lint_table_drift_refused(self):
        self.refuse(["--phase=mstg", "--lint"], seed(arity=9), b"arity")
        self.refuse(["--phase=mstg", "--lint"], seed(dup=True), b"duplicate")
    def test_negative_corrupt_streams(self):
        i = self.mstg.index(b"3", self.mstg.index(b"mstg"))
        bad_ver = self.mstg[:i] + b"4" + self.mstg[i+1:]
        cases = {"empty": b"", "garbage": b"hello\n", "bin-trailing": self.bmstg + b"\x00",
                 "bin-trunc": self.bmstg[:-3], "txt-trunc": self.mstg[:len(self.mstg)//2],
                 "txt-trailing": self.mstg + b"x", "txt-version": bad_ver}
        for name, data in cases.items():
            for phase in (["--phase=mstg"], ["--phase=opt-mstg", "-O0"]):
                r = run([str(BIN), *phase], data=data, timeout=120)
                self.assertNotEqual(r.returncode, 0, (name, phase))
                self.assertEqual(r.stdout, b"", (name, phase))
    def test_regression_sources_pin_contract(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        codec = CODEC_SRC.read_text(encoding="utf-8")
        for n in ("roundTripTextBytes", "maxTextDepth", "nesting too deep"):
            self.assertIn(n, codec)
        self.assertIn("roundTripTextBytes", PIPE_SRC.read_text(encoding="utf-8"))
        for n in ("arity disagrees with field reps", "duplicate datacon", "duplicate header key"):
            self.assertIn(n, LINT_SRC.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
