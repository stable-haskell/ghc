#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276-s6d: WasmGC verifier fuzz hardening triad.
Regression: cyclic/self supertype indices, a final type used as a
supertype, multiple supertypes, and an empty `rec` group were not all
fail-closed (final/multi-super/empty-rec verified RIGHT); truncated
LEB128 varints and out-of-range struct field indices must refuse
without crash/hang. Positive (+): valid module, valid non-final
subtype, valid struct.get field 0, and mutually-recursive `rec`
field references verify. Negative (-): self/forward-cyclic
supertypes, final-as-super, >1 supertype, empty rec, field index
past the struct (live and dead code), and LEB128 truncated at section
length, vec count, supertype and field immediates all refuse LEFT.
.bmstg pipe door (driver pre-checks + re-verify) is pinned by needle.
Pure Haskell: no Java (n/a)."""
from __future__ import annotations
import hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / ".build/w276-s6d"; VBIN, VOBJ = BASE / "bin/verifier-harness", BASE / "verifier-obj"
HARNESS = ('module Main where\nimport Control.Exception (SomeException, try, evaluate)\n'
           'import qualified Data.ByteString as BS\nimport System.Environment (getArgs)\n'
           'import WasmGcVerifier (verifyWasmGcBytes)\n'
           'run :: BS.ByteString -> IO (Either String String)\n'
           'run b = case verifyWasmGcBytes b of { Left e -> pure (Left e); Right s -> do _ <- evaluate (length (show s)); pure (Right (show s)) }\n'
           'main :: IO ()\nmain = do\n  (p:_) <- getArgs\n  bs <- BS.readFile p\n'
           '  r <- try (run bs) :: IO (Either SomeException (Either String String))\n'
           '  case r of { Left ex -> putStrLn ("CRASH " ++ show ex); Right v -> putStrLn (either ("LEFT " ++) ("RIGHT " ++) v) }\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
PKGS = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]
WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, timeout=600): return subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, tag, extra):
    digest = hashlib.sha256(src.read_bytes() + b"".join(p.read_bytes() for p in extra)).hexdigest()
    key = BASE / (tag + ".sha256")
    if out.is_file() and key.is_file() and key.read_text().strip() == digest: return
    outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", *WARN, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, *INCS,
             "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
    key.write_text(digest + "\n", encoding="utf-8")
def uleb(n):
    b = bytearray()
    while True:
        x, n = n & 0x7F, n >> 7
        b.append(x | 0x80 if n else x)
        if not n: return bytes(b)
def sec(i, p): return bytes([i]) + uleb(len(p)) + p
H = b"\x00asm\x01\x00\x00\x00"; FUNC = b"\x60\x00\x00"; ST1 = b"\x5f\x01\x7f\x01"
NONFIN = b"\x50\x00" + ST1; GOOD = b"\x41\x00\xfb\x00\x01\x1a\x0b"
def mod(types, body):
    body = b"\x00" + body
    return (H + sec(1, uleb(len(types)) + b"".join(types)) + sec(3, uleb(1) + uleb(0))
            + sec(10, uleb(1) + uleb(len(body)) + body))
def sup_bytes(idx): return b"\x50\x01" + uleb(idx) + ST1
class W276TypeCycleFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-s6d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        wgc = ROOT / "native-hs/wasmgc"
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        build(ghc, cls.tmp / "Harness.hs", VOBJ, VBIN, "harness",
              (wgc / "WasmGcVerifier.hs", wgc / "WasmGcAst.hs", wgc / "WasmGcLeb128.hs"))
    def verify(self, data):
        p = self.tmp / "case.wasm"; p.write_bytes(data)
        r = run([str(VBIN), str(p)], timeout=60)
        self.assertEqual(r.returncode, 0, r.stderr[-500:]); return r.stdout.decode(errors="ignore")
    def assertRight(self, data): self.assertTrue(self.verify(data).startswith("RIGHT"), data.hex())
    def assertLeft(self, data, needle=None):
        out = self.verify(data)
        self.assertTrue(out.startswith("LEFT verify-wasmgc:"), out)
        if needle: self.assertIn(needle, out)
    def test_positive_valid_modules(self):
        self.assertRight(mod([FUNC, ST1], GOOD))
        self.assertRight(mod([FUNC, NONFIN, sup_bytes(1)], GOOD))  # non-final super, 1 super
        self.assertRight(mod([FUNC, ST1], b"\x41\x00\xfb\x00\x01\xfb\x02\x01\x00\x1a\x0b"))  # field 0
        rec = b"\x4e\x02\x5f\x01\x64\x02\x00\x5f\x01\x64\x01\x00"  # mutual field refs in rec: valid
        self.assertRight(mod([FUNC, rec], b"\x0b"))
    def test_regression_supertype_cycles_and_abuse(self):
        src = (ROOT / "native-hs/wasmgc/WasmGcVerifier.hs").read_text(encoding="utf-8")
        for needle in ("supertype is final", "at most one supertype", "empty rec group",
                       "Note [W276 supertype and rec-group fuzz hardening]", "maxBlockDepthB275"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLeft(mod([FUNC, sup_bytes(1)], b"\x0b"), "must precede")  # self-cycle
        cyc = H + sec(1, uleb(1) + b"\x4e\x02" + sup_bytes(2) + sup_bytes(1))
        self.assertLeft(cyc, "must precede")  # forward 2-cycle inside rec
        self.assertLeft(mod([FUNC, ST1, sup_bytes(1)], GOOD), "final")  # final used as super
        self.assertLeft(mod([FUNC, NONFIN, b"\x50\x02\x01\x01" + ST1], GOOD), "at most one")  # dup/multi
        self.assertLeft(mod([FUNC, b"\x4e\x00", ST1], GOOD), "empty rec")  # empty rec group
    def test_negative_field_index_and_truncated_leb(self):
        self.assertLeft(mod([FUNC, ST1], b"\x41\x00\xfb\x00\x01\xfb\x02\x01\x05\x1a\x0b"), "field index out of range")
        self.assertLeft(mod([FUNC, ST1], b"\x00\xfb\x02\x01\x09\x1a\x0b"), "field index out of range")  # dead code too
        self.assertLeft(mod([FUNC, ST1], b"\x41\x00\xfb\x00\x01\xfb\x02\x01\x80"), "truncated")  # field LEB at EOF of body
        self.assertLeft(H + b"\x01\x80", "truncated")  # section-length LEB
        self.assertLeft(H + sec(1, b"\x81"), "truncated")  # type-count LEB
        self.assertLeft(mod([FUNC, b"\x50\x01\x80"], b"\x0b"), "truncated")  # supertype LEB
    def test_bmstg_door_needles(self):
        drv = (ROOT / "native-hs/wasmgc/WasmGcWasiDriver.hs").read_text(encoding="utf-8")
        for needle in ("maxBmstgVarintRunB275", "unterminated varint", "verifyWasmGcBytes bytes"):
            self.assertIn(needle, drv)
if __name__ == "__main__":
    unittest.main()
