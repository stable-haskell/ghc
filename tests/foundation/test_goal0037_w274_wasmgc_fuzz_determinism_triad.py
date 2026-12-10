#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s6d: exhaustive bit-flip/truncation MSTG refusal,
deterministic .wasm, and bounded-locals verifier triad.
Regression: a 35-byte crafted .wasm naming 2^28 locals in one run-length
group forced the byte verifier to materialise ~10 GB (peak RSS in the
w274 probe) before refusing; no cap bounded run-length expansion, and
no test swept every truncation/flip. Positive (+): canonical module
emits byte-identical .wasm (3 repeats, -O0/-O2), verifies, and a body
with 100000 locals (the cap) verifies. Negative (-): every proper
.bmstg truncation, every header bit-flip, trailing byte, and every
.wasm truncation not ending on a section boundary refuses; no flip
crashes or hangs the verifier; 100001+ locals refuse fast. Pure
Haskell emitter/verifier: no Java (n/a)."""
from __future__ import annotations
import hashlib, shutil, subprocess, sys, tempfile, time, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / ".build/w274-s6d"
BIN, OBJ, PBIN, POBJ = BASE / "bin/mstg-wasmgc", BASE / "obj", BASE / "bin/producer", BASE / "producer-obj"
VBIN, VOBJ = BASE / "bin/verifier-harness", BASE / "verifier-obj"
PRODUCER = ('module Main where\nimport qualified Data.ByteString as BS\n'
            'import MstgCodec (freezeBinary, freezeText)\n' 'import WasmGcPrograms (canonicalPrograms, wpModule)\n'
            'import System.Environment (getArgs)\nmain :: IO ()\nmain = do\n'
            '  [b, t] <- getArgs\n  case canonicalPrograms of\n'
            '    (p:_) -> BS.writeFile b (freezeBinary (wpModule p)) >> BS.writeFile t (freezeText (wpModule p))\n'
            '    [] -> error "no canonical programs"\n')
HARNESS = ('module Main where\nimport Control.Exception (SomeException, try, evaluate)\n'
           'import Data.Bits (xor, shiftL)\nimport qualified Data.ByteString as BS\n'
           'import System.Environment (getArgs)\n'
           'import WasmGcVerifier (verifyWasmGcBytes)\n'
           'run :: BS.ByteString -> IO (Either String String)\n'
           'run b = case verifyWasmGcBytes b of { Left e -> pure (Left e); Right s -> do _ <- evaluate (length (show s)); pure (Right (show s)) }\n'
                      'wrap :: BS.ByteString -> IO (Either String String)\n'
           'wrap b = do r <- try (run b) :: IO (Either SomeException (Either String String))\n'
           '            pure (either (\\ex -> Left ("CRASH " ++ show ex)) id r)\n'
                      'flipB :: BS.ByteString -> Int -> Int -> BS.ByteString\n'
           'flipB bs i bit = BS.take i bs `BS.append` BS.singleton (BS.index bs i `xor` (1 `shiftL` bit)) `BS.append` BS.drop (i+1) bs\n'
                      'reportT :: Int -> Either String String -> IO ()\n'
           'reportT k (Right _) = putStrLn ("ACCEPT-TRUNC " ++ show k)\n'
           'reportT _ (Left _) = pure ()\n'
                      'reportF :: Int -> Int -> Either String String -> IO ()\n'
           "reportF i bit (Left ('C':_)) = putStrLn (\"CRASH \" ++ show i ++ \".\" ++ show bit)\n"
           'reportF _ _ _ = pure ()\n'
           'main :: IO ()\nmain = do\n  (mode:path:_) <- getArgs\n  bs <- BS.readFile path\n'
           '  case mode of\n'
           '    "verify" -> run bs >>= \\v -> putStrLn (either ("LEFT " ++) ("RIGHT " ++) v)\n'
           '    _ -> do mapM_ (\\k -> wrap (BS.take k bs) >>= reportT k) [0..BS.length bs - 1]\n'
           '            mapM_ (\\i -> mapM_ (\\bit -> wrap (flipB bs i bit) >>= reportF i bit) [0..7]) [0..BS.length bs - 1]\n'
           '            putStrLn "DONE"\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
PKGS = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]; WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, tag, extra_srcs=()):
    digest = hashlib.sha256(src.read_bytes() + b"".join(p.read_bytes() for p in extra_srcs)).hexdigest()
    key = BASE / (tag + ".sha256")
    if out.is_file() and key.is_file() and key.read_text().strip() == digest: return
    outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", *WARN, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, *INCS,
             "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
    key.write_text(digest + "\n", encoding="utf-8")
def uleb(n): return bytes([(n & 0x7F) | 0x80]) + uleb(n >> 7) if n > 0x7F else bytes([n])
def sec(i, payload): return bytes([i]) + uleb(len(payload)) + payload
def locals_module(runlen, idx):
    body = uleb(1) + uleb(runlen) + b"\x7f" + b"\x20" + uleb(idx) + b"\x1a\x0b"
    return (b"\x00asm\x01\x00\x00\x00" + sec(1, uleb(1) + b"\x60\x00\x00")
            + sec(3, uleb(1) + uleb(0)) + sec(10, uleb(1) + uleb(len(body)) + body))
def section_ends(wasm):
    ends, o = set(), 8
    while o < len(wasm):
        pid, o = wasm[o], o + 1; ln, sh = 0, 0
        while True:
            ln |= (wasm[o] & 0x7F) << sh; sh += 7; o += 1
            if wasm[o - 1] < 0x80: break
        o += ln; ends.add(o)
    return ends
def sha(b): return hashlib.sha256(b).hexdigest()
class WasmGcFuzzDeterminismTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s6d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        wgc = ROOT / "native-hs/wasmgc"
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        build(ghc, wgc / "WasmGcDriverMain.hs", OBJ, BIN, "driver", (wgc / "WasmGcVerifier.hs",))
        build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN, "producer")
        build(ghc, cls.tmp / "Harness.hs", VOBJ, VBIN, "harness",
              (wgc / "WasmGcVerifier.hs", wgc / "WasmGcAst.hs", wgc / "WasmGcLeb128.hs"))
        cls.bm = cls.tmp / "prog.bmstg"; r = run([str(PBIN), str(cls.bm), str(cls.tmp / "prog.mstg")], timeout=120)
        assert r.returncode == 0, r.stderr[-500:]
        cls.bm_bytes = cls.bm.read_bytes(); assert cls.bm_bytes[:5] == b"BMSTG"
        r = run([str(BIN), str(cls.bm)], timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.wasm = r.stdout; assert cls.wasm[:4] == b"\x00asm"
    def emit(self, args, data=None): return run([str(BIN), *args], data=data, timeout=120)
    def verify(self, data, timeout=60):
        p = self.tmp / "case.wasm"; p.write_bytes(data); t0 = time.monotonic()
        r = run([str(VBIN), "verify", str(p)], timeout=timeout); return r, time.monotonic() - t0
    def test_regression_locals_bomb_refused_fast(self):
        src = (ROOT / "native-hs/wasmgc/WasmGcVerifier.hs").read_text(encoding="utf-8")
        for needle in ("maxLocalsPerBody", "too many locals in function body",
                       "Note [Bounded locals expansion in the byte verifier]"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r, dt = self.verify(locals_module(0x0FFFFFFF, 0x0FFFFFFF - 1))
        self.assertLess(dt, 10, "locals bomb not refused promptly"); self.assertIn(b"too many locals", r.stdout, r.stdout + r.stderr)
    def test_positive_deterministic_and_valid(self):
        hashes = set()
        for args in ([str(self.bm)], ["-O0", str(self.bm)], ["-O2", str(self.bm)]):
            for _ in range(3):
                r = self.emit(args); self.assertEqual(r.returncode, 0, r.stderr[-400:])
                hashes.add(sha(r.stdout))
        self.assertEqual(len(hashes), 1, "nondeterministic .wasm")
        self.assertEqual(sha(self.wasm), hashes.pop())
        r, _ = self.verify(self.wasm); self.assertTrue(r.stdout.startswith(b"RIGHT"), r.stdout)
        r, _ = self.verify(locals_module(100000, 99999)); self.assertTrue(r.stdout.startswith(b"RIGHT"), r.stdout)  # at the cap
    def test_negative_locals_cap_plus_one(self):
        r, dt = self.verify(locals_module(100001, 100000))
        self.assertLess(dt, 10); self.assertIn(b"too many locals", r.stdout, r.stdout + r.stderr)
    def test_negative_exhaustive_mstg_truncation_and_header_flips(self):
        b = self.bm_bytes
        for k in range(len(b)):
            r = self.emit(["--from-mstg", "-"], b[:k])
            self.assertNotEqual(r.returncode, 0, f"trunc {k} accepted"); self.assertEqual(r.stdout, b"", f"trunc {k}")
        for i in range(9):
            for bit in range(8):
                d = bytearray(b); d[i] ^= 1 << bit
                r = self.emit(["--from-mstg", "-"], bytes(d))
                self.assertNotEqual(r.returncode, 0, f"flip {i}.{bit} accepted"); self.assertNotIn(b"CallStack", r.stderr, f"flip {i}.{bit} crashed")
        r = self.emit(["--from-mstg", "-"], b + b"\x00")
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
    def test_negative_wasm_fuzz_no_crash_no_midsection_truncation(self):
        p = self.tmp / "fuzz.wasm"; p.write_bytes(self.wasm)
        r = run([str(VBIN), "fuzz", str(p)], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr[-500:])
        lines = [l for l in r.stdout.decode().splitlines() if l and not l.startswith("DONE")]
        self.assertFalse(any(l.startswith("CRASH") for l in lines), lines[:5])
        accepted = {int(l.rsplit(" ", 1)[1]) for l in lines if l.startswith("ACCEPT-TRUNC")}
        self.assertLessEqual(accepted, section_ends(self.wasm) | {8, len(self.wasm)}, accepted)
if __name__ == "__main__":
    unittest.main()
