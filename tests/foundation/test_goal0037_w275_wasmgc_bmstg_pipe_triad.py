#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s6d: direct .bmstg -> WasmGC door triad.
Regression: WasmGcWasiDriver had no .bmstg door (callers detoured via
text/driver mains), the byte verifier's pVec recursed per element on
an unbounded count (run-count bomb = stack growth), and block nesting
in pInstrs was unbounded. Positive (+): valid .bmstg lowers through
lowerBmstgBytes to byte-identical .wasm (3 repeats), verifies RIGHT,
\0asm magic, and the same bytes via the mstg-wasmgc driver door.
Negative (-): bad magic/version, truncations, trailing byte, a 2000-
byte unterminated-varint run, oversize input, unknown entry, and
wasm-level run-count/block-depth/type-index bombs all refuse cleanly
(no CRASH, no stdout bytes, fast). Pure Haskell: no Java (n/a)."""
from __future__ import annotations
import hashlib, shutil, subprocess, sys, tempfile, time, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BASE = ROOT / ".build/w275-s6d"
WGC = ROOT / "native-hs/wasmgc"; DRV = WGC / "WasmGcWasiDriver.hs"; VER = WGC / "WasmGcVerifier.hs"
WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("wasmgc", "mstg", "jstg")]
PKGS = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]
PRODUCER = ('module Main where\nimport qualified Data.ByteString as BS\n'
            'import MstgCodec (freezeBinary)\nimport WasmGcPrograms (canonicalPrograms, wpModule)\n'
            'import System.Environment (getArgs)\nmain :: IO ()\nmain = do\n'
            '  (b:_) <- getArgs\n  case canonicalPrograms of\n'
            '    (p:_) -> BS.writeFile b (freezeBinary (wpModule p))\n'
            '    [] -> error "no canonical programs"\n')
HARNESS = ('module Main where\n'
  'import Control.Exception (SomeException, evaluate, try)\n'
  'import qualified Data.ByteString as BS\n'
  'import System.Environment (getArgs)\nimport System.Exit (exitFailure)\n'
  'import WasmGcVerifier (verifyWasmGcBytes)\n'
  'import WasmGcWasiDriver (lowerBmstgBytes)\n'
  'wrap :: IO (Either String BS.ByteString) -> IO (Either String BS.ByteString)\n'
  'wrap act = do r <- try (do e <- act; _ <- evaluate (either length BS.length e); pure e) :: IO (Either SomeException (Either String BS.ByteString))\n'
  '              pure (either (\\ex -> Left ("CRASH " ++ show ex)) id r)\n'
  'main :: IO ()\nmain = do\n'
  '  (mode:entry:path:_) <- getArgs\n  bs <- BS.readFile path\n'
  '  case mode of\n'
  '    "lower" -> wrap (pure (lowerBmstgBytes entry bs)) >>= \\v -> case v of { Right out -> BS.putStr out; Left e -> putStrLn ("LEFT " ++ e) >> exitFailure }\n'
  '    _ -> case verifyWasmGcBytes bs of { Right _ -> putStrLn "RIGHT"; Left e -> putStrLn ("LEFT " ++ e) >> exitFailure }\n')
def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, tag, extra):
    digest = hashlib.sha256(src.read_bytes() + b"".join(p.read_bytes() for p in extra)).hexdigest()
    key = BASE / (tag + ".sha256")
    if out.is_file() and key.is_file() and key.read_text().strip() == digest: return
    outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-O1", *WARN, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, *INCS,
             "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:].decode(errors="ignore")
    key.write_text(digest + "\n", encoding="utf-8")
def uleb(n): return bytes([(n & 0x7F) | 0x80]) + uleb(n >> 7) if n > 0x7F else bytes([n])
def sec(i, payload): return bytes([i]) + uleb(len(payload)) + payload
def count_bomb_module():
    return b"\x00asm\x01\x00\x00\x00" + sec(1, uleb(0xFFFFFFFF))
def depth_bomb_module():
    body = uleb(0) + b"\x02\x40" * 5000 + b"\x0b" * 5000 + b"\x0b"
    return (b"\x00asm\x01\x00\x00\x00" + sec(1, uleb(1) + b"\x60\x00\x00")
            + sec(3, uleb(1) + uleb(0)) + sec(10, uleb(1) + uleb(len(body)) + body))
def typeidx_bomb_module():
    body = uleb(0) + b"\x02" + uleb(999) + b"\x0b" * 2
    return (b"\x00asm\x01\x00\x00\x00" + sec(1, uleb(1) + b"\x60\x00\x00")
            + sec(3, uleb(1) + uleb(0)) + sec(10, uleb(1) + uleb(len(body)) + body))
def sha(b): return hashlib.sha256(b).hexdigest()
class BmstgPipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc and "9.14" in run([ghc, "--version"], timeout=60).stdout.decode(), "pinned GHC 9.14"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s6d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        build(ghc, cls.tmp / "Harness.hs", BASE / "harness-obj", BASE / "bin/harness", "harness", (DRV, VER))
        build(ghc, cls.tmp / "Producer.hs", BASE / "producer-obj", BASE / "bin/producer", "producer", ())
        build(ghc, WGC / "WasmGcDriverMain.hs", BASE / "driver-obj", BASE / "bin/mstg-wasmgc", "driver", (VER,))
        cls.bm = cls.tmp / "prog.bmstg"
        r = run([str(BASE / "bin/producer"), str(cls.bm)], timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.bm_bytes = cls.bm.read_bytes(); assert cls.bm_bytes[:8] == b"BMSTG\x03\x00\x00"
    def lower(self, data, entry="main", timeout=60):
        p = self.tmp / "case.bmstg"; p.write_bytes(data); t0 = time.monotonic()
        r = run([str(BASE / "bin/harness"), "lower", entry, str(p)], timeout=timeout); return r, time.monotonic() - t0
    def verify(self, data, timeout=60):
        p = self.tmp / "case.wasm"; p.write_bytes(data); t0 = time.monotonic()
        r = run([str(BASE / "bin/harness"), "verify", "-", str(p)], timeout=timeout); return r, time.monotonic() - t0
    def test_regression_surface_wired(self):
        for f, needles in ((DRV, ("lowerBmstgBytes", "checkBmstgDoorBytes", "maxBmstgDoorBytes",
                                   "unterminated varint", "Note [W275 direct .bmstg door", "writeWasmEither")),
                           (VER, ("run-count exceeds remaining input", "maxBlockDepthB275",
                                  "block nesting too deep", "Note [W275 run-count bound", "Note [W275 bounded block nesting"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_positive_deterministic_valid(self):
        hashes = set()
        for _ in range(3):
            r, _ = self.lower(self.bm_bytes); self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(r.stdout[:4], b"\x00asm"); hashes.add(sha(r.stdout))
        self.assertEqual(len(hashes), 1, "nondeterministic .wasm from .bmstg door")
        expect = hashes.pop()
        dev = run([str(BASE / "bin/mstg-wasmgc"), str(self.bm)], timeout=120)
        self.assertEqual(dev.returncode, 0, dev.stderr[-400:]); self.assertEqual(sha(dev.stdout), expect)
        r, _ = self.verify(dev.stdout); self.assertTrue(r.stdout.startswith(b"RIGHT"), r.stdout)
    def test_negative_bmstg_door_refusals(self):
        b = self.bm_bytes
        cases = {"empty": b"", "garbage": b"not a bmstg module at all", "magic-only": b"BMSTG\x03\x00\x00",
                 "bad-version": b"BMSTG\x09\x00\x00" + b[8:], "bad-magic": b"XMSTG\x03\x00\x00" + b[8:],
                 "trunc-half": b[: len(b) // 2], "trunc-minus1": b[:-1], "trailing": b + b"\x00",
                 "varint-bomb": b[:8] + b"\x80" * 2000 + b[8:]}
        for name, data in cases.items():
            with self.subTest(case=name):
                r, dt = self.lower(data)
                self.assertNotEqual(r.returncode, 0, name); self.assertLess(dt, 30, name)
                self.assertTrue(r.stdout.startswith(b"LEFT "), (name, r.stdout[:200]))
                self.assertNotIn(b"CRASH", r.stdout + r.stderr, name); self.assertIn(b"refuse-wasmgc", r.stdout, name)
        r, _ = self.lower(b, entry="noSuchEntry")
        self.assertNotEqual(r.returncode, 0); self.assertIn(b"unknown entry", r.stdout)
        r, _ = self.lower(b"\x80" * 3000)
        self.assertNotEqual(r.returncode, 0); self.assertIn(b"bmstg door", r.stdout)
    def test_negative_wasm_verifier_bombs(self):
        cases = {"count-bomb": (count_bomb_module(), b"run-count exceeds remaining input"),
                 "depth-bomb": (depth_bomb_module(), b"block nesting too deep"),
                 "typeidx-bomb": (typeidx_bomb_module(), b"LEFT ")}
        for name, (data, needle) in cases.items():
            with self.subTest(case=name):
                r, dt = self.verify(data)
                self.assertNotEqual(r.returncode, 0, name); self.assertLess(dt, 10, name)
                self.assertIn(needle, r.stdout, (name, r.stdout[:200])); self.assertNotIn(b"CRASH", r.stdout + r.stderr, name)
if __name__ == "__main__":
    unittest.main()
