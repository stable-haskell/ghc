#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w278-s9b: WasmGC >300-function stress/determinism triad.
Regression: no canonical-span walk on emitted bytes; sectionSpansB278
refuses bad magic, overlong LEBs, past-end lengths, out-of-order
sections, and the .bmstg door runs it per lowering. Positive (+):
350-func chain deterministic under export permutation, all writers
agree, sections [1,3,7,10,0] minimal LEBs, wasmtime e349==61075.
Negative (-): corrupt .bmstg / truncated / reordered .wasm refuse."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = (
  'module Main where\n' 'import Control.Exception (SomeException, evaluate, try)\n' 'import qualified Data.ByteString as B\n'
  'import System.Environment (getArgs)\n' 'import System.Exit (exitFailure)\n' 'import MstgCodec (freezeBinary)\n'
  'import WasmGcAst\n' 'import WasmGcBinaryWriter\n' 'import WasmGcPrograms (canonicalPrograms, wpModule)\n'
  'import WasmGcVerifier (verifyWasmGcBytes)\n' 'import WasmGcWasiDriver (lowerBmstgBytes)\n' 'n :: Int; n = 350\n'
  'sig :: FuncType; sig = FuncType [] [VT_I32]\n' 'mkFunc :: Int -> WasmFunc\n' 'mkFunc i = WasmFunc 0 [] (replicate 60 I_Nop ++ [I_I32Const (toInteger i)] ++ (if i > 0 then [I_Call (fromIntegral (i - 1)), I_I32Add] else [])) ("f" ++ show i)\n' 'modRev :: WasmModule\n' 'modRev = WasmModule [RecGroup [SubType True [] (CT_Func sig)]] [] [mkFunc i | i <- [0 .. n - 1]] [] [ExpFunc ("e" ++ show i) (fromIntegral i) | i <- [n - 1, n - 2 .. 0]] Nothing [] [] []\n'
  'guarded :: IO (Either String B.ByteString) -> IO (Either String B.ByteString)\n' 'guarded act = do r <- try (do e <- act; _ <- evaluate (either length B.length e); pure e) :: IO (Either SomeException (Either String B.ByteString)); pure (either (\ex -> Left ("CRASH " ++ show ex)) id r)\n' 'main :: IO ()\n' 'main = do\n' '  args <- getArgs\n'
  '  case args of\n' '    ("large" : path : _) -> case writeWasmDeterministic modRev of\n' '      Left e -> putStrLn ("Left " ++ e) >> exitFailure\n'
  '      Right bs -> do B.writeFile path bs; mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v)) [("funcs", show (either (const (-1)) sumFuncCount (verifyWasmGcBytes bs))), ("det", show (writeWasmDeterministic modRev == Right bs)), ("perm", show (writeWasmDeterministic (modRev {wmExports = reverse (wmExports modRev)}) == Right bs)), ("writers", show (writeWasmCompact modRev == Right (writeWasm modRev) && writeWasmCompactB9 modRev == Right (writeWasm modRev) && writeWasmBuilderB3 modRev == Right (writeWasm modRev))), ("spans", show [s | (s, _, _) <- either (const []) id (sectionSpansB278 bs)])]\n'
  '    ("freeze" : path : _) -> case canonicalPrograms of { (p : _) -> B.writeFile path (freezeBinary (wpModule p)); [] -> putStrLn "Left none" >> exitFailure }\n' '    ("spans" : path : _) -> do bs <- B.readFile path; putStrLn (either id (const "Right") (sectionSpansB278 bs))\n' '    ("lower" : entry : inp : outp : _) -> do bs <- B.readFile inp; r <- guarded (pure (lowerBmstgBytes entry bs)); case r of { Left e -> putStrLn ("LEFT " ++ e) >> exitFailure; Right out -> B.writeFile outp out >> putStrLn "ok" }\n' '    _ -> putStrLn "Left usage" >> exitFailure\n')
def run(cmd, timeout=900, **kw): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, **kw)
def find_tool(pat, name):
    hits = sorted(glob.glob(pat))
    return str(next((Path(h) for h in hits if Path(h).is_file()), "")) or shutil.which(name) or ""
def cabal_build(ghc, cabal, tmp):
    pkg = tmp / "wpkg"; (pkg / "src").mkdir(parents=True)
    (pkg / "wpkg.cabal").write_text(
        "cabal-version: 2.4\nname: wpkg\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
        "library\n  hs-source-dirs: " + str(W) + "\n  exposed-modules: WasmGcBinaryWriter\n"
        "  other-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier\n  build-depends: base, bytestring, containers\n"
        "  ghc-options: " + " ".join(FLAGS) + "\n  default-language: Haskell2010\n")
    env = dict(os.environ, PATH=str(Path(ghc).parent) + os.pathsep + os.environ.get("PATH", ""))
    r = run([cabal, "build", "--with-compiler=" + ghc, "--jobs=2"], timeout=900, cwd=str(pkg), env=env)
    assert r.returncode == 0, (r.stdout + r.stderr)[-2500:]
def uleb_val(b, i):
    r = s = 0; st = i
    while True:
        x = b[i]; i += 1; r |= (x & 0x7F) << s; s += 7
        if not x & 0x80: return r, i, i - st
def uleb_enc(n):
    out = bytearray()
    while True:
        x = n & 0x7F; n >>= 7; out.append(x | (0x80 if n else 0))
        if not n: return bytes(out)
def parse_sections(raw):
    assert raw[:8] == b"\x00asm\x01\x00\x00\x00"; i, secs = 8, []
    while i < len(raw):
        sid = raw[i]; i += 1; ln, ni, hw = uleb_val(raw, i)
        assert raw[i:ni] == uleb_enc(ln), "non-minimal LEB"; assert ni + ln <= len(raw)
        secs.append((sid, ni, ln, hw)); i = ni + ln
    assert i == len(raw); return secs
class W278LargeShardTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = find_tool("/nix/store/*ghc-9.14*/bin/ghc", "ghc")
        cls.cabal = find_tool("/nix/store/*cabal-install*/bin/cabal", "cabal")
        cls.wm = find_tool("/nix/store/*wasmtime*/bin/wasmtime", "wasmtime")
        assert cls.ghc and cls.cabal, "pinned ghc/cabal not found"
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w278-s9b-"); cls.addClassCleanup(cls.tmpd.cleanup)
        cls.tmp = Path(cls.tmpd.name); cabal_build(cls.ghc, cls.cabal, cls.tmp)
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
        pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
        r = run([cls.ghc, "--make", "-O0", *FLAGS, "-j2", "-threaded", "-rtsopts"]
                + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs]
                + [f"-i{cls.tmp}", "-main-is", "Main", str(cls.tmp / "Probe.hs"),
                   "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.tmp / "probe")], timeout=1800)
        assert r.returncode == 0, (r.stdout + r.stderr)[-2500:]
        cls.probe = str(cls.tmp / "probe"); cls.wasm = cls.tmp / "large.wasm"
        out = run([cls.probe, "large", str(cls.wasm)], 300); assert out.returncode == 0, out.stdout + out.stderr
        cls.kv = dict(x.split("=", 1) for x in out.stdout.splitlines() if "=" in x)
        cls.raw = cls.wasm.read_bytes(); bm = cls.tmp / "prog.bmstg"
        r = run([cls.probe, "freeze", str(bm)], 120); assert r.returncode == 0
        cls.bm = bm.read_bytes(); assert cls.bm[:8] == b"BMSTG\x03\x00\x00"
    def test_regression_span_surface_wired(self):
        for f in (W / "WasmGcBinaryWriter.hs", W / "WasmGcWasiDriver.hs"):
            self.assertIn("sectionSpansB278", f.read_text(encoding="utf-8"), f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_positive_large_deterministic(self):
        self.assertEqual(self.kv["funcs"], "350"); self.assertEqual(self.kv["det"], "True")
        self.assertEqual(self.kv["perm"], "True"); self.assertEqual(self.kv["writers"], "True")
        secs = parse_sections(self.raw); self.assertEqual([s for s, _, _, _ in secs], [1, 3, 7, 10, 0])
        self.assertEqual(self.kv["spans"], "[1,3,7,10,0]")
        by = {s: (o, ln, hw) for s, o, ln, hw in secs}
        self.assertEqual(uleb_val(self.raw, by[3][0])[0], 350); self.assertEqual(uleb_val(self.raw, by[10][0])[0], 350)
        self.assertEqual(by[10][2], 3, "code section length must be 3-byte LEB")
        again = self.tmp / "large2.wasm"; run([self.probe, "large", str(again)], 300)
        self.assertEqual(again.read_bytes(), self.raw)
        if self.wm:
            r = run([self.wm, "compile", "-o", str(self.tmp / "l.cwasm"), str(self.wasm)], 300)
            self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-1500:])
            r = run([self.wm, "run", "--invoke", "e349", str(self.wasm)], 300)
            self.assertEqual(r.stdout.strip(), "61075", (r.stdout, r.stderr))
    def test_positive_bmstg_door_valid(self):
        p = self.tmp / "ok.bmstg"; p.write_bytes(self.bm); o = self.tmp / "ok.wasm"
        r = run([self.probe, "lower", "main", str(p), str(o)], 300)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        ids = [s for s, _, _, _ in parse_sections(o.read_bytes())]
        self.assertEqual(ids, sorted(ids, key=lambda s: (s == 0, s)))
    def test_negative_corrupt_bmstg_and_wasm(self):
        b = self.bm
        cases = {"empty": b"", "garbage": b"not a bmstg module at all", "bad-magic": b"XMSTG\x03\x00\x00" + b[8:],
                 "trunc-half": b[:len(b) // 2], "trunc-magic": b"BMSTG\x03\x00\x00",
                 "trailing-bomb": b + b"\x80" * 2000, "varint-bomb": b[:8] + b"\x80" * 2000 + b[8:]}
        for name, data in cases.items():
            with self.subTest(case=name):
                p = self.tmp / "case.bmstg"; p.write_bytes(data)
                r = run([self.probe, "lower", "main", str(p), str(self.tmp / "x.wasm")], 120)
                self.assertNotEqual(r.returncode, 0, name)
                self.assertTrue(r.stdout.startswith("LEFT "), (name, r.stdout[:200]))
                self.assertIn("refuse-wasmgc", r.stdout, name); self.assertNotIn("CRASH", r.stdout + r.stderr, name)
        tp = self.tmp / "trunc.wasm"; tp.write_bytes(self.raw[:-1])
        r = run([self.probe, "spans", str(tp)], 120)
        self.assertTrue(r.stdout.startswith("writer: section spans:"), r.stdout)
        secs = parse_sections(self.raw); chunks = []
        for idx, (sid, off, ln, hw) in enumerate(secs):
            st = off - hw - 1
            en = secs[idx + 1][1] - secs[idx + 1][3] - 1 if idx + 1 < len(secs) else len(self.raw)
            chunks.append(self.raw[st:en])
        rp = self.tmp / "reord.wasm"; rp.write_bytes(self.raw[:8] + chunks[1] + chunks[0] + b"".join(chunks[2:]))
        r = run([self.probe, "spans", str(rp)], 120)
        self.assertIn("out of canonical order", r.stdout, r.stdout); self.assertNotIn("CRASH", r.stdout + r.stderr)
if __name__ == "__main__":
    unittest.main()
