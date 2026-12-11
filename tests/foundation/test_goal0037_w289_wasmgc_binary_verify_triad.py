#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w289-g07 triad: WasmGC canonical sections, ref-cast, verifier bounds.
Regression: verifier accepted oversized memarg alignment, cross-hierarchy
ref.cast (extern->struct), empty numeric sections; writer dispatch gate
accepted (ref nofunc) casts, dangling ref.null, oversized alignment;
sectionSpans accepted unknown/zero-length sections. Positive (+): valid
ref.cast/memarg/export modules verify and wasmtime-compile. Negative (-):
each bad shape refuses LEFT (verify-wasmgc:/writer:) with no crash."""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"; BIN = ROOT / ".build/w289-g07/harness"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import WasmGcAst
import WasmGcBinaryWriter (checkDispatchBounds, sectionSpansB278)
import WasmGcVerifier (verifyWasmGcBytes)
tag :: Either String a -> String; tag (Left e) = "Left " ++ e; tag (Right _) = "Right ok"
mkMod :: [Instr] -> WasmModule
mkMod body = WasmModule [RecGroup [SubType True [] (CT_Func (FuncType [] []))], RecGroup [SubType True [] (CT_Struct [FieldType False (ST_Val VT_I32)])]] [] [WasmFunc 0 [] body "f"] [] [] Nothing [] [WasmMem 1 1] []
disp :: [Instr] -> String; disp body = tag (checkDispatchBounds (mkMod body))
main :: IO (); main = do
  args <- getArgs
  case args of
    (p:_) -> do bs <- BS.readFile p; putStrLn ("verify=" ++ tag (verifyWasmGcBytes bs)); putStrLn ("spans=" ++ tag (sectionSpansB278 bs))
    [] -> mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
      [ ("disp-cast-nofunc", disp [I_RefCast (RefType False HT_NoFunc)])
      , ("disp-cast-ok", disp [I_RefCast (RefType False (HT_Var 1))])
      , ("disp-refnull-dang", disp [I_RefNull (HT_Var 99)])
      , ("disp-align3", disp [I_I32Load 3 0]), ("disp-align2", disp [I_I32Load 2 0]), ("disp-align8", disp [I_I32Load8U 1 0]) ]
'''
def run(cmd, cwd=ROOT, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def find_ghc():
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return hits[0] if hits else shutil.which("ghc")
def build(work):
    ghc = find_ghc(); assert ghc, "ghc 9.14 not found"
    owned = [W / n for n in ("WasmGcBinaryWriter.hs", "WasmGcVerifier.hs", "WasmGcAst.hs", "WasmGcLeb128.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    r = run([ghc, "--make", "-O0", *flags, "-hide-all-packages", *pkgs, f"-i{W}", "-o", str(BIN), "-outputdir", str(work / "obj"), str(src)])
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; return BIN
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); return str(hits[0]) if hits else None
def uleb(n):
    b = bytearray()
    while True:
        x, n = n & 0x7F, n >> 7; b.append(x | 0x80 if n else x)
        if not n: return bytes(b)
def sec(i, p): return bytes([i]) + uleb(len(p)) + p
H = b"\x00asm\x01\x00\x00\x00"; FUNC = b"\x60\x00\x00"; ST1 = b"\x5f\x01\x7f\x01"; MEM = sec(5, b"\x01\x01\x01\x01")
def mod(body, mem=False, export=None):
    m = H + sec(1, b"\x02" + FUNC + ST1) + sec(3, b"\x01\x00")
    if mem: m += MEM
    if export is not None: m += sec(7, export)
    return m + sec(10, uleb(1) + uleb(len(body)) + body)
GOOD_CAST = mod(b"\x00\x41\x00\xfb\x00\x01\xfb\x16\x01\x1a\x0b")
class W289G07Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289-g07-"); cls.work = Path(cls.tmp.name); build(cls.work)
        proc = run([str(BIN)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def probe(self, data):
        p = self.work / "case.wasm"; p.write_bytes(data); r = run([str(BIN), str(p)], self.work)
        self.assertEqual(r.returncode, 0, r.stderr[-500:])
        return dict(kv.split("=", 1) for kv in r.stdout.splitlines() if "=" in kv)
    def test_1_regression_writer_dispatch_gate(self):
        o = self.out
        for key, needle in (("disp-cast-nofunc", "non-null reference to empty heap type"), ("disp-refnull-dang", "heap type index out of range"), ("disp-align3", "memarg alignment"), ("disp-align8", "memarg alignment")):
            self.assertIn(needle, o[key], key)
        for f, needles in (("WasmGcBinaryWriter.hs", ("checkRefBounds", "memarg alignment", "unknown section id")),
                           ("WasmGcVerifier.hs", ("memarg alignment exceeds natural alignment", "castCompatible", "empty numeric section"))):
            src = (W / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_valid_cast_align_export(self):
        self.assertTrue(self.out["disp-cast-ok"].startswith("Right"), self.out); self.assertTrue(self.out["disp-align2"].startswith("Right"), self.out)
        cases = {"cast": GOOD_CAST, "cast-any": mod(b"\x00\xd0\x6e\xfb\x16\x01\x1a\x0b"), "align": mod(b"\x00\x41\x00\x28\x02\x00\x1a\x0b", mem=True), "export": mod(b"\x00\x0b", export=b"\x01\x01f\x00\x00")}
        wt = wasmtime()
        for name, data in cases.items():
            o = self.probe(data); self.assertTrue(o["verify"].startswith("Right ok"), (name, o)); self.assertTrue(o["spans"].startswith("Right ok"), (name, o))
            if wt:
                p = self.work / (name + ".wasm"); p.write_bytes(data); r = run([wt, "compile", str(p), "-o", str(p) + ".cwasm"], self.work)
                self.assertEqual(r.returncode, 0, (name, r.stdout, r.stderr))
    def test_3_negative_sections_align_cast_hierarchy(self):
        for name, data, needle in [
            ("empty-export", mod(b"\x00\x0b", export=b"\x00"), "empty export section"),
            ("zero-len-type", H + sec(1, b"") + sec(3, b"\x01\x00") + sec(10, b"\x01\x03\x00\x0b\x0b"), "empty numeric section"),
            ("align3", mod(b"\x00\x41\x00\x28\x03\x00\x1a\x0b", mem=True), "memarg alignment"),
            ("align8u1", mod(b"\x00\x41\x00\x2d\x01\x00\x1a\x0b", mem=True), "memarg alignment"),
            ("cast-extern", mod(b"\x00\xd0\x6f\xfb\x16\x01\x1a\x0b"), "reference type mismatch"),
            ("cast-nofunc", mod(b"\x00\x41\x00\xfb\x00\x01\xfb\x16\x73\x1a\x0b"), "non-null reference to empty heap type")]:
            self.assertIn(needle, self.probe(data)["verify"], name)
        span_cases = [H + sec(1, b"\x01" + FUNC) + sec(4, b"\x00") + sec(3, b"\x01\x00") + sec(10, b"\x01\x03\x00\x0b\x0b"),
                      H + sec(1, b"\x01" + FUNC) + sec(3, b"\x01\x00") + sec(7, b"") + sec(10, b"\x01\x03\x00\x0b\x0b")]
        for data in span_cases: self.assertTrue(self.probe(data)["spans"].startswith("Left writer: section spans:"), self.probe(data))
    def test_4_java_canary_cached_javac(self):
        with tempfile.TemporaryDirectory(prefix="w289-g07-java-") as td:
            src = Path(td) / "Canary.java"; src.write_text("public class Canary { public static void main(String[] a) { System.out.println(\"javac-ok\"); } }\n", encoding="utf-8")
            try: classes = cached_javac([src])
            except Exception as e: self.skipTest(f"javac unavailable: {e}")
            java = shutil.which("java"); self.assertIsNotNone(java, "java not on PATH")
            r = subprocess.run([java, "-cp", str(classes), "Canary"], capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stderr[-2000:]); self.assertIn("javac-ok", r.stdout)
if __name__ == "__main__": unittest.main()
