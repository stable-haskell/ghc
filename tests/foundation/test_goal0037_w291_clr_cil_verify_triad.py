#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W291-g07 triad (INV-QUAL-007 <=140 LOC): PE/CLI stack balance + method metadata.
Regression: verifyDll never ran the stack pass (only maxStackVerify did) and parseFat
ignored the header-size nibble and a zero code size, so a DLL with declared maxstack
below computed depth, an unbalanced ret, a bogus fat header size, or an empty fat
body verified clean -- and ClrFromMstg's door called only verifyDll. Positive: writer
DLL (computed==declared==2) passes verifyDll, maxStackVerify, bounds gate, emitClrDll
and the JstgToCil stack-metadata gate. Negative: patched maxstack/header-size/code-size
and a nop-substituted add refuse in verifyDll; fat-field units and pinned-maxstack
metadata refusals are named. GHC 9.14 -Wall -Werror."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"; BIN = ROOT / ".build/w291-g07/bin/harness"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def find_ghc() -> str | None:
    try: cached_javac([])
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word16, Word32, Word8)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (writeDll)
import ClrFromMstg (emitClrDll, validateEmittedDllBounds)
import JstgToCil (checkCilStackMetadata)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), SectionInfo (..), checkDeclaredMaxStack, checkFatHeaderFields, maxStackVerify, verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W291G07 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
isLeft :: Either String a -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
mkAsm :: Maybe Int -> [CilInstr] -> CilAssembly
mkAsm pin body = CilAssembly "W291Fat" version0000 [CilTypeDef "App" "Worker" True True False sysObject [] [CilMethod "Fat" TInt32 [] True True False True [CilLocal TInt32 False] pin body Nothing False]] Nothing
fatAsm :: CilAssembly
fatAsm = mkAsm Nothing [ILdcI4 1, ILdcI4 2, IAdd, IStLoc 0, ILdLoc 0, IRet]
patchAt :: BS.ByteString -> Int -> [Word8] -> BS.ByteString
patchAt dll off bs = BS.append (BS.take off dll) (BS.append (BS.pack bs) (BS.drop (off + length bs) dll))
fatBodyOff :: BS.ByteString -> Either String (Int, MethodBodyInfo)
fatBodyOff dll = do
  ds <- verifyDll dll
  body <- case [b | b <- dsMethodBodies ds, not (mbiTiny b)] of { (b:_) -> Right b; [] -> Left "no fat body" }
  sec <- case [s | s <- dsSections ds, mbiRva body >= secRva s, mbiRva body < secRva s + secVSize s] of { (s:_) -> Right s; [] -> Left "no section" }
  Right (fromIntegral (secRawPtr sec) + (fromIntegral (mbiRva body) - fromIntegral (secRva sec)), body)
gIdent :: String -> String -> MstgIdent
gIdent ty n = MstgIdent (Just "test") (Just ty) "v" n Nothing Nothing
modA :: MstgModule
modA = MstgModule "test" "modA" "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent "TypA" "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  report ref "p-fatfield-unit" (checkFatHeaderFields 4096 (0x3003 :: Word16) (6 :: Word32) == Right ()) "0x3003/6 ok"
  expectLeft ref "n-fatfield-size" "header size" (checkFatHeaderFields 4096 0x0003 6)
  expectLeft ref "n-fatfield-code0" "code size" (checkFatHeaderFields 4096 0x3003 0)
  report ref "p-declared-unit" (checkDeclaredMaxStack 4096 2 2 == Right () && isLeft (checkDeclaredMaxStack 4096 3 2)) "eq ok gt refused"
  report ref "p-meta-ok" (checkCilStackMetadata fatAsm == Right ()) "fatAsm metadata"
  expectLeft ref "n-meta-pin-range" "pinned maxstack" (checkCilStackMetadata (mkAsm (Just 70000) [ILdcI4 1, IRet]))
  expectLeft ref "n-meta-pin-mismatch" "maxstack mismatch" (checkCilStackMetadata (mkAsm (Just 3) [ILdcI4 1, ILdcI4 2, IAdd, IStLoc 0, ILdLoc 0, IRet]))
  expectLeft ref "n-meta-underflow" "underflow" (checkCilStackMetadata (mkAsm Nothing [ILdcI4 1, IAdd, IRet]))
  case writeDll fatAsm of
    Left why -> report ref "p-fat-write" False why
    Right dll -> do
      report ref "p-fat-write" True "fat dll"
      report ref "p-verify-ok" (not (isLeft (verifyDll dll))) "verifyDll accepts writer dll"
      case maxStackVerify dll of
        Left why -> report ref "p-maxstack-ok" False why
        Right triples -> report ref "p-maxstack-ok" (any (\(_, c, d) -> c == 2 && d == 2) triples) (show triples)
      report ref "p-bounds-ok" (validateEmittedDllBounds dll == Right ()) "bounds gate"
      case fatBodyOff dll of
        Left why -> report ref "r-patches" False why
        Right (off, body) -> do
          expectLeft ref "r-maxstack0-verify" "declared maxstack" (verifyDll (patchAt dll (off + 2) [0, 0]))
          expectLeft ref "r-maxstack0-bounds" "declared maxstack" (validateEmittedDllBounds (patchAt dll (off + 2) [0, 0]))
          expectLeft ref "r-hdrsize-verify" "header size" (verifyDll (patchAt dll (off + 1) [0x00]))
          expectLeft ref "r-code0-verify" "code size" (verifyDll (patchAt dll (off + 4) [0, 0, 0, 0]))
          case [diOffset i | i <- mbiInstrs body] of
            (_ : _ : addOff : _) -> expectLeft ref "r-unbalanced-verify" "stack height" (verifyDll (patchAt dll (off + 12 + addOff) [0x00]))
            offs -> report ref "r-unbalanced-verify" False ("instr offsets " ++ show offs)
  report ref "p-emit-ok" (not (isLeft (emitClrDll modA))) "single emit + metadata gate"
  fails <- readIORef ref; putStrLn ("W291G07 SUMMARY failures=" ++ show fails)
  when (fails /= 0) exitFailure
"""
EXPECTED = ["p-fatfield-unit", "n-fatfield-size", "n-fatfield-code0", "p-declared-unit", "p-meta-ok", "n-meta-pin-range", "n-meta-pin-mismatch", "n-meta-underflow", "p-fat-write", "p-verify-ok", "p-maxstack-ok", "p-bounds-ok", "r-maxstack0-verify", "r-maxstack0-bounds", "r-hdrsize-verify", "r-code0-verify", "r-unbalanced-verify", "p-emit-ok"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        text = Path(__file__).read_text(encoding="utf-8"); self.assertLessEqual(len(text.splitlines()), 140)
        for f, needles in ((CLR / "ClrFromMstg.hs", ("maxStackVerify", "Note [Stack Metadata Resume Gates]")), (CLR / "JstgToCil.hs", ("checkCilStackMetadata", "pinned maxstack", "Note [CIL Stack Metadata]")), (CLR / "PeCliVerifier.hs", ("checkFatHeaderFields", "header size", "Note [Fat Header Fields]", "Note [Stack Balance In VerifyDll]"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_java_canary_cached_javac(self):
        with tempfile.TemporaryDirectory(prefix="w291g07-java-") as td:
            src = Path(td) / "Canary.java"; src.write_text("public class Canary { public static void main(String[] a) { System.out.println(\"javac-ok\"); } }\n", encoding="utf-8")
            try: classes = cached_javac([src])
            except Exception as e: self.skipTest(f"javac unavailable: {e}")
            java = shutil.which("java"); self.assertIsNotNone(java, "java not on PATH")
            r = subprocess.run([java, "-cp", str(classes), "Canary"], capture_output=True, text=True, timeout=60); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); self.assertIn("javac-ok", r.stdout)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w291g07-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); src = cls.tmp / "Probe.hs"; src.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.bin = BIN
        owned = [CLR / n for n in ("JstgToCil.hs", "ClrFromMstg.hs", "PeCliVerifier.hs")] + [Path(__file__)]
        fresh = cls.bin.is_file() and all(cls.bin.stat().st_mtime >= p.stat().st_mtime for p in owned)
        if cls.ghc_ok and not fresh:
            cls.bin.parent.mkdir(parents=True, exist_ok=True)
            pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]
            incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc", "codegen")]
            cls.build = _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", "Main", str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.bin)], cls.env, 1800)
        else: cls.build = None
        cls.out = _run([str(cls.bin)], cls.env, 600).stdout if cls.bin.is_file() else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable")
        if self.build is not None: self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-3000:])
        self.assertIn("W291G07 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W291G07 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
