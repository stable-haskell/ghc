#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W289-g06 triad (INV-QUAL-007 <=140 LOC): MSTG->CIL resume gates + ECMA-335 fat maxstack.
Regression: emitClrDllMulti had no RTS-hook census/PE-bounds walk (single emitClrDll had both);
checkClrRtsHooks accepted any same-named Spawn/Take/Put; maxStackVerify never compared fat
declared depth to computed depth. Positive: hand-built MSTG modules pass census, single+multi
emit, bounds, verifyDll, maxStackVerify (computed==declared==2); multi resume order-independent.
Negative: fat declared patched to 0, Spawn return mutated, Yield dropped, MZ corrupted, empty/
duplicate links, empty type sig, declared<computed unit cases refuse. GHC 9.14 -Wall -Werror."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"; BIN = ROOT / ".build/w289-g06/bin/harness"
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
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (writeDll)
import ClrFromMstg (ClrIrFormat (..), emitClrDll, emitClrDllMulti, resumableDllMultiFromBytes, validateEmittedDllBounds, validateModuleRtsHooks, validateModulesRtsHooks)
import JstgToCil (checkClrRtsHooks)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import MstgCodec (freezeBinary)
import MstgToCilDll (mstgToCilAssembly)
import PeCliVerifier (DllSummary (..), MethodBodyInfo (..), SectionInfo (..), checkDeclaredMaxStack, checkTypeSigBytes, maxStackVerify, verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W289G06 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
isLeft :: Either String a -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
fatAsm :: CilAssembly
fatAsm = CilAssembly "W289Fat" version0000 [CilTypeDef "App" "Worker" True True False sysObject [] [CilMethod "Fat" TInt32 [] True True False True [CilLocal TInt32 False] Nothing [ILdcI4 1, ILdcI4 2, IAdd, IStLoc 0, ILdLoc 0, IRet] Nothing False]] Nothing
fatPatch :: BS.ByteString -> Either String BS.ByteString
fatPatch dll = do
  ds <- verifyDll dll
  body <- case [b | b <- dsMethodBodies ds, not (mbiTiny b)] of { (b:_) -> Right b; [] -> Left "no fat body" }
  sec <- case [s | s <- dsSections ds, mbiRva body >= secRva s, mbiRva body < secRva s + secVSize s] of { (s:_) -> Right s; [] -> Left "no section" }
  let off = fromIntegral (secRawPtr sec) + (fromIntegral (mbiRva body) - fromIntegral (secRva sec))
  Right (BS.append (BS.take (off + 2) dll) (BS.append (BS.pack [0, 0]) (BS.drop (off + 4) dll)))
gIdent :: String -> String -> MstgIdent
gIdent ty n = MstgIdent (Just "test") (Just ty) "v" n Nothing Nothing
moduleFor :: String -> String -> MstgModule
moduleFor modName tyName = MstgModule "test" modName "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent tyName "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
mutThread :: (CilMethod -> Maybe CilMethod) -> CilAssembly -> CilAssembly
mutThread f asm = asm { caTypes = map mutTd (caTypes asm) } where
  mutTd td | tdName td == "HsThread" = td { tdMethods = concatMap (\m -> case f m of { Just m' -> [m']; Nothing -> [] }) (tdMethods td) } | otherwise = td
mutSpawn, dropYield :: CilAssembly -> CilAssembly
mutSpawn = mutThread (\m -> Just (if metName m == "Spawn" then m { metReturn = TVoid } else m))
dropYield = mutThread (\m -> if metName m == "Yield" then Nothing else Just m)
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  report ref "p-declared-unit" (checkDeclaredMaxStack 4096 2 2 == Right () && checkDeclaredMaxStack 4096 1 2 == Right () && isLeft (checkDeclaredMaxStack 4096 3 2)) "eq/lt ok, gt refused"; expectLeft ref "n-declared-unit-msg" "below computed" (checkDeclaredMaxStack 4096 3 2); expectLeft ref "n-sig-empty" "truncated" (checkTypeSigBytes BS.empty)
  case writeDll fatAsm of
    Left why -> report ref "p-fat-write" False why
    Right dll -> do
      report ref "p-fat-write" True "fat dll"
      case maxStackVerify dll of
        Left why -> report ref "p-fat-maxstack" False why
        Right triples -> report ref "p-fat-maxstack" (any (\(_, c, d) -> c == 2 && d == 2) triples) (show triples)
      case fatPatch dll of
        Left why -> report ref "r-fat-patch-refused" False why
        Right patched -> expectLeft ref "r-fat-patch-refused" "declared maxstack" (maxStackVerify patched)
  let modA = moduleFor "modA" "TypA"; modB = moduleFor "modB" "TypB"
  report ref "p-hooks-single" (validateModuleRtsHooks modA == Right ()) "modA census"; report ref "p-hooks-multi" (validateModulesRtsHooks [modA, modB] == Right ()) "modA+modB census"
  case mstgToCilAssembly modA of
    Left why -> report ref "p-hook-ok" False why
    Right asm -> do
      report ref "p-hook-ok" (checkClrRtsHooks asm == Right ()) "real signatures"
      expectLeft ref "r-hook-sig-refused" "bad RTS hook method signature" (checkClrRtsHooks (mutSpawn asm))
      expectLeft ref "n-hook-missing" "missing RTS method HsThread.Yield" (checkClrRtsHooks (dropYield asm))
  case emitClrDllMulti [modB, modA] of
    Left why -> report ref "p-multi-ok" False why
    Right dll -> do
      report ref "p-multi-ok" (not (isLeft (verifyDll dll)) && validateEmittedDllBounds dll == Right () && not (isLeft (maxStackVerify dll))) "verify+bounds+maxstack"
      report ref "p-multi-det" (emitClrDllMulti [modA, modB] == Right dll) "order-independent"
      case BS.uncons dll of
        Nothing -> report ref "n-bounds-corrupt" False "empty dll"
        Just (_, rest) -> expectLeft ref "n-bounds-corrupt" "MZ" (validateEmittedDllBounds (BS.cons 0 rest))
  report ref "p-single-ok" (not (isLeft (emitClrDll modA))) "single emit"
  fwd <- resumableDllMultiFromBytes FmtBmstg [freezeBinary modB, freezeBinary modA]
  report ref "p-multi-resume" (not (isLeft fwd) && fwd == emitClrDllMulti [modA, modB]) "bmstg resume gates"
  report ref "n-multi-empty" (isLeft (emitClrDllMulti [])) "zero modules"; report ref "n-multi-duplicate" (isLeft (emitClrDllMulti [modA, moduleFor "modA" "TypOther"])) "duplicate names"
  fails <- readIORef ref; putStrLn ("W289G06 SUMMARY failures=" ++ show fails)
  when (fails /= 0) exitFailure
"""
EXPECTED = ["p-declared-unit", "n-declared-unit-msg", "n-sig-empty", "p-fat-write", "p-fat-maxstack", "r-fat-patch-refused", "p-hooks-single", "p-hooks-multi", "p-hook-ok", "r-hook-sig-refused", "n-hook-missing", "p-multi-ok", "p-multi-det", "n-bounds-corrupt", "p-single-ok", "p-multi-resume", "n-multi-empty", "n-multi-duplicate"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        text = Path(__file__).read_text(encoding="utf-8"); self.assertLessEqual(len(text.splitlines()), 140)
        for f, needles in ((CLR / "ClrFromMstg.hs", ("validateModulesRtsHooks", "Note [Multi-Module Resume Gates]")), (CLR / "JstgToCil.hs", ("hookMethodShapes", "bad RTS hook method signature", "Note [RTS Hook Method Signatures]")), (CLR / "PeCliVerifier.hs", ("checkDeclaredMaxStack", "declared maxstack", "Note [Fat MaxStack Declaration]"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertIn("validateEmittedDllBounds dll >> Right dll", (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_java_canary_cached_javac(self):
        with tempfile.TemporaryDirectory(prefix="w289g06-java-") as td:
            src = Path(td) / "Canary.java"; src.write_text("public class Canary { public static void main(String[] a) { System.out.println(\"javac-ok\"); } }\n", encoding="utf-8")
            try: classes = cached_javac([src])
            except Exception as e: self.skipTest(f"javac unavailable: {e}")
            java = shutil.which("java"); self.assertIsNotNone(java, "java not on PATH")
            r = subprocess.run([java, "-cp", str(classes), "Canary"], capture_output=True, text=True, timeout=60); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); self.assertIn("javac-ok", r.stdout)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w289g06-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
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
        self.assertIn("W289G06 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W289G06 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
