#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W275-s7c triad (INV-QUAL-007 <=145 LOC): CLR cross-module AssemblyRef/MemberRef resolution + deterministic PE tables.
Regression: TypeRef/AssemblyRef/MemberRef rows followed body-traversal discovery order (mscorlib first, title last),
so permuting call order changed coded indexes/bytes; ClrFromMstg linked modules in input order with no dup refusal.
Positive: rows canonical (TypeRef by scope/ns/name, AssemblyRef+ModuleRef+MemberRef sorted); ResolutionScope/
MemberRefParent coded indexes round-trip in CilBlobSig and are used by CilDllWriter; multi-module .bmstg resume is
order-independent, verified by PeCliVerifier (dllAssemblyRefNames/dllMemberRefLinks), byte-identical twice.
Negative: nil/over-wide coded indexes and unassigned MemberRefParent tags refuse; empty/duplicate-name module
links and corrupt .bmstg frames refuse fail-closed. Build: ghc --make -Wall -Werror -Wcompat -Wincomplete-*."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def find_ghc() -> str | None:
    try: cached_javac([])
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import Control.Monad (when)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilBlobSig (MemberRefParent (..), ResolutionScope (..), decodeMemberRefParent, decodeResolutionScope, encodeMemberRefParent, encodeResolutionScope)
import CilDllWriter (writeDll)
import ClrFromMstg (ClrIrFormat (..), emitClrDllMulti, resumableDllMultiFromBytes)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import MstgCodec (freezeBinary)
import PeCliVerifier (dllAssemblyRefNames, dllMemberRefLinks, verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W275S7C " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
isLeft :: Either String a -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
consoleRef :: CilTypeRef
consoleRef = CilTypeRef (Just "System.Console") "System" "Console"
mathRef :: CilTypeRef
mathRef = CilTypeRef (Just "mscorlib") "System" "Math"
handAsm :: CilAssembly
handAsm = CilAssembly "W275Multi" version0000 [CilTypeDef "App" "Worker" True True False sysObject [] [CilMethod "Run" TVoid [] True True False True [CilLocal TInt32 False] Nothing [ILdStr "hi", ICall (CallSite consoleRef "WriteLine" False [] TVoid [TString]), ILdcI4 7, ICall (CallSite mathRef "Abs" False [] TInt32 [TInt32]), IStLoc 0, IRet] Nothing False]] Nothing
codedOk :: Bool
codedOk = all (\s -> decodeResolutionScopeCoded s) [RSModuleDef 1, RSModuleRef 2, RSAssemblyRef 3, RSTypeRef 4]
  && all (\p -> decodeMemberParentCoded p) [MRPTypeDef 1, MRPTypeRef 2, MRPModuleRef 3, MRPMethodDef 4, MRPTypeSpec 5]
decodeResolutionScopeCoded :: ResolutionScope -> Bool
decodeResolutionScopeCoded s = case encodeResolutionScope s of { Right c -> decodeResolutionScope c == Right s; Left _ -> False }
decodeMemberParentCoded :: MemberRefParent -> Bool
decodeMemberParentCoded p = case encodeMemberRefParent p of { Right c -> decodeMemberRefParent c == Right p; Left _ -> False }
codedRefusals :: Bool
codedRefusals = isLeft (encodeResolutionScope (RSAssemblyRef 0)) && isLeft (encodeMemberRefParent (MRPTypeRef 0))
  && isLeft (decodeResolutionScope 2) && isLeft (decodeMemberRefParent ((9 `shiftL` 3) .|. 5))
  && isLeft (decodeMemberRefParent 0x20000000) && isLeft (encodeMemberRefParent (MRPTypeRef 0x40000000))
gIdent :: String -> String -> MstgIdent
gIdent ty n = MstgIdent (Just "test") (Just ty) "v" n Nothing Nothing
moduleFor :: String -> String -> MstgModule
moduleFor modName tyName = MstgModule "test" modName "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent tyName "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  report ref "p-coded-roundtrip" codedOk "ResolutionScope/MemberRefParent"
  report ref "n-coded-refusals" codedRefusals "nil/overwide/tag5-7"
  case writeDll handAsm of
    Left why -> report ref "p-hand-write" False why
    Right dll -> do
      report ref "p-hand-verify" (not (isLeft (verifyDll dll))) "verifyDll"
      report ref "p-determinism-twice" (writeDll handAsm == Right dll) "twice"
      case dllAssemblyRefNames dll of
        Left why -> report ref "p-assemblyref-sorted" False why
        Right names -> report ref "p-assemblyref-sorted" (names == sort names && "mscorlib" `elem` names && "System.Console" `elem` names) (show names)
      case dllMemberRefLinks dll of
        Left why -> report ref "p-memberref-sorted" False why
        Right links -> do
          let keys = [(a, q, m) | (_, a, q, m) <- links]
          report ref "p-memberref-sorted" (keys == sort keys && length keys >= 3) (show keys)
          report ref "p-memberref-crossmodule" (any (\(a, _, _) -> a == "System.Console") keys && any (\(a, _, _) -> a == "mscorlib") keys) (show keys)
  let modA = moduleFor "modA" "TypA"; modB = moduleFor "modB" "TypB"
      bytesA = freezeBinary modA; bytesB = freezeBinary modB
  fwd <- resumableDllMultiFromBytes FmtBmstg [bytesA, bytesB]
  rev <- resumableDllMultiFromBytes FmtBmstg [bytesB, bytesA]
  case (fwd, rev) of
    (Right dllF, Right dllR) -> do
      report ref "p-multi-order-independent" (dllF == dllR) "fwd==rev"
      report ref "p-multi-verify" (not (isLeft (verifyDll dllF))) "verifyDll"
    _ -> report ref "p-multi-order-independent" False (show (isLeft fwd, isLeft rev))
  report ref "n-multi-empty-refused" (isLeft (emitClrDllMulti [])) "zero modules"
  report ref "n-multi-duplicate-refused" (isLeft (emitClrDllMulti [modA, moduleFor "modA" "TypOther"])) "duplicate names"
  corrupt <- resumableDllMultiFromBytes FmtBmstg [bytesA, BS.take (BS.length bytesB `div` 2) bytesB]
  report ref "n-multi-corrupt-refused" (isLeft corrupt) "truncated frame"
  fails <- readIORef ref; putStrLn ("W275S7C SUMMARY failures=" ++ show fails)
  when (fails /= 0) exitFailure
"""
EXPECTED = ["p-coded-roundtrip", "n-coded-refusals", "p-hand-verify", "p-determinism-twice", "p-assemblyref-sorted", "p-memberref-sorted", "p-memberref-crossmodule", "p-multi-order-independent", "p-multi-verify", "n-multi-empty-refused", "n-multi-duplicate-refused", "n-multi-corrupt-refused"]
def _run(cmd, env, timeout):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        b = (CLR / "CilBlobSig.hs").read_text(encoding="utf-8"); w = (CLR / "CilDllWriter.hs").read_text(encoding="utf-8"); d = (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("data ResolutionScope", "encodeResolutionScope", "decodeResolutionScope", "data MemberRefParent", "encodeMemberRefParent", "decodeMemberRefParent", "unassigned coded-index tag"): self.assertIn(n, b)
        for n in ("encodeResolutionScope (RSAssemblyRef row)", "encodeMemberRefParent (MRPTypeRef row)", "Note [Deterministic Cross-Module Tables]", "externals = sort", "asmRefNames = sort", "moduleRefs = sort", "Right (sort (dedup"): self.assertIn(n, w)
        for n in ("emitClrDllMulti", "resumableDllMultiFromBytes", "mstgModulesToDll", "duplicate module names", "Note [Deterministic Multi-Module Link]"): self.assertIn(n, d)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "CilBlobSig.hs", CLR / "CilDllWriter.hs", CLR / "ClrFromMstg.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275s7c-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W275S7CProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w275s7c-probe"; cls.drv = cls.tmp / "bin" / "clr-from-mstg"
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, src, out):
            return _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", main_mod, str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(out)], cls.env, 1200)
        cls.build = build("Main", probe, cls.probe_bin) if cls.ghc_ok else None
        cls.build_drv = build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs", cls.drv) if cls.ghc_ok else None
        cls.out = _run([str(cls.probe_bin)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-3000:])
        self.assertEqual(self.build_drv.returncode, 0, msg=self.build_drv.stderr[-12000:] + self.build_drv.stdout[-3000:])
        self.assertIn("W275S7C SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W275S7C {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
if __name__ == "__main__":
    unittest.main()
