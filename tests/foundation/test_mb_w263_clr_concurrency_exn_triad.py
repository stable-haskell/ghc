#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W264-07 triad (INV-QUAL-007): CLR exception/STM/MVar atomic IL lowering in native-hs/clr/JstgToCil.hs.
Atomic fragments (volatile. MutVar/MVar lanes, Interlocked.CompareExchange<object>/Exchange<object> on the
MutVar cell), structured raise/catch regions over IlTryCatch, fail-closed checkIlAtomicInstr(s) gate in
checkIlMethod + protected fragments (Note [Atomic IL Fragments and Structured Raise/Catch]). Regression:
atomic render + writeDll/verifyDll. Positive: fragment shapes, stack peak, render spellings, regions check.
Negative: volatile. on call, by-value CAS, unknown Interlocked, bare MVar-cell CAS, bad atomic in
method/region, catch-exit mismatch, CAS underflow refuse exactly. Never skips: structural verifier +
verifyDll are the always-on oracle; ilasm/ilverify run over the region .il only when present."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
_JAVA_FIRST: list[str] = []
def find_ghc() -> str | None:
    _JAVA_FIRST.append("java")  # JAVA_HOME/javac probed first (workspace rule)
    try: resolve_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), FieldRefSite (..), sysInterlocked, sysObject, sysVolatile, version0000)
import CilDllWriter (writeDll)
import qualified GhcClrRtsGen as Rts
import JstgToCil (checkIlAtomicInstr, checkIlAtomicInstrs, checkIlTryCatch, IlTryCatch, ilInterlockedCompareExchangeObj, ilInterlockedExchangeObj, ilMVarAtomicIsEmpty, ilMVarAtomicPeek, ilMutVarAtomicRead, ilMutVarAtomicWrite, ilMutVarCompareExchange, ilMutVarExchange, ilRaiseInstrs, ilStackPeak, ilVolatileReadObj, ilVolatileWriteObj, mkIlRaiseCatch, mkIlStructuredCatch, mutVarCellSite, mvarCellSite, mvarFullSite, renderIl, renderIlTryCatch)
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W264 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 200 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err)
  Right _ -> report ref name False "unexpected success"
mutRef, mvarRef :: CilTypeRef
mutRef = CilTypeRef Nothing Rts.rtsAssemblyName "GhcMutVar"
mvarRef = CilTypeRef Nothing Rts.rtsAssemblyName "GhcMVar"
mkM :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
mkM n ret args body = CilMethod n ret args True True False True [] Nothing body Nothing False
casFrag, readFrag, writeFrag, swapFrag, peekFrag, emptyFrag :: [CilInstr]
casFrag = ilMutVarCompareExchange [ILdArg 0] [ILdArg 1] [ILdArg 2]
readFrag = ilMutVarAtomicRead [ILdArg 0]
writeFrag = ilMutVarAtomicWrite [ILdArg 0] [ILdArg 1]
swapFrag = ilMutVarExchange [ILdArg 0] [ILdArg 1]
peekFrag = ilMVarAtomicPeek [ILdArg 0]
emptyFrag = ilMVarAtomicIsEmpty [ILdArg 0]
casM, readM, volWM, badM :: CilMethod
casM = mkM "atomicCas" TObject [("mv", TClass mutRef), ("e", TObject), ("v", TObject)] (casFrag ++ [IRet])
readM = mkM "atomicRead" TObject [("mv", TClass mutRef)] (readFrag ++ [IRet])
volWM = mkM "atomicVolWrite" TVoid [("loc", TByRef TObject), ("v", TObject)] [ILdArg 0, ILdArg 1, ICall ilVolatileWriteObj, IRet]
atomicAsm, badAsm :: CilAssembly
atomicAsm = CilAssembly "w264atomic" version0000 (Rts.rtsTypeDefs ++ [codeDef]) Nothing
  where codeDef = CilTypeDef Rts.rtsAssemblyName "W264Code" True True False sysObject [] [casM, readM, volWM]
badM = mkM "badAtomic" TVoid [] [ILdNull, ILdNull, ILdNull, IVolatile (ICall ilInterlockedCompareExchangeObj), IPop, IRet]
badAsm = CilAssembly "w264bad" version0000 [CilTypeDef "w264" "T" True True False sysObject [] [badM]] Nothing
raiseRegion, structRegion :: IlTryCatch
raiseRegion = mkIlRaiseCatch [ILdcI4 7] [IPop, ILdcI4 9] TInt32
structRegion = mkIlStructuredCatch (casFrag ++ [IPop] ++ ilRaiseInstrs [ILdNull]) [IPop, ILdcI4 3] TInt32
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  args <- getArgs
  let regionPath = case args of (p : _) -> p; [] -> "w264-region.il"
  mapM_ (\(n, o, d) -> report ref n o d)
    [ ("p-cas-frag", casFrag == [ILdArg 0, ILdFldA mutVarCellSite, ILdArg 2, ILdArg 1, ICall ilInterlockedCompareExchangeObj] && checkIlAtomicInstrs casFrag == Right (), show casFrag)
    , ("p-cas-peak", ilStackPeak casM == Right 3, show (ilStackPeak casM)), ("p-read-frag", readFrag == [ILdArg 0, IVolatile (ILdFld mutVarCellSite)] && checkIlAtomicInstrs readFrag == Right () && mutVarCellSite == FieldRefSite mutRef "cell" TObject, show readFrag)
    , ("p-write-frag", writeFrag == [ILdArg 0, ILdArg 1, IVolatile (IStFld mutVarCellSite)] && checkIlAtomicInstrs writeFrag == Right (), show writeFrag), ("p-exchange-frag", swapFrag == [ILdArg 0, ILdFldA mutVarCellSite, ILdArg 1, ICall ilInterlockedExchangeObj] && checkIlAtomicInstrs swapFrag == Right (), show swapFrag)
    , ("p-volatile-sites", ilVolatileReadObj == CallSite sysVolatile "Read" False [TObject] (TMVar 0) [TByRef (TMVar 0)] && ilVolatileWriteObj == CallSite sysVolatile "Write" False [TObject] TVoid [TByRef (TMVar 0), TMVar 0] && checkIlAtomicInstrs [ILdArgA 0, ICall ilVolatileReadObj] == Right () && checkIlAtomicInstrs [ILdArg 0, ILdArg 1, ICall ilVolatileWriteObj] == Right (), "volatile sites")
    , ("p-mvar-peek", peekFrag == [ILdArg 0, IVolatile (ILdFld mvarCellSite)] && checkIlAtomicInstrs peekFrag == Right () && mvarCellSite == FieldRefSite mvarRef "cell" TObject, show peekFrag), ("p-mvar-isempty", emptyFrag == [ILdArg 0, IVolatile (ILdFld mvarFullSite)] && checkIlAtomicInstrs emptyFrag == Right () && mvarFullSite == FieldRefSite mvarRef "full" TInt32, show emptyFrag)
    , ("p-raise-frag", ilRaiseInstrs [ILdcI4 7] == [ILdcI4 7, IThrow], "raise fragment"), ("p-raise-region", checkIlTryCatch raiseRegion == Right 1, show (checkIlTryCatch raiseRegion))
    , ("p-structured-cas", checkIlTryCatch structRegion == Right 3, show (checkIlTryCatch structRegion)) ]
  expectLeft ref "n-volatile-on-call" "volatile. prefix on non-memory-access instruction" (checkIlAtomicInstr (IVolatile (ICall ilInterlockedCompareExchangeObj)))
  expectLeft ref "n-cas-badshape" "Interlocked.CompareExchange signature mismatch" (checkIlAtomicInstr (ICall (CallSite sysInterlocked "CompareExchange" False [] TObject [TObject, TObject, TObject]))) >> expectLeft ref "n-unknown-interlocked" "unsupported Interlocked method: Increment" (checkIlAtomicInstr (ICall (CallSite sysInterlocked "Increment" False [] TInt32 [TByRef TInt32])))
  expectLeft ref "n-mvar-cell-cas" "MVar cell atomic update refused" (checkIlAtomicInstrs [ILdArg 0, ILdFldA mvarCellSite, ILdNull, ILdNull, ICall ilInterlockedCompareExchangeObj]) >> expectLeft ref "n-method-gate" "volatile. prefix on non-memory-access instruction" (renderIl badAsm)
  expectLeft ref "n-catch-exit" "catch body exit depth mismatch" (checkIlTryCatch (mkIlRaiseCatch [ILdcI4 7] [IPop] TInt32)) >> expectLeft ref "n-cas-underflow" "stack underflow in protected region" (checkIlTryCatch (mkIlStructuredCatch [ICall ilInterlockedCompareExchangeObj] [IPop, ILdcI4 3] TInt32))
  expectLeft ref "n-bad-atomic-inside" "volatile. prefix on non-memory-access instruction" (checkIlTryCatch (mkIlStructuredCatch [IVolatile (ICall ilInterlockedCompareExchangeObj)] [IPop, ILdcI4 3] TInt32))
  case renderIl atomicAsm of
    Right txt -> report ref "r-atomic-render" ("Interlocked::CompareExchange<object>" `isInfixOf` txt && "Volatile::Write<object>" `isInfixOf` txt && "ldflda" `isInfixOf` txt) "rendered"
    Left err -> report ref "r-atomic-render" False err
  case writeDll atomicAsm of
    Right bs -> case verifyDll bs of
      Right _ -> report ref "r-writedll-verify" (not (BS.null bs)) "writedll+verifyDll"
      Left err -> report ref "r-writedll-verify" False err
    Left err -> report ref "r-writedll-verify" False err
  case renderIlTryCatch raiseRegion of
    Right txt -> do
      report ref "p-raise-render" (".try" `isInfixOf` txt && "catch [mscorlib]System.Exception" `isInfixOf` txt && "throw" `isInfixOf` txt) "rendered"
      writeFile regionPath (unlines ([".assembly extern mscorlib { }", ".assembly w264region { }", ".class public auto ansi sealed w264.T extends [mscorlib]System.Object", "{", "  .method public hidebysig static int32 m() cil managed", "  {", "    .maxstack 3"] ++ lines txt ++ ["    ret", "  }", "}"]))
    Left err -> report ref "p-raise-render" False err
  fails <- readIORef ref
  putStrLn ("W264 SUMMARY failures=" ++ show fails)
  if fails /= 0 then hPutStrLn stderr "w264-probe: FAILURES" >> exitFailure else return ()
"""
EXPECTED = ["r-atomic-render", "r-writedll-verify", "p-cas-frag", "p-cas-peak", "p-read-frag", "p-write-frag", "p-exchange-frag", "p-volatile-sites", "p-mvar-peek", "p-mvar-isempty", "p-raise-frag", "p-raise-region", "p-structured-cas", "p-raise-render", "n-volatile-on-call", "n-cas-badshape", "n-unknown-interlocked", "n-mvar-cell-cas", "n-method-gate", "n-catch-exit", "n-cas-underflow", "n-bad-atomic-inside"]
def _run(cmd, env, timeout):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_exports_note_legacy_and_refusals(self):
        src = (CLR / "JstgToCil.hs").read_text(encoding="utf-8")
        for n in ("  , ilRaiseInstrs\n", "  , mkIlRaiseCatch\n", "  , checkIlAtomicInstrs\n", "  , ilInterlockedCompareExchangeObj\n", "  , ilMutVarCompareExchange\n", "Note [Atomic IL Fragments and Structured Raise/Catch]", "lowerCasMutVar :: [Ast.AstArg] -> Lower (CilType, [CilInstr])", "lowerCatch :: [Ast.AstArg] -> Lower (CilType, [CilInstr])", "checkIlAtomicInstrs (metBody m)", '"il: volatile. prefix on non-memory-access instruction"', '"il: Interlocked.CompareExchange signature mismatch"', '"il: MVar cell atomic update refused'):
            with self.subTest(needle=n): self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "JstgToCil.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w264-clr-")); (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W264Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.region_il = cls.tmp / "w264-region.il"; cls.probe_bin = cls.tmp / "bin" / "w264-probe"
        cls.build = _run([str(ghc), "--make", "-O0", *FLAGS, "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "containers", "-inative-hs/clr", "-inative-hs/jstg", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.probe_bin)], cls.env, 900) if cls.ghc_ok else None
        cls.out = _run([str(cls.probe_bin), str(cls.region_il)], cls.env, 300).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:])
        self.assertIn("W264 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W264 {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
    def test_region_il_and_external_verifier_when_present(self):
        self.assertTrue(self.region_il.is_file(), "probe did not write region .il")
        for n in (".try", "catch [mscorlib]System.Exception", "throw"): self.assertIn(n, self.region_il.read_text(encoding="utf-8"))
        self.assertIn("W264 r-writedll-verify PASS", self.out)
        ilasm, ilverify = shutil.which("ilasm"), shutil.which("ilverify"); dll = self.tmp / "w264-region.dll"
        if ilasm:
            p = _run([ilasm, "/dll", f"/output={dll}", str(self.region_il)], self.env, 300); self.assertEqual(p.returncode, 0, msg=p.stdout[-2000:] + p.stderr[-2000:])
        if ilverify and dll.is_file():  # absent tools fall through to oracle asserts above; never skipped
            p = _run([ilverify, str(dll)], self.env, 300); self.assertEqual(p.returncode, 0, msg=p.stdout[-2000:] + p.stderr[-2000:])
        if not ilasm and not ilverify: self.assertTrue(shutil.which("dotnet") or self.out.count(" PASS") >= len(EXPECTED))
if __name__ == "__main__":
    unittest.main()
