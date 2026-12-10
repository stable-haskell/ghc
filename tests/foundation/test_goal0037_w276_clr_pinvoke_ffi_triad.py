#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W276 triad (INV-QUAL-007): CLR static P/Invoke FFI (safe/unsafe ccall).
Regression: generic static ccall fell to ExtStub_/strict refusal; now lowers to a
bodiless PInvoke leaf (CilPInvoke, ImplMap/ModuleRef rows via CilDllWriter).
Positive: bare+module-labelled, safe (SupportsLastError) and unsafe, void/int/double
cases lower, writeDllAnyCpu deterministic, PeCliVerifier accepts.
Negative: dynamic, varargs-marked, data target, non-ccall, interruptible,
unmarshalable (lifted) args, empty label all refuse closed; writer refuses NUL names."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w276s7b/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_ghc():
    try: _java_probe()
    except Exception: pass
    e = os.environ.get("PINNED_GHC914", ""); w = shutil.which("ghc"); hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return e if e and Path(e).is_file() else (w if w else (hits[0] if hits else None))
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilMethod (..), CilPInvoke (..), CilTypeDef (..))
import CilDllWriter (checkPInvokeDecl, pinvokeFlagsCdecl, pinvokeFlagsCdeclSafe, writeDllAnyCpu)
import JstgToCil (lowerDocWithName)
import Jstg.Ast (AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W276 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "ok" }
gId :: String -> AstIdent; gId n = AstIdent BindingEntity (Just "w276") (Just "Kernels") "v" n Nothing (Just 0)
topB :: String -> AstBinder; topB n = AstBinder (gId n) [AstRep "lifted"] (Just True)
argB :: String -> String -> AstBinder; argB n r = AstBinder (gId n) [AstRep r] Nothing
docOf :: [AstBind] -> AstDoc; docOf binds = AstDoc "2.2-draft" "w276" "Kernels" [] [AstBindGroup False binds] [] [] []
xOf :: String -> AstArg; xOf n = AstVar (gId n)
iArg :: Integer -> AstArg; iArg k = AstLitArg (NumberLiteral "int" (show k))
foreignBind :: String -> AstOperation -> [AstBinder] -> [AstArg] -> [AstRep] -> AstBind
foreignBind n op params args reps = AstBind (topB n) (AstClosure "reentrant" "current" [] params (AstOp op args reps Nothing) (Just reps) Nothing)
staticBind :: String -> String -> String -> String -> Bool -> [AstBinder] -> [AstArg] -> [AstRep] -> AstBind
staticBind n conv safety label isFunc params args reps = foreignBind n (ForeignStatic conv safety label isFunc) params args reps
hasLeaf :: CilAssembly -> String -> String -> Bool
hasLeaf asm modName entry = any leaf (concatMap tdMethods (caTypes asm))
  where leaf m = case metPInvoke m of { Just p -> piModule p == modName && piEntry p == entry && null (metBody m); Nothing -> False }
checkDoc :: IORef Int -> String -> String -> String -> String -> AstDoc -> IO ()
checkDoc ref name want modName entry doc = case lowerDocWithName "W276" doc of
  Left e -> report ref name False e
  Right asm -> case writeDllAnyCpu asm of
    { Left e -> report ref name False e; Right dll -> case verifyDll dll of
      { Left e -> report ref name False e; Right _ -> report ref name (want `isInfixOf` show asm && hasLeaf asm modName entry && writeDllAnyCpu asm == Right dll && not ("ExtStub_" `isInfixOf` show asm)) (take 160 (show asm)) } }
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  report ref "p-flags" (pinvokeFlagsCdecl == 515 && pinvokeFlagsCdeclSafe == 579) (show (pinvokeFlagsCdecl, pinvokeFlagsCdeclSafe))
  checkDoc ref "p-unsafe-bare" "piEntry = \"my_strlen\", piFlags = 515" "libc" "my_strlen" (docOf [staticBind "fs" "ccall" "unsafe" "my_strlen" True [argB "x" "int64"] [xOf "x"] [AstRep "int64"]])
  checkDoc ref "r-unsafe-literal" "piEntry = \"my_abs\", piFlags = 515" "libc" "my_abs" (docOf [staticBind "fa" "ccall" "unsafe" "my_abs" True [] [iArg 41] [AstRep "int64"]])
  checkDoc ref "p-safe-module" "piEntry = \"my_add\", piFlags = 579" "mylib" "my_add" (docOf [staticBind "fs2" "ccall" "safe" "mylib:my_add" True [argB "x" "int64", argB "y" "int64"] [xOf "x", xOf "y"] [AstRep "int64"]])
  checkDoc ref "p-void" "piEntry = \"my_free\", piFlags = 515" "libc" "my_free" (docOf [staticBind "fv" "ccall" "unsafe" "my_free" True [argB "x" "int64"] [xOf "x"] []])
  checkDoc ref "p-double" "piEntry = \"my_sin\", piFlags = 515" "libm" "my_sin" (docOf [staticBind "fd" "ccall" "unsafe" "libm:my_sin" True [argB "x" "double"] [xOf "x"] [AstRep "double"]])
  expectLeft ref "n-flag-nul" "NUL byte in pinvoke entry" (checkPInvokeDecl (CilPInvoke "libc" "bad\0entry" pinvokeFlagsCdecl))
  expectLeft ref "n-dynamic" "unsupported foreign dynamic operation" (lowerDocWithName "W276" (docOf [foreignBind "dyn" (ForeignDynamic "ccall" "unsafe") [argB "x" "int64"] [xOf "x"] [AstRep "int64"]]))
  expectLeft ref "n-varargs" "unsupported varargs foreign operation" (lowerDocWithName "W276" (docOf [staticBind "va" "ccall" "unsafe" "my_printf..." True [argB "x" "int64"] [xOf "x"] [AstRep "int"]]))
  expectLeft ref "n-data-target" "unsupported foreign operation" (lowerDocWithName "W276" (docOf [staticBind "dt" "ccall" "unsafe" "my_data" False [] [] [AstRep "int64"]]))
  expectLeft ref "n-nonccall" "unsupported foreign operation" (lowerDocWithName "W276" (docOf [staticBind "nc" "stdcall" "unsafe" "my_fn" True [] [] [AstRep "int64"]]))
  expectLeft ref "n-interruptible" "unsupported foreign operation" (lowerDocWithName "W276" (docOf [staticBind "ni" "ccall" "interruptible" "my_fn" True [] [] [AstRep "int64"]]))
  expectLeft ref "n-unmarshalable" "unmarshalable PInvoke argument" (lowerDocWithName "W276" (docOf [staticBind "nu" "ccall" "unsafe" "my_fn" True [argB "x" "lifted"] [xOf "x"] [AstRep "int64"]]))
  expectLeft ref "n-empty-label" "unsupported foreign operation" (lowerDocWithName "W276" (docOf [staticBind "ne" "ccall" "unsafe" "" True [] [] [AstRep "int64"]]))
  fails <- readIORef ref; putStrLn ("W276 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w276-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["p-flags", "p-unsafe-bare", "r-unsafe-literal", "p-safe-module", "p-void", "p-double", "n-flag-nul", "n-dynamic", "n-varargs", "n-data-target", "n-nonccall", "n-interruptible", "n-unmarshalable", "n-empty-label"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8"); w = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8")
        for n in ('Note [Static PInvoke Foreign Calls]', 'isStaticPInvokeCall', 'lowerStaticPInvoke', 'unsupported foreign dynamic operation', 'unsupported varargs foreign operation'): self.assertIn(n, j)
        for n in ('pinvokeFlagsCdeclSafe', 'checkPInvokeDecl', 'pinvokeSortKey'): self.assertIn(n, w)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276s7b-")); cls.obj = ROOT / ".build/w276s7b/obj"; cls.bin = ROOT / ".build/w276s7b/bin/w276-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W276Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/jstg", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W276 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W276 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
