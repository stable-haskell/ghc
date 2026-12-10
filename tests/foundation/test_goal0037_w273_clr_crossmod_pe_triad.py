#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W273-s7d triad (INV-QUAL-007): cross-module .dll AssemblyRef/MemberRef linking.
Regression: a policy-authorized sibling assembly (App -> [W273Lib]Calc.Add/Base)
selected the .NET 10 title parent, fabricating a spurious System.Runtime
AssemblyRef, and PeCliVerifier exposed no MemberRef->TypeRef->AssemblyRef audit.
Positive: Lib+App AnyCPU PE32/CLI dlls verify, links resolve to W273Lib/W273.Calc,
dotnet runs App against sibling Lib printing 42. Negative: default policy and
verify-without-allowlist refuse, tampered/truncated/bad-MZ dlls refuse closed.
No Java compiled here: cached_javac n/a (Haskell probe only)."""
from __future__ import annotations
import glob, os, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs" / "clr"
BIN = ROOT / ".build/w273-s7d/bin/w273-probe"; OBJ = ROOT / ".build/w273-s7d/obj"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main (main) where
import qualified Data.ByteString as BS
import Data.List (intercalate); import System.Environment (getArgs); import System.Exit (exitFailure)
import CilAst (CilAssembly (..), CilEntryPoint (..), CilField (..), CilInstr (..), CilMethod (..), CilVersion (..),
  CilType (..), CilTypeDef (..), CilTypeRef (..), CallSite (..), FieldRefSite (..), sysObject, version0000)
import CilDllWriter (ClrHostFfiPolicy (..), ExtAssemblySpec (..), PeFlavor (..), writeDllAnyCpu,
  writeDllWithPolicy, writeRuntimeConfig)
import PeCliVerifier (dllAssemblyRefNames, dllMemberRefLinks, verifyDll, verifyDllWithExts)
calcRef :: CilTypeRef; calcRef = CilTypeRef (Just "W273Lib") "W273" "Calc"
meth :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
meth n r ps b = CilMethod n r ps True True False True [] Nothing b Nothing False
libAsm :: CilAssembly
libAsm = CilAssembly "W273Lib" (CilVersion 1 2 3 4)
  [CilTypeDef "W273" "Calc" True False False sysObject [CilField "Base" TInt32 True True False]
    [meth "Add" TInt32 [("a", TInt32), ("b", TInt32)] [ILdArg 0, ILdArg 1, IAdd, IRet]]] Nothing
addSite :: CallSite; addSite = CallSite calcRef "Add" False [] TInt32 [TInt32, TInt32]
wlSite :: CallSite; wlSite = CallSite (CilTypeRef (Just "mscorlib") "System" "Console") "WriteLine" False [] TVoid [TInt32]
appAsm :: CilAssembly
appAsm = CilAssembly "W273App" version0000
  [CilTypeDef "W273" "Program" True False False sysObject []
    [meth "Main" TVoid [] [ILdcI4 20, ILdcI4 22, ICall addSite,
      ILdSFld (FieldRefSite calcRef "Base" TInt32), IAdd, ICall wlSite, IRet]]]
  (Just (CilEntryPoint "W273" "Program" "Main"))
pol :: ClrHostFfiPolicy; pol = ClrHostFfiPolicy [ExtAssemblySpec "W273Lib" (1, 2, 3, 4) []]
die :: String -> IO a; die e = putStrLn ("FAIL " ++ e) >> exitFailure
audit :: String -> BS.ByteString -> IO ()
audit tag bs = case dllAssemblyRefNames bs of
  Left e -> die (tag ++ " asmrefs " ++ e)
  Right ns -> do
    putStrLn (tag ++ " ASMREFS " ++ intercalate "," ns)
    case dllMemberRefLinks bs of
      Left e -> die (tag ++ " links " ++ e)
      Right ls -> mapM_ (\(r, a, t, m) -> putStrLn (tag ++ " LINK " ++ show r ++ " " ++ a ++ "|" ++ t ++ "|" ++ m)) ls
emit :: FilePath -> IO ()
emit dir = case (writeDllAnyCpu libAsm, writeDllWithPolicy PeAnyCpu pol appAsm, writeDllAnyCpu appAsm) of
  (Left e, _, _) -> die e; (_, Left e, _) -> die e
  (Right _, Right _, Right _) -> die "default policy accepted W273Lib"
  (Right lib, Right app, Left refused) -> do
    BS.writeFile (dir ++ "/W273Lib.dll") lib; BS.writeFile (dir ++ "/W273App.dll") app
    writeFile (dir ++ "/W273App.runtimeconfig.json") (writeRuntimeConfig "W273App")
    putStrLn ("DEFAULT-REFUSED " ++ refused); audit "LIB" lib; audit "APP" app
    case verifyDll lib of { Left e -> die e; Right _ -> putStrLn "LIB-VERIFY-OK" }
    case verifyDllWithExts [] app of
      Left e -> putStrLn ("VERIFY-EXT-REFUSED " ++ e); Right _ -> die "unallowlisted xref accepted"
    case verifyDllWithExts ["W273Lib"] app of
      Left e -> die e; Right _ -> putStrLn "VERIFY-EXT-OK"
auditFile :: FilePath -> IO ()
auditFile p = do
  bs <- BS.readFile p
  case dllAssemblyRefNames bs of
    Left e -> putStrLn ("AUDIT-LEFT " ++ e)
    Right ns -> do
      putStrLn ("ASMREFS " ++ intercalate "," ns)
      case dllMemberRefLinks bs of
        Left e -> putStrLn ("AUDIT-LEFT " ++ e)
        Right ls -> mapM_ (\(r, a, t, m) -> putStrLn ("LINK " ++ show r ++ " " ++ a ++ "|" ++ t ++ "|" ++ m)) ls
      case verifyDllWithExts ["W273Lib"] bs of
        Left e -> putStrLn ("VERIFY-EXT-REFUSED " ++ e); Right _ -> putStrLn "VERIFY-EXT-OK"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("emit" : dir : _) -> emit dir
    ("audit" : p : _) -> auditFile p
    _ -> die "usage: emit DIR | audit DLL"
"""
def run(cmd, timeout=600, cwd=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=str(cwd or ROOT))
def find_ghc() -> str:
    pin = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    return pin if Path(pin).is_file() else (shutil.which("ghc") or "")
def find_dotnet() -> str:
    hits = sorted(glob.glob("/nix/store/*dotnet-sdk-wrapped-10*/bin/dotnet"))
    return hits[0] if hits else (shutil.which("dotnet") or "")
class W273CrossModTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = find_ghc(); assert cls.ghc, "pinned GHC 9.14 unavailable"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s7d-")); cls.dotnet = find_dotnet()
        owned = [CLR / "CilDllWriter.hs", CLR / "PeCliVerifier.hs", CLR / "CilAst.hs", CLR / "CilBlobSig.hs"]
        src = cls.tmp / "Probe.hs"; src.write_text(PROBE, encoding="utf-8")
        if not (BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned + [src])):
            OBJ.mkdir(parents=True, exist_ok=True); BIN.parent.mkdir(parents=True, exist_ok=True)
            b = run([cls.ghc, "--make", "-j2", "-O0", *FLAGS, "-hide-all-packages", "-package", "base",
                     "-package", "bytestring", "-package", "containers", f"-i{CLR}", str(src),
                     "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
            assert b.returncode == 0, (b.stdout + b.stderr)[-8000:].decode(errors="ignore")
        cls.outdir = cls.tmp / "dlls"; cls.outdir.mkdir(parents=True, exist_ok=True)
        r = run([str(BIN), "emit", str(cls.outdir)], timeout=300)
        assert r.returncode == 0, r.stderr[-2000:]
        cls.out = r.stdout.decode(); cls.lib = cls.outdir / "W273Lib.dll"; cls.app = cls.outdir / "W273App.dll"
    def audit(self, data: bytes, name: str) -> str:
        p = self.tmp / name; p.write_bytes(data)
        r = run([str(BIN), "audit", str(p)], timeout=300); return r.stdout.decode() + r.stderr.decode()
    def test_regression_no_spurious_framework_ref_and_links(self):
        w = (CLR / "CilDllWriter.hs").read_text(encoding="utf-8"); v = (CLR / "PeCliVerifier.hs").read_text(encoding="utf-8")
        for n in ("titleAttrFor _policy refs", "Set.member a frameworkExtSet"): self.assertIn(n, w)
        for n in ("dllMemberRefLinks", "unsupported MemberRefParent table", "ResolutionScope"): self.assertIn(n, v)
        self.assertIn("APP ASMREFS mscorlib,W273Lib", self.out); self.assertNotIn("System.Runtime", self.out)
        self.assertIn("LINK 1 W273Lib|W273.Calc|Add", self.out); self.assertIn("LINK 2 W273Lib|W273.Calc|Base", self.out)
        self.assertIn("mscorlib|System.Console|WriteLine", self.out)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_pe_cli_validity_and_dotnet_execution(self):
        for dll in (self.lib, self.app):
            b = dll.read_bytes(); pe = struct.unpack_from("<I", b, 0x3C)[0]
            self.assertEqual(b[:2], b"MZ"); self.assertEqual(b[pe:pe + 4], b"PE\0\0")
            self.assertEqual(struct.unpack_from("<I", b, pe + 8)[0], 0)
            self.assertEqual(struct.unpack_from("<H", b, pe + 4)[0], 0x014C)
            self.assertEqual(struct.unpack_from("<H", b, pe + 24)[0], 0x10B)
            self.assertIn(b"BSJB", b); self.assertGreater(len(b), 512)
        self.assertIn("LIB-VERIFY-OK", self.out); self.assertIn("VERIFY-EXT-OK", self.out)
        self.assertIn("DEFAULT-REFUSED", self.out)
        self.assertTrue(self.dotnet and self.app.is_file(), "dotnet/app dll unavailable")
        env = dict(os.environ, DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1", DOTNET_CLI_HOME=str(self.tmp / "dn"))
        r = run([self.dotnet, str(self.app)], timeout=300, cwd=self.outdir)
        self.assertEqual((r.returncode, r.stdout.decode()), (0, "42\n"), r.stderr[-2000:])
    def test_negative_tamper_truncate_and_bad_magic_refused(self):
        app = self.app.read_bytes()
        tampered = app.replace(b"W273Lib", b"X273Lib", 1)
        self.assertNotEqual(tampered, app); out = self.audit(tampered, "tamper.dll")
        self.assertIn("ASMREFS mscorlib,X273Lib", out); self.assertIn("VERIFY-EXT-REFUSED", out)
        self.assertIn("AUDIT-LEFT", self.audit(app[:len(app) // 2], "trunc.dll"))
        self.assertIn("AUDIT-LEFT", self.audit(b"NZ" + app[2:], "badmz.dll"))
        calc = app.replace(b"Calc", b"Xalc", 1); self.assertNotEqual(calc, app)
        self.assertIn("W273.Xalc|Add", self.audit(calc, "calc.dll"))
if __name__ == "__main__": unittest.main()
