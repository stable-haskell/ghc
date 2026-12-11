#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s8d: JvmEmitVerify enforces Loader allowlist pre-jar.
Regression: verifyEmittedClasses admitted a class directly referencing
java/lang/IndexOutOfBoundsException (pre-fix probe: Right). Positive:
allowlisted java/lang + ghcjvm/rts refs, Con$/UnboxedRet$ shapes, and a
real Lib+Main program through jvmAssembleJar (java -Xverify:all = 42).
Negative: IOOBE, Throwable, ghcjvm/rts/Main, java/lang/System (hs owner)
all fail closed naming the ref; no jar written on refusal."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w280-s8d", ROOT / ".build/w280-s8d/harness", ROOT / ".build/w280-s8d/obj"
OWNED = [ROOT / "native-hs/mstg/JvmEmitVerify.hs", ROOT / "native-hs/mstg/MstgToJvmClass.hs"]
GATE = OWNED[0]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Data.Word (Word8)
import Jstg.Ast
import JvmEmitVerify (verifyEmittedClasses)
import MstgToJvmClass (JvmProgram (..), jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
utf8 :: String -> BS.ByteString
utf8 s = BS.pack ([1, fromIntegral (length s `div` 256), fromIntegral (length s `mod` 256)] ++ map (fromIntegral . fromEnum) s :: [Word8])
mkClass :: String -> [String] -> BS.ByteString
mkClass owner refs = BS.pack ([0xCA,0xFE,0xBA,0xBE,0,0,0,69,0,count] :: [Word8]) <> BS.concat entries <> BS.pack ([0,2,0,2,0,0,0] :: [Word8])
  where
    names = owner : refs
    count = fromIntegral (1 + 2 * length names)
    entries = concatMap entryOf (zip [1 :: Int ..] names)
    entryOf (i, n) = [utf8 n, BS.pack [7,0,fromIntegral (2 * i - 1)]]
ident :: String -> String -> AstIdent; ident m n = AstIdent BindingEntity (Just "main") (Just m) "" n Nothing Nothing
libDoc :: AstDoc
libDoc = AstDoc "2.3-draft" "main" "Lib" [] [AstBindGroup False [AstBind b r]] [] [] []
  where b = AstBinder (ident "Lib" "val") [AstRep "int"] Nothing
        r = AstClosure "updatable" "current" [] [] (AstLit (NumberLiteral "int" "40")) (Just [AstRep "int"]) Nothing
mainDoc :: AstDoc
mainDoc = AstDoc "2.3-draft" "main" "Main" [] [AstBindGroup False [AstBind b r]] [] [] []
  where b = AstBinder (ident "Main" "main") [AstRep "int"] Nothing
        body = AstOp (PrimOp "+#") [AstVar (ident "Lib" "val"), AstLitArg (NumberLiteral "int" "2")] [AstRep "int"] Nothing
        r = AstClosure "updatable" "current" [] [] body (Just [AstRep "int"]) Nothing
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["syn", owner, ref] -> putStrLn (showVerify owner [ref])
    ["assemble-syn", owner, ref, out] -> case jvmAssembleJar (JvmProgram owner [(owner, mkClass owner [ref])]) of
      Left e -> putStrLn ("LEFT " ++ e)
      Right _ -> BS.writeFile out BS.empty >> putStrLn "RIGHT"
    ["real", out] -> case jvmCompileModules [libDoc, mainDoc] "Main.main" [] of
      Left e -> failWith e
      Right prog -> case jvmAssembleJar prog of
        Left e -> failWith e
        Right jar -> BS.writeFile out jar >> putStrLn "REAL-OK"
    _ -> failWith "usage"
  where
    showVerify owner refs = case verifyEmittedClasses owner [(owner, mkClass owner refs)] of
      Left e -> "LEFT " ++ e
      Right _ -> "RIGHT"
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_java() -> str:
    cands = [shutil.which("java") or ""] + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def loader_subset(name: str) -> set[str]:
    p = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
    text = p.read_text(encoding="utf-8") if p.is_file() else run(["git", "show", "HEAD:jvm/rts/src/ghcjvm/rts/Loader.java"], ROOT).stdout
    m = re.search(rf"{name} =\s*(?:Set\.of\()?(.*?)(?:\);|\n)", text, re.S); assert m, name
    return set(re.findall(r'"([^"]+)"', m.group(1)))
class AllowlistTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-s8d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
    def syn(self, ref: str, owner: str = "hs/main/M") -> str:
        return run([str(self.bin), "syn", owner, ref], self.work, timeout=120).stdout.strip()
    def test_gate_lists_match_loader_exactly(self) -> None:
        gate = GATE.read_text(encoding="utf-8")
        for name in ("JAVA_ALLOWLIST", "RTS_ALLOWLIST"):
            missing = [e for e in sorted(loader_subset(name)) if f'"{e}"' not in gate]
            self.assertEqual(missing, [], f"{name} entries missing from gate")
        for banned in ("java/lang/IndexOutOfBoundsException", "java/lang/Throwable"):
            self.assertNotIn(banned, loader_subset("JAVA_ALLOWLIST") | loader_subset("RTS_ALLOWLIST"))
            self.assertIn(f'"{banned}"', gate)
        self.assertIn('"ghcjvm/rts/Con$"', gate); self.assertIn('"ghcjvm/rts/UnboxedRet$"', gate)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_ioobe_and_throwable_refused(self) -> None:
        for ref in ("java/lang/IndexOutOfBoundsException", "java/lang/Throwable"):
            out = self.syn(ref); self.assertTrue(out.startswith("LEFT "), out); self.assertIn(ref, out); self.assertIn("allowlist", out)
        jar = self.work / "bad.jar"
        proc = run([str(self.bin), "assemble-syn", "hs/main/M", "java/lang/Throwable", str(jar)], self.work, timeout=120)
        self.assertIn("LEFT ", proc.stdout); self.assertIn("java/lang/Throwable", proc.stdout); self.assertFalse(jar.exists())
    def test_positive_allowed_refs_and_real_program(self) -> None:
        for ref in ("java/lang/String", "java/lang/ArithmeticException", "ghcjvm/rts/Thunk", "ghcjvm/rts/Con$ZZ9", "ghcjvm/rts/UnboxedRet$ZZ9"):
            self.assertEqual(self.syn(ref), "RIGHT", ref)
        for ref in ("ghcjvm/rts/Main", "ghcjvm/rts/Loader", "java/lang/System"):
            self.assertTrue(self.syn(ref).startswith("LEFT "), ref)
        jar = self.work / "real.jar"
        proc = run([str(self.bin), "real", str(jar)], self.work, timeout=300)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertGreater(jar.stat().st_size, 0)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:] + out.stdout[-500:]); self.assertEqual(out.stdout.strip(), "42")
if __name__ == "__main__":
    unittest.main()
