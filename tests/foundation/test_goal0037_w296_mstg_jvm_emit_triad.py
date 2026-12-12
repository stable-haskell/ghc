#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w296-g01): JVM emit hardening triad. Regression: access flags truncated by putU2, <init>
returning I, bad catch, negative uniqs, bare shard owner, pool count 0 assembled. Positive: valid
flags/overloads load (cached_javac) -> 42. Negative: corrupt magic refuses, hygiene clean."""
from __future__ import annotations
import glob, hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w296-g01", ROOT / ".build/w296-g01/harness", ROOT / ".build/w296-g01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs", "JvmPrimopLower.hs")]
HARNESS = r"""module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import qualified JvmClosureLower as C
import qualified JvmPrimopLower as P
import MstgToJvmClass (AsmMethod (..), ExHandler (..), FieldSpec (..), Op (..), VType (..), assembleClassWith, classFilePoolCount)
showR :: Either String a -> String
showR e = either (const "REFUSED") (const "OK") e
hdr :: Int -> BS.ByteString
hdr n = BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69, 0, fromIntegral n]
main :: IO ()
main = do
  (mode : rest) <- getArgs
  case mode of
    "checks" -> mapM_ putStrLn
      [ "WORKER_NEG=" ++ C.workerMethodName "f" (-1), "WORKER_POS=" ++ C.workerMethodName "f" 3
      , "FUN_NEG=" ++ C.funClassFor "o" "f" (Just (-1)), "THUNK_NEG=" ++ C.thunkClassFor "o" "f" (Just (-2))
      , "OWNER_BARE=" ++ C.ownerOfShardClass "$C12", "OWNER_OK=" ++ C.ownerOfShardClass "bridge/M$C12"
      , "POOL0=" ++ showR (classFilePoolCount (hdr (0 :: Int))), "POOL7=" ++ show (classFilePoolCount (hdr (7 :: Int)))
      , "INV=" ++ showR (P.checkPrimopInventories "t")
      , "DIVREM=" ++ [case P.unsignedDivRemCall n of Just _ -> 'Y'; Nothing -> 'N' | n <- P.unsignedDivRemOps ++ ["quotInt#", "remInt#"]]
      , "STRICT=" ++ show (P.strictPrimopArityOk "+#" 2 && not (P.strictPrimopArityOk "+#" 1) && not (P.strictPrimopArityOk "rompe#" (-1))) ]
    "emit" -> case rest of
        (outFile : _) -> case assembleClassWith "w296/TriVal" "java/lang/Object" [FieldSpec "v" "I" 0x0049]
          [ AsmMethod "<init>" "()V" 1 1 [VRef] [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OReturn] []
          , AsmMethod "answer" "()I" 9 1 [VInt] [OConstInt 42, OIReturn] []
          , AsmMethod "answer" "(I)I" 9 1 [VInt] [OLoadInt 0, OIReturn] []
          , AsmMethod "touch" "()I" 0x29 1 [VInt] [OConstInt 0, OIReturn] [] ] of
          Left e -> putStrLn ("REFUSED " ++ e)
          Right b -> BS.writeFile outFile b >> putStrLn ("EMITTED " ++ show (BS.length b))
        [] -> putStrLn "REFUSED no-out-path"
    _ -> do
      let (fields, methods) = case mode of
            "fieldflagbig" -> ([FieldSpec "x" "I" 0x10000], [])
            "fieldflagneg" -> ([FieldSpec "x" "I" (-1)], [])
            "fieldfinalvol" -> ([FieldSpec "x" "I" 0x51], [])
            "fieldtwovis" -> ([FieldSpec "x" "I" 3], [])
            "methodflagbig" -> ([], [AsmMethod "m" "()V" 0x10000 0 [] [OReturn] []])
            "methodabsstatic" -> ([], [AsmMethod "m" "()V" 0x409 0 [] [OReturn] []])
            "methodfinalabs" -> ([], [AsmMethod "m" "()V" 0x411 0 [] [OReturn] []])
            "initbadret" -> ([], [AsmMethod "<init>" "()I" 1 1 [VRef] [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OConstInt 0, OIReturn] []])
            "initstatic" -> ([], [AsmMethod "<init>" "()V" 9 1 [VRef] [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OReturn] []])
            "clinitbad" -> ([], [AsmMethod "<clinit>" "(I)V" 9 1 [VInt] [OReturn] []])
            "dupmethod" -> ([], [AsmMethod "m" "()V" 9 0 [] [OReturn] [], AsmMethod "m" "()V" 9 0 [] [OReturn] []])
            "badcatch" -> ([], [AsmMethod "m" "()V" 9 0 []
              [OLabel "s", OConstInt 0, OPop, OLabel "e", OGoto "end", OLabel "h", OPop, OLabel "end", OReturn]
              [ExHandler "s" "e" "h" (Just "bad.class")]])
            _ -> ([], [])
      case assembleClassWith "w296/TriVal" "java/lang/Object" fields methods of
        Left e -> putStrLn ("REFUSED " ++ e)
        Right _ -> putStrLn "EMITTED"
"""
LOAD = r"""import java.nio.file.*;
public class Load {
  static class L extends ClassLoader { L() { super(Load.class.getClassLoader()); }
    Class<?> def(byte[] b) { return defineClass(null, b, 0, b.length); } }
  public static void main(String[] a) throws Exception {
    Class<?> c = new L().def(Files.readAllBytes(Path.of(a[0])));
    System.out.println("LOAD-OK " + c.getName() + " " + c.getMethod("answer").invoke(null) + " " + c.getMethod("answer", int.class).invoke(null, 42) + " " + c.getMethod("touch").invoke(null)); }
}
"""
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
def run(cmd, cwd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str: return (sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")) or [shutil.which("ghc") or ""])[-1]
def find_javamod(name: str) -> str:
    p = shutil.which(name) or (sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")) or [""])[-1]
    assert p and Path(p).is_file(), f"{name} not found"; return p
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    sdk = glob.glob("/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk")
    opt = [f"-optc--sysroot={sdk[0]}", f"-optl--sysroot={sdk[0]}"] if sdk else []
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-hide-all-packages", *opt, *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class W296EmitTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w296g01-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_harness()
        src = cls.work / "Load.java"; src.write_text(LOAD, encoding="utf-8")
        cls.loaddir = cached_javac([src], javac_bin=find_javamod("javac")); cls.java = find_javamod("java")
        out = run([str(cls.bin), "checks"], cls.work, timeout=120)
        assert out.returncode == 0, out.stderr[-1000:]
        cls.checks = dict(l.split("=", 1) for l in out.stdout.splitlines() if "=" in l)
    def harness(self, *args: str) -> str:
        out = run([str(self.bin), *args], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_pre_fix_shapes(self) -> None:
        self.assertEqual(self.checks["WORKER_NEG"], "f$wneg1")
        self.assertEqual(self.checks["FUN_NEG"], "o/f$Funneg1")
        self.assertEqual(self.checks["THUNK_NEG"], "o/f$Thunkneg2")
        self.assertEqual(self.checks["OWNER_BARE"], "$C12")
        self.assertEqual(self.checks["POOL0"], "REFUSED")
        for mode in ("fieldflagbig", "fieldflagneg", "fieldfinalvol", "fieldtwovis",
                     "methodflagbig", "methodabsstatic", "methodfinalabs",
                     "initbadret", "initstatic", "clinitbad", "badcatch", "dupmethod"):
            with self.subTest(mode=mode): self.assertTrue(self.harness(mode).startswith("REFUSED"), mode)
    def test_positive_valid_class_loads(self) -> None:
        self.assertEqual(self.checks["WORKER_POS"], "f$w3")
        self.assertEqual(self.checks["OWNER_OK"], "bridge/M")
        self.assertEqual(self.checks["POOL7"], "Right 7")
        self.assertEqual(self.checks["INV"], "OK"); self.assertEqual(self.checks["DIVREM"], "YYYYNN")
        self.assertEqual(self.checks["STRICT"], "True")
        clsfile = self.work / "TriVal.class"; self.assertTrue(self.harness("emit", str(clsfile)).startswith("EMITTED"))
        out = run([self.java, "-Xverify:all", "-cp", str(self.loaddir), "Load", str(clsfile)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "LOAD-OK w296.TriVal 42 42 0"), out.stderr[-1000:])
    def test_negative_corrupt_and_hygiene(self) -> None:
        clsfile = self.work / "TriVal.class"; self.harness("emit", str(clsfile))
        bad = self.work / "bad.class"; raw = bytearray(clsfile.read_bytes()); raw[0] = 0; bad.write_bytes(bytes(raw))
        out = run([self.java, "-cp", str(self.loaddir), "Load", str(bad)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            self.assertNotIn('rawSystem "ghc"', owned.read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
