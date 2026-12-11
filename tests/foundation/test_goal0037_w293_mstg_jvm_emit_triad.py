#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w293-g02): JVM emit hardening triad. Regression: negative shard
'$C-1', strict arity accepted -1, duplicate fields assembled, malformed
descriptors framed silently. Positive: valid class loads (cached_javac) -> 42.
Negative: 300-param/256-word descriptors, bad names, corrupt magic refuse."""
from __future__ import annotations
import glob, hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w293-g02", ROOT / ".build/w293-g02/harness", ROOT / ".build/w293-g02/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs", "JvmPrimopLower.hs")]
HARNESS = r"""module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import qualified JvmClosureLower as C
import qualified JvmPrimopLower as P
import MstgToJvmClass (AsmMethod (..), FieldSpec (..), Op (..), VType (..), assembleClassWith, classFilePoolCount)
showR :: Either String a -> String
showR (Left _) = "REFUSED"
showR (Right _) = "OK"
main :: IO ()
main = do
  (mode : rest) <- getArgs
  case mode of
    "checks" -> mapM_ putStrLn
      [ "SHARD_NEG=" ++ C.shardClassFor "bridge/M" (-1)
      , "SHARD2=" ++ C.shardClassFor "bridge/M" 2
      , "STRICT_NEG=" ++ show (P.strictPrimopArityOk "seq#" (-1) && P.strictPrimopArityOk "+#" (-1))
      , "STRICT_OK=" ++ show (P.strictPrimopArityOk "+#" 2 && not (P.strictPrimopArityOk "+#" 1))
      , "PAP_NEG=" ++ show (C.papPlanFor (-1) 0) ++ "/" ++ show (C.papPlanFor 2 2)
      , "DESC_OK=" ++ show (C.checkMethodDescriptor "t" "([Ljava/lang/Object;J)V")
      , "DESC_BAD1=" ++ showR (C.checkMethodDescriptor "t" "(Lfoo)V")
      , "DESC_BAD2=" ++ showR (C.checkMethodDescriptor "t" "(I")
      , "DESC_BAD3=" ++ showR (C.checkMethodDescriptor "t" "")
      , "DESC_300=" ++ showR (C.checkMethodDescriptor "t" ("(" ++ replicate 300 'I' ++ ")V"))
      , "DESC_WORDS=" ++ showR (C.checkMethodDescriptor "t" ("(" ++ replicate 128 'J' ++ ")V"))
      , "FIELD_OK=" ++ showR (C.checkFieldDescriptor "t" "[Ljava/lang/Object;")
      , "FIELD_BAD=" ++ showR (C.checkFieldDescriptor "t" "V") ++ "/" ++ showR (C.checkFieldDescriptor "t" "II")
      , "CLASS_OK=" ++ showR (C.checkClassBinaryName "t" "bridge/rt/Foo$C1")
      , "CLASS_BAD=" ++ showR (C.checkClassBinaryName "t" "bridge/") ++ "/" ++ showR (C.checkClassBinaryName "t" "bridge//Foo") ++ "/" ++ showR (C.checkClassBinaryName "t" "bridge/Foo.class")
      , "NAME_INIT=" ++ showR (C.checkUnqualifiedName "t" True "<init>") ++ "/" ++ showR (C.checkUnqualifiedName "t" False "<init>")
      , "INV=" ++ showR (P.checkPrimopInventories "t")
      , "POOL_MAGIC=" ++ showR (classFilePoolCount (BS.pack [0, 1, 2, 3, 0, 0, 0, 69, 0, 1])) ]
    "emit" -> case rest of
        (outFile : _) -> case assembleClassWith "w293/TriVal" "java/lang/Object" [FieldSpec "answer" "I" 1]
          [ AsmMethod "<init>" "()V" 1 1 [VRef] [OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V", OReturn] []
          , AsmMethod "answer" "()I" 9 0 [] [OConstInt 42, OIReturn] [] ] of
          Left e -> putStrLn ("REFUSED " ++ e)
          Right b -> BS.writeFile outFile b >> putStrLn ("EMITTED " ++ show (BS.length b))
        [] -> putStrLn "REFUSED no-out-path"
    _ -> do
      let (cls, sup, flds, ms) = case mode of
            "dupfield" -> ("w293/TriVal", "java/lang/Object", [FieldSpec "x" "I" 1, FieldSpec "x" "I" 1], [])
            "baddesc" -> ("w293/TriVal", "java/lang/Object", [], [AsmMethod "m" "(Lfoo)V" 9 0 [] [OConstInt 0, OIReturn] []])
            "badclass" -> ("bridge/", "java/lang/Object", [], [])
            _ -> ("w293/TriVal", "w293/TriVal", [], [])
      case assembleClassWith cls sup flds ms of
        Left e -> putStrLn ("REFUSED " ++ e)
        Right _ -> putStrLn "EMITTED"
"""
LOAD = r"""import java.nio.file.*; import java.lang.reflect.*;
public class Load {
  static class L extends ClassLoader { L() { super(Load.class.getClassLoader()); }
    Class<?> def(byte[] b) { return defineClass(null, b, 0, b.length); } }
  public static void main(String[] a) throws Exception {
    Class<?> c = new L().def(Files.readAllBytes(Path.of(a[0])));
    System.out.println("LOAD-OK " + c.getName() + " " + c.getMethod("answer").invoke(null)); }
}
"""
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
def run(cmd, cwd, timeout=600):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else (shutil.which("ghc") or "")
def find_javamod(name: str) -> str:
    hits = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    p = hits[-1] if hits else shutil.which(name)
    assert p and Path(p).is_file(), f"{name} not found"
    return p
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class W293EmitTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293g02-"); cls.addClassCleanup(cls.tmp.cleanup)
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
        self.assertEqual(self.checks["SHARD_NEG"], "bridge/M")
        self.assertEqual(self.checks["STRICT_NEG"], "False")
        self.assertEqual(self.checks["PAP_NEG"], "UnderApplied/SaturatedDirect")
        self.assertEqual(self.checks["POOL_MAGIC"], "REFUSED")
        for mode in ("dupfield", "baddesc", "badclass", "selfsuper"):
            with self.subTest(mode=mode): self.assertTrue(self.harness(mode).startswith("REFUSED"), mode)
    def test_positive_valid_class_loads(self) -> None:
        self.assertEqual(self.checks["DESC_OK"], "Right 2")
        for k in ("FIELD_OK", "CLASS_OK", "INV"): self.assertEqual(self.checks[k], "OK", k)
        self.assertEqual(self.checks["STRICT_OK"], "True")
        self.assertEqual(self.checks["SHARD2"], "bridge/M$C2")
        clsfile = self.work / "TriVal.class"; self.assertTrue(self.harness("emit", str(clsfile)).startswith("EMITTED"))
        out = run([self.java, "-Xverify:all", "-cp", str(self.loaddir), "Load", str(clsfile)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "LOAD-OK w293.TriVal 42"), out.stderr[-1000:])
    def test_negative_corrupt_and_hygiene(self) -> None:
        for key in ("DESC_BAD1", "DESC_BAD2", "DESC_BAD3", "DESC_300", "DESC_WORDS"):
            self.assertEqual(self.checks[key], "REFUSED", key)
        self.assertEqual(self.checks["FIELD_BAD"], "REFUSED/REFUSED")
        self.assertEqual(self.checks["CLASS_BAD"], "REFUSED/REFUSED/REFUSED")
        self.assertEqual(self.checks["NAME_INIT"], "OK/REFUSED")
        clsfile = self.work / "TriVal.class"; self.harness("emit", str(clsfile))
        bad = self.work / "bad.class"; raw = bytearray(clsfile.read_bytes()); raw[0] = 0; bad.write_bytes(bytes(raw))
        out = run([self.java, "-cp", str(self.loaddir), "Load", str(bad)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            self.assertNotIn('rawSystem "ghc"', owned.read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
