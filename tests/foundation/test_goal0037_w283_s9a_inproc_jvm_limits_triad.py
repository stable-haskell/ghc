#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w283-s9a: strict/CAF/closure MSTG -> verifiable classfiles.

Regression: JvmProductionLower internUtf8/freezePool and the ClassFileWriter
u2 counts (methods, BootstrapMethods, StackMapTable frames) silently
truncated past 65535 via masking putU2, emitting classfiles HotSpot rejects.
Positive: 6*7 kernel jar runs under java -Xverify:all printing 42; writer
class verifies via defineClass+forName and is byte-deterministic.
Negative: 70000-char module (utf8), 65536 writer methods (u2 count), raw
CP/u2/utf8 limit helpers all fail closed naming the 65535 bound, no output.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w283-s9a", ROOT / ".build/w283-s9a/harness", ROOT / ".build/w283-s9a/obj"
OWNED = [ROOT / "native-hs/mstg/JvmClosureLower.hs", ROOT / "native-hs/mstg/JvmProductionLower.hs", ROOT / "native-hs/codegen/ClassFileWriter.hs"]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import ClassFileWriter (writeCodeClass)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))
import qualified JvmClosureLower as C
import JvmProductionLower (lowerProductionModule, productionJar)
import qualified LinkMetadata as LM
import MstgAst (MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> MstgIdent; ident n = MstgIdent Nothing Nothing "v" n Nothing Nothing
binder :: String -> MstgBinder; binder n = MstgBinder (ident n) [] Nothing
mkMod :: String -> MstgModule; mkMod name = MstgModule "w283" name "jvm" "3.0" [] [] [] [] [] [MBindGroup False
  [MstgBind (binder "main") (MThunk (MOp (MPrimOp "*#") [MLitArg (NumberLit "int" "6"), MLitArg (NumberLit "int" "7")] [] Nothing))]]
mkMethod :: String -> FinishedMethod; mkMethod nm = FinishedMethod { fmBinding = LM.Identity "binding" "main" "Probe" nm "v" Nothing Nothing
  , fmOwner = "hs/main/Probe", fmName = nm, fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
  , fmDocHash = replicate 64 '0', fmSrcHash = replicate 64 '0', fmMaxLocals = 2
  , fmInfos = [MethodInfo 0 Function nm 0 0 0 0 0 False], fmCode = [FLdcInt 7, FIReturn] }
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
main :: IO (); main = getArgs >>= \\args -> case args of
  ["kernel", out] -> case lowerProductionModule (mkMod "Kernel") "main" >>= productionJar of
    Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "KERNEL-OK"
  ["huge"] -> putStrLn (showRes (lowerProductionModule (mkMod (replicate 70000 'a')) "main"))
  ["writer", out] -> case writeCodeClass "hs/main/Probe" [mkMethod "b0"] of
    Left e -> failWith e
    Right b -> BS.writeFile out b >> putStrLn ("WRITER-OK det=" ++ show (b == either (const BS.empty) id (writeCodeClass "hs/main/Probe" [mkMethod "b0"])))
  ["many"] -> putStrLn (showRes (writeCodeClass "hs/main/Probe" [mkMethod "b0" | _ <- [1 :: Int .. 65536]]))
  ["limits"] -> mapM_ putStrLn [showRes (C.checkCpLimit "t" 65536), showRes (C.checkU2Limit "t" 65536), showRes (C.checkUtf8Limit "t" (replicate 65536 'x')), showRes (C.checkCpLimit "t" 65535)]
  _ -> failWith "usage"
"""
PROBE = """import java.nio.file.Files; import java.nio.file.Path;
public class Probe {
  static final class L extends ClassLoader {
    L(ClassLoader p) { super(p); }
    Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } }
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[0]));
    Class<?> c = new L(Probe.class.getClassLoader()).def(a[1], b);
    Class.forName(c.getName(), true, c.getClassLoader());
    System.out.println("PROBE-OK " + c.getName()); } }
"""
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/plan", "native-hs/driver", "native-hs/jstg"]
PKGS = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    for d in DIRS: assert (ROOT / d).is_dir(), f"missing compile closure dir {d}"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-O0", "-Wall", "-Werror", *PKGS, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def rts_cp(jdk: Path, work: Path) -> str:
    jar = ROOT / ".build/jvm/ghc-jvm-rts.jar"
    if jar.is_file(): return str(jar)
    srcs = sorted(glob.glob(str(ROOT / "jvm/rts/src/ghcjvm/rts/*.java")))
    if not srcs: raise unittest.SkipTest("no RTS jar or jvm/rts sources for JVM execution leg")
    src = work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
    return str(cached_javac(srcs + [src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(jdk / "javac")))
class LimitsTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283-s9a-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def test_positive_kernel_jvm_and_writer(self) -> None:
        jar, jar2 = self.work / "k.jar", self.work / "k2.jar"
        for out in (jar, jar2):
            p = self.harness("kernel", str(out)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("KERNEL-OK", p.stdout)
        self.assertEqual(jar.read_bytes(), jar2.read_bytes(), "kernel jar not deterministic")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        rts = rts_cp(self.jdk, self.work)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{rts}:{jar}", "mstg.prod.Kernel"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "42"), out.stderr[-1000:])
        cls = self.work / "Probe.class"
        p = self.harness("writer", str(cls)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("WRITER-OK det=True", p.stdout)
        data = cls.read_bytes(); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe"); self.assertEqual(int.from_bytes(data[6:8], "big"), 69)
        if ":Probe.java" not in rts and not str(rts).endswith(".jar"):
            cp = rts
        else:
            probe_src = self.work / "Probe.java"; probe_src.write_text(PROBE, encoding="utf-8")
            cp = str(cached_javac([probe_src], classpath=[rts], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))) + ":" + rts
        probe = run([str(self.jdk / "java"), "-Xverify:all", "-cp", cp, "Probe", str(cls), "hs.main.Probe"], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stderr[-1000:]); self.assertIn("PROBE-OK hs.main.Probe", probe.stdout)
    def test_negative_limits_fail_closed(self) -> None:
        for mode in ("huge", "many"):
            p = self.harness(mode); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT "), (mode, p.stdout)); self.assertIn("65535", p.stdout, mode)
        p = self.harness("limits"); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        lines = p.stdout.strip().splitlines(); self.assertEqual(len(lines), 4, p.stdout)
        for ln in lines[:3]: self.assertTrue(ln.startswith("LEFT ") and "65535" in ln, ln)
        self.assertEqual(lines[3], "RIGHT")
if __name__ == "__main__":
    unittest.main()
