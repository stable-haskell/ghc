#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w299-g37abi: slice-1 production lowering is Loader-clean.

Regression (exact pre-fix reproducers P1..P4): ``lowerProductionModule``
embedded a host ``main`` (System/Dispatcher/PrintStream) in the guest
``Code`` class, so HotSpot ran it but the real ``Loader.check`` refused
it (``references java/lang/System, outside ... allowlist``). Positive
(+): P1..P4, Int64 boundaries and the unsigned-word lane results ride
``Fiber.w[0]`` back through a separate ``$Host`` launcher and print
exact 64-bit values under ``-Xverify:all``; the guest class passes
``Loader.check``. Negative (-): unknown/wrong-arity primops refuse at
lowering, and the host launcher itself is refused as a guest class
(superclass is not ``ghcjvm/rts/Code``), pinning the separation.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w299-g37abi", ROOT / ".build/w299-g37abi/harness", ROOT / ".build/w299-g37abi/obj"
OWNED = [ROOT / "native-hs/mstg/JvmProductionLower.hs"]
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import JvmProductionLower (ProductionProgram (..), lowerProductionModule, productionCodeClass, productionJar)
import MstgAst (MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> MstgIdent; ident n = MstgIdent Nothing Nothing "v" n Nothing Nothing
num :: String -> MstgArg; num v = MLitArg (NumberLit "int" v)
bin :: String -> String -> String -> MstgExpr; bin n a b = MOp (MPrimOp n) [num a, num b] [] Nothing
mkMod :: String -> MstgExpr -> MstgModule; mkMod nm e = MstgModule "w299" nm "jvm" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (MstgBinder (ident "entry") [] Nothing) (MThunk e)]]
kern :: String -> MstgModule; kern "p1" = mkMod "P1" (MLit (NumberLit "int" "2147483647"))
kern "p2" = mkMod "P2" (bin "+#" "2147483647" "1")
kern "p3" = mkMod "P3" (MLit (NumberLit "int" "4294967295"))
kern "p4" = mkMod "P4" (bin "*#" "65536" "65536")
kern "bmin" = mkMod "Bmin" (MLit (NumberLit "int" "-9223372036854775808"))
kern "bwrap" = mkMod "Bwrap" (bin "+#" "9223372036854775807" "1")
kern "bneg" = mkMod "Bneg" (bin "*#" "-1" "-1")
kern "quot" = mkMod "Quot" (bin "quotWord#" "18446744073709551615" "7")
kern "badprim" = mkMod "Bad" (bin "noSuchPrimop#" "1" "7")
kern "badarity" = mkMod "Bad" (MOp (MPrimOp "+#") [num "1"] [] Nothing)
kern other = mkMod "Other" (MLit (NumberLit "int" other))
main :: IO (); main = getArgs >>= \args -> case args of
  ["kernel", tag, out] -> case lowerProductionModule (kern tag) "entry" of
    Left e -> failWith e
    Right prog -> case productionJar prog of
      Left e -> failWith e
      Right jar -> do BS.writeFile out jar
                      mapM_ putStrLn [productionCodeClass (kern tag), prodMainClass prog]
  ["refuse", tag] -> case lowerProductionModule (kern tag) "entry" of
    Left e -> putStrLn ("LEFT " ++ e)
    Right _ -> putStrLn "RIGHT"
  _ -> failWith "usage"
"""
PROBE = r"""
import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      var e = zf.getEntry(a[1] + ".class");
      if (e == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(e).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    }
  }
}
"""
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/jstg", "native-hs/driver"]
def run(cmd, timeout=240):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc")) or [""])[0]
def find_jdk():
    jh = os.environ.get("JAVA_HOME")
    if jh and (Path(jh) / "bin/java").is_file(): return Path(jh) / "bin"
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def rts_jar():
    env = os.environ.get("GHC_JVM_RTS_JAR")
    if env and Path(env).is_file(): return env
    jar = ROOT / ".build/jvm/ghc-jvm-rts.jar"
    if jar.is_file(): return str(jar)
    raise unittest.SkipTest("no ghc-jvm-rts.jar (set GHC_JVM_RTS_JAR)")
def build_harness():
    ghc = pinned_ghc(); assert ghc and Path(ghc).is_file(), "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers".split() for x in ("-package", p)]
    proc = run([ghc, "--make", "-O0", "-Wall", "-Werror", *pkgs, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)])
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class ProductionLoaderTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w299-g37abi-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(); cls.jdk = find_jdk(); cls.rts = rts_jar()
        assert (cls.jdk / "java").is_file() and (cls.jdk / "javac").is_file(), "temurin JDK not found"
        (cls.work / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        p = run([str(cls.jdk / "javac"), "-cp", cls.rts, "-d", str(cls.work / "probe"), str(cls.work / "LoaderProbe.java")])
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.probe_cp = f"{cls.rts}:{cls.work / 'probe'}"
    def kernel(self, tag):
        jar = self.work / f"{tag}.jar"
        p = run([str(self.bin), "kernel", tag, str(jar)])
        self.assertEqual(p.returncode, 0, p.stderr[-1500:])
        code, host = p.stdout.strip().splitlines()[:2]
        return jar, code, host
    def check_case(self, tag, want):
        jar, code, host = self.kernel(tag)
        p = run([str(self.jdk / "java"), "-Xverify:all", "-cp", self.probe_cp, "LoaderProbe", str(jar), code])
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("LOADER-OK " + code, p.stdout)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{jar}", host.replace("/", ".")])
        self.assertEqual(out.returncode, 0, out.stderr[-1500:])
        self.assertEqual(out.stdout.strip(), want)
        return jar, code, host
    def test_regression_p1_to_p4_loader_clean(self):
        self.assertEqual(self.check_case("p1", "2147483647")[1], "mstg/prod/P1")
        self.assertEqual(self.check_case("p2", "2147483648")[2], "mstg/prod/P2$Host")
        self.assertEqual(self.check_case("p3", "4294967295")[0].name, "p3.jar")
        self.assertEqual(self.check_case("p4", "4294967296")[1], "mstg/prod/P4")
    def test_positive_int64_boundaries_and_word_lane(self):
        self.check_case("bmin", "-9223372036854775808")
        self.check_case("bwrap", "-9223372036854775808")
        self.check_case("bneg", "1")
        self.check_case("quot", "2635249153387078802")
    def test_negative_refusals_and_host_is_not_guest(self):
        for tag, needle in (("badprim", "unsupported primop"), ("badarity", "arguments")):
            p = run([str(self.bin), "refuse", tag])
            self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT ") and needle in p.stdout, p.stdout)
        jar, _code, host = self.kernel("p4")
        p = run([str(self.jdk / "java"), "-Xverify:all", "-cp", self.probe_cp, "LoaderProbe", str(jar), host])
        self.assertEqual(p.returncode, 3, p.stdout + p.stderr)
        self.assertIn("superclass must be ghcjvm/rts/Code", p.stdout)
if __name__ == "__main__":
    unittest.main()
