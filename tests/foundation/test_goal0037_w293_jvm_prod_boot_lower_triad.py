#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w293-g01: JVM prod/boot lowering + emit-verify hardening (triad).

Regression (pre-fix RIGHT): verifyEmittedClasses admitted duplicate
class names and a declared this_class mismatching its entry name;
productionJar packed hand-built programs with no gate (bridge/rt
bytes, duplicates, missing main all jarred); compileBootArchiveToJar
[] produced an RTS-only jar; lowerProductionProgram accepted
duplicate modules. Positive (+): allowed refs pass, (+# 40 2) kernel
prints 42 under HotSpot -Xverify:all against the cached_javac RTS,
boot jar is deterministic, epoch-shaped, and BootVerifier-clean.
Negative (-): refused carriers/Evil refs, empty programs, and malformed/mismatched jar epochs all fail closed.
Guest/host split: the kernel's runnable main is the separate
``$Host`` launcher (Dispatcher + print); the guest ``Code`` class
passes the real ``Loader.check``, runs directly and via
``Dispatcher``, and the host class is refused as a guest.
"""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w293-g01", ROOT / ".build/w293-g01/harness", ROOT / ".build/w293-g01/obj"
OWNED = [ROOT / p for p in ("native-hs/mstg/JvmProductionLower.hs", "native-hs/mstg/JvmBootArchiveLower.hs", "native-hs/mstg/JvmEmitVerify.hs")]
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import Data.Word (Word8)
import Jstg.Ast
import JvmBootArchiveLower (BootCompileStats (..), compileBootArchiveToJar, compileBootDocsToJar, verifyJarEpoch)
import JvmEmitVerify (verifyEmittedClasses)
import JvmProductionLower (ProductionProgram (..), lowerProductionModule, lowerProductionProgram, productionJar)
import MstgAst (MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
utf8 :: String -> BS.ByteString
utf8 s = BS.pack ([1, fromIntegral (length s `div` 256), fromIntegral (length s `mod` 256)] ++ map (fromIntegral . fromEnum) s :: [Word8])
mkClass :: String -> [String] -> BS.ByteString
mkClass owner refs = BS.pack ([0xCA,0xFE,0xBA,0xBE,0,0,0,69,0,count] :: [Word8]) <> BS.concat entries <> BS.pack ([0,2,0,2,0,0,0,0,0,0,0,0,0,0,0] :: [Word8])
  where names = owner : refs; count = fromIntegral (1 + 2 * length names)
        entries = concatMap entryOf (zip [1 :: Int ..] names)
        entryOf (i, n) = [utf8 n, BS.pack [7,0,fromIntegral (2 * i - 1)]]
ident :: String -> String -> MstgIdent; ident v n = MstgIdent Nothing Nothing v n Nothing Nothing
binder :: String -> MstgBinder; binder n = MstgBinder (ident "v" n) [] Nothing
num :: String -> MstgArg; num v = MLitArg (NumberLit "int" v)
mkMod :: MstgModule
mkMod = MstgModule "w293" "W293q" "jvm" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (binder "main") (MThunk (MOp (MPrimOp "+#") [num "40", num "2"] [] Nothing))]]
badProg :: String -> ProductionProgram
badProg "bridge" = ProductionProgram "mstg/prod/W293q" [("mstg/prod/W293q", BS.pack (map (fromIntegral . fromEnum) "xx bridge/rt/Fake"))]
badProg "dup" = ProductionProgram "mstg/prod/W293q" [("mstg/prod/W293q", mkClass "mstg/prod/W293q" []), ("mstg/prod/W293q", mkClass "mstg/prod/W293q" [])]
badProg "nomain" = ProductionProgram "mstg/prod/Nope" [("mstg/prod/W293q", mkClass "mstg/prod/W293q" [])]
badProg _ = ProductionProgram "mstg/prod/W293q" []
aident :: String -> String -> AstIdent; aident m n = AstIdent BindingEntity (Just "main") (Just m) "" n Nothing Nothing
libDoc :: AstDoc
libDoc = AstDoc "2.3-draft" "main" "Lib" [] [AstBindGroup False [AstBind b r]] [] [] []
  where b = AstBinder (aident "Lib" "val") [AstRep "int"] Nothing
        r = AstClosure "updatable" "current" [] [] (AstLit (NumberLiteral "int" "40")) (Just [AstRep "int"]) Nothing
mainDoc :: AstDoc
mainDoc = AstDoc "2.3-draft" "main" "Main" [] [AstBindGroup False [AstBind b r]] [] [] []
  where b = AstBinder (aident "Main" "main") [AstRep "int"] Nothing
        body = AstOp (PrimOp "+#") [AstVar (aident "Lib" "val"), AstLitArg (NumberLiteral "int" "2")] [AstRep "int"] Nothing
        r = AstClosure "updatable" "current" [] [] body (Just [AstRep "int"]) Nothing
main :: IO ()
main = getArgs >>= \args -> case args of
    ["syn", owner, ref] -> putStrLn (showRes (verifyEmittedClasses owner [(owner, mkClass owner [ref])]))
    ["dup"] -> putStrLn (showRes (verifyEmittedClasses "hs/main/M" [("hs/main/M", mkClass "hs/main/M" []), ("hs/main/M", mkClass "hs/main/M" [])]))
    ["mismatch"] -> putStrLn (showRes (verifyEmittedClasses "bridge/prog/M" [("bridge/prog/M", mkClass "bridge/prog/N" [])]))
    ["kernel", out] -> case lowerProductionModule mkMod "main" >>= productionJar of
      Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "KERNEL-OK"
    ["badjar", mode] -> putStrLn (showRes (productionJar (badProg mode)))
    ["bootempty"] -> putStrLn (showRes (compileBootArchiveToJar []))
    ["bootok", out] -> case compileBootDocsToJar [libDoc, mainDoc] of
      Left e -> failWith e; Right (jar, stats) -> BS.writeFile out jar >> putStrLn (bcsEpoch stats)
    ["duplink"] -> putStrLn (showRes (lowerProductionProgram [mkMod, mkMod] "W293q.main"))
    ["epochbad"] -> mapM_ putStrLn [showRes (verifyJarEpoch "not-hex" BS.empty), showRes (verifyJarEpoch (replicate 64 '0') BS.empty)]
    _ -> failWith "usage"
"""
PROBES = r"""
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      var e = zf.getEntry(a[1] + ".class");
      if (e == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(e).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    }
  }
}
class GuestProbe {
  public static void main(String[] a) throws Exception {
    Code code = (Code) Class.forName(a[0]).getDeclaredConstructor().newInstance();
    Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 64, false); f1.next = code.info(0);
    int direct = code.run(0, f1);
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 64, false); f2.next = code.info(0);
    int disp = Dispatcher.run(f2);
    System.out.println("DIRECT " + direct + " " + f1.w[0]);
    System.out.println("DISPATCH " + disp + " " + f2.w[0]);
  }
}
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc driver frontend-tools".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    for d in DIRS: assert (ROOT / "native-hs" / d).is_dir(), f"missing dir {d}"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    flags = ["-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-j2", *flags, "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def rts_cp(jdk: Path) -> str:
    env = os.environ.get("GHC_JVM_RTS_JAR")
    if env and Path(env).is_file(): return env
    jar = ROOT / ".build/jvm/ghc-jvm-rts.jar"
    if jar.is_file(): return str(jar)
    srcs = sorted(glob.glob(str(ROOT / "jvm/rts/src/ghcjvm/rts/*.java")))
    assert srcs, "no RTS jar or jvm/rts sources for JVM execution leg"
    return str(cached_javac(srcs, extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(jdk / "javac")))
class ProdBootLowerTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293-g01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.rts = rts_cp(cls.jdk)
        (cls.work / "Probes.java").write_text(PROBES, encoding="utf-8")
        p = run([str(cls.jdk / "javac"), "-cp", cls.rts, "-d", str(cls.work / "probe"), str(cls.work / "Probes.java")], cls.work, timeout=120)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    def h(self, *args: str) -> str:
        p = run([str(self.bin), *args], self.work, timeout=300); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); return p.stdout.strip()
    def left(self, out: str, needle: str) -> None:
        self.assertTrue(out.startswith("LEFT ") and needle in out, out)
    def test_regression_fail_open_defects_refused(self) -> None:
        self.left(self.h("dup"), "duplicate"); self.left(self.h("mismatch"), "this_class")
        self.left(self.h("bootempty"), "empty"); self.left(self.h("duplink"), "duplicate")
        for mode, needle in (("bridge", "bridge/rt"), ("dup", "duplicate"), ("nomain", "main class")):
            self.left(self.h("badjar", mode), needle)
    def test_positive_kernel_and_boot_jar(self) -> None:
        self.assertEqual(self.h("syn", "hs/main/M", "java/lang/String"), "RIGHT")
        jar = self.work / "kernel.jar"; self.assertEqual(self.h("kernel", str(jar)), "KERNEL-OK")
        guest, host = "mstg/prod/W293q", "mstg/prod/W293q$Host"
        chk = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}", "LoaderProbe", str(jar), guest], self.work, timeout=120)
        self.assertEqual(chk.returncode, 0, chk.stdout + chk.stderr); self.assertIn("LOADER-OK " + guest, chk.stdout)
        rej = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}", "LoaderProbe", str(jar), host], self.work, timeout=120)
        self.assertEqual(rej.returncode, 3, rej.stdout + rej.stderr)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{jar}", "mstg.prod.W293q$Host"], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "42")
        probe = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}:{jar}", "GuestProbe", "mstg.prod.W293q"], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout + probe.stderr)
        self.assertEqual(probe.stdout.strip(), "DIRECT 8 42\nDISPATCH 8 42")
        boot = self.work / "boot.jar"; epoch = self.h("bootok", str(boot))
        self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", epoch), epoch)
        boot2 = self.work / "boot2.jar"; self.assertEqual(self.h("bootok", str(boot2)), epoch)
        self.assertEqual(boot.read_bytes(), boot2.read_bytes(), "boot jar not deterministic")
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", str(boot), "bridge.rt.BootVerifier", str(boot)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:] + out.stdout[-500:]); self.assertIn("BOOT-VERIFY ok=", out.stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_fail_closed(self) -> None:
        for ref in ("java/lang/Throwable", "ghcjvm/rts/Evil"):
            self.left(self.h("syn", "hs/main/M", ref), ref)
        self.left(self.h("badjar", "empty"), "empty")
        lines = self.h("epochbad").splitlines(); self.left(lines[0], "malformed"); self.left(lines[1], "mismatch")
if __name__ == "__main__":
    unittest.main()
