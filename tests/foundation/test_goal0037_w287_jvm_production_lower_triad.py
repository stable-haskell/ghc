#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w287-g03: production slice-1 closure/primop lowering (triad).

Regression (pre-fix): slice-1 ``lowerProductionModule`` lowered
``quotWord#``/``remWord#`` to signed ``ldiv``/``lrem`` (so
``quotWord#(2^64-1,7)`` printed 0, not 2635249153387078802) and refused
``quotWord64#``/``remWord64#`` entirely; ``checkUtf8Limit`` counted
characters, so 65535 NULs (131070 modified-UTF-8 bytes) passed and were
silently truncated by ``putU2`` at freeze. Positive (+): quot/rem and
quot64 print unsigned results under ``-Xverify:all`` against the real
production RTS jar, signed ``quotInt#``(-1,7)=0 unchanged, 32767 NULs
(65534 bytes) accepted, jars deterministic. Negative (-): 65535 NULs
refused, unknown primop and wrong-arity ``quotWord#`` refused,
``unsignedDivRemCall`` never resolves signed ``quotInt#``. Guest/host
split: the runnable main class is the separate ``$Host`` launcher;
the guest ``Code`` class is checked with the real ``Loader.check``,
run directly and via ``Dispatcher``, and refused as a guest when the
host class is presented instead.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w287-g03", ROOT / ".build/w287-g03/harness", ROOT / ".build/w287-g03/obj"
OWNED = [ROOT / p for p in ("native-hs/mstg/JvmClosureLower.hs", "native-hs/mstg/JvmProductionLower.hs", "native-hs/mstg/JvmPrimopLower.hs")]
MAXW = "18446744073709551615"
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import qualified JvmClosureLower as C
import JvmProductionLower (lowerProductionModule, productionJar)
import qualified JvmPrimopLower as P
import MstgAst (MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> MstgIdent; ident n = MstgIdent Nothing Nothing "v" n Nothing Nothing
binder :: String -> MstgBinder; binder n = MstgBinder (ident n) [] Nothing
num :: String -> String -> MstgArg; num r v = MLitArg (NumberLit r v)
mkMod :: MstgExpr -> MstgModule
mkMod body = MstgModule "w287" "W287q" "jvm" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (binder "main") (MThunk body)]]
bin :: String -> [MstgArg] -> MstgExpr; bin n as = MOp (MPrimOp n) as [] Nothing
kmod :: String -> MstgModule
kmod "quot" = mkMod (bin "quotWord#" [num "word" "MAXW", num "word" "7"])
kmod "rem" = mkMod (bin "remWord#" [num "word" "MAXW", num "word" "7"])
kmod "quot64" = mkMod (bin "quotWord64#" [num "word64" "MAXW", num "word64" "7"])
kmod "signed" = mkMod (bin "quotInt#" [num "int" "-1", num "int" "7"])
kmod "plusw" = mkMod (bin "plusWord#" [num "word" "9223372036854775807", num "word" "1"])
kmod "badprim" = mkMod (bin "noSuchPrimop#" [num "int" "1", num "int" "7"])
kmod "badarity" = mkMod (bin "quotWord#" [num "word" "MAXW"])
kmod other = mkMod (bin other [])
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
main :: IO (); main = getArgs >>= \\args -> case args of
  ["kernel", mode, out] -> case lowerProductionModule (kmod mode) "main" >>= productionJar of
    Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "KERNEL-OK"
  ["refuse", mode] -> putStrLn (showRes (lowerProductionModule (kmod mode) "main"))
  ["limits"] -> mapM_ putStrLn [showRes (C.checkUtf8Limit "t" (replicate 32767 '\\0')), showRes (C.checkUtf8Limit "t" (replicate 65535 '\\0')), show (P.unsignedDivRemCall "quotWord64#"), show (P.unsignedDivRemCall "quotInt#"), show (P.isUnsignedDivRemOp "remWord64#"), show P.unsignedDivRemOps]
  _ -> failWith "usage"
""".replace("MAXW", MAXW)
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
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/driver", "native-hs/jstg"]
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
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    for d in DIRS: assert (ROOT / d).is_dir(), f"missing compile closure dir {d}"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    flags = ["-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat"]
    proc = run([ghc, "--make", *flags, *PKGS, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def rts_cp(jdk: Path) -> str:
    env = os.environ.get("GHC_JVM_RTS_JAR")
    if env and Path(env).is_file(): return env
    jar = ROOT / ".build/jvm/ghc-jvm-rts.jar"
    if jar.is_file(): return str(jar)
    srcs = sorted(glob.glob(str(ROOT / "jvm/rts/src/ghcjvm/rts/*.java")))
    if not srcs: raise unittest.SkipTest("no RTS jar or jvm/rts sources for JVM execution leg")
    return str(cached_javac(srcs, extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(jdk / "javac")))
class ProductionLowerTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287-g03-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.rts = rts_cp(cls.jdk)
        (cls.work / "Probes.java").write_text(PROBES, encoding="utf-8")
        p = run([str(cls.jdk / "javac"), "-cp", cls.rts, "-d", str(cls.work / "probe"), str(cls.work / "Probes.java")], cls.work, timeout=120)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def run_kernel(self, mode: str) -> str:
        jar = self.work / f"{mode}.jar"
        p = self.harness("kernel", mode, str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("KERNEL-OK", p.stdout)
        guest, host = "mstg/prod/W287q", "mstg/prod/W287q$Host"
        chk = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}", "LoaderProbe", str(jar), guest], self.work, timeout=120)
        self.assertEqual(chk.returncode, 0, chk.stdout + chk.stderr); self.assertIn("LOADER-OK " + guest, chk.stdout)
        rej = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}", "LoaderProbe", str(jar), host], self.work, timeout=120)
        self.assertEqual(rej.returncode, 3, rej.stdout + rej.stderr)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{jar}", "mstg.prod.W287q$Host"], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); want = out.stdout.strip()
        probe = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.rts}:{self.work / 'probe'}:{jar}", "GuestProbe", "mstg.prod.W287q"], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout + probe.stderr)
        self.assertEqual(probe.stdout.strip(), f"DIRECT 8 {want}\nDISPATCH 8 {want}")
        return want
    def test_regression_unsigned_word_div_rem_slice1(self) -> None:
        self.assertEqual(self.run_kernel("quot"), "2635249153387078802")
        self.assertEqual(self.run_kernel("rem"), "1")
        p = self.harness("limits"); lines = p.stdout.strip().splitlines()
        self.assertTrue(lines[1].startswith("LEFT ") and "65535" in lines[1], p.stdout)
    def test_positive_quot64_signed_and_utf8_boundary(self) -> None:
        self.assertEqual(self.run_kernel("quot"), "2635249153387078802")
        self.assertEqual(self.run_kernel("quot64"), "2635249153387078802")
        self.assertEqual(self.run_kernel("plusw"), "-9223372036854775808")
        self.assertEqual(self.run_kernel("signed"), "0")
        jar = self.work / "quot-again.jar"
        p = self.harness("kernel", "quot", str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        self.assertEqual(jar.read_bytes(), (self.work / "quot.jar").read_bytes(), "kernel jar not deterministic")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        lines = self.harness("limits").stdout.strip().splitlines()
        self.assertEqual(lines[0], "RIGHT"); self.assertIn("divideUnsigned", lines[2])
        self.assertEqual(lines[3], "Nothing"); self.assertEqual(lines[4], "True"); self.assertIn("quotWord64#", lines[5])
    def test_negative_fail_closed(self) -> None:
        for mode, needle in (("badprim", "unsupported primop"), ("badarity", "arguments")):
            p = self.harness("refuse", mode); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT ") and needle in p.stdout, p.stdout)
if __name__ == "__main__":
    unittest.main()
