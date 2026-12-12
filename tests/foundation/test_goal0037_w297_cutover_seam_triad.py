#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w297-g05): pure JVM backend seam triad. Regression: helper module with no nullary-Int entry was refused by per-module entry resolution, and a qualified Lib.add7 call resolved to Main's zero external stub. Positive: Main entry computes add7 35 cross-module in-process (no jvm/compiler subprocess, no Python) -> deterministic jar, java -Xverify:all prints 42, manifest bridge.MainMain.
Negative: cross-target, entry-less sole module, duplicate module, truncated jar all fail closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w297-g05", ROOT / ".build/w297-g05/harness", ROOT / ".build/w297-g05/obj"
OWNED = [ROOT / "native-hs/codegen/PureCompilerMain.hs", ROOT / "native-hs/codegen/PureSourceToJar.hs",
         ROOT / "native-hs/mstg/UnifiedMultiTargetLink.hs"]
HARNESS = r'''module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import MstgAst
import MstgCodec (freezeText)
import MstgDriverPipeline (InputFormat (..))
import PureSourceToJar (PureJvmBackendLink (..), compilePureJvmBackend, defaultMstgDriverRequest)
g :: String -> MstgIdent
g n = MstgIdent (Just "test") (Just "PureJvm") "v" n Nothing Nothing
l :: String -> Integer -> MstgIdent
l n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
intR :: MstgRep
intR = MstgRep "int"
modu :: String -> String -> [MstgItem] -> MstgModule
modu name target items = MstgModule "test" name target "2.2-draft" [] [] [] [] [] items
fun :: String -> [MstgBinder] -> MstgExpr -> MstgBind
fun n b body = MstgBind (MstgBinder (g n) [intR] (Just False))
  (MClosure "reentrant" "current" [] b body (Just [intR]) Nothing)
extId :: MstgIdent
extId = MstgIdent (Just "test") (Just "Lib") "v" "add7" Nothing Nothing
mainBox, libBox, libClr :: MstgModule
mainBox = (modu "Main" "jvm25" [MBindGroup False [fun "kMain" [] (MApp extId [MLitArg (NumberLit "int" "35")])]])
  {mstgExternals = [MstgExternal extId 1 "function" "other" (Just [intR]) Nothing]}
libBox = modu "Lib" "jvm25" [MBindGroup False [MstgBind (MstgBinder (g "add7") [intR] (Just False))
  (MClosure "reentrant" "current" [] [MstgBinder (l "x" 0) [intR] Nothing]
    (MOp (MPrimOp "+#") [MVarArg (l "x" 0), MLitArg (NumberLit "int" "7")] [intR] Nothing)
    (Just [intR]) Nothing)]]
libClr = libBox {mstgTarget = "clr10"}
link1, link2 :: [(String, BS.ByteString, InputFormat)]
link1 = [("Lib.mstg", freezeText libBox, InMstg), ("Main.mstg", freezeText mainBox, InMstg)]
link2 = [("Main.mstg", freezeText mainBox, InMstg), ("Lib.mstg", freezeText libBox, InMstg)]
showR :: Either String a -> String
showR e = either ("REFUSED " ++) (const "OK") e
main :: IO ()
main = do
  (mode : rest) <- getArgs
  case mode of
    "link" -> case (compilePureJvmBackend defaultMstgDriverRequest link1,
                    compilePureJvmBackend defaultMstgDriverRequest link2) of
      (Right a, Right b) -> do
        BS.writeFile (rest !! 0) (pjblJar a); BS.writeFile (rest !! 1) (pjblJar b)
        putStrLn ("MAINCLASS=" ++ pjblMainClass a); putStrLn ("MODULES=" ++ show (pjblModules a))
        putStrLn ("SAMEJAR=" ++ show (pjblJar a == pjblJar b))
      (Left e, _) -> putStrLn ("REFUSED " ++ e)
      (_, Left e) -> putStrLn ("REFUSED " ++ e)
    "badtarget" -> putStrLn (showR (compilePureJvmBackend defaultMstgDriverRequest
      [("Lib.mstg", freezeText libClr, InMstg), ("Main.mstg", freezeText mainBox, InMstg)]))
    "noentry" -> putStrLn (showR (compilePureJvmBackend defaultMstgDriverRequest
      [("Lib.mstg", freezeText libBox, InMstg)]))
    "dup" -> putStrLn (showR (compilePureJvmBackend defaultMstgDriverRequest
      [("A.mstg", freezeText mainBox, InMstg), ("B.mstg", freezeText mainBox, InMstg)]))
    _ -> putStrLn "REFUSED unknown-mode"
'''
PROBE = r'''import java.net.*; import java.nio.file.*;
public class Probe { public static void main(String[] a) throws Exception {
  var cl = new URLClassLoader(new URL[]{Path.of(a[0]).toUri().toURL()}, Probe.class.getClassLoader()); cl.loadClass("bridge.MainMain").getMethod("main", String[].class).invoke(null, (Object) new String[0]); } }
'''
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time array".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc plan driver native-cli frontend-tools".split()
def run(cmd, cwd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    sdk = glob.glob("/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk")
    opt = [f"-optc--sysroot={sdk[0]}", f"-optl--sysroot={sdk[0]}"] if sdk else []
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-hide-all-packages", *opt, *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class CutoverSeamTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w297g05-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(); cls.java = find_java()
        assert cls.java, "java (Temurin 25) not found"
        src = cls.work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cls.probedir = cached_javac([src], javac_bin=str(Path(cls.java).with_name("javac")))
    def harness(self, *args: str) -> str:
        out = run([str(self.bin), *args], self.work, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_helper_without_entry_links(self) -> None:
        j1, j2 = self.work / "a.jar", self.work / "b.jar"
        out = self.harness("link", str(j1), str(j2))
        self.assertIn("MAINCLASS=bridge/MainMain", out); self.assertIn('MODULES=["Main","Lib"]', out)
        self.assertIn("SAMEJAR=True", out); self.assertEqual(j1.read_bytes(), j2.read_bytes())
        self.assertEqual(j1.read_bytes()[:2], b"PK")
        with zipfile.ZipFile(j1) as zf:
            self.assertIn("META-INF/MANIFEST.MF", zf.namelist())
            self.assertIn("Main-Class: bridge.MainMain", zf.read("META-INF/MANIFEST.MF").decode())
            self.assertTrue(any(n.endswith("LibMain.class") for n in zf.namelist()), zf.namelist())
    def test_positive_jar_executes_verify_all(self) -> None:
        j1 = self.work / "a.jar"
        if not j1.exists(): self.harness("link", str(j1), str(self.work / "b.jar"))
        out = run([self.java, "-Xverify:all", "-jar", str(j1)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "42"), out.stderr[-1000:])
        probe = run([self.java, "-cp", str(self.probedir), "Probe", str(j1)], self.work, timeout=120)
        self.assertEqual((probe.returncode, probe.stdout.strip()), (0, "42"), probe.stderr[-1000:])
    def test_negative_fail_closed(self) -> None:
        for mode, needle in (("badtarget", "cross-target"), ("noentry", "no nullary Int entry"), ("dup", "duplicate module")):
            with self.subTest(mode=mode):
                out = self.harness(mode)
                self.assertTrue(out.startswith("REFUSED "), out); self.assertIn(needle, out)
        j1 = self.work / "a.jar"; bad = self.work / "trunc.jar"
        if not j1.exists(): self.harness("link", str(j1), str(self.work / "b.jar"))
        bad.write_bytes(j1.read_bytes()[: len(j1.read_bytes()) // 2])
        out = run([self.java, "-Xverify:all", "-jar", str(bad)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        pcm = OWNED[0].read_text(encoding="utf-8")
        self.assertIn('optJvmTarget opts /= "25"', pcm); self.assertIn("not (null (optOptJvm opts))", pcm)
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8")
            self.assertNotIn("jvm/compiler/", text); self.assertNotIn('rawSystem "ghc"', text)
if __name__ == "__main__": unittest.main()
