#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w297-g03: boot207 JVM lowering triad (INV-QUAL-007).
Regression: oversized CString# literals (the ~15 KiB Unicode bitmap#
tables) refused lowering ("bitmapzh1: method code exceeds 65535
bytes") because the inline per-byte rodata builder blew one thunk
method; oversized tables now ride chunked Latin-1 string constants.
Positive (+): the real boot archive compiles through
compileBootArchive into one HotSpot -Xverify:all-verified jar.
Negative (-): empty archives and bad string-literal hex fail closed.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w297-g03", ROOT / ".build/w297-g03/harness", ROOT / ".build/w297-g03/obj"
OWNED = [ROOT / p for p in ("native-hs/mstg/MstgToJvmClass.hs", "native-hs/mstg/JvmClosureLower.hs", "native-hs/mstg/JvmPrimopLower.hs")]
MAIN_REPO = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import Data.List (isSuffixOf, sort, sortOn)
import JarWriter (writeJar)
import Jstg.Ast
import Jstg.Json (parseJson)
import JvmBootArchiveLower (compileBootDocsToExecutableJar)
import MstgToJvmClass (BootArchiveStats (..), bootVerifierClass, compileBootArchive)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
loadDoc :: FilePath -> IO (Either String AstDoc)
loadDoc path = do
  content <- readFile path
  length content `seq` case parseJson content of
    Left e -> return (Left (path ++ ": json: " ++ e))
    Right v -> case readAstDocWithEnvelope bootArchiveAstEnvelope v of
      Left e -> return (Left (path ++ ": ast: " ++ e))
      Right d -> return (Right d)
hexOf :: [Int] -> String
hexOf = concatMap (\b -> [hexDigit (b `div` 16), hexDigit (b `mod` 16)])
  where hexDigit n = "0123456789abcdef" !! n
strBinder :: String -> AstBinder
strBinder m = AstBinder (AstIdent BindingEntity (Just "main") (Just m) "" "bitmapzh1" Nothing Nothing) [AstRep "addr"] (Just True)
bigDoc :: String -> AstDoc
bigDoc hex = AstDoc "2.3-draft" "main" "Bigstr" [] [AstString (strBinder "Bigstr") hex] [] [] []
bigHex :: String; bigHex = hexOf (take 20000 (cycle [0 .. 255]))
main :: IO ()
main = getArgs >>= \args -> case args of
    ["boot", dir, out] -> do
      entries <- listDirectory dir
      let paths = sort [dir ++ "/" ++ e | e <- entries, ".jstg.json" `isSuffixOf` e]
      loaded <- mapM loadDoc paths
      case sequence loaded of
        Left e -> failWith e
        Right docs -> case compileBootArchive docs of
          Left e -> failWith e
          Right (classes, st) -> case bootVerifierClass of
            Left e -> failWith e
            Right (vn, vb) -> case writeJar (Just (map (\c -> if c == '/' then '.' else c) vn)) [(n ++ ".class", b) | (n, b) <- sortOn fst ((vn, vb) : classes)] of
              Left e -> failWith e
              Right jar -> BS.writeFile out jar >> putStrLn (show (basModules st) ++ "/" ++ show (length paths) ++ " PASS classes=" ++ show (basClasses st))
    ["bigstr", out] -> case compileBootDocsToExecutableJar [bigDoc bigHex] of
      Left e -> failWith e
      Right (jar, _) -> BS.writeFile out jar >> putStrLn "BIGSTR-OK"
    ["badhex"] -> putStrLn (showRes (compileBootDocsToExecutableJar [bigDoc "abc"]))
    ["empty"] -> putStrLn (showRes (compileBootDocsToExecutableJar []))
    _ -> failWith "usage"
"""
PROBE = r"""
import java.io.File; import java.net.URL; import java.net.URLClassLoader; import java.util.*; import java.util.jar.*;
public class Probe { public static void main(String[] a) throws Exception {
  File jar = new File(a[0]); List<String> names = new ArrayList<>();
  try (JarFile jf = new JarFile(jar)) { Enumeration<JarEntry> es = jf.entries();
    while (es.hasMoreElements()) { String n = es.nextElement().getName();
      if (n.endsWith(".class")) names.add(n.substring(0, n.length() - 6)); } }
  Collections.sort(names); int ok = 0;
  try (URLClassLoader cl = new URLClassLoader(new URL[]{jar.toURI().toURL()}, ClassLoader.getSystemClassLoader().getParent())) {
    for (String name : names) { try { Class<?> c = Class.forName(name.replace('/', '.'), false, cl); c.getDeclaredMethods(); c.getDeclaredFields(); ok++; }
      catch (Throwable t) { System.out.println("FAIL " + name + ": " + t); } } }
  System.out.println("PROBE ok=" + ok + "/" + names.size()); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc driver frontend-tools".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str: return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")) or [""])[-1]
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def boot_dir() -> Path | None:
    for cand in (ROOT / ".build/demo-bootlib/docs", ROOT / ".build/boot-archive/docs", MAIN_REPO / ".build/demo-bootlib/docs", MAIN_REPO / ".build/boot-archive/docs"):
        if cand.is_dir() and list(cand.glob("*.jstg.json")): return cand
    return None
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + PROBE.encode() + b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    flags = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-j2", *flags, "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}",
                *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"),
                "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class Boot207Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w297-g03-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        src = cls.work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cls.probe_cp = str(cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(cls.jdk / "javac")))
    def h(self, *args: str) -> str:
        p = run([str(self.bin), *args], self.work, timeout=2400); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:]); return p.stdout.strip()
    def java_verify(self, jar: Path) -> str:
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar), str(jar)], self.work, timeout=600)
        self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-2000:]); self.assertIn("BOOT-VERIFY fail=0", out.stdout)
        probe = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{self.probe_cp}:{jar}", "Probe", str(jar)], self.work, timeout=600)
        self.assertEqual(probe.returncode, 0, (probe.stdout + probe.stderr)[-2000:]); self.assertNotIn("FAIL ", probe.stdout, probe.stdout)
        return out.stdout.strip() + " | " + probe.stdout.strip().splitlines()[-1]
    def test_regression_big_string_literal(self) -> None:
        jar = self.work / "bigstr.jar"; self.assertEqual(self.h("bigstr", str(jar)), "BIGSTR-OK")
        self.assertTrue(jar.read_bytes().startswith(b"PK\x03\x04")); print(self.java_verify(jar))
    def test_positive_real_boot_archive(self) -> None:
        docs = boot_dir()
        if docs is None: self.skipTest("no real .jstg.json boot docs found")
        total = len(list(docs.glob("*.jstg.json"))); jar = self.work / "boot.jar"; out = self.h("boot", str(docs), str(jar))
        print(out); self.assertTrue(out.startswith(f"{total}/{total} PASS"), out)
        with zipfile.ZipFile(jar) as zf: classes = [n for n in zf.namelist() if n.endswith(".class")]
        self.assertTrue(classes); print(f"{total}/207 modules, {len(classes)} classes: " + self.java_verify(jar))
    def test_negative_fail_closed(self) -> None:
        empty = self.h("empty"); self.assertTrue(empty.startswith("LEFT ") and "empty" in empty, empty)
        bad = self.h("badhex"); self.assertTrue(bad.startswith("LEFT ") and "bad string literal hex" in bad, bad)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
