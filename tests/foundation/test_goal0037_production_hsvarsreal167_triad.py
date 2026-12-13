#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (hsvarsreal167): real Haskell demand of pinned sharedCAF.
Regression: before hsvars158 the FastString/GlobalVars labels had no
production lowering, so demanding ``stringTable`` refused; hsvars158
called HsVarsStore only from Java, never compiled Haskell (px165).
Positive (+): real Haskell imports the boot archive's real
``GHC.Internal.Conc.Sync.sharedCAF`` with the exact pinned FFI
(``ccall unsafe "getOrSetLibHSghcFastStringTable" :: Ptr a -> IO (Ptr a)``,
FastString.hs:411; same shape GlobalHasPprDebug). Competing runtime
candidates x+111/x+222 (FastString) and x+333/x+444 (distinct GlobalVars
slot) must yield each slot's first winner, slots unaliased.
Negative (-): same label at wrong result rep, and at ``safe``, refuse at
compile time with no jar. Main + Loader.check + -Xverify:all, sandbox.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""
HS = """{-# LANGUAGE MagicHash, ForeignFunctionInterface #-}
module HsVarsReal where
import GHC.Exts (Int(I#), Int#)
import GHC.Internal.IO (unsafePerformIO)
import GHC.Internal.Conc.Sync (sharedCAF)
import Foreign.Ptr (Ptr)
foreign import ccall unsafe "getOrSetLibHSghcFastStringTable"
  getFsTable :: Ptr a -> IO (Ptr a)
foreign import ccall unsafe "getOrSetLibHSghcGlobalHasPprDebug"
  getHasPprDebug :: Ptr a -> IO (Ptr a)
{-# NOINLINE probe #-}
probe :: Int -> IO Int
probe x = do
  a <- sharedCAF (x + 111) getFsTable
  b <- sharedCAF (x + 222) getFsTable
  d <- sharedCAF (x + 333) getHasPprDebug
  e <- sharedCAF (x + 444) getHasPprDebug
  let fsOk = a == x + 111 && b == a
      gvOk = d == x + 333 && e == d && a /= d
  return $ if fsOk && gvOk then 167 else 100 + (if b == a then 0 else 2) + (if a == d then 5 else 0)
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry x = case unsafePerformIO (probe (I# x)) of I# n -> n
"""


def badmod(mod, safety, sig, result):  # type-correct Haskell, wrong FFI shape
    return ("{-# LANGUAGE MagicHash, ForeignFunctionInterface #-}\n"
            f"module {mod} where\n"
            "import GHC.Prim (Int#)\nimport GHC.Internal.IO (unsafePerformIO)\n"
            "import Foreign.Ptr (Ptr, nullPtr)\n"
            f'foreign import ccall {safety} "getOrSetLibHSghcFastStringTable" badGet :: {sig}\n'
            "{-# NOINLINE entry #-}\nentry :: Int# -> Int#\n"
            f"entry x = case unsafePerformIO (badGet (nullPtr :: Ptr Int)) of {result}\n")


BADREP = badmod("BadRep", "unsafe", "Ptr a -> IO Int", "_ -> x")
BADSAFE = badmod("BadSafe", "safe", "Ptr a -> IO (Ptr a)", "_ -> x")


def find_jdk_bin() -> Path:
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    f = shutil.which("java"); return Path(f).parent if f else Path("")


class ProductionHsVarsReal167TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-hsvarsreal167-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")):
            shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "HsVarsReal.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("HsVarsReal.hs", out="app.jar")
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/HsVarsReal.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in jar.namelist()))
            self.assertIn(b"ghcjvm/rts/HsVarsStore", jar.read("hs/main/HsVarsReal.class"))
            manifest = json.loads(jar.read("hs/main/HsVarsReal.link.json"))
        imports = manifest["imports"] + manifest["statics"]
        self.assertTrue(any(i["id"]["module"] == "GHC.Internal.Conc.Sync" and i["id"]["unit"] == "ghc-internal" and "sharedCAF" in i["id"]["name"] for i in imports), imports)
        self.assertIn("LOADER-OK hs/main/HsVarsReal", self.java("LoaderProbe", "app.jar", "hs/main/HsVarsReal"))

    def compile(self, src, ok=True, out="app.jar"):
        target = self.cwd / out; target.unlink(missing_ok=True)
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "--boot-jar", "boot.jar", "-o", out, src], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()

    def run_entry(self, x):
        return self.java("ghcjvm.rts.Main", "--boot-jar", "boot.jar", "app.jar", "HsVarsReal.entry", str(x)).strip()

    def test_regression_sharedcaf_faststring_first_winner(self):
        # 167 requires b == first candidate x+111, never loser x+222 (102).
        self.assertEqual(self.run_entry(0), "167")

    def test_positive_distinct_keys_and_shifted_candidates(self):
        for x in (5, -3):  # shifted runtime candidates; slots must not alias (103-105)
            self.assertEqual(self.run_entry(x), "167", f"x={x}")

    def test_negative_wrong_signature_and_safety_refused_before_execution(self):
        for name, src in (("BadRep.hs", BADREP), ("BadSafe.hs", BADSAFE)):
            (self.cwd / name).write_text(src, encoding="utf-8")
            res = self.compile(name, ok=False, out=name[:-3] + ".jar")
            self.assertIn(b"unsupported foreign call or signature", res.stderr, res.stderr[:2000])
            self.assertIn(b"getOrSetLibHSghcFastStringTable", res.stderr, res.stderr[:2000])
        self.assertEqual(self.run_entry(0), "167")  # refusals wrote no jar; positive intact


if __name__ == "__main__":
    unittest.main()
