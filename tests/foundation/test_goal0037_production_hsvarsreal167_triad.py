#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (hsvarsreal167): real Haskell demand of pinned sharedCAF.
Regression: before hsvars158 the FastString/GlobalVars labels had no production
lowering, so demanding ``stringTable`` refused; hsvars158 called HsVarsStore
only from Java, never compiled Haskell (px165). Positive (+): real Haskell
imports the boot archive's real ``GHC.Internal.Conc.Sync.sharedCAF`` with the
exact pinned FFI; competing candidates must yield each slot's first winner,
slots unaliased. Negative (-): wrong result rep / ``safe`` refuse, no jar.
Installed route: RTS classes dir, boot jar and libdir derive from the
installed prefix (explicit ``GHC_JVM_*`` env wins); Main + Loader.check.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
def _iroot(e):
    r = e.resolve().parent.parent / "libexec/ghc-jvm"
    return r if (r / "boot.jar").is_file() and (r / "rts-classes/ghcjvm/rts/JarMain.class").is_file() else None
IROOT = _iroot(EXE)
RTS = Path(os.environ.get("GHC_JVM_RTS_CLASSES") or (IROOT / "rts-classes" if IROOT else os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/production-stage/rts-classes")))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR") or os.environ.get("BOOT_ARCHIVE_JAR") or (IROOT / "boot.jar" if IROOT else ROOT / ".build/production-boot/boot.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR") or (IROOT / "lib" if IROOT else ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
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
            "import GHC.Prim (Int#)\nimport GHC.Internal.IO (unsafePerformIO)\nimport Foreign.Ptr (Ptr, nullPtr)\n"
            f'foreign import ccall {safety} "getOrSetLibHSghcFastStringTable" badGet :: {sig}\n'
            "{-# NOINLINE entry #-}\nentry :: Int# -> Int#\n"
            f"entry x = case unsafePerformIO (badGet (nullPtr :: Ptr Int)) of {result}\n")

BADREP = badmod("BadRep", "unsafe", "Ptr a -> IO Int", "_ -> x"); BADSAFE = badmod("BadSafe", "safe", "Ptr a -> IO (Ptr a)", "_ -> x")

def find_jdk_bin() -> Path:
    jh = Path(os.environ.get("JAVA_HOME", "")); f = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(f).parent if f else Path(""))

class ProductionHsVarsReal167TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag, ok in ((EXE, "GHC_JVM_EXE_GHC", EXE.is_file()), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR", BOOT.is_file()), (LIBDIR, "GHC_JVM_GHC_LIBDIR", LIBDIR.is_dir())):
            if not ok: raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        if not ((RTS / "ghcjvm/rts/JarMain.class").is_file() if RTS.is_dir() else RTS.is_file()):
            raise unittest.SkipTest(f"missing GHC_JVM_RTS_CLASSES artifact: {RTS}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-hsvarsreal167-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        (cls.cwd / "HsVarsReal.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", str(RTS), "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        (cls.cwd / "home").mkdir(exist_ok=True)
        cls.env = dict(PATH=f"{cls.shims}:/usr/bin:/bin", HOME=str(cls.cwd / "home"), TMPDIR=str(cls.cwd), LANG="C", LC_ALL="C", JAVA_HOME=str(cls.jdk.parent), GHC_JVM_EXE_GHC=str(EXE), GHC_JVM_GHC_LIBDIR=str(LIBDIR), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if RTS.is_dir(): cls.env["GHC_JVM_RTS_CLASSES"] = str(RTS)
        stage = IROOT or ROOT / ".build/production-stage"
        rel = {"GHC_JVM_BCPROV_JAR": "deps/bcprov-jdk18on-1.83.jar", "GHC_JVM_NATIVE_DIR": "nativedir", "GHC_JVM_LICENSES_DIR": "licenses"}
        cls.env.update({k: os.environ.get(k) or str(stage / r) for k, r in rel.items()})
        if bad := [k for k in rel if not Path(cls.env[k]).exists()]: raise unittest.SkipTest(f"missing {bad[0]} env asset: {cls.env[bad[0]]}")
        self = cls(); self.compile("HsVarsReal.hs", out="app.jar")
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/HsVarsReal.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in jar.namelist()))
            self.assertIn(b"ghcjvm/rts/HsVarsStore", jar.read("hs/main/HsVarsReal.class"))
            manifest = json.loads(jar.read("hs/main/HsVarsReal.link.json"))
        imports = manifest["imports"] + manifest["statics"]
        self.assertTrue(any(i["id"]["module"] == "GHC.Internal.Conc.Sync" and i["id"]["unit"] == "ghc-internal" and "sharedCAF" in i["id"]["name"] for i in imports), imports)
        self.assertIn("LOADER-OK hs/main/HsVarsReal", self.java("LoaderProbe", "app.jar", "hs/main/HsVarsReal"))

    def sandbox(self, cmd, deny_users=False):
        if sys.platform != "darwin" or not Path("/usr/bin/sandbox-exec").is_file(): return cmd
        esc = str(self.cwd).replace("\\", "\\\\").replace('"', '\\"')
        pol = f'(version 1)(allow default)(deny network*)(deny file-write*)(allow file-write* (subpath "{esc}") (literal "/dev/null"))'
        return ["/usr/bin/sandbox-exec", "-p", pol + ('(deny file-read* (subpath "/Users"))' if deny_users else ""), *cmd]
    def compile(self, src, ok=True, out="app.jar"):
        target = self.cwd / out; target.unlink(missing_ok=True)
        res = subprocess.run(self.sandbox([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "--boot-jar", str(BOOT), "-o", out, src]), cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", f"{RTS}:.", *args]
        res = subprocess.run(self.sandbox(cmd, deny_users=True), cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()

    def run_entry(self, x):
        return self.java("ghcjvm.rts.Main", "--boot-jar", str(BOOT), "app.jar", "HsVarsReal.entry", str(x)).strip()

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
