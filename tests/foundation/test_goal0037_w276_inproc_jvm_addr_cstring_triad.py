#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (w276-s9c): in-process JVM Addr#/CString# rodata triad.
Regression: CString literals rode a Latin-1 String carrier (UTF-8 bytes
garbled on putStr#) and every addrCmp spelling lowered to equality, so
neAddr#/ltAddr# lied. Positive: byte[] rodata tables execute on
ghcjvm.rts classes (-Xverify:all, force-load + Loader.check probe);
sum = 195+66+eq/ne/lt/le/gt/ge(self)=3 + eqTwoSite0 + neDiff1 = 265.
Negative: bad entry / dropped Lib fail closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w276s9c", ROOT / ".build/w276s9c/harness", ROOT / ".build/w276s9c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("JvmPrimopLower.hs", "MstgToJvmClass.hs")]
# "A\xc3\xa9B" and "h\xc3\xabllo" as GHC 9.14 Addr# prim literals (raw bytes).
AB = "A" + chr(0xC3) + chr(0xA9) + "B"
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\n"
  "{-# NOINLINE chAt #-}\nchAt :: Int# -> Addr# -> Int#\nchAt i a = ord# (indexCharOffAddr# a i)\n"
  "{-# NOINLINE w8At #-}\nw8At :: Int# -> Addr# -> Int#\nw8At i a = word2Int# (word8ToWord# (indexWord8OffAddr# a i))\n"
  "{-# NOINLINE selfCmp #-}\nselfCmp :: (Addr# -> Addr# -> Int#) -> Addr# -> Int#\nselfCmp f a = f a a\n"
  "{-# NOINLINE probe #-}\nprobe :: Int\nprobe = I# (chAt 1# \"" + AB + "\"# +# w8At 3# \"" + AB + "\"# +# selfCmp eqAddr# \"hello\"# +# selfCmp neAddr# \"hello\"# +# selfCmp ltAddr# \"hello\"# +# selfCmp leAddr# \"hello\"# +# selfCmp gtAddr# \"hello\"# +# selfCmp geAddr# \"hello\"# +# eqAddr# \"hello\"# \"world\"# +# neAddr# \"hello\"# \"world\"#)\n")
MAIN = "module Main where\nimport Lib\n{-# NOINLINE entry #-}\nentry :: Int\nentry = probe\nmain :: IO ()\nmain = print entry\n"
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), defaultInTreeConfig, compileHsToMstg)
import PureJvmBootLinker (defaultLinkSpec, linkModulesJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  (libdir : mode : entry : workDir : outJar : srcs@(_:_)) <- getArgs
  let cfg = (defaultInTreeConfig workDir) {itcLibdir = Just libdir, itcLint = False}
  r <- compileHsToMstg cfg srcs
  case r of
    Left e -> failWith e
    Right mods ->
      let linked = if mode == "drop" then filter (\\c -> cmName c /= "Lib") mods else mods
      in case linkModulesJar (defaultLinkSpec entry) linked of
        Left e -> failWith e
        Right (jar, _) -> do BS.writeFile outJar jar; putStrLn "linked=1"
"""
VERIFY = r"""import java.io.*; import java.util.*; import java.util.jar.*;
public class VerifyAll {
  static class L extends ClassLoader { L() { super(VerifyAll.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) { Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        String name = e.getName().replace('/', '.').replaceAll("\\.class$", ""); Class.forName(name, true, l); ok++; } }
    System.out.println("VERIFY-OK " + ok); }
}
"""
LOADER = r"""import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe { public static void main(String[] a) throws Exception { int ok = 0, rej = 0;
  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement();
    if (!e.getName().endsWith(".class")) continue; String in = e.getName().substring(0, e.getName().length() - 6);
    try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; } } }
  System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED + [Path(__file__)]): return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O1", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class AddrCStringTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s9c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc()
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        vsrc = cls.work / "src" / "VerifyAll.java"; vsrc.parent.mkdir(); vsrc.write_text(VERIFY, encoding="utf-8")
        cls.vdir = cached_javac([vsrc], javac_bin=str(Path(cls.java).with_name("javac")))
        lsrc = BUILD / "LoaderProbe.java"; lsrc.parent.mkdir(parents=True, exist_ok=True); lsrc.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", lsrc], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).with_name("javac")))
    def link(self, tag: str, mode: str, entry: str = "entry"):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        return run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(out), str(srcdir / "Lib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env), out
    def test_source_wiring(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j, m = OWNED[0].read_text(encoding="utf-8"), OWNED[1].read_text(encoding="utf-8")
        for n in ("isEqAddrOp", "isNeAddrOp", "isAddrOrdOp", "isIndexCharOffAddrOp", "isIndexWord8OffAddrOp"): self.assertIn(n, j)
        for n in ("rodataTableOps", "ONewArray 8", "OBAStore", "identityHashCode", 'OCheckCast "[B"', "Primop.isIndexCharOffAddrOp", "Primop.isNeAddrOp", "Primop.isAddrOrdOp"): self.assertIn(n, m)
    def test_regression_and_positive_jar(self) -> None:
        proc, jar = self.link("regression", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:] + out.stdout[-500:])
        self.assertEqual(out.stdout, "265\n")
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{jar}", "VerifyAll", str(jar)], self.work, timeout=120)
        self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
        with zipfile.ZipFile(jar) as zf: ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:] + probe.stderr[-500:])
        self.assertIn("LOADER-PROBE ok=", probe.stdout)
        ok = int(probe.stdout.split("ok=")[1].split()[0]); rej = int(probe.stdout.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, ncls, probe.stdout)
    def test_negative_fail_closed_no_jar(self) -> None:
        for tag, mode, entry in [("badentry", "link", "nopeEntry"), ("drop", "drop", "entry")]:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, mode, entry); self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:] + proc.stderr[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__": unittest.main()
