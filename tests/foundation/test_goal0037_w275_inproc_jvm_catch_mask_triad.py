#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w275-s9b): in-process JVM catch#/raise#/mask# on explicit stack.
Regression: catch# lowered to a JVM exception table (Java stack load-bearing,
INV-STACK-001) and mask primops/getMaskingState# were stubs, so a masked
probe read 0. Positive: poisoned-PATH .hs->jar link via compileHsToMstg,
java -Xverify:all prints native 41 (caught 40 + masked 1 + unmasked 0),
bridge/rt/HsXStack present, Loader.check classifies every class.
Negative: bad entry / dropped Lib fail closed, no jar."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w275-s9b", ROOT / ".build/w275-s9b/harness", ROOT / ".build/w275-s9b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\nimport GHC.Types (IO (IO))\n"
       "import Control.Exception (try, SomeException, mask)\nimport GHC.IO (getMaskingState, MaskingState (..))\nimport System.IO.Unsafe (unsafePerformIO)\n"
       "{-# NOINLINE raiseAction #-}\nraiseAction :: IO Int\nraiseAction = IO (\\s -> raiseIO# (userError \"boom\") s)\n"
       "{-# NOINLINE probeMask #-}\nprobeMask :: IO Int\n"
       "probeMask = fmap (\\s -> case s of Unmasked -> 0; MaskedInterruptible -> 1; MaskedUninterruptible -> 2) getMaskingState\n"
       "{-# NOINLINE entry #-}\nentry :: Int\nentry = unsafePerformIO $ do\n"
       "  r <- try raiseAction\n  m1 <- mask (\\_ -> probeMask)\n  m0 <- mask (\\restore -> restore probeMask)\n"
       "  case r of\n    Left (_ :: SomeException) -> pure (40 + m1 + m0)\n    Right n -> pure (n + 1000)\n")
MAIN = "module Main where\nimport Lib (entry)\nmain :: IO ()\nmain = print entry\n"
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
        Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("linkedModules=" ++ show stats)
"""
PROBE = """import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    int ok = 0, rej = 0;
    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();
      while (es.hasMoreElements()) { var e = es.nextElement();
        if (!e.getName().endsWith(".class")) { continue; }
        String in = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; }
        catch (Loader.Rejected r) { rej++; } } }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]  # -Wcompat trips pre-existing frontend code; owned files are Cabal-checked with it
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class CatchMaskTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275-s9b-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            s = cls.shims / tool; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcs = {}
        for tag in ("pos", "native"):
            d = cls.work / f"src-{tag}"; d.mkdir(); (d / "Lib.hs").write_text(LIB, encoding="utf-8"); (d / "Main.hs").write_text(MAIN, encoding="utf-8"); cls.srcs[tag] = d
    def drive(self, tag: str, mode: str, entry: str):
        jar = self.work / f"{tag}.jar"
        return run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(jar), str(self.srcs["pos"] / "Lib.hs"), str(self.srcs["pos"] / "Main.hs")], self.work, timeout=600, env=self.env), jar
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_explicit_stack_catch_mask_jar(self) -> None:
        proc, jar = self.drive("pos", "link", "entry")
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        self.assertEqual(self.java_out(jar), "41")
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist(); self.assertIn("bridge/rt/HsXStack.class", names)
            entry = [(n, zf.read(n)) for n in names if n.endswith(".class") and not n.startswith("bridge/rt/")]
            self.assertTrue(entry and any(b"HsXStack" in d for _, d in entry), names)
            for name in names:
                if name.endswith(".class"):
                    data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        ok = int(probe.stdout.rsplit("ok=", 1)[1].split()[0]); rej = int(probe.stdout.rsplit("rejected=", 1)[1].split()[0])
        with zipfile.ZipFile(jar) as zf: ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertEqual(ok + rej, ncls, probe.stdout[-1000:])
    def test_positive_matches_native_oracle(self) -> None:
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcs["native"], timeout=300)
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        self.assertEqual(run([str(self.work / "native")], self.work, timeout=60).stdout.strip(), "41")
        proc, jar = self.drive("pos2", "link", "entry"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertEqual(self.java_out(jar), "41")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        gen, pipe = OWNED[0].read_text(encoding="utf-8"), OWNED[1].read_text(encoding="utf-8")
        self.assertIn("popOwned", gen); self.assertNotIn("ExHandler tryStart", gen)
        self.assertIn("checkExplicitStackClasses", pipe); self.assertNotIn("jvm/compiler/", gen + pipe)
    def test_negative_fail_closed_no_jar(self) -> None:
        for tag, mode, entry in [("badentry", "link", "nopeEntry"), ("drop", "drop", "entry")]:
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, mode, entry)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__": unittest.main()
