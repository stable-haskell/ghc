#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w273-s9d): in-process ErrorBelchOps/absentSumFieldError triad.
Regression: Panic.absentSumFieldError (module absent) rode the external
stub / unknown-head null path instead of the ErrorBelchOps bottom leg
("entered absent sum field!"), so forcing it never faulted as a bottom.
Positive: poisoned-PATH link, java -Xverify:all exits nonzero with the
exact leg message, matching the native panic oracle. Negative: applied
absentSumFieldError, dropped Lib, and bad entry all fail closed, no jar.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w273-s9d", ROOT / ".build/w273-s9d/harness", ROOT / ".build/w273-s9d/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "PureJvmBootLinker.hs", "InTreeMstgPipeline.hs")]
LIB = ("module Lib where\nimport GHC.Internal.Prim.Panic (absentSumFieldError)\n"
       "import Control.Exception (try, evaluate, SomeException)\nimport System.IO.Unsafe (unsafePerformIO)\n"
       "{-# NOINLINE probeAbsent #-}\nprobeAbsent :: Int\n"
       "probeAbsent = unsafePerformIO $ do\n  r <- try (evaluate (absentSumFieldError :: Int))\n"
       "  case r of\n    Left (_ :: SomeException) -> pure 4242\n    Right n -> pure n\n")
BADLIB = ("module Lib where\nimport GHC.Internal.Prim.Panic (absentSumFieldError)\n"
          "{-# NOINLINE probeBad #-}\nprobeBad :: Int\nprobeBad = absentSumFieldError 1\n")
MAIN = ("module Main where\nimport Lib\n"
        "{-# NOINLINE entry #-}\nentry :: Int\nentry = probeAbsent\n"
        "main :: IO ()\nmain = print entry\n")
BADMAIN = MAIN.replace("probeAbsent", "probeBad")
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), defaultInTreeConfig, compileHsToMstg)
import Jstg.Ast (AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToJvmClass (jvmCompileModules)
import PureJvmBootLinker (defaultLinkSpec, linkModulesJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
appliedDoc :: AstDoc
appliedDoc = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    absent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim.Panic") "v" "absentSumFieldError" Nothing Nothing
    binder = AstBinder (AstIdent BindingEntity (Just "main") (Just "Lib") "v" "entry" Nothing Nothing) [AstRep "lifted"] (Just True)
    rhs = AstClosure "updatable" "caf" [] [] (AstApp absent [AstLitArg (NumberLiteral "Int" "1")]) (Just [AstRep "lifted"]) Nothing
main :: IO ()
main = do
  (libdir : mode : entry : workDir : outJar : srcs@(_:_)) <- getArgs
  if mode == "applied"
    then case jvmCompileModules [appliedDoc] "Lib.entry" [] of
      Left _ -> exitFailure
      Right _ -> putStrLn "applied absentSumFieldError unexpectedly compiled"
    else do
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
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else shutil.which("ghc") or ""
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    fresh = (BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED + [Path(__file__)]))
    if fresh: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    extra = ["-Wall", "-Werror"]
    proc = run([ghc, "--make", "-j2", "-O0", *extra, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class ErrorBelchTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w273-s9d-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def link(self, tag: str, lib: str, main: str, mode: str = "link", entry: str = "entry"):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(lib, encoding="utf-8"); (srcdir / "Main.hs").write_text(main, encoding="utf-8")
        out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        proc = run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(out), str(srcdir / "Lib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env)
        return proc, out
    def test_regression_absent_bottom_jar(self) -> None:
        proc, jar = self.link("regression", LIB, MAIN); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0, out.stdout[-1000:]); self.assertEqual(out.stdout.strip(), "")
        self.assertIn("entered absent sum field!", out.stderr)
    def test_positive_matches_native_poisoned_path(self) -> None:
        srcdir = self.work / "src-native"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], srcdir, timeout=300); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        native = run([str(self.work / "native")], self.work, timeout=60)
        self.assertNotEqual(native.returncode, 0, native.stdout[-1000:]); self.assertIn("entered absent sum field!", native.stderr)
        proc, jar = self.link("positive", LIB, MAIN); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            blob = b""
            for name in zf.namelist():
                if name.endswith(".class"):
                    data = zf.read(name); blob += data; self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
            self.assertIn(b"entered absent sum field!", blob)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0, out.stdout[-1000:]); self.assertEqual(out.stdout.strip(), "")
        self.assertIn("entered absent sum field!", out.stderr)
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = [("applied", BADLIB, BADMAIN, "applied", "entry"), ("badentry", LIB, MAIN, "link", "nopeEntry"), ("drop", LIB, MAIN, "drop", "entry")]
        for tag, lib, main, mode, entry in cases:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, lib, main, mode, entry); self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:] + proc.stderr[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__": unittest.main()
