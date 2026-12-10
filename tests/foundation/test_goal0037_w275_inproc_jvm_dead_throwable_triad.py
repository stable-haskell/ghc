#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w275-s9a): zero dead bytecode/handlers after terminators.
Regression: a multi-arm Case whose default arm is dead after an athrow
scrutinee (absentSumFieldError) carried a catch# arm, a newArray# fill
loop (fuel-bounce back-edge), and an unboxed shift arm. stripDeadOps
seeded every handler label as a reachability root, so a dead handler
body falling through into a back-edge re-entered its own protected
range and survived layout with its exception-table entry and handler frame.
The fix qualifies handlers from the entry-only reachable set
(fixpoint growth for nested handlers). Positive: hand-built AstDoc
harness (multi-arm entry case, live fuel-bounce `go` worker returning an
unboxed shift, dead inner case), poisoned PATH, java -Xverify:all prints
156, Loader.check classifies every class, entry classes carry no
HsArr/HsExn/Throwable refs. Negative: bad entry/applied fail closed.
"""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w275-s9a", ROOT / ".build/w275-s9a/harness", ROOT / ".build/w275-s9a/obj"
OWNED = [ROOT / "native-hs/mstg/MstgToJvmClass.hs"]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast (AstArg (..), AstBind (..), AstAlt (..), AstAltCon (..), AstAltType (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToJvmClass (jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> AstIdent; ident n = AstIdent BindingEntity (Just "main") (Just "Lib") "v" n Nothing Nothing
absent :: AstIdent; absent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim.Panic") "v" "absentSumFieldError" Nothing Nothing
binder :: String -> String -> AstBinder; binder n r = AstBinder (ident n) [AstRep r] (Just True)
litE :: Integer -> AstExpr; litE n = AstLit (NumberLiteral "int" (show n))
litA :: Integer -> AstExpr -> AstAlt; litA n e = AstAlt (LitAlt (NumberLiteral "int" (show n))) [] e
intArg :: Integer -> AstArg; intArg n = AstLitArg (NumberLiteral "int" (show n))
deadLoop :: AstExpr; deadLoop = AstOp (PrimOp "newArray#") [intArg 3, intArg 0, AstLitArg NullAddrLiteral] [AstRep "lifted"] Nothing
shiftE :: AstExpr; shiftE = AstOp (PrimOp "uncheckedIShiftL#") [intArg 39, intArg 2] [AstRep "int"] Nothing
catchE :: AstExpr; catchE = AstOp (PrimOp "catch#") [intArg 0, intArg 0] [AstRep "int"] Nothing
goBody :: AstExpr
goBody = AstCase (litE 0) (binder "m" "int") (PrimAlt (AstRep "int")) [litA 0 shiftE, AstAlt DefaultAlt [] (AstApp (ident "go") [intArg 0])]
deadInner :: AstExpr
deadInner = AstCase (AstApp absent []) (binder "s" "int") (PrimAlt (AstRep "int")) [litA 0 (AstCase catchE (binder "c" "int") (PrimAlt (AstRep "int")) [litA 0 deadLoop, litA 1 shiftE, AstAlt DefaultAlt [] (litE 9)]), litA 1 shiftE, AstAlt DefaultAlt [] (litE 9)]
entryBody :: AstExpr
entryBody = AstCase (litE 0) (binder "t" "int") (PrimAlt (AstRep "int")) [litA 0 (AstApp (ident "go") [intArg 0]), litA 1 shiftE, AstAlt DefaultAlt [] deadInner]
entryBind :: AstExpr -> AstBind
entryBind b = AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)
goBind :: AstBind
goBind = AstBind (binder "go" "lifted") (AstClosure "updatable" "caf" [] [binder "n" "int"] goBody (Just [AstRep "int"]) Nothing)
doc :: AstExpr -> AstDoc
doc b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False [entryBind b, goBind]] [] [] []
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  let (entryName, d) = case mode of
        "applied" -> ("Lib.entry", doc (AstApp absent [intArg 1]))
        "badentry" -> ("Lib.nope", doc entryBody)
        _ -> ("Lib.entry", doc entryBody)
  case jvmCompileModules [d] entryName [] of
    Left e -> failWith e
    Right prog -> case jvmAssembleJar prog of
      Left e -> failWith e
      Right jar -> do BS.writeFile outJar jar; putStrLn "HARNESS-OK"
"""
PROBE = """import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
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
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_java() -> str:
    cands = [shutil.which("java") or ""] + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class NoDeadThrowableTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275-s9a-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
    def compile_jar(self, mode: str) -> tuple[subprocess.CompletedProcess, Path]:
        jar = self.work / f"{mode}.jar"
        return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def test_positive_verify_all_and_loader_check(self) -> None:
        proc, jar = self.compile_jar("dead")
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process compile")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); self.assertEqual(out.stdout.strip(), "156")
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        m = re.search(r"ok=(\d+) rejected=(\d+)", probe.stdout); self.assertIsNotNone(m, probe.stdout[-1000:])
        with zipfile.ZipFile(jar) as zf:
            ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertEqual(int(m.group(1)) + int(m.group(2)), ncls, probe.stdout[-1000:])
    def test_regression_no_dead_loop_catch_or_throwable_in_entry_classes(self) -> None:
        proc, jar = self.compile_jar("dead")
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        with zipfile.ZipFile(jar) as zf:
            entry = [(n, zf.read(n)) for n in zf.namelist() if n.endswith(".class") and not n.startswith("bridge/rt/")]
            self.assertTrue(entry, zf.namelist())
            for name, data in entry:
                self.assertNotIn(b"bridge/rt/HsArr", data, f"{name}: dead newArray loop survived")
                self.assertNotIn(b"bridge/rt/HsExn", data, f"{name}: dead catch handler survived")
                self.assertNotIn(b"java/lang/Throwable", data, f"{name}: dead Throwable reference survived")
    def test_negative_fail_closed_no_jar(self) -> None:
        for mode in ("badentry", "applied"):
            with self.subTest(case=mode):
                proc, jar = self.compile_jar(mode)
                self.assertNotEqual(proc.returncode, 0, (mode, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{mode}: jar written on failure")
if __name__ == "__main__":
    unittest.main()
