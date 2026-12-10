#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w277-s9b): in-process JVM Weak/Stable/ByteArray primops.
Regression: makeStablePtr# discarded its payload (HsStable(0)), deRefStablePtr# was
a null stub, mkWeakNoFinalizer# smuggled State# in as finalizer, deRefWeak# fell to
the multi-result stub (0,null). Fix: ghcjvm.rts.StablePtrOps make/deRef, explicit-null
HsWeak + (flag,value) Tuple2 deRef, is*Op predicates. Positive: AstDoc harness,
poisoned PATH, -Xverify:all on ghcjvm.rts cp, stable 65 / weak 166 / copy 177 / dead 0.
Negative: bad entry (no jar), null stable payload and OOB copy refuse at runtime."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w277-s9b", ROOT / ".build/w277-s9b/harness", ROOT / ".build/w277-s9b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmPrimopLower.hs")]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast (AstAlt (..), AstAltCon (..), AstAltType (..), AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToJvmClass (jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> AstIdent; ident n = AstIdent BindingEntity (Just "main") (Just "Lib") "v" n Nothing Nothing
binder :: String -> String -> AstBinder; binder n r = AstBinder (ident n) [AstRep r] (Just True)
litE :: Integer -> AstExpr; litE n = AstLit (NumberLiteral "int" (show n))
litA :: Integer -> AstArg; litA n = AstLitArg (NumberLiteral "int" (show n))
varA :: String -> AstArg; varA n = AstVar (ident n)
nullA :: AstArg; nullA = AstLitArg NullAddrLiteral
prim :: String -> [AstArg] -> [String] -> AstExpr; prim n as rs = AstOp (PrimOp n) as (map AstRep rs) Nothing
seq1 :: String -> String -> AstExpr -> AstExpr -> AstExpr
seq1 nm rep e body = AstCase e (binder (nm ++ "s") rep) PolyAlt [AstAlt DefaultAlt [binder nm rep] body]
newBA :: String -> AstExpr -> AstExpr; newBA nm body = seq1 nm "lifted" (prim "newByteArray#" [litA 4, nullA] ["lifted"]) body
wrB :: String -> String -> Integer -> Integer -> AstExpr -> AstExpr
wrB nm ba i v body = seq1 nm "lifted" (prim "writeWord8Array#" [varA ba, litA i, litA v, nullA] []) body
rdB :: String -> AstExpr; rdB ba = prim "indexWord8Array#" [varA ba, litA 0, nullA] ["int"]
from64 :: AstExpr
from64 = newBA "ba" (wrB "w" "ba" 0 65 (seq1 "sp" "lifted" (prim "makeStablePtr#" [varA "ba", nullA] ["lifted"]) (seq1 "ba2" "lifted" (prim "deRefStablePtr#" [varA "sp"] ["lifted"]) (rdB "ba2"))))
weakBody :: Bool -> AstExpr
weakBody live = newBA "key" (newBA "val" (wrB "w" "val" 0 66 (seq1 "wk" "lifted" (prim "mkWeakNoFinalizer#" [varA "key", if live then varA "val" else nullA, nullA] ["lifted"]) (AstCase (prim "deRefWeak#" [varA "wk"] ["int", "lifted"]) (binder "ds" "lifted") (MultiAlt 2) [AstAlt DefaultAlt [binder "flag" "int", binder "v" "lifted"] (if live then seq1 "n" "int" (prim "*#" [varA "flag", litA 100] ["int"]) (seq1 "b" "int" (rdB "v") (prim "+#" [varA "n", varA "b"] ["int"])) else varAExpr "flag")]))))
varAExpr :: String -> AstExpr; varAExpr n = AstApp (ident n) []
copyBody :: Integer -> AstExpr
copyBody len = newBA "src" (wrB "w0" "src" 0 72 (wrB "w1" "src" 1 105 (newBA "dst" (seq1 "w2" "lifted" (prim "copyByteArray#" [varA "src", litA 0, varA "dst", litA 0, litA len, nullA] []) (seq1 "r0" "int" (rdB "dst") (seq1 "r1" "int" (seqIdx "dst" 1) (seq1 "r2" "int" (seqIdx "dst" 2) (seq1 "r3" "int" (seqIdx "dst" 3) (seq1 "s0" "int" (prim "+#" [varA "r0", varA "r1"] ["int"]) (seq1 "s1" "int" (prim "+#" [varA "r2", varA "r3"] ["int"]) (prim "+#" [varA "s0", varA "s1"] ["int"])))))))))))
seqIdx :: String -> Integer -> AstExpr; seqIdx ba i = prim "indexWord8Array#" [varA ba, litA i, nullA] ["int"]
nullBody :: AstExpr; nullBody = seq1 "sp" "lifted" (prim "makeStablePtr#" [nullA, nullA] ["lifted"]) (litE 1)
docOf :: AstExpr -> AstDoc; docOf b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False [AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)]] [] [] []
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  let (entryName, d) = case mode of
        "stable" -> ("Lib.entry", docOf from64)
        "weak" -> ("Lib.entry", docOf (weakBody True))
        "weakdead" -> ("Lib.entry", docOf (weakBody False))
        "copy" -> ("Lib.entry", docOf (copyBody 4))
        "copyoob" -> ("Lib.entry", docOf (copyBody 99))
        "stablenull" -> ("Lib.entry", docOf nullBody)
        "badentry" -> ("Lib.nope", docOf from64)
        _ -> ("Lib.entry", docOf from64)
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
    int ok = 0, rej = 0, sup = 0;
    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();
      while (es.hasMoreElements()) { var e = es.nextElement();
        if (!e.getName().endsWith(".class")) { continue; }
        String in = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; if (r.getMessage().contains("superclass must be ghcjvm/rts/Code")) { sup++; } } } }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej + " superclass=" + sup); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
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
class WeakStableTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-s9b-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.rts = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/StablePtrOps.java"], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).parent / "javac"))
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
    def compile_jar(self, mode: str) -> tuple[subprocess.CompletedProcess, Path]:
        jar = self.work / f"{mode}.jar"; return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def java_run(self, jar: Path) -> subprocess.CompletedProcess: return run([self.java, "-Xverify:all", "-cp", f"{jar}:{self.rts}", "bridge.Lib"], self.work, timeout=120)
    def java_out(self, jar: Path) -> str:
        out = self.java_run(jar); self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_weak_stable_roundtrip(self) -> None:
        for mode, expected in (("stable", "65"), ("weak", "166")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
    def test_positive_copy_dead_weak_and_loader_check(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        for mode, expected in (("copy", "177"), ("weakdead", "0")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process compile")
        _, jar = self.compile_jar("stable")
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        m = re.search(r"ok=(\d+) rejected=(\d+) superclass=(\d+)", probe.stdout); self.assertIsNotNone(m, probe.stdout[-1000:])
        with zipfile.ZipFile(jar) as zf: ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertEqual(int(m.group(1)) + int(m.group(2)), ncls, probe.stdout[-1000:]); self.assertEqual(int(m.group(3)), int(m.group(2)), probe.stdout[-1000:])
    def test_negative_fail_closed(self) -> None:
        proc, jar = self.compile_jar("badentry"); self.assertNotEqual(proc.returncode, 0, (proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists(), "badentry: jar written on failure")
        for mode in ("stablenull", "copyoob"):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
                out = self.java_run(jar); self.assertNotEqual(out.returncode, 0, (mode, out.stdout[-500:], out.stderr[-1000:]))
if __name__ == "__main__":
    unittest.main()
