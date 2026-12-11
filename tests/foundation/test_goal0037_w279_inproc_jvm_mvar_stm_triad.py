#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w279-s8b): in-process JVM fork#/yield#/delay#/atomically# triad.
Regression: fork# was a null stub (child never ran), yield#/delay# discarded
their arguments, so a forked writer's cell read back the initial value.
Fix: ForkRunner thread spawn (null action refuses), Thread.yield, clamped
Thread.sleep, atomically# inline apply -- all through JvmPrimopLower
isForkOp/isYieldOp/isDelayOp/isAtomicallyOp. Positive: AstDoc harness,
poisoned PATH, -Xverify:all with ghcjvm.rts on cp, fork 42 / atomically 42 /
yield+delay 43 / negative delay 44. Negative: bad entry (no jar), null fork
action refuses at runtime."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, time, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w279-s8b", ROOT / ".build/w279-s8b/harness", ROOT / ".build/w279-s8b/obj"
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
seqM :: String -> AstExpr -> AstExpr -> AstExpr
seqM nm e body = AstCase e (binder (nm ++ "s") "lifted") (MultiAlt 2) [AstAlt DefaultAlt [binder (nm ++ "tid") "lifted", binder (nm ++ "st") "lifted"] body]
readCell :: AstExpr; readCell = prim "readMutVar#" [varA "cell", nullA] ["int"]
plusN :: AstExpr; plusN = seq1 "n" "int" readCell (prim "+#" [varA "n", litA 1] ["int"])
writeCell :: Integer -> AstExpr; writeCell v = prim "writeMutVar#" [varA "cell", litA v, nullA] []
forkBody :: AstExpr
forkBody = seqM "fk" (prim "fork#" [varA "child", nullA] ["lifted", "lifted"]) (seqM "dl" (prim "delay#" [litA 200000, nullA] ["lifted", "lifted"]) (seqM "yd" (prim "yield#" [nullA] ["lifted", "lifted"]) plusN))
atomBody :: AstExpr
atomBody = seq1 "at" "lifted" (prim "atomically#" [varA "act", nullA] ["lifted"]) (seq1 "n" "int" readCell (prim "+#" [varA "n", litA 2] ["int"]))
ydBody :: AstExpr
ydBody = seq1 "y1" "lifted" (prim "yield#" [nullA] []) (seq1 "d1" "lifted" (prim "delay#" [litA 50000, nullA] []) readCell)
negDelayBody :: AstExpr
negDelayBody = seq1 "d2" "lifted" (prim "delay#" [litA (-5), nullA] []) (litE 44)
forkNullBody :: AstExpr
forkNullBody = seq1 "fn" "lifted" (prim "fork#" [nullA, nullA] ["lifted"]) (litE 1)
cellBind :: Integer -> AstBind
cellBind v = AstBind (binder "cell" "lifted") (AstClosure "updatable" "caf" [] [] (prim "newMutVar#" [litA v, nullA] ["lifted"]) (Just [AstRep "lifted"]) Nothing)
actBind :: String -> Integer -> AstBind
actBind nm v = AstBind (binder nm "lifted") (AstClosure "updatable" "caf" [ident "cell"] [binder (nm ++ "s") "lifted"] (writeCell v) (Just [AstRep "lifted"]) Nothing)
docOf :: [AstBind] -> AstExpr -> AstDoc
docOf binds b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False (binds ++ [AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)])] [] [] []
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  let (entryName, d) = case mode of
        "fork" -> ("Lib.entry", docOf [cellBind 0, actBind "child" 41] forkBody)
        "atomically" -> ("Lib.entry", docOf [cellBind 0, actBind "act" 40] atomBody)
        "yielddelay" -> ("Lib.entry", docOf [cellBind 43] ydBody)
        "delayneg" -> ("Lib.entry", docOf [cellBind 43] negDelayBody)
        "forknull" -> ("Lib.entry", docOf [cellBind 0] forkNullBody)
        "badentry" -> ("Lib.nope", docOf [cellBind 0] forkBody)
        _ -> ("Lib.entry", docOf [cellBind 0, actBind "child" 41] forkBody)
  case jvmCompileModules [d] entryName [] of
    Left e -> failWith e
    Right prog -> case jvmAssembleJar prog of
      Left e -> failWith e
      Right jar -> do BS.writeFile outJar jar; putStrLn "HARNESS-OK"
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
class ConcurrencyTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-s8b-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.rts = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/ForkOps.java", ROOT / "jvm/rts/src/ghcjvm/rts/Delay.java", ROOT / "jvm/rts/src/ghcjvm/rts/Stm.java"], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).parent / "javac"))
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
    def compile_jar(self, mode: str) -> tuple[subprocess.CompletedProcess, Path]:
        jar = self.work / f"{mode}.jar"; return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def java_run(self, jar: Path) -> subprocess.CompletedProcess: return run([self.java, "-Xverify:all", "-cp", f"{jar}:{self.rts}", "bridge.Lib"], self.work, timeout=120)
    def java_out(self, jar: Path) -> str:
        out = self.java_run(jar); self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_fork_child_writes_concurrently(self) -> None:
        proc, jar = self.compile_jar("fork"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        t0 = time.monotonic(); self.assertEqual(self.java_out(jar), "42"); self.assertLess(time.monotonic() - t0, 30)
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("bridge/rt/ForkRunner.class", zf.namelist())
            main = b"".join(zf.read(n) for n in zf.namelist() if n.endswith(".class"))
            for needle in (b"ForkRunner", b"sleep", b"yield"):
                self.assertIn(needle, main)
    def test_positive_atomically_yield_delay(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        for mode, expected in (("atomically", "42"), ("yielddelay", "43")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process compile")
        proc, jar = self.compile_jar("delayneg"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        t0 = time.monotonic(); self.assertEqual(self.java_out(jar), "44"); self.assertLess(time.monotonic() - t0, 10)
    def test_negative_fail_closed(self) -> None:
        proc, jar = self.compile_jar("badentry"); self.assertNotEqual(proc.returncode, 0, (proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists(), "badentry: jar written on failure")
        proc, jar = self.compile_jar("forknull"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = self.java_run(jar); self.assertNotEqual(out.returncode, 0, (out.stdout[-500:], out.stderr[-1000:]))
        self.assertIn("fork#: null action", out.stderr)
if __name__ == "__main__": unittest.main()
