#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w281-s8d): in-process JVM compact async + boxed scalar triad.
Regression: myThreadId# null stub, killThread#/throwTo# discarded args
(target never interrupted), boxed ("lifted"-rep) Word8# arith/cmp fell
to cRefPrimOp null carriers. Fix: HsThread pending carrier (deliver=
put+interrupt, poll at delay#/yield# and self-delivery via HsXStack/
HsExn), myThreadId#=Thread.currentThread, boxed scalars compute on
int/word lane, Word8 arith masked to 8 bits, then boxed. Positive:
AstDoc harness, poisoned PATH, jvmAssembleJar emit gate, -Xverify:all;
async=110 throwto=0 boxed=1225 selfthrow=78. Negative: bad entry (no
jar), null ThreadId throwTo#/killThread# refuse, corrupt jar rejected."""
from __future__ import annotations; import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w281-s8d", ROOT / ".build/w281-s8d/harness", ROOT / ".build/w281-s8d/obj"; OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmPrimopLower.hs")]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast (AstAlt (..), AstAltCon (..), AstAltType (..), AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToJvmClass (jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs); import System.Exit (exitFailure); import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> AstIdent; ident n = AstIdent BindingEntity (Just "main") (Just "Lib") "v" n Nothing Nothing
binder :: String -> String -> AstBinder; binder n r = AstBinder (ident n) [AstRep r] (Just True)
litE :: Integer -> AstExpr; litE n = AstLit (NumberLiteral "int" (show n))
litA :: Integer -> AstArg; litA n = AstLitArg (NumberLiteral "int" (show n))
varA :: String -> AstArg; varA n = AstVar (ident n); nullA :: AstArg; nullA = AstLitArg NullAddrLiteral; varE :: String -> AstExpr; varE n = AstApp (ident n) []
prim :: String -> [AstArg] -> [String] -> AstExpr; prim n as rs = AstOp (PrimOp n) as (map AstRep rs) Nothing
seq1 :: String -> String -> AstExpr -> AstExpr -> AstExpr
seq1 nm rep e body = AstCase e (binder (nm ++ "s") rep) PolyAlt [AstAlt DefaultAlt [binder nm rep] body]
seqM :: String -> AstExpr -> AstExpr -> AstExpr
seqM nm e body = AstCase e (binder (nm ++ "s") "lifted") (MultiAlt 2) [AstAlt DefaultAlt [binder (nm ++ "tid") "lifted", binder (nm ++ "st") "lifted"] body]
stepI :: String -> String -> [AstArg] -> AstExpr -> AstExpr; stepI nm op as body = seq1 nm "int" (prim op as ["int"]) body
sum2 :: String -> String -> String -> AstExpr -> AstExpr; sum2 nm a b body = stepI nm "+#" [varA a, varA b] body
readCell :: AstExpr; readCell = prim "readMutVar#" [varA "cell", nullA] ["int"]
writeCell :: Integer -> AstExpr; writeCell v = prim "writeMutVar#" [varA "cell", litA v, nullA] []
delayV :: Integer -> AstExpr -> AstExpr; delayV us body = seq1 "dl" "lifted" (prim "delay#" [litA us, nullA] []) body
childBind :: String -> Integer -> Integer -> AstBind
childBind nm us v = AstBind (binder nm "lifted") (AstClosure "updatable" "caf" [ident "cell"] [binder (nm ++ "s") "lifted"] (delayV us (writeCell v)) (Just [AstRep "lifted"]) Nothing)
cellBind :: Integer -> AstBind
cellBind v = AstBind (binder "cell" "lifted") (AstClosure "updatable" "caf" [] [] (prim "newMutVar#" [litA v, nullA] ["lifted"]) (Just [AstRep "lifted"]) Nothing)
asyncBody :: AstExpr
asyncBody = seqM "fk" (prim "fork#" [varA "child", nullA] ["lifted", "lifted"]) (seqM "mt" (prim "myThreadId#" [nullA] ["lifted", "lifted"]) (seq1 "k" "lifted" (prim "killThread#" [varA "fktid", nullA] []) (seqM "dl" (prim "delay#" [litA 1500000, nullA] ["lifted", "lifted"]) (seq1 "n" "int" readCell (stepI "e1" "eqAddr#" [varA "mttid", varA "mttid"] (stepI "e2" "neAddr#" [varA "mttid", nullA] (stepI "m1" "*#" [varA "e1", litA 10] (sum2 "s1" "n" "m1" (stepI "m2" "*#" [varA "e2", litA 100] (sum2 "s2" "s1" "m2" (varE "s2")))))))))))
throwtoBody :: AstExpr
throwtoBody = seqM "fk" (prim "fork#" [varA "child", nullA] ["lifted", "lifted"]) (delayV 200000 (seq1 "t" "lifted" (prim "throwTo#" [varA "fktid", litA 7, nullA] []) (delayV 2000000 (seq1 "n" "int" readCell (prim "+#" [varA "n", litA 0] ["int"])))))
boxedBody :: AstExpr
boxedBody = seq1 "c" "lifted" (prim "chr#" [litA 65] ["lifted"]) (stepI "o" "ord#" [varA "c"] (seq1 "w" "lifted" (prim "plusWord8#" [litA 300, litA 16] ["lifted"]) (stepI "wi" "word8ToInt#" [varA "w"] (seq1 "e" "lifted" (prim "eqWord8#" [varA "w", litA 60] ["lifted"]) (stepI "ei" "+#" [varA "e", litA 0] (seq1 "ec" "lifted" (prim "eqChar#" [varA "c", varA "c"] ["lifted"]) (stepI "eci" "+#" [varA "ec", litA 0] (stepI "t1" "*#" [varA "ei", litA 100] (stepI "t2" "*#" [varA "eci", litA 1000] (sum2 "s1" "o" "wi" (sum2 "s2" "s1" "t1" (sum2 "s3" "s2" "t2" (varE "s3")))))))))))))
actBind :: AstBind
actBind = AstBind (binder "act" "lifted") (AstClosure "updatable" "caf" [] [binder "as" "lifted"] (seqM "mt" (prim "myThreadId#" [varA "as"] ["lifted", "lifted"]) (seq1 "t" "lifted" (prim "throwTo#" [varA "mttid", litA 5, varA "mtst"] []) (litE 1))) (Just [AstRep "int"]) Nothing)
hdlBind :: AstBind
hdlBind = AstBind (binder "hdl" "lifted") (AstClosure "updatable" "caf" [ident "cell"] [binder "hp" "lifted", binder "hs" "lifted"] (writeCell 77) (Just [AstRep "lifted"]) Nothing)
selfBody :: AstExpr; selfBody = seq1 "cr" "int" (prim "catch#" [varA "act", varA "hdl"] ["int"]) (seq1 "n" "int" readCell (sum2 "s" "cr" "n" (varE "s")))
nullBody :: String -> AstExpr
nullBody nm = seq1 "x" "lifted" (if nm == "killnull" then prim "killThread#" [nullA, nullA] [] else prim "throwTo#" [nullA, litA 5, nullA] []) (litE 1)
docOf :: [AstBind] -> AstExpr -> AstDoc
docOf binds b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False (binds ++ [AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)])] [] [] []
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  let (entryName, d) = case mode of
        "async" -> ("Lib.entry", docOf [cellBind 0, childBind "child" 800000 111] asyncBody)
        "throwto" -> ("Lib.entry", docOf [cellBind 0, childBind "child" 800000 222] throwtoBody)
        "boxed" -> ("Lib.entry", docOf [] boxedBody)
        "selfthrow" -> ("Lib.entry", docOf [cellBind 0, actBind, hdlBind] selfBody)
        "thrownull" -> ("Lib.entry", docOf [] (nullBody "thrownull"))
        "killnull" -> ("Lib.entry", docOf [] (nullBody "killnull"))
        "badentry" -> ("Lib.nope", docOf [] boxedBody)
        _ -> ("Lib.entry", docOf [] boxedBody)
  case jvmCompileModules [d] entryName [] of
    Left e -> failWith e
    Right prog -> case jvmAssembleJar prog of
      Left e -> failWith e
      Right jar -> do BS.writeFile outJar jar; putStrLn "HARNESS-OK"
"""
LOADER = ('import ghcjvm.rts.Loader; import java.util.zip.ZipFile;\npublic class LoaderProbe { public static void main(String[] a) throws Exception { int ok = 0, rej = 0;\n'
  '  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement();\n    if (!e.getName().endsWith(".class")) continue; String in = e.getName().substring(0, e.getName().length() - 6);\n'
  '    try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; } } } System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }\n')
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split(); PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str: hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str: cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []; return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class CompactAsyncTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281s8d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).with_name("javac")))
    def compile_jar(self, mode: str):
        jar = self.work / f"{mode}.jar"; return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def java_run(self, jar: Path): return run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
    def java_out(self, jar: Path) -> str:
        out = self.java_run(jar); self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_async_kill_and_throwto(self) -> None:
        for mode, expected in (("async", "110"), ("throwto", "0")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
    def test_positive_boxed_selfthrow_loader(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        for mode, expected in (("boxed", "1225"), ("selfthrow", "78")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process compile")
        proc, jar = self.compile_jar("async"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist(); self.assertIn("bridge/rt/HsThread.class", names)
            classes = [n for n in names if n.endswith(".class")]
            for n in classes:
                data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-500:] + probe.stderr[-500:])
        ok = int(probe.stdout.split("ok=")[1].split()[0]); rej = int(probe.stdout.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, len(classes), probe.stdout)
    def test_negative_fail_closed(self) -> None:
        proc, jar = self.compile_jar("badentry")
        self.assertNotEqual(proc.returncode, 0, proc.stdout[-500:] + proc.stderr[-500:]); self.assertFalse(jar.exists(), "badentry: jar written on failure")
        for mode, needle in (("thrownull", "throwTo#: null ThreadId"), ("killnull", "killThread#: null ThreadId")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
                out = self.java_run(jar); self.assertNotEqual(out.returncode, 0, out.stdout[-500:]); self.assertIn(needle, out.stderr)
        proc, jar = self.compile_jar("boxed"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        bad = self.work / "trunc.jar"; data = jar.read_bytes(); bad.write_bytes(data[: len(data) // 2])
        out = run([self.java, "-Xverify:all", "-jar", str(bad)], self.work, timeout=120); self.assertNotEqual(out.returncode, 0, out.stdout[-500:])
if __name__ == "__main__":
    unittest.main()
