#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w277-s9a): unboxed-sum / multi-field unboxed-con triad.
Regression: unboxed constructors of one tycon shared carriers with no
tag, so AlgAlt/MultiAlt sum dispatch fell through into the first arm
(second sum arm printed 7; MultiAlt/multi-field threw ClassCastException).
Fix: Tuple2(tag,payload) wrappers + tag dispatch in MstgToJvmClass.
Positive: AstDoc harness, poisoned PATH, -Xverify:all + Loader.check,
multi-field (3) and lone tuple (13). Negative: bad entry / bad arity
fail closed, no jar. """
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w277-s9a", ROOT / ".build/w277-s9a/harness", ROOT / ".build/w277-s9a/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast (AstAlt (..), AstAltCon (..), AstAltType (..), AstArg (..), AstBind (..), AstBinder (..), AstConstructor (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstRep (..), AstRhs (..), AstTycon (..), ConstructorLayout (..), Entity (..))
import MstgToJvmClass (jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: Entity -> String -> AstIdent; ident e n = AstIdent e (Just "main") (Just "Lib") "v" n Nothing Nothing
binder :: String -> String -> AstBinder; binder n r = AstBinder (ident BindingEntity n) [AstRep r] (Just True)
litE :: Integer -> AstExpr; litE n = AstLit (NumberLiteral "int" (show n))
litA :: Integer -> AstArg; litA n = AstLitArg (NumberLiteral "int" (show n))
varE :: String -> AstExpr; varE n = AstApp (ident BindingEntity n) []
mkL, mkR, mkA, mkB, mkSolo :: AstIdent
mkL = ident ConstructorEntity "MkL"; mkR = ident ConstructorEntity "MkR"
mkA = ident ConstructorEntity "MkA"; mkB = ident ConstructorEntity "MkB"; mkSolo = ident ConstructorEntity "MkSoloU"
sumTy, multiTy, soloTy :: AstIdent
sumTy = ident TyconEntity "Sum2"; multiTy = ident TyconEntity "UMulti"; soloTy = ident TyconEntity "SoloU"
sumCons :: [AstConstructor]; sumCons = [AstConstructor mkL sumTy 0 1 (UnboxedLayout "sum"), AstConstructor mkR sumTy 1 1 (UnboxedLayout "sum")]
multiCons :: [AstConstructor]; multiCons = [AstConstructor mkA multiTy 0 2 (UnboxedLayout "sum"), AstConstructor mkB multiTy 1 3 (UnboxedLayout "sum")]
soloCons :: [AstConstructor]; soloCons = [AstConstructor mkSolo soloTy 0 2 (UnboxedLayout "tuple")]
sumTys :: [AstTycon]; sumTys = [AstTycon sumTy [(mkL, 0), (mkR, 1)]]
arm1 :: AstIdent -> String -> AstExpr -> AstAlt; arm1 con b e = AstAlt (DataAlt con) [binder b "int"] e
armN :: AstIdent -> [String] -> AstExpr -> AstAlt; armN con bs e = AstAlt (DataAlt con) [binder b "int" | b <- bs] e
sumSecond :: AstAltType -> AstExpr; sumSecond altTy = AstCase (AstCon mkR [litA 41] []) (binder "s" "lifted") altTy [arm1 mkL "x" (litE 7), arm1 mkR "y" (varE "y")]
sumFirst :: AstExpr; sumFirst = AstCase (AstCon mkL [litA 5] []) (binder "s" "lifted") (AlgAlt sumTy) [arm1 mkL "x" (varE "x"), arm1 mkR "y" (litE 7)]
multiBody :: AstExpr; multiBody = AstCase (AstCon mkB [litA 1, litA 2, litA 3] []) (binder "s" "lifted") (AlgAlt multiTy) [armN mkA ["a", "b"] (varE "a"), armN mkB ["a", "bb", "c"] (varE "c")]
tupleBody :: AstExpr; tupleBody = AstCase (AstCon mkSolo [litA 9, litA 13] []) (binder "s" "lifted") (AlgAlt soloTy) [armN mkSolo ["a", "bb"] (varE "bb")]
docOf :: [AstConstructor] -> [AstTycon] -> AstExpr -> AstDoc; docOf cons tys b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False [AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)]] cons tys []
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  let (entryName, d) = case mode of
        "sum" -> ("Lib.entry", docOf sumCons sumTys (sumSecond (AlgAlt sumTy)))
        "multialt" -> ("Lib.entry", docOf sumCons sumTys (sumSecond (MultiAlt 2)))
        "sumfirst" -> ("Lib.entry", docOf sumCons sumTys sumFirst)
        "multi" -> ("Lib.entry", docOf multiCons [AstTycon multiTy [(mkA, 0), (mkB, 1)]] multiBody)
        "tuple" -> ("Lib.entry", docOf soloCons [AstTycon soloTy [(mkSolo, 0)]] tupleBody)
        "badarity" -> ("Lib.entry", docOf multiCons [AstTycon multiTy [(mkA, 0), (mkB, 1)]] (AstCon mkB [litA 1, litA 2] []))
        "badentry" -> ("Lib.nope", docOf sumCons sumTys (sumSecond (AlgAlt sumTy)))
        _ -> ("Lib.entry", docOf sumCons sumTys (sumSecond (AlgAlt sumTy)))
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
class UnboxedSumTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-s9a-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
    def compile_jar(self, mode: str) -> tuple[subprocess.CompletedProcess, Path]:
        jar = self.work / f"{mode}.jar"; return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_unboxed_sum_second_arm_dispatches(self) -> None:
        for mode, expected in (("sum", "41"), ("multialt", "41"), ("sumfirst", "5")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
    def test_positive_multi_field_tuple_and_loader_check(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        for mode, expected in (("multi", "3"), ("tuple", "13")):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), expected)
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process compile")
        _, jar = self.compile_jar("multi")
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        m = re.search(r"ok=(\d+) rejected=(\d+) superclass=(\d+)", probe.stdout); self.assertIsNotNone(m, probe.stdout[-1000:])
        with zipfile.ZipFile(jar) as zf:
            ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertEqual(int(m.group(1)) + int(m.group(2)), ncls, probe.stdout[-1000:]); self.assertEqual(int(m.group(3)), int(m.group(2)), probe.stdout[-1000:])
    def test_negative_fail_closed_no_jar(self) -> None:
        for mode in ("badarity", "badentry"):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode)
                self.assertNotEqual(proc.returncode, 0, (mode, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{mode}: jar written on failure")
if __name__ == "__main__":
    unittest.main()
