#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""Goal 0037 (w277-s9c): in-process JVM PAP / over-saturation Apply triad.
Regression: local under-application (cPapAlloc) loaded the closure slot
straight into Pap(Fun,[Object;)V with no checkcast to bridge/rt/Fun;
after a case-arm join the slot frame type is Object, so -Xverify:all
raised VerifyError. Fix: cast in cPapAlloc (Closure.funClassName).
Positive: top under, top over (arity-1 returning Fun), local over all
print 25 under -Xverify:all; Loader.check classifies every class.
Negative: bad entry fails closed with no jar; surplus args past a
non-Fun result throw "over-applied Pap" at runtime, no hang."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w277-s9c", ROOT / ".build/w277-s9c/harness", ROOT / ".build/w277-s9c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs")]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast (AstAlt (..), AstAltCon (..), AstAltType (..), AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstRep (..), AstOperation (..), AstRhs (..), Entity (..))
import MstgToJvmClass (jvmAssembleJar, jvmCompileModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> AstIdent; ident n = AstIdent BindingEntity (Just "main") (Just "Lib") "v" n Nothing Nothing
tb :: String -> String -> AstBinder; tb n r = AstBinder (ident n) [AstRep r] (Just True)
litA :: Integer -> AstArg; litA n = AstLitArg (NumberLiteral "int" (show n))
plus :: AstIdent -> AstIdent -> AstExpr; plus a b = AstOp (PrimOp "+#") [AstVar a, AstVar b] [AstRep "int"] Nothing
cloR :: String -> [AstIdent] -> [AstBinder] -> AstExpr -> AstRhs; cloR r f args b = AstClosure "single-entry" "caf" f args b (Just [AstRep r]) Nothing
clo :: [AstIdent] -> [AstBinder] -> AstExpr -> AstRhs; clo = cloR "int"
add2Bind :: AstBind; add2Bind = AstBind (tb "add2" "int") (clo [] [tb "x" "int", tb "y" "int"] (plus (ident "x") (ident "y")))
lamBody :: AstExpr; lamBody = AstLet False [AstBind (tb "lam" "lifted") (clo [ident "n"] [tb "m" "int"] (plus (ident "n") (ident "m")))] (AstApp (ident "lam") [])
mkBind :: String -> AstBind; mkBind n = AstBind (tb n "lifted") (cloR "lifted" [] [tb "n" "int"] lamBody)
incBind :: AstBind; incBind = AstBind (tb "inc" "int") (clo [] [tb "x" "int"] (AstOp (PrimOp "+#") [AstVar (ident "x"), litA 1] [AstRep "int"] Nothing))
gBind :: AstIdent -> AstBind; gBind hd = AstBind (tb "g" "lifted") (clo [] [] (AstApp hd [litA 20]))
applyG :: AstExpr; applyG = AstApp (ident "g") [litA 5]
armBody :: AstExpr; armBody = AstLet False [gBind (ident "add2")] applyG
caseArm :: AstExpr; caseArm = AstCase (AstLit (NumberLiteral "int" "1")) (tb "s" "int") (PrimAlt (AstRep "int")) [AstAlt (LitAlt (NumberLiteral "int" "2")) [tb "x" "int"] (AstLit (NumberLiteral "int" "0")), AstAlt (LitAlt (NumberLiteral "int" "1")) [tb "x" "int"] armBody, AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "0"))]
localUnder :: AstExpr; localUnder = AstLet False [add2Bind] caseArm
entryBind :: AstExpr -> AstBind; entryBind b = AstBind (tb "entry" "int") (clo [] [] b)
docOf :: [AstBind] -> AstExpr -> AstDoc; docOf extra b = AstDoc "1.0" "main" "Lib" [] [AstBindGroup False (entryBind b : extra)] [] [] []
modes :: [(String, String, AstDoc)]
modes =
  [ ("localunder", "Lib.entry", docOf [] localUnder)
  , ("topunder", "Lib.entry", docOf [add2Bind] (AstLet False [gBind (ident "add2")] applyG))
  , ("topover", "Lib.entry", docOf [mkBind "mk"] (AstApp (ident "mk") [litA 20, litA 5]))
  , ("localover", "Lib.entry", docOf [] (AstLet False [mkBind "mk"] (AstApp (ident "mk") [litA 20, litA 5])))
  , ("overerr", "Lib.entry", docOf [incBind] (AstApp (ident "inc") [litA 20, litA 5]))
  , ("badentry", "Lib.nope", docOf [mkBind "mk"] (AstApp (ident "mk") [litA 20, litA 5]))
  ]
main :: IO ()
main = do
  (mode : outJar : _) <- getArgs
  (entryName, d) <- case [(e, doc) | (m, e, doc) <- modes, m == mode] of { [(e, doc)] -> pure (e, doc); _ -> failWith ("bad mode " ++ mode) }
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
class PapOverSatTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-s9c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
    def compile_jar(self, mode: str) -> tuple[subprocess.CompletedProcess, Path]:
        jar = self.work / f"{mode}.jar"; return run([str(self.bin), mode, str(jar)], self.work, timeout=300, env=self.env), jar
    def java_run(self, jar: Path) -> subprocess.CompletedProcess:
        return run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
    def java_out(self, jar: Path) -> str:
        out = self.java_run(jar); self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_local_under_application_verifies(self) -> None:
        proc, jar = self.compile_jar("localunder"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertEqual(self.java_out(jar), "25")
    def test_positive_top_under_over_and_loader_check(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        for mode in ("topunder", "topover", "localover"):
            with self.subTest(mode=mode):
                proc, jar = self.compile_jar(mode); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), "25")
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process compile")
        _, jar = self.compile_jar("topover")
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        m = re.search(r"ok=(\d+) rejected=(\d+) superclass=(\d+)", probe.stdout); self.assertIsNotNone(m, probe.stdout[-1000:])
        with zipfile.ZipFile(jar) as zf:
            ncls = len([n for n in zf.namelist() if n.endswith(".class")])
            self.assertIn("bridge/rt/Pap.class", zf.namelist())
        self.assertEqual(int(m.group(1)) + int(m.group(2)), ncls, probe.stdout[-1000:]); self.assertEqual(int(m.group(3)), int(m.group(2)), probe.stdout[-1000:])
    def test_negative_fail_closed_no_jar_and_overerr_throws(self) -> None:
        proc, jar = self.compile_jar("badentry")
        self.assertNotEqual(proc.returncode, 0, (proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists())
        proc, jar = self.compile_jar("overerr"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = self.java_run(jar)
        self.assertNotEqual(out.returncode, 0, out.stdout[-500:]); self.assertIn("over-applied Pap", out.stderr + out.stdout)
if __name__ == "__main__":
    unittest.main()
