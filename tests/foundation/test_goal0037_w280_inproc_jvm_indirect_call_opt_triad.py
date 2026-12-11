#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s8b: in-process JVM tail-bounce + compact-frame triad.
Regression: saturated self tail-call emitted invokestatic+ireturn per hop
(Java stack grows per iteration); every StackMapTable frame was full_frame.
Positive: slot-store+goto bounce (one forwarder invokestatic), -Xverify:all
deep run prints 1250025000, Loader.check accounts all, javap -v compressed.
Negative: lifted bare, non-tail self-call NOT bounced, bad entry/corrupt."""
from __future__ import annotations
import io, shutil, subprocess, sys, tarfile, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import qualified Data.ByteString as BS
import Jstg.Ast
import MstgToJvmClass (jvmAssembleJar, jvmCompileDoc)
import System.Environment (getArgs)
gI :: String -> AstIdent
gI n = AstIdent BindingEntity (Just "u") (Just "M") "v" n Nothing Nothing
lI :: String -> Integer -> AstIdent
lI n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)
bI :: String -> Integer -> AstBinder
bI n o = AstBinder (lI n o) [AstRep "int"] Nothing
gB :: String -> AstBinder
gB n = AstBinder (gI n) [AstRep "int"] Nothing
clos :: [AstBinder] -> AstExpr -> AstRhs
clos args body = AstClosure "updatable" "" [] args body (Just [AstRep "int"]) Nothing
op2 :: String -> AstIdent -> AstIdent -> AstExpr
op2 n a b = AstOp (PrimOp n) [AstVar a, AstVar b] [AstRep "int"] Nothing
lit :: String -> AstLiteral
lit t = NumberLiteral "int" t
cdBody :: AstExpr
cdBody = let nI = lI "n" 0; accI = lI "acc" 1; tI = lI "t" 2; a2I = lI "a2" 4 in AstCase (AstApp nI []) (bI "scr" 5) (PrimAlt (AstRep "int"))
  [ AstAlt (LitAlt (lit "0")) [] (AstApp accI [])
  , AstAlt DefaultAlt [bI "d" 6] (AstLet False
      [ AstBind (bI "t" 2) (clos [] (AstOp (PrimOp "-#") [AstVar nI, AstLitArg (lit "1")] [AstRep "int"] Nothing))
      , AstBind (bI "a2" 4) (clos [] (op2 "+#" accI nI)) ] (AstApp (gI "cd") [AstVar tI, AstVar a2I])) ]
ntBody :: AstExpr
ntBody = let nI = lI "n" 0 in AstCase (AstApp nI []) (bI "scr" 5) (PrimAlt (AstRep "int"))
  [ AstAlt (LitAlt (lit "0")) [] (AstLit (lit "0"))
  , AstAlt DefaultAlt [bI "d" 6] (AstLet False
      [ AstBind (bI "t" 2) (clos [] (AstOp (PrimOp "-#") [AstVar nI, AstLitArg (lit "1")] [AstRep "int"] Nothing))
      , AstBind (bI "r" 3) (clos [] (AstApp (gI "sumNT") [AstVar (lI "t" 2)])) ] (op2 "+#" nI (lI "r" 3))) ]
doc :: AstDoc
doc = AstDoc "2.3-draft" "u" "M" []
  [ AstBindGroup False
      [ AstBind (gB "cd") (clos [bI "n" 0, bI "acc" 1] cdBody)
      , AstBind (gB "sumNT") (clos [bI "n" 0] ntBody)
      , AstBind (AstBinder (gI "liftedFn") [AstRep "lifted"] Nothing)
          (AstClosure "updatable" "" [] [AstBinder (lI "b" 0) [AstRep "lifted"] Nothing]
            (AstApp (lI "b" 0) []) (Just [AstRep "lifted"]) Nothing)
      , AstBind (gB "probeLift") (clos [] (AstApp (gI "liftedFn") [AstLitArg (lit "3")])) ] ] [] [] []
main :: IO ()
main = do
  (jarPath : _) <- getArgs
  case jvmCompileDoc doc "cd" [50000, 0] of
    Left e -> putStrLn ("compile:LEFT:" ++ e)
    Right prog -> case jvmAssembleJar prog of
      Left e -> putStrLn ("jar:LEFT:" ++ e)
      Right bytes -> BS.writeFile jarPath bytes >> putStrLn "compile:OK"
  case jvmCompileDoc doc "nopeEntry" [] of
    Left _ -> putStrLn "bad-entry:LEFT"
    Right _ -> putStrLn "bad-entry:RIGHT"
"""
VERIFY = r"""import java.io.*; import java.util.*; import java.util.jar.*;
public class VerifyAll {
  static class L extends ClassLoader { L() { super(VerifyAll.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) { Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        String name = e.getName().replace('/', '.').replaceAll("\\.class$", ""); Class.forName(name, true, l); ok++; } }
    System.out.println("VERIFY-OK " + ok); } }
"""
LOADER = r"""import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe { public static void main(String[] a) throws Exception {
  int ok = 0, rej = 0; String first = "";
  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();
    while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
      String in = e.getName().substring(0, e.getName().length() - 6);
      try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; }
      catch (Loader.Rejected r) { rej++; if (first.isEmpty()) first = r.getMessage(); } } }
  System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej + " first=" + first); } }
"""
def run(cmd, cwd, timeout=120):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def find_java():
    import os
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
class TailBounceTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280s8b-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java not found"
        ghc = shutil.which("ghc"); assert ghc, "ghc not on PATH"
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/codegen"], cwd=str(ROOT), capture_output=True, timeout=120)
        (cls.work / "jstg").mkdir()
        with tarfile.open(fileobj=io.BytesIO(arc.stdout)) as tf: tf.extractall(cls.work)
        (cls.work / "Probe.hs").write_text(PROBE); (cls.work / "VerifyAll.java").write_text(VERIFY); (cls.work / "LoaderProbe.java").write_text(LOADER)
        javac = str(Path(cls.java).with_name("javac"))
        cls.vdir = cached_javac([cls.work / "VerifyAll.java"], javac_bin=javac)
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", cls.work / "LoaderProbe.java"], extra_flags=("-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=javac)
        r = run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "containers", f"-i{ROOT / 'native-hs/mstg'}", f"-i{cls.work / 'native-hs/jstg'}", f"-i{cls.work / 'native-hs/codegen'}", "-main-is", "Main", str(cls.work / "Probe.hs"), "-outputdir", str(cls.work / "o"), "-o", str(cls.work / "p")], ROOT, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.jar = cls.work / "prog.jar"; p = run([str(cls.work / "p"), str(cls.jar)], cls.work)
        assert p.returncode == 0 and "compile:OK" in p.stdout, p.stdout + p.stderr
        cls.probe_out = p.stdout
        with zipfile.ZipFile(cls.jar) as zf: cls.classes = {n: zf.read(n) for n in zf.namelist() if n.endswith(".class")}
        cls.mod = next(v for k, v in cls.classes.items() if k.endswith("MMain.class"))
    def javap_mod(self, verbose=False):
        d = self.work / "cls"; d.mkdir(exist_ok=True); (d / "bridge").mkdir(exist_ok=True)
        (d / "bridge" / "MMain.class").write_bytes(self.mod)
        r = run([str(Path(self.java).with_name("javap")), "-cp", str(d), *(" -v".split() if verbose else ["-c"]), "-p", "bridge.MMain"], self.work)
        assert r.returncode == 0, r.stderr[-1000:]
        return r.stdout
    def test_regression_tail_bounce_no_invokestatic_loop(self):
        javap = self.javap_mod()
        direct = [ln for ln in javap.splitlines() if "invokestatic" in ln and "cd$direct" in ln]
        self.assertEqual(len(direct), 1, javap[-2000:]); self.assertIn("goto", javap)
        v = self.javap_mod(verbose=True); self.assertIn("StackMapTable", v)
        self.assertTrue(any(k in v for k in ("same_frame", "same_locals_1_stack_item", "append", "chop")), "no compressed frame")
    def test_positive_verify_loader_deep_run(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        out = run([self.java, "-Xverify:all", "-jar", str(self.jar)], self.work)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "1250025000")
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{self.jar}", "VerifyAll", str(self.jar)], self.work)
        self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
        lp = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(self.jar)], self.work); self.assertEqual(lp.returncode, 0, lp.stdout[-500:])
        line = next(l for l in lp.stdout.splitlines() if l.startswith("LOADER-PROBE"))
        ok = int(line.split("ok=")[1].split()[0]); rej = int(line.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, len(self.classes)); self.assertNotIn("MMain", " ".join(l for l in lp.stdout.splitlines() if l.startswith("LOADER-REJECT")))
    def test_negative_lifted_nontail_badentry(self):
        self.assertIn("bad-entry:LEFT", self.probe_out); self.assertNotIn(b"liftedFn$direct", self.mod)
        self.assertNotIn(b"tailBounce", self.mod); self.assertIn(b"liftedFn", self.mod)
        javap = self.javap_mod()
        self.assertTrue(any("sumNT" in ln and "invokestatic" in ln for ln in javap.splitlines()), javap[-1500:])
        bad = self.work / "bad.jar"; bad.write_bytes(bytes(self.jar.read_bytes()[:64] + b"\xff\xff" + self.jar.read_bytes()[66:]))
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{bad}", "VerifyAll", str(bad)], self.work)
        self.assertNotEqual(chk.returncode, 0, chk.stdout[-500:])
if __name__ == "__main__":
    unittest.main()
