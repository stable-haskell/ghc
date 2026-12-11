#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w278-s8d: in-process JVM -O2 $direct primitive workers triad.
Regression: primitive top calls emitted the bare worker name. Positive:
cd$direct invokestatic, -Xverify:all prints 5050, Loader accounts all.
Negative: lifted stays bare, bad entry refused, corrupt jar rejected."""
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
op :: String -> AstIdent -> AstArg -> AstExpr
op n a b = AstOp (PrimOp n) [AstVar a, b] [AstRep "int"] Nothing
lit :: String -> AstLiteral
lit t = NumberLiteral "int" t
cdBody :: AstExpr
cdBody = let nI = lI "n" 0; accI = lI "acc" 1; tI = lI "t" 2; a2I = lI "a2" 4 in AstCase (AstApp nI []) (bI "scr" 5) (PrimAlt (AstRep "int"))
  [ AstAlt (LitAlt (lit "0")) [] (AstApp accI [])
  , AstAlt DefaultAlt [bI "d" 6] (AstLet False
      [ AstBind (bI "t" 2) (clos [] (op "-#" nI (AstLitArg (lit "1"))))
      , AstBind (bI "a2" 4) (clos [] (AstOp (PrimOp "+#") [AstVar accI, AstVar nI] [AstRep "int"] Nothing)) ]
      (AstApp (gI "cd") [AstVar tI, AstVar a2I])) ]
liftedBody :: AstExpr
liftedBody = AstApp (gI "liftedFn") [AstLitArg (lit "3")]
doc :: AstDoc
doc = AstDoc "2.3-draft" "u" "M" []
  [ AstBindGroup False
      [ AstBind (gB "cd") (clos [bI "n" 0, bI "acc" 1] cdBody)
      , AstBind (AstBinder (gI "liftedFn") [AstRep "lifted"] Nothing)
          (AstClosure "updatable" "" [] [AstBinder (lI "b" 0) [AstRep "lifted"] Nothing]
            (AstApp (lI "b" 0) []) (Just [AstRep "lifted"]) Nothing)
      , AstBind (gB "probeLift") (clos [] liftedBody) ] ] [] [] []
main :: IO ()
main = do
  (jarPath : _) <- getArgs
  case jvmCompileDoc doc "cd" [100, 0] of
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
    try (JarFile j = new JarFile(a[0])) {
      Enumeration<JarEntry> es = j.entries();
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
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def find_java():
    import os
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
class DirectWorkerTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278s8d-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java not found"
        ghc = shutil.which("ghc"); assert ghc, "ghc not on PATH"
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/codegen"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0, arc.stderr[-500:]
        (cls.work / "jstg").mkdir()
        with tarfile.open(fileobj=io.BytesIO(arc.stdout)) as tf: tf.extractall(cls.work)
        (cls.work / "Probe.hs").write_text(PROBE)
        (cls.work / "VerifyAll.java").write_text(VERIFY); (cls.work / "LoaderProbe.java").write_text(LOADER)
        cls.vdir = cached_javac([cls.work / "VerifyAll.java"], javac_bin=str(Path(cls.java).with_name("javac")))
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", cls.work / "LoaderProbe.java"],
            extra_flags=("-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).with_name("javac")))
        r = run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base", "-package", "bytestring",
                 "-package", "containers", f"-i{ROOT / 'native-hs/mstg'}", f"-i{cls.work / 'native-hs/jstg'}", f"-i{cls.work / 'native-hs/codegen'}",
                 "-main-is", "Main", str(cls.work / "Probe.hs"), "-outputdir", str(cls.work / "o"), "-o", str(cls.work / "p")], ROOT, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.jar = cls.work / "prog.jar"
        p = run([str(cls.work / "p"), str(cls.jar)], cls.work, timeout=120)
        assert p.returncode == 0 and "compile:OK" in p.stdout, p.stdout + p.stderr
        cls.probe_out = p.stdout
        with zipfile.ZipFile(cls.jar) as zf:
            cls.classes = {n: zf.read(n) for n in zf.namelist() if n.endswith(".class")}
        cls.mod = next(v for k, v in cls.classes.items() if k.endswith("MMain.class"))
    def javap_mod(self):
        d = self.work / "cls"; d.mkdir(exist_ok=True)
        name = next(k for k in self.classes if k.endswith("MMain.class"))
        (d / "bridge").mkdir(exist_ok=True); (d / "bridge" / "MMain.class").write_bytes(self.classes[name])
        r = run([str(Path(self.java).with_name("javap")), "-cp", str(d), "-c", "-p", "bridge.MMain"], self.work, timeout=120)
        assert r.returncode == 0, r.stderr[-1000:]
        return r.stdout
    def test_regression_direct_worker(self):
        self.assertIn(b"cd$direct", self.mod)
        javap = self.javap_mod()
        self.assertIn("cd$direct", javap); self.assertIn("invokestatic", javap)
        self.assertIn("cd$direct", " ".join(l for l in javap.splitlines() if "invokestatic" in l))
        self.assertNotIn("bridge/rt/Fun.apply", javap.split("probeLift")[0].split("cd$direct")[-1] if "cd$direct" in javap else javap)
    def test_positive_verify_loader_run(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        out = run([self.java, "-Xverify:all", "-jar", str(self.jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "5050")
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{self.jar}", "VerifyAll", str(self.jar)], self.work, timeout=120)
        self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
        lp = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(lp.returncode, 0, lp.stdout[-500:])
        line = next(l for l in lp.stdout.splitlines() if l.startswith("LOADER-PROBE"))
        ok = int(line.split("ok=")[1].split()[0]); rej = int(line.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, len(self.classes)); self.assertNotIn("$direct", line.split("first=")[1])
    def test_negative_lifted_and_bad_entry(self):
        self.assertIn("bad-entry:LEFT", self.probe_out)
        self.assertNotIn(b"liftedFn$direct", self.mod); self.assertIn(b"liftedFn", self.mod)
        bad = self.work / "bad.jar"; bad.write_bytes(bytes(self.jar.read_bytes()[:64] + b"\xff\xff" + self.jar.read_bytes()[66:]))
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{bad}", "VerifyAll", str(bad)], self.work, timeout=120)
        self.assertNotEqual(chk.returncode, 0, chk.stdout[-500:])
if __name__ == "__main__": unittest.main()
