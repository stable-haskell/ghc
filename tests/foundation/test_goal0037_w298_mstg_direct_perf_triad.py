#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w298-e01): JVM backend perf triad. Regression: recursive-let loops
invokestatic per hop, quotRemInt# args twice, narrow left-shift pre-mask kept.
Positive: $direct goto bounce, arg call once, one land, -Xverify:all parity."""
from __future__ import annotations
import glob, hashlib, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w298-e01", ROOT / ".build/w298-e01/harness", ROOT / ".build/w298-e01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs", "JvmPrimopLower.hs")]
HARNESS = r"""{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import qualified Data.ByteString as BS
import Jstg.Ast
import MstgToJvmClass (jvmAssembleJar, jvmCompileDoc)
import System.Environment (getArgs); import System.FilePath ((</>))
gI n = AstIdent BindingEntity (Just "u") (Just "M") "v" n Nothing Nothing
lI n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)
bI n o = AstBinder (lI n o) [AstRep "int"] Nothing; gB n = AstBinder (gI n) [AstRep "int"] Nothing
clos args body = AstClosure "updatable" "" [] args body (Just [AstRep "int"]) Nothing
lit t = NumberLiteral "int" t; vb n o = AstVar (lI n o)
iop n a b = AstOp (PrimOp n) [AstVar a, AstVar b] [AstRep "int"] Nothing
vbind n o e = AstBind (bI n o) (clos [] e)
argfBody = AstOp (PrimOp "+#") [vb "n" 0, AstLitArg (lit "1")] [AstRep "int"] Nothing
dmBody = AstLet False [vbind "av" 25 (AstApp (gI "argf") [vb "n" 0])] (AstCase (AstOp (PrimOp "quotRemInt#") [vb "av" 25, AstLitArg (lit "7")] [AstRep "int", AstRep "int"] Nothing)
    (bI "scrD" 20) (MultiAlt 2) [AstAlt DefaultAlt [bI "q" 21, bI "r" 22]
      (AstLet False [vbind "t2" 23 (AstOp (PrimOp "*#") [vb "q" 21, AstLitArg (lit "100")] [AstRep "int"] Nothing)] (iop "+#" (lI "t2" 23) (lI "r" 22)))])
loopBody = AstCase (AstApp (lI "x" 8) []) (bI "scr" 10) (PrimAlt (AstRep "int"))
  [ AstAlt (LitAlt (lit "0")) [] (AstApp (lI "a" 9) [])
  , AstAlt DefaultAlt [bI "d" 11] (AstLet False
      [ vbind "t" 12 (AstOp (PrimOp "-#") [vb "x" 8, AstLitArg (lit "1")] [AstRep "int"] Nothing), vbind "a2" 13 (iop "+#" (lI "a" 9) (lI "k" 1)) ]
      (AstApp (lI "loop" 7) [vb "t" 12, vb "a2" 13])) ]
goBody = AstLet True [AstBind (AstBinder (lI "loop" 7) [AstRep "lifted"] Nothing) (AstClosure "updatable" "" [lI "k" 1, lI "loop" 7] [bI "x" 8, bI "a" 9] loopBody (Just [AstRep "int"]) Nothing)]
  (AstApp (lI "loop" 7) [vb "n" 0, vb "acc" 2])
ntBody = AstLet True [AstBind (AstBinder (lI "loopNT" 17) [AstRep "lifted"] Nothing) (AstClosure "updatable" "" [lI "loopNT" 17] [bI "x" 8]
    (AstCase (AstApp (lI "x" 8) []) (bI "scr" 10) (PrimAlt (AstRep "int"))
      [ AstAlt (LitAlt (lit "0")) [] (AstLit (lit "0"))
      , AstAlt DefaultAlt [bI "d" 11] (AstLet False
          [ vbind "t" 12 (AstOp (PrimOp "-#") [vb "x" 8, AstLitArg (lit "1")] [AstRep "int"] Nothing), vbind "r" 14 (AstApp (lI "loopNT" 17) [vb "t" 12]) ]
          (AstOp (PrimOp "+#") [AstLitArg (lit "1"), vb "r" 14] [AstRep "int"] Nothing)) ]) (Just [AstRep "int"]) Nothing)]
  (AstApp (lI "loopNT" 17) [vb "n" 0])
shBody = AstLet False [vbind "wIn" 30 (AstOp (PrimOp "int2Word#") [vb "n" 0] [AstRep "word"] Nothing)]
  (AstLet False [vbind "wSh" 31 (AstOp (PrimOp "uncheckedShiftLWord8#") [vb "wIn" 30, AstLitArg (lit "3")] [AstRep "word8"] Nothing)]
    (AstOp (PrimOp "word2Int#") [vb "wSh" 31] [AstRep "int"] Nothing))
doc = AstDoc "2.3-draft" "u" "M" []
  [ AstBindGroup False
      [ AstBind (gB "argf") (clos [bI "n" 0] argfBody), AstBind (gB "dm") (clos [bI "n" 0] dmBody)
      , AstBind (gB "go") (clos [bI "n" 0, bI "k" 1, bI "acc" 2] goBody)
      , AstBind (gB "ntGo") (clos [bI "n" 0] ntBody), AstBind (gB "shE") (clos [bI "n" 0] shBody) ] ] [] [] []
emit out entry args name = case jvmCompileDoc doc entry args of
  Left e -> putStrLn (name ++ ":LEFT:" ++ e)
  Right prog -> case jvmAssembleJar prog of
    Left e -> putStrLn (name ++ ":JARLEFT:" ++ e)
    Right bytes -> BS.writeFile (out </> name) bytes >> putStrLn (name ++ ":OK")
main = do
  (out : _) <- getArgs
  emit out "go" [200000, 3, 7] "go.jar"; emit out "dm" [100] "dm.jar"; emit out "shE" [511] "sh.jar"
  case jvmCompileDoc doc "nopeEntry" [] of
    Left _ -> putStrLn "BADENTRY-REFUSED"
    Right _ -> putStrLn "BADENTRY-ACCEPTED"
"""
REF = r"""public class Ref { public static void main(String[] a) {
  int go = 7; for (int i = 0; i < 200000; i++) go += 3;
  System.out.println(go); System.out.println((101 / 7) * 100 + 101 % 7); System.out.println((511 << 3) & 0xFF); } }
"""
VERIFY = r"""import java.util.*; import java.util.jar.*;
public class VerifyAll { static class L extends ClassLoader { L() { super(VerifyAll.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) { Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        Class.forName(e.getName().replace('/', '.').replaceAll("\\.class$", ""), true, l); ok++; } }
    System.out.println("VERIFY-OK " + ok); } }"""
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()  # include dirs
def run(cmd, cwd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str: return (sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")) or [shutil.which("ghc") or ""])[-1]
def find_javamod(name: str) -> str:
    p = shutil.which(name) or (sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")) or [""])[-1]
    assert p and Path(p).is_file(), f"{name} not found"; return p
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    sdk = glob.glob("/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"); opt = [f"-optc--sysroot={sdk[0]}", f"-optl--sysroot={sdk[0]}"] if sdk else []
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-hide-all-packages", *opt, *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def method_block(javap: str, needle: str) -> str:
    out, inside = [], False
    for ln in javap.splitlines():
        if not inside and needle in ln and re.search(r"\b(static|void|int|long)\b", ln): inside = True
        elif inside and re.match(r"  (public|protected|private) ", ln) and needle not in ln: break
        if inside: out.append(ln)
    return "\n".join(out)
class W298DirectPerfTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w298e01-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(); cls.java = find_javamod("java")
        for src_name, src in (("Ref.java", REF), ("VerifyAll.java", VERIFY)): (cls.work / src_name).write_text(src, encoding="utf-8")
        cls.refdir = cached_javac([cls.work / "Ref.java"], javac_bin=find_javamod("javac")); cls.vdir = cached_javac([cls.work / "VerifyAll.java"], javac_bin=find_javamod("javac"))
        out = run([str(cls.bin), str(cls.work)], cls.work, timeout=300)
        assert out.returncode == 0 and "BADENTRY-REFUSED" in out.stdout, out.stdout + out.stderr
        for jar in ("go.jar", "dm.jar", "sh.jar"): assert f"{jar}:OK" in out.stdout, out.stdout
        cls.out = out.stdout; assert "LEFT" not in out.stdout.replace("BADENTRY-REFUSED", ""), out.stdout
        with zipfile.ZipFile(cls.work / "go.jar") as zf: cls.mod = zf.read("bridge/MMain.class")
        d = cls.work / "cls/bridge"; d.mkdir(parents=True); (d / "MMain.class").write_bytes(cls.mod)
        javap = run([str(Path(cls.java).with_name("javap")), "-cp", str(cls.work / "cls"), "-c", "-p", "bridge.MMain"], cls.work)
        assert javap.returncode == 0, javap.stderr[-1000:]; cls.javap = javap.stdout
    def test_regression_bytecode_efficiency(self) -> None:
        loop = method_block(self.javap, "loop$w")
        self.assertIn("goto", loop); self.assertNotIn("loop$w", "\n".join(l for l in loop.splitlines() if "invokestatic" in l))
        self.assertEqual(len([l for l in self.javap.splitlines() if "invokestatic" in l and "loop$w" in l]), 1, self.javap[-1500:])
        self.assertEqual(method_block(self.javap, "dm$direct").count("argf$direct"), 1)
        sh = method_block(self.javap, "shE$direct"); self.assertIn("lshl", sh); self.assertEqual(sh.count("land"), 1, sh[-1200:])
        nt = method_block(self.javap, "loopNT$w")
        self.assertTrue(any("invokestatic" in l and "loopNT$w" in l for l in nt.splitlines()), nt[-1200:])
    def test_positive_verify_all_java25_parity(self) -> None:
        ref = run([self.java, "-cp", str(self.refdir), "Ref"], self.work, timeout=120)
        self.assertEqual(ref.returncode, 0, ref.stderr[-500:]); expected = ref.stdout.splitlines()
        for jar, want in (("go.jar", expected[0]), ("dm.jar", expected[1]), ("sh.jar", expected[2])):
            out = run([self.java, "-Xverify:all", "-jar", str(self.work / jar)], self.work, timeout=300)
            self.assertEqual((out.returncode, out.stdout.strip()), (0, want), jar + out.stderr[-1000:])
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{self.work / 'go.jar'}", "VerifyAll", str(self.work / "go.jar")], self.work, timeout=300)
        self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
    def test_negative_corrupt_and_hygiene(self) -> None:
        self.assertIn("BADENTRY-REFUSED", self.out); self.assertNotIn("BADENTRY-ACCEPTED", self.out)
        bad = self.work / "bad.jar"; bad.write_bytes(bytes((self.work / "go.jar").read_bytes()[:64]))
        chk = run([self.java, "-Xverify:all", "-cp", f"{self.vdir}:{bad}", "VerifyAll", str(bad)], self.work, timeout=300)
        self.assertNotEqual(chk.returncode, 0, chk.stdout[-500:])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn('rawSystem "ghc"', owned.read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
