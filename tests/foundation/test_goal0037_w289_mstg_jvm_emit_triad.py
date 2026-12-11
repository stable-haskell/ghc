#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w289-g01: recursive closure + primop frames, fail-closed limits.
Regression (pre-fix): 300-param top closure emitted RIGHT then HotSpot
ClassFormatError (too many arguments); astral chars counted 3 bytes not
6 CESU-8 (20000 emoji passed the utf8 bound at 120000 real bytes);
``internUtf8`` unchecked, so a 70000-char binder name lowered corrupt.
Positive (+): fact/mutual/shift recursive primop kernels print 120/2/36
under ``-Xverify:all``, every class verifies on load, 10922 astral
(65532B), arity 255, frame delta 65535 pass. Negative (-): arity
256/negative/total>255, delta 65536, 10923 astral, long name refuse.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w289-g01", ROOT / ".build/w289-g01/harness", ROOT / ".build/w289-g01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs", "JvmPrimopLower.hs")]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import qualified JvmClosureLower as C
import qualified JvmPrimopLower as P
import MstgAst
import MstgToJvmClass (mstgToJvmProgram, jvmAssembleJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
idn :: String -> Integer -> MstgIdent; idn n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bdr :: String -> Integer -> [String] -> MstgBinder; bdr n o reps = MstgBinder (idn n o) (map MstgRep reps) Nothing
num :: String -> MstgArg; num v = MLitArg (NumberLit "int" v)
modOf :: [MstgItem] -> MstgModule; modOf items = MstgModule "w289p" "W289p" "jvm" "3.0" [] [] [] [] [] items
intOp :: String -> [MstgArg] -> MstgExpr; intOp n as = MOp (MPrimOp n) as [MstgRep "int"] Nothing
decBind :: String -> Integer -> MstgIdent -> MstgBind; decBind t o v = MstgBind (bdr t o ["int"]) (MSingleEntry (intOp "-#" [MVarArg v, num "1"]))
factRec :: MstgExpr; factRec = MLet False [decBind "t" 7 (idn "n" 1), MstgBind (bdr "u" 8 ["int"]) (MSingleEntry (MApp (idn "fact" 2) [MVarArg (idn "t" 7)]))] (intOp "*#" [MVarArg (idn "n" 1), MVarArg (idn "u" 8)])
factBody :: MstgExpr; factBody = MCase (MVar (idn "n" 1)) (bdr "scr" 90 ["int"]) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1")), MstgAlt MDefaultAlt [] factRec]
factBind :: MstgBind; factBind = MstgBind (bdr "fact" 2 ["lifted"]) (MClosure "updatable" "" [idn "fact" 2] [bdr "n" 1 ["int"]] factBody (Just [MstgRep "int"]) Nothing)
factMod :: MstgModule; factMod = modOf [MBindGroup False [MstgBind (bdr "main" 3 ["lifted"]) (MThunk (MLet True [factBind] (MApp (idn "fact" 2) [num "5"])))]] 
shiftRec :: MstgExpr; shiftRec = MLet False [decBind "t" 7 (idn "n" 1), MstgBind (bdr "s" 8 ["int"]) (MSingleEntry (intOp "uncheckedShiftLInt32#" [num "3", num "2"])), MstgBind (bdr "u" 9 ["int"]) (MSingleEntry (MApp (idn "g" 2) [MVarArg (idn "t" 7)]))] (intOp "+#" [MVarArg (idn "s" 8), MVarArg (idn "u" 9)])
shiftBody :: MstgExpr; shiftBody = MCase (MVar (idn "n" 1)) (bdr "scr" 90 ["int"]) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0")), MstgAlt MDefaultAlt [] shiftRec]
shiftBind :: MstgBind; shiftBind = MstgBind (bdr "g" 2 ["lifted"]) (MClosure "updatable" "" [idn "g" 2] [bdr "n" 1 ["int"]] shiftBody (Just [MstgRep "int"]) Nothing)
shiftMod :: MstgModule; shiftMod = modOf [MBindGroup False [MstgBind (bdr "main" 3 ["lifted"]) (MThunk (MLet True [shiftBind] (MApp (idn "g" 2) [num "3"])))]] 
evenBody :: MstgExpr; evenBody = MCase (intOp "remInt#" [MVarArg (idn "n" 1), num "2"]) (bdr "scr" 91 ["int"]) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1")), MstgAlt MDefaultAlt [] (MLet False [decBind "t" 7 (idn "n" 1)] (MApp (idn "oddF" 5) [MVarArg (idn "t" 7)]))]
oddBody :: MstgExpr; oddBody = MCase (MVar (idn "n" 6)) (bdr "scr" 92 ["int"]) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0")), MstgAlt MDefaultAlt [] (MLet False [decBind "t" 9 (idn "n" 6)] (MApp (idn "evenF" 4) [MVarArg (idn "t" 9)]))]
evenBind :: MstgBind; evenBind = MstgBind (bdr "evenF" 4 ["lifted"]) (MClosure "updatable" "" [idn "evenF" 4, idn "oddF" 5] [bdr "n" 1 ["int"]] evenBody (Just [MstgRep "int"]) Nothing)
oddBind :: MstgBind; oddBind = MstgBind (bdr "oddF" 5 ["lifted"]) (MClosure "updatable" "" [idn "evenF" 4, idn "oddF" 5] [bdr "n" 6 ["int"]] oddBody (Just [MstgRep "int"]) Nothing)
mutBody :: MstgExpr; mutBody = MLet False [MstgBind (bdr "a" 10 ["int"]) (MSingleEntry (MApp (idn "evenF" 4) [num "10"])), MstgBind (bdr "b" 11 ["int"]) (MSingleEntry (MApp (idn "oddF" 5) [num "7"]))] (intOp "+#" [MVarArg (idn "a" 10), MVarArg (idn "b" 11)])
mutMod :: MstgModule; mutMod = modOf [MBindGroup False [MstgBind (bdr "main" 3 ["lifted"]) (MThunk (MLet True [evenBind, oddBind] mutBody))]]
top300Mod :: MstgModule; top300Mod = modOf [MBindGroup False [fBind, MstgBind (bdr "main" 3 ["lifted"]) (MThunk (MApp (idn "f" 2) [num "7" | _ <- [1 :: Int .. 300]]))]]
  where fBind = MstgBind (bdr "f" 2 ["lifted"]) (MClosure "updatable" "" [] [bdr ("p" ++ show i) (5000 + toInteger i) ["int"] | i <- [0 :: Int .. 299]] (MVar (idn "p0" 5000)) (Just [MstgRep "int"]) Nothing)
longName :: String; longName = replicate 70000 'a'
longMod :: MstgModule; longMod = modOf [MBindGroup False [MstgBind (bdr longName 3 ["lifted"]) (MThunk (MLit (NumberLit "int" "42"))), MstgBind (bdr "main" 4 ["lifted"]) (MThunk (MVar (idn longName 3)))]]
kmod :: String -> MstgModule; kmod "fact" = factMod; kmod "mut" = mutMod; kmod "shift" = shiftMod; kmod "top300" = top300Mod; kmod _ = longMod
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
main :: IO (); main = getArgs >>= \args -> case args of
  ["emit", mode, out] -> case mstgToJvmProgram (kmod mode) "main" [] >>= jvmAssembleJar of Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "EMIT-OK"
  ["doc", mode] -> putStrLn (showRes (mstgToJvmProgram (kmod mode) "main" []))
  ["limits"] -> mapM_ putStrLn [showRes (C.checkUtf8Limit "t" (replicate 10922 '\x1F600')), showRes (C.checkUtf8Limit "t" (replicate 10923 '\x1F600')), show (C.mutf8ByteLength "A\0\x1F600\xE9"), showRes (C.checkClosureArity "t" 0 255), showRes (C.checkClosureArity "t" 0 256), showRes (C.checkClosureArity "t" 200 100), showRes (C.checkClosureArity "t" (-1) 0), showRes (C.checkFrameDelta "t" 65535), showRes (C.checkFrameDelta "t" 65536), show (P.isNarrowIntShiftOp "uncheckedShiftLInt32#"), show (P.isNarrowIntShiftOp "uncheckedShiftRAInt16#"), show (P.isNarrowIntShiftOp "uncheckedIShiftL64#"), show (P.isFloatCmpOp "eqFloat#"), show (P.isFloatCmpOp "==##"), show (P.isFloatCmpOp "==#"), show (P.isFloatCmpOp "quotInt#"), show (length P.narrowIntShiftOps), show (length P.floatCmpOps)]
  _ -> failWith "usage"
'''
PROBE = """import java.util.*; import java.util.zip.*;
public class VerifyProbe {
  static class CL extends ClassLoader { final Map<String, byte[]> m;
    CL(Map<String, byte[]> m) { super(VerifyProbe.class.getClassLoader()); this.m = m; }
    protected Class<?> findClass(String n) throws ClassNotFoundException { byte[] b = m.get(n);
      if (b == null) throw new ClassNotFoundException(n); return defineClass(n, b, 0, b.length); } }
  public static void main(String[] a) throws Exception {
    Map<String, byte[]> all = new LinkedHashMap<>();
    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement();
      if (e.getName().endsWith(".class")) all.put(e.getName().substring(0, e.getName().length() - 6).replace('/', '.'), zf.getInputStream(e).readAllBytes()); } }
    CL cl = new CL(all); int ok = 0, fail = 0;
    for (String n : all.keySet()) { try { Class.forName(n, false, cl); ok++; } catch (Throwable t) { fail++; System.out.println("VERIFY-FAIL " + n + ": " + t); } }
    System.out.println("VERIFY-PROBE ok=" + ok + " fail=" + fail); } }
"""
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/driver", "native-hs/jstg"]
PKGS = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    for d in DIRS: assert (ROOT / d).is_dir(), f"missing compile closure dir {d}"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    flags = ["-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat"]
    proc = run([ghc, "--make", *flags, *PKGS, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class MstgJvmEmitTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289-g01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def run_kernel(self, mode: str, want: str) -> Path:
        jar = self.work / f"{mode}.jar"
        p = self.harness("emit", mode, str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("EMIT-OK", p.stdout)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, want), out.stderr[-1000:])
        return jar
    def test_regression_wide_descriptor_and_astral_utf8(self) -> None:
        for mode, needle in (("top300", "255"),):
            p = self.harness("doc", mode); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT ") and needle in p.stdout, p.stdout)
        lines = self.harness("limits").stdout.strip().splitlines()
        self.assertTrue(lines[1].startswith("LEFT ") and "65535" in lines[1], lines[1])
        self.assertEqual(lines[2], "11")
    def test_positive_recursive_primop_kernels_verify(self) -> None:
        jars = {m: self.run_kernel(m, w) for m, w in (("fact", "120"), ("mut", "2"), ("shift", "36"))}
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        probe_src = self.work / "VerifyProbe.java"; probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([probe_src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        with zipfile.ZipFile(jars["fact"]) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(all(zf.read(n)[:4] == b"\xca\xfe\xba\xbe" and int.from_bytes(zf.read(n)[6:8], "big") == 69 for n in classes))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "VerifyProbe", str(jars["fact"])], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout[-1000:])
        self.assertIn(f"VERIFY-PROBE ok={len(classes)} fail=0", out.stdout)
        lines = self.harness("limits").stdout.strip().splitlines()
        self.assertEqual(lines[0], "RIGHT"); self.assertEqual(lines[3], "RIGHT"); self.assertEqual(lines[7], "RIGHT")
        self.assertEqual(lines[9:13], ["True", "True", "False", "True"]); self.assertEqual(lines[13:16], ["True", "False", "False"])
        self.assertEqual((lines[16], lines[17]), ("6", "18"))
    def test_negative_fail_closed_limits(self) -> None:
        p = self.harness("doc", "longref"); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        self.assertTrue(p.stdout.startswith("LEFT ") and "65535" in p.stdout, p.stdout[:300])
        lines = self.harness("limits").stdout.strip().splitlines()
        for i, needle in ((4, "255"), (5, "255"), (6, "255"), (8, "65535")):
            self.assertTrue(lines[i].startswith("LEFT ") and needle in lines[i], (i, lines[i]))
if __name__ == "__main__":
    unittest.main()
