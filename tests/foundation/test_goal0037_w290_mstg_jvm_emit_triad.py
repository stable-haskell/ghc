#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g01: multi-arg PAP, CAF, strict primop frames.
Regression (pre-fix): value-position local Fun applied under-arity
crashed ArrayIndexOutOfBounds in generated apply; over-arity dropped
extra args; wrong-count strict primops stubbed to 0; cyclic scalar CAF
surfaced as ClassCastException at the unbox. Positive (+): PAP chains,
over-application, CAFs, strict kernels print 42/103/84 verified.
Negative (-): wrong-count primops refuse LEFT; cyclic CAF throws HsExn.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w290-g01", ROOT / ".build/w290-g01/harness", ROOT / ".build/w290-g01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs", "JvmPrimopLower.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import qualified Data.ByteString as BS
import qualified JvmClosureLower as C
import qualified JvmPrimopLower as P
import MstgAst
import MstgToJvmClass (mstgToJvmProgram, jvmAssembleJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = do hPutStrLn stderr m; exitFailure
idn n o = MstgIdent Nothing Nothing "v" n Nothing (Just o); bdr n o reps = MstgBinder (idn n o) (map MstgRep reps) Nothing
num v = MLitArg (NumberLit "int" v); wnum v = MLitArg (NumberLit "word64" v)
modOf items = MstgModule "w290p" "W290p" "jvm" "3.0" [] [] [] [] [] items; intOp n as = MOp (MPrimOp n) as [MstgRep "int"] Nothing
wordOp n as = MOp (MPrimOp n) as [MstgRep "word64"] Nothing; let1 b e = MLet False [b] e
sBind n o reps e = MstgBind (bdr n o reps) (MSingleEntry e); mainBind e = MstgBind (bdr "main" 3 ["lifted"]) (MThunk e)
add3Body = let1 (sBind "s" 24 ["int"] (intOp "+#" [MVarArg (idn "b" 22), MVarArg (idn "c" 23)])) (intOp "+#" [MVarArg (idn "a" 21), MVarArg (idn "s" 24)]); add3Bind = MstgBind (bdr "add3" 20 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 21 ["int"], bdr "b" 22 ["int"], bdr "c" 23 ["int"]] add3Body (Just [MstgRep "int"]) Nothing)
topAdd3 = MstgBind (bdr "add3t" 20 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 21 ["int"], bdr "b" 22 ["int"], bdr "c" 23 ["int"]] add3Body (Just [MstgRep "int"]) Nothing); papLocalMod = modOf [MBindGroup False [mainBind (MLet False [add3Bind, sBind "p" 30 ["lifted"] (MApp (idn "add3" 20) [num "10", num "20"])] (MApp (idn "p" 30) [num "12"]))]]
papTop1Mod = modOf [MBindGroup False [topAdd3, mainBind (let1 (sBind "p" 30 ["lifted"] (MApp (idn "add3t" 20) [num "10"])) (MApp (idn "p" 30) [num "20", num "12"]))]]; valLocalFullMod = modOf [MBindGroup False [mainBind (MLet False [add3Bind, sBind "g" 111 ["lifted"] (MVar (idn "add3" 20)), sBind "p" 112 ["lifted"] (MApp (idn "g" 111) [num "10", num "20"])] (MApp (idn "p" 112) [num "12"]))]]
innerBind = MstgBind (bdr "inc" 50 ["lifted"]) (MClosure "updatable" "" [] [bdr "x" 51 ["int"]] (intOp "+#" [MVarArg (idn "x" 51), num "1"]) (Just [MstgRep "int"]) Nothing); mkBind = MstgBind (bdr "mk" 52 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 53 ["int"], bdr "b" 54 ["int"]] (MVar (idn "inc" 50)) (Just [MstgRep "lifted"]) Nothing)
overFunMod = modOf [MBindGroup False [innerBind, mkBind, mainBind (MApp (idn "mk" 52) [num "10", num "20", num "41"])]]; wBody = let1 (sBind "s" 64 ["word64"] (wordOp "plusWord64#" [MVarArg (idn "b" 62), MVarArg (idn "c" 63)])) (wordOp "plusWord64#" [MVarArg (idn "a" 61), MVarArg (idn "s" 64)])
topWadd3 = MstgBind (bdr "wadd3" 60 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 61 ["word64"], bdr "b" 62 ["word64"], bdr "c" 63 ["word64"]] wBody (Just [MstgRep "word64"]) Nothing); papWideMod = modOf [MBindGroup False [topWadd3, mainBind (let1 (sBind "p" 65 ["lifted"] (MApp (idn "wadd3" 60) [wnum "19", wnum "23"])) (let1 (sBind "r" 66 ["word64"] (MApp (idn "p" 65) [wnum "0"])) (intOp "word64ToInt#" [MVarArg (idn "r" 66)])))]]
cafBind = MstgBind (bdr "cx" 40 ["int"]) (MClosure "updatable" "" [] [] (MLit (NumberLit "int" "21")) (Just [MstgRep "int"]) Nothing); cafMod = modOf [MBindGroup False [cafBind, mainBind (intOp "+#" [MVarArg (idn "cx" 40), MVarArg (idn "cx" 40)])]]
cafWBind = MstgBind (bdr "cw" 80 ["word64"]) (MClosure "updatable" "" [] [] (wordOp "plusWord64#" [wnum "40", wnum "2"]) (Just [MstgRep "word64"]) Nothing); cafWMod = modOf [MBindGroup False [cafWBind, mainBind (let1 (sBind "i" 81 ["int"] (intOp "word64ToInt#" [MVarArg (idn "cw" 80)])) (intOp "+#" [MVarArg (idn "i" 81), MVarArg (idn "i" 81)]))]]
strict2Mod = modOf [MBindGroup False [mainBind (MLet False [sBind "w" 70 ["word64"] (wordOp "timesWord64#" [wnum "6", wnum "7"]), sBind "v" 71 ["int"] (intOp "word64ToInt#" [MVarArg (idn "w" 70)])] (intOp "+#" [MVarArg (idn "v" 71), num "0"]))]]; capBind = MstgBind (bdr "addc" 95 ["lifted"]) (MClosure "updatable" "" [idn "k" 96] [bdr "a" 97 ["int"], bdr "b" 98 ["int"]] (let1 (sBind "s" 99 ["int"] (intOp "+#" [MVarArg (idn "a" 97), MVarArg (idn "b" 98)])) (intOp "+#" [MVarArg (idn "s" 99), MVarArg (idn "k" 96)])) (Just [MstgRep "int"]) Nothing)
capPapMod = modOf [MBindGroup False [mainBind (MLet False [sBind "k" 96 ["int"] (MLit (NumberLit "int" "100")), capBind, sBind "p" 100 ["lifted"] (MApp (idn "addc" 95) [num "1"])] (MApp (idn "p" 100) [num "2"]))]]; primMod n as = modOf [MBindGroup False [mainBind (intOp n as)]]; cycBind = MstgBind (bdr "cy" 120 ["int"]) (MClosure "updatable" "" [] [] (intOp "+#" [MVarArg (idn "cy" 120), num "1"]) (Just [MstgRep "int"]) Nothing); cycMod = modOf [MBindGroup False [cycBind, mainBind (intOp "+#" [MVarArg (idn "cy" 120), num "0"])]]
kmod "papLocal" = papLocalMod; kmod "papTop1" = papTop1Mod; kmod "vallocal" = valLocalFullMod; kmod "overFun" = overFunMod; kmod "papWide" = papWideMod; kmod "caf" = cafMod; kmod "cafW" = cafWMod; kmod "strict2" = strict2Mod; kmod "capPap" = capPapMod; kmod "cyc" = cycMod; kmod "badPrim" = primMod "+#" [num "5"]; kmod "badPrim3" = primMod "+#" [num "5", num "6", num "7"]
kmod "unaryBad" = primMod "negateInt#" [num "5", num "6"]; kmod "zeroPrim" = primMod "+#" []
kmod "unkPrim" = primMod "frobnicate#" [num "5"]; kmod _ = papLocalMod
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
main :: IO (); main = getArgs >>= \args -> case args of
  ["emit", mode, out] -> case mstgToJvmProgram (kmod mode) "main" [] >>= jvmAssembleJar of Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "EMIT-OK"
  ["doc", mode] -> putStrLn (showRes (mstgToJvmProgram (kmod mode) "main" []))
  ["limits"] -> mapM_ putStrLn [show (C.papPlanFor 3 2), show (C.papPlanFor 3 3), show (C.papPlanFor 3 4), show (C.papPlanFor 0 0), show (C.papPlanFor 2 1), C.forceCafScalarName, C.cafLoopMessage, show (P.strictPrimopArity "+#"), show (P.strictPrimopArity "negateInt#"), show (P.strictPrimopArity "plusWord64#"), show (P.strictPrimopArity "frobnicate#"), showRes (P.checkStrictPrimopArity "t" "+#" 2), showRes (P.checkStrictPrimopArity "t" "+#" 1), showRes (P.checkStrictPrimopArity "t" "seq#" 9)]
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
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = sdk + os.pathsep + env.get("LIBRARY_PATH", "")
    cmd = [ghc, "--make", *flags, *PKGS, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class MstgJvmPapCafPrimopTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-g01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def run_kernel(self, mode: str, want: str) -> Path:
        jar = self.work / f"{mode}.jar"
        p = self.harness("emit", mode, str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("EMIT-OK", p.stdout)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, want), out.stderr[-1000:])
        return jar
    def test_regression_value_local_pap_and_strict_stub(self) -> None:
        self.run_kernel("vallocal", "42")  # pre-fix: ArrayIndexOutOfBounds in add3$Fun.apply
        p = self.harness("doc", "badPrim"); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        self.assertTrue(p.stdout.startswith("LEFT ") and "takes 2" in p.stdout, p.stdout)  # pre-fix: RIGHT, printed 0
    def test_positive_pap_caf_primop_kernels_verify(self) -> None:
        jars = {m: self.run_kernel(m, w) for m, w in (("papLocal", "42"), ("papTop1", "42"), ("overFun", "42"), ("papWide", "42"), ("capPap", "103"), ("caf", "42"), ("cafW", "84"), ("strict2", "42"), ("unkPrim", "0"))}
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        probe_src = self.work / "VerifyProbe.java"; probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([probe_src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        with zipfile.ZipFile(jars["papLocal"]) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(all(zf.read(n)[:4] == b"\xca\xfe\xba\xbe" and int.from_bytes(zf.read(n)[6:8], "big") == 69 for n in classes))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "VerifyProbe", str(jars["papLocal"])], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout[-1000:])
        self.assertIn(f"VERIFY-PROBE ok={len(classes)} fail=0", out.stdout)
        lines = self.harness("limits").stdout.strip().splitlines()
        self.assertEqual(lines[:5], ["UnderApplied", "SaturatedDirect", "OverApplied", "SaturatedDirect", "UnderApplied"])
        self.assertEqual((lines[5], lines[6]), ("forceCafScalar", "<<loop>>"))
        self.assertEqual((lines[7], lines[8], lines[9], lines[10]), ("Just 2", "Just 1", "Just 2", "Nothing"))
        self.assertEqual((lines[11], lines[13]), ("RIGHT", "RIGHT"))
    def test_negative_fail_closed_arity_and_loop(self) -> None:
        for mode, needle in (("badPrim3", "takes 2"), ("unaryBad", "takes 1"), ("zeroPrim", "takes 2")):
            p = self.harness("doc", mode); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT ") and needle in p.stdout and "arity mismatch" in p.stdout, p.stdout)
        lines = self.harness("limits").stdout.strip().splitlines()
        self.assertTrue(lines[12].startswith("LEFT ") and "takes 2" in lines[12], lines[12])
        jar = self.work / "cyc.jar"
        p = self.harness("emit", "cyc", str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=60)
        self.assertNotEqual(out.returncode, 0, out.stdout)
        self.assertIn("bridge.rt.HsExn", out.stdout + out.stderr)
        self.assertNotIn("ClassCastException", out.stdout + out.stderr)
if __name__ == "__main__":
    unittest.main()
