#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w291-g03: staged multi-arg PAP, CAF, strict primop frames.
Regression (pre-fix): negative PAP/primop counts planned silently (unknown
primop at -1 args was RIGHT); skewed Fun/CAF descriptors emitted bad frames.
Positive (+): staged 4/5-arg PAP, local over-application, wide-lane PAP
print 42 verified. Negative (-): corrupt shapes refuse LEFT; cyclic word64
CAF throws HsExn <<loop>>, never ClassCastException.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w291-g03", ROOT / ".build/w291-g03/harness", ROOT / ".build/w291-g03/obj"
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
idn n o = MstgIdent Nothing Nothing "v" n Nothing (Just o); bdr n o reps = MstgBinder (idn n o) (map MstgRep reps) Nothing;
num v = MLitArg (NumberLit "int" v); wnum v = MLitArg (NumberLit "word64" v); modOf items = MstgModule "w291p" "W291p" "jvm" "3.0" [] [] [] [] [] items; intOp n as = MOp (MPrimOp n) as [MstgRep "int"] Nothing;
wordOp n as = MOp (MPrimOp n) as [MstgRep "word64"] Nothing; let1 b e = MLet False [b] e; sBind n o reps e = MstgBind (bdr n o reps) (MSingleEntry e); mainBind e = MstgBind (bdr "main" 3 ["lifted"]) (MThunk e);
add3Body = let1 (sBind "s" 24 ["int"] (intOp "+#" [MVarArg (idn "b" 22), MVarArg (idn "c" 23)])) (intOp "+#" [MVarArg (idn "a" 21), MVarArg (idn "s" 24)]); add3Bind = MstgBind (bdr "add3" 20 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 21 ["int"], bdr "b" 22 ["int"], bdr "c" 23 ["int"]] add3Body (Just [MstgRep "int"]) Nothing); papLocalMod = modOf [MBindGroup False [mainBind (MLet False [add3Bind, sBind "p" 30 ["lifted"] (MApp (idn "add3" 20) [num "10", num "20"])] (MApp (idn "p" 30) [num "12"]))]];
innerBind = MstgBind (bdr "inc" 50 ["lifted"]) (MClosure "updatable" "" [] [bdr "x" 51 ["int"]] (intOp "+#" [MVarArg (idn "x" 51), num "1"]) (Just [MstgRep "int"]) Nothing); mkBind = MstgBind (bdr "mk" 52 ["lifted"]) (MClosure "updatable" "" [idn "inc" 50] [bdr "a" 53 ["int"], bdr "b" 54 ["int"]] (MVar (idn "inc" 50)) (Just [MstgRep "lifted"]) Nothing);
cafBind = MstgBind (bdr "cx" 40 ["int"]) (MClosure "updatable" "" [] [] (MLit (NumberLit "int" "21")) (Just [MstgRep "int"]) Nothing); cafMod = modOf [MBindGroup False [cafBind, mainBind (intOp "+#" [MVarArg (idn "cx" 40), MVarArg (idn "cx" 40)])]];
primMod n as = modOf [MBindGroup False [mainBind (intOp n as)]]; cycBind = MstgBind (bdr "cy" 120 ["int"]) (MClosure "updatable" "" [] [] (intOp "+#" [MVarArg (idn "cy" 120), num "1"]) (Just [MstgRep "int"]) Nothing); cycMod = modOf [MBindGroup False [cycBind, mainBind (intOp "+#" [MVarArg (idn "cy" 120), num "0"])]];
add4Body = let1 (sBind "u" 226 ["int"] (intOp "+#" [MVarArg (idn "c" 223), MVarArg (idn "d" 224)])) (let1 (sBind "t" 227 ["int"] (intOp "+#" [MVarArg (idn "a" 221), MVarArg (idn "b" 222)])) (intOp "+#" [MVarArg (idn "t" 227), MVarArg (idn "u" 226)])); add4Bind = MstgBind (bdr "add4" 220 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 221 ["int"], bdr "b" 222 ["int"], bdr "c" 223 ["int"], bdr "d" 224 ["int"]] add4Body (Just [MstgRep "int"]) Nothing); stage4TopMod = modOf [MBindGroup False [add4Bind, mainBind (let1 (sBind "p1" 230 ["lifted"] (MApp (idn "add4" 220) [num "10"])) (let1 (sBind "p2" 231 ["lifted"] (MApp (idn "p1" 230) [num "20"])) (MApp (idn "p2" 231) [num "11", num "1"])))]];
stage4LocalMod = modOf [MBindGroup False [mainBind (MLet False [add4Bind, sBind "p1" 230 ["lifted"] (MApp (idn "add4" 220) [num "10", num "20"])] (let1 (sBind "p2" 231 ["lifted"] (MApp (idn "p1" 230) [num "11"])) (MApp (idn "p2" 231) [num "1"])))]]; overLocalMod = modOf [MBindGroup False [mainBind (MLet False [innerBind] (let1 mkBind (MApp (idn "mk" 52) [num "10", num "20", num "41"])))]]; grp291 n o reps e r = MstgBind (bdr n o reps) (MClosure "updatable" "" [] [] e (Just [MstgRep r]) Nothing);
cycWBind = grp291 "cw2" 240 ["word64"] (wordOp "plusWord64#" [MVarArg (idn "cw2" 240), wnum "1"]) "word64"; cycWMod = modOf [MBindGroup False [cycWBind, mainBind (intOp "word64ToInt#" [MVarArg (idn "cw2" 240)])]]; boxedBadMod = modOf [MBindGroup False [mainBind (MOp (MPrimOp "+#") [num "5"] [MstgRep "lifted"] Nothing)]];
floatMod = modOf [MBindGroup False [mainBind (let1 (sBind "f" 250 ["float"] (MOp (MPrimOp "timesFloat#") [MLitArg (NumberLit "float" "1086324736"), MLitArg (NumberLit "float" "1088421888")] [MstgRep "float"] Nothing)) (intOp "float2Int#" [MVarArg (idn "f" 250)]))]]; dblArg v = MLitArg (NumberLit "double" v); addDblBind = MstgBind (bdr "addd" 260 ["lifted"]) (MClosure "updatable" "" [] [bdr "x" 261 ["double"], bdr "y" 262 ["double"]] (MOp (MPrimOp "+#") [MVarArg (idn "x" 261), MVarArg (idn "y" 262)] [MstgRep "double"] Nothing) (Just [MstgRep "double"]) Nothing);
papDblMod = modOf [MBindGroup False [addDblBind, mainBind (let1 (sBind "p" 265 ["lifted"] (MApp (idn "addd" 260) [dblArg "4626322717216342016"])) (let1 (sBind "r" 266 ["double"] (MApp (idn "p" 265) [dblArg "4626885667169763328"])) (intOp "double2Int#" [MVarArg (idn "r" 266)])))]]; add5Body = let1 (sBind "v1" 276 ["int"] (intOp "+#" [MVarArg (idn "d" 274), MVarArg (idn "e" 275)])) (let1 (sBind "v2" 277 ["int"] (intOp "+#" [MVarArg (idn "c" 273), MVarArg (idn "v1" 276)])) (let1 (sBind "v3" 278 ["int"] (intOp "+#" [MVarArg (idn "b" 272), MVarArg (idn "v2" 277)])) (intOp "+#" [MVarArg (idn "a" 271), MVarArg (idn "v3" 278)]))); add5Bind = MstgBind (bdr "add5" 270 ["lifted"]) (MClosure "updatable" "" [] [bdr "a" 271 ["int"], bdr "b" 272 ["int"], bdr "c" 273 ["int"], bdr "d" 274 ["int"], bdr "e" 275 ["int"]] add5Body (Just [MstgRep "int"]) Nothing);
pap5Mod = modOf [MBindGroup False [add5Bind, mainBind (let1 (sBind "p" 280 ["lifted"] (MApp (idn "add5" 270) [num "1", num "2"])) (MApp (idn "p" 280) [num "3", num "4", num "32"]))]];

kmod "stage4Top" = stage4TopMod; kmod "stage4Local" = stage4LocalMod; kmod "overLocal" = overLocalMod; kmod "cycW" = cycWMod; kmod "boxedBad" = boxedBadMod; kmod "floatOk" = floatMod; kmod "papDbl" = papDblMod; kmod "pap5" = pap5Mod
kmod "papLocal" = papLocalMod; kmod "caf" = cafMod; kmod "cyc" = cycMod; kmod "badPrim" = primMod "+#" [num "5"]; kmod "badPrim3" = primMod "+#" [num "5", num "6", num "7"]
kmod "unaryBad" = primMod "negateInt#" [num "5", num "6"]; kmod "zeroPrim" = primMod "+#" []; kmod "unkPrim" = primMod "frobnicate#" [num "5"]; kmod _ = papLocalMod
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
showE :: Show a => Either String a -> String; showE (Left e) = "LEFT " ++ e; showE (Right v) = show v
main :: IO (); main = getArgs >>= \args -> case args of
  ["emit", mode, out] -> case mstgToJvmProgram (kmod mode) "main" [] >>= jvmAssembleJar of Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "EMIT-OK"
  ["doc", mode] -> putStrLn (showRes (mstgToJvmProgram (kmod mode) "main" []))
  ["limits2"] -> mapM_ putStrLn [showE (C.checkPapArgs "t" 3 2), showE (C.checkPapArgs "t" 3 3), showE (C.checkPapArgs "t" 3 4), showE (C.checkPapArgs "t" (-1) 0), showE (C.checkPapArgs "t" 3 (-1)), showRes (C.checkFunDescriptor "t" ["I", "J"] ["I", "J", "D"]), showRes (C.checkFunDescriptor "t" ["I", "J"] ["I"]), showRes (C.checkFunDescriptor "t" ["I", "J"] ["I", "D", "D"]), showRes (C.checkNullaryWorkerDesc "t" []), showRes (C.checkNullaryWorkerDesc "t" ["I"]), showRes (P.checkStrictPrimopArity "t" "frobnicate#" (-1)), showRes (P.checkStrictPrimopArity "t" "+#" 2)]
  _ -> failWith "usage"'''
PROBE = """import java.util.*; import java.util.zip.*;
public class VerifyProbe { static class CL extends ClassLoader { final Map<String, byte[]> m;
  CL(Map<String, byte[]> m) { super(VerifyProbe.class.getClassLoader()); this.m = m; }
  protected Class<?> findClass(String n) throws ClassNotFoundException { byte[] b = m.get(n);
    if (b == null) throw new ClassNotFoundException(n); return defineClass(n, b, 0, b.length); } }
  public static void main(String[] a) throws Exception { Map<String, byte[]> all = new LinkedHashMap<>();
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
class MstgJvmPapCafFramesTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291-g03-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def run_kernel(self, mode: str, want: str) -> Path:
        jar = self.work / f"{mode}.jar"
        p = self.harness("emit", mode, str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("EMIT-OK", p.stdout)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, want), out.stderr[-1000:])
        return jar
    def limits2(self) -> list:
        return self.harness("limits2").stdout.strip().splitlines()
    def test_regression_pap_and_negative_counts(self) -> None:
        self.run_kernel("papLocal", "42")  # staged local PAP stays verified
        lines = self.limits2()  # pre-fix: last line RIGHT; pap negatives planned
        self.assertEqual(lines[:3], ["UnderApplied", "SaturatedDirect", "OverApplied"])
        self.assertTrue(lines[3].startswith("LEFT ") and "arity out of range" in lines[3], lines[3])
        self.assertTrue(lines[4].startswith("LEFT ") and "supplied count out of range" in lines[4], lines[4])
        self.assertTrue(lines[10].startswith("LEFT ") and "out of range" in lines[10], lines[10])
    def test_positive_staged_pap_caf_wide_kernels_verify(self) -> None:
        jars = {m: self.run_kernel(m, "42") for m in ("stage4Top", "stage4Local", "overLocal", "pap5", "papDbl", "floatOk", "caf")}
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        probe_src = self.work / "VerifyProbe.java"; probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([probe_src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        with zipfile.ZipFile(jars["stage4Top"]) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(all(zf.read(n)[:4] == b"\xca\xfe\xba\xbe" and int.from_bytes(zf.read(n)[6:8], "big") == 69 for n in classes))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "VerifyProbe", str(jars["stage4Top"])], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout[-1000:]); self.assertIn(f"VERIFY-PROBE ok={len(classes)} fail=0", out.stdout)
        lines = self.limits2(); self.assertEqual((lines[5], lines[8], lines[11]), ("RIGHT", "RIGHT", "RIGHT"))
    def test_negative_fail_closed_shapes_and_loop(self) -> None:
        for mode, needle in (("boxedBad", "takes 2"), ("badPrim3", "takes 2"), ("unaryBad", "takes 1"), ("zeroPrim", "takes 2")):
            p = self.harness("doc", mode); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            self.assertTrue(p.stdout.startswith("LEFT ") and needle in p.stdout and "arity mismatch" in p.stdout, p.stdout)
        lines = self.limits2()
        self.assertTrue(lines[6].startswith("LEFT ") and "parameter(s) for" in lines[6], lines[6])
        self.assertTrue(lines[7].startswith("LEFT ") and "prefix mismatch" in lines[7], lines[7])
        self.assertTrue(lines[9].startswith("LEFT ") and "top-thunk worker takes 1" in lines[9], lines[9])
        for mode in ("cyc", "cycW"):
            jar = self.work / f"{mode}.jar"
            p = self.harness("emit", mode, str(jar)); self.assertEqual(p.returncode, 0, p.stderr[-500:])
            out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=60)
            self.assertNotEqual(out.returncode, 0, out.stdout); self.assertIn("bridge.rt.HsExn", out.stdout + out.stderr)
            self.assertNotIn("ClassCastException", out.stdout + out.stderr)
if __name__ == "__main__":
    unittest.main()
