#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g02: JvmRtsAbi/JvmPureRtsGen/JvmEmitVerify alignment (<=140 LOC).
Regression: canonical owners Capability/Dispatcher/Abi were refused by the
emit verifier for mstg/prod owners (pre-fix probe: admitted=False), so a
production class naming Dispatcher.run failed verifyEmittedClasses.
Positive: pure bridge classes verify, every bridge member ref matches
pureRtsMembers, a cached_javac production Probe on the exact production
descriptors verifies defect-free, and each tabled descriptor appears in
JvmProductionLower. Negative: hs guest -> ghcjvm/rts/Bogus, a wrong-arity
Thunk descriptor, truncated bytes, and unknown lookups all fail closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"; BUILD = ROOT / ".build/w288-g02"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import Control.Monad (forM_)
import JvmEmitVerify (verifyEmittedClasses)
import JvmPureRtsGen (pureRtsClasses, pureRtsMemberFor)
import JvmRtsAbi (bridgeMemberDefects, contractAlignmentDefects, productionMemberDefects, productionMemberFor, productionRtsMembers)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory); import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["abi"] -> let ds = contractAlignmentDefects ++ bridgeMemberDefects pureRtsClasses ++ productionMemberDefects pureRtsClasses
               in if null ds then putStrLn "ABI-OK" else failWith (unlines ds)
    ["dump",dir] -> do
      createDirectoryIfMissing True dir
      forM_ pureRtsClasses $ \(n,b) -> do createDirectoryIfMissing True (takeDirectory (dir </> n)); BS.writeFile (dir </> n ++ ".class") b
      putStrLn ("DUMPED " ++ show (length pureRtsClasses))
    ["members"] -> forM_ productionRtsMembers $ \(o,n,d) -> putStrLn (o ++ " " ++ n ++ " " ++ d)
    ["lookup",o,n] -> look productionMemberFor o n
    ["plookup",o,n] -> look pureRtsMemberFor o n
    ("verify":mn:pairs) -> do
      cs <- mapM readPair pairs
      let ds = bridgeMemberDefects cs ++ productionMemberDefects cs
      case verifyEmittedClasses mn cs of
        Left e -> putStrLn ("LEFT " ++ e)
        Right r -> if null ds then putStrLn ("RIGHT " ++ show r) else putStrLn ("DEFECTS " ++ unlines ds)
    _ -> failWith "usage"
  where
    look f o n = case f o n of
      Left e -> putStrLn ("LEFT " ++ e)
      Right d -> putStrLn ("RIGHT " ++ d)
    readPair p = case break (== '=') p of
      (n,'=':f) -> do b <- BS.readFile f; pure (n, b)
      _ -> failWith ("bad pair " ++ p)
"""
def J(pkg, body): return f"package {pkg}; {body}"
RTS = {
 "Code.java": J("ghcjvm.rts", "public class Code {}"),
 "Info.java": J("ghcjvm.rts", 'public class Info { public int tag; public static Info blockWithFormal(Code c,int a,int b,String s,int d,int e,int f,int g,int h){return null;} public static void initPackedInfos(Code c,Info[] i,String a,String b,int n){} }'),
 "Fiber.java": J("ghcjvm.rts", "public class Fiber { public long[] w; public Object[] r; public Info next; public long fuel; public Fiber(long a,int b,boolean c){} public Object takeR(int i){return null;} public boolean reserve(int a,int b){return true;} public int reserveFailed(){return 0;} public void pushContinuation(Info i){} }"),
 "Thunk.java": J("ghcjvm.rts", "public class Thunk { public static Thunk of0(Info i){return null;} public static int enterForCaseReturn(Fiber f,Object o){return 0;} }"),
 "Pap.java": J("ghcjvm.rts", "public class Pap { public static Pap ofFunction(Info i){return null;} }"),
 "Con.java": J("ghcjvm.rts", "public class Con { public Info info; public static Con of0(int t){return null;} public static Con make(Info i,long[] w,Object[] r){return null;} public long word(int i){return 0;} public Object ref(int i){return null;} }"),
 "Dispatcher.java": J("ghcjvm.rts", "public class Dispatcher { public static int run(Fiber f){return 8;} }"),
 "Capability.java": J("ghcjvm.rts", "public class Capability { public static Object make(Fiber f){return null;} }"),
 "Abi.java": J("ghcjvm.rts", "public class Abi { public static int fuel = 65536; }")}
PROBE = J("mstg.prod", "import ghcjvm.rts.*; public class Probe { public static int probe(Fiber f,Info i,Con c,Code code){ Object oc = Capability.class; Object oa = Abi.class; Abi ab = (Abi) oa; int x = Dispatcher.run(f) + Thunk.enterForCaseReturn(f, oc) + ((Capability) oc == null ? 0 : 1) + (ab == null ? 0 : 1); Thunk t = Thunk.of0(i); Pap p = Pap.ofFunction(i); Con k = Con.make(i, f.w, f.r); Con z = Con.of0(c.info.tag); long w = c.word(0); Object r = c.ref(0); f.next = Info.blockWithFormal(code,0,0,\"m\",0,0,0,0,0); f.pushContinuation(i); Info.initPackedInfos(code, new Info[]{i}, \"a\", \"b\", 0); return x + (t==null?0:1) + (p==null?0:1) + (k==null?0:1) + (z==null?0:1) + (int)w + (r==null?0:1) + (f.reserve(1,2)?0:1) + f.reserveFailed() + (f.takeR(0)==null?0:1) + (int)f.fuel; } }")
def run(cmd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def build_harness(tmp):
    ghc = shutil.which("ghc"); assert ghc, "ghc not found"
    (tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    BUILD.mkdir(parents=True, exist_ok=True); BIN, OBJ = BUILD / "harness", BUILD / "obj"
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-package", "bytestring", "-package", "containers", f"-i{MSTG}", "-main-is", "Main", str(tmp / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=900)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return BIN
class RtsAbiVerifyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w288-g02-")); cls.bin = build_harness(cls.tmp)
        src = cls.tmp / "rts"; src.mkdir()
        for n, t in RTS.items(): (src / n).write_text(t, encoding="utf-8")
        (src / "Probe.java").write_text(PROBE, encoding="utf-8")
        cls.prod_cp = Path(cached_javac([src / n for n in RTS] + [src / "Probe.java"]))
    def harness(self, *args): return run([str(self.bin), *args], timeout=300)
    def w(self, rel, text):
        p = self.tmp / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_text(text, encoding="utf-8"); return p
    def test_regression_contract_alignment_clean(self):
        r = self.harness("abi"); self.assertEqual((r.returncode, r.stdout.strip()), (0, "ABI-OK"), r.stderr)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_bridge_and_production(self):
        out = self.tmp / "pure"; self.assertEqual(self.harness("dump", str(out)).returncode, 0)
        cls = sorted(out.rglob("*.class")); self.assertEqual(len(cls), 16)
        pairs = [f"{p.relative_to(out).with_suffix('')}={p}" for p in cls]
        v = self.harness("verify", "bridge/rt/Thunk", *pairs); self.assertTrue(v.stdout.startswith("RIGHT "), v.stdout + v.stderr)
        pf = self.prod_cp / "mstg/prod/Probe.class"
        v2 = self.harness("verify", "mstg/prod/Probe", f"mstg/prod/Probe={pf}"); self.assertTrue(v2.stdout.startswith("RIGHT "), v2.stdout + v2.stderr)
        lower = (MSTG / "JvmProductionLower.hs").read_text(encoding="utf-8"); mem = self.harness("members").stdout.splitlines()
        self.assertGreaterEqual(len(mem), 20)
        for line in mem: self.assertIn(line.rsplit(" ", 1)[1], lower, line)
    def test_negative_guest_bogus_wrong_desc_truncated(self):
        cp = Path(cached_javac([self.w("neg/ghcjvm/rts/Bogus.java", J("ghcjvm.rts", "public class Bogus {}")), self.w("neg/Bad.java", J("hs", "import ghcjvm.rts.Bogus; public class Bad { public static Object m(){ return Bogus.class; } }"))]))
        v = self.harness("verify", "hs/Bad", f"hs/Bad={cp / 'hs/Bad.class'}")
        self.assertTrue(v.stdout.startswith("LEFT ") and "ghcjvm/rts/Bogus" in v.stdout, v.stdout)
        cp2 = Path(cached_javac([self.w("neg2/ghcjvm/rts/Fiber.java", RTS["Fiber.java"]), self.w("neg2/ghcjvm/rts/Info.java", RTS["Info.java"]), self.w("neg2/ghcjvm/rts/Code.java", RTS["Code.java"]), self.w("neg2/ghcjvm/rts/Thunk.java", J("ghcjvm.rts", "public class Thunk { public static int enterForCaseReturn(Fiber f){return 0;} }")), self.w("neg2/Leak.java", J("mstg.prod", "import ghcjvm.rts.*; public class Leak { public static int m(Fiber f){ return Thunk.enterForCaseReturn(f); } }"))]))
        v2 = self.harness("verify", "mstg/prod/Leak", f"mstg/prod/Leak={cp2 / 'mstg/prod/Leak.class'}")
        self.assertTrue(v2.stdout.startswith("DEFECTS ") and "enterForCaseReturn (Lghcjvm/rts/Fiber;)I" in v2.stdout, v2.stdout + v2.stderr)
        bad = self.tmp / "Bad.class"; bad.write_bytes(b"\xca\xfe\xba\xbe\x00")
        self.assertTrue(self.harness("verify", "hs/Bad", f"hs/Bad={bad}").stdout.startswith("LEFT "))
        self.assertTrue(self.harness("lookup", "ghcjvm/rts/Thunk", "bogus").stdout.startswith("LEFT "))
        self.assertTrue(self.harness("plookup", "bridge/rt/Thunk", "bogus").stdout.startswith("LEFT "))
        self.assertEqual(self.harness("plookup", "bridge/rt/Thunk", "force").stdout.strip(), "RIGHT (Ljava/lang/Object;)Ljava/lang/Object;")
if __name__ == "__main__": unittest.main()
