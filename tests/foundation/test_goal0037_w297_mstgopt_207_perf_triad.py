#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w297-e01 MstgOpt triad. Regression: worker-tier minted MPureRecCall
lanes beyond tpMaxUnboxedLanes (pre-fix Left). Positive: tail/divmod/HOF kernels
eval raw==opt; 207 boot modules optimize clean or refuse only at input boundary
(zero introduced lint), clean subset jars via compileBootArchiveToJarOpt.
Negative: shadow/primop-disagree inputs and lint-breaking plugin pass fail closed."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w297-e01", ROOT / ".build/w297-e01/harness", ROOT / ".build/w297-e01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgOpt.hs", "MstgOptGeneral.hs", "MstgLint.hs", "MstgAst.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort); import qualified Data.ByteString as BS
import System.Directory (listDirectory); import System.Environment (getArgs)
import System.Exit (exitFailure); import System.FilePath ((</>)); import System.IO (hPutStrLn, stderr)
import Jstg.Ast (bootArchiveAstEnvelope, readAstDocWithEnvelope); import Jstg.Json (parseJson)
import JvmBootArchiveLower (compileBootArchiveToJarOpt); import MstgAst
import MstgBridge (fromJstgDoc); import MstgCodec (utf8ToString); import MstgEval (EvalValue(..), evalModule)
import MstgLint (LintError(..)); import MstgOpt
die m = hPutStrLn stderr m >> exitFailure; need c m = if c then pure () else die m
g n = MstgIdent (Just "test") (Just "W297") "v" n Nothing Nothing; l n o = localIdent n o
intR = MstgRep "int"; liftR = MstgRep "lifted"; intB n o = MstgBinder (l n o) [intR] Nothing
litI n = MLitArg (NumberLit "int" (show (n :: Integer))); litE n = MLit (NumberLit "int" (show (n :: Integer)))
seqInt rhs b body = MCase rhs b (MPrimAlt intR) [MstgAlt MDefaultAlt [] body]; op n a b = MOp (MPrimOp n) [a, b] [intR] Nothing
modOf items = MstgModule "test" "W297" "jvm25" "3.0" [] [] [] [] [] items
funBind ident args body = MstgBind (MstgBinder ident [intR] (Just False)) (MClosure "reentrant" "current" [] args body (Just [intR]) Nothing)
entryOf e = modOf [MBindGroup False [funBind (g "main") [] e]]; runD mm = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm
nB = intB "n" 10; aB = intB "a" 11; scrB = intB "scr" 12; n1B = intB "n1" 13; a1B = intB "a1" 14; sumId = g "sumTo"; kSum = g "kSum"
sumBody = MCase (MVar (binderIdent nB)) scrB (MPrimAlt intR) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (binderIdent aB)), MstgAlt MDefaultAlt [] (seqInt (op "-#" (MVarArg (binderIdent nB)) (litI 1)) n1B (seqInt (op "+#" (MVarArg (binderIdent aB)) (MVarArg (binderIdent nB))) a1B (MApp sumId [MVarArg (binderIdent n1B), MVarArg (binderIdent a1B)])))]
sumMod = modOf [MBindGroup True [funBind sumId [nB, aB] sumBody, funBind kSum [] (MApp sumId [litI 100, litI 0])]]
qB = intB "q" 20; rB = intB "r" 21
dmMod = entryOf (seqInt (op "quotInt#" (litI 100) (litI 7)) qB (seqInt (op "remInt#" (litI 100) (litI 7)) rB (op "+#" (MVarArg (binderIdent qB)) (MVarArg (binderIdent rB)))))
twiceId = g "twice"; kHof = g "kHof"; xB = intB "x" 30; fB = MstgBinder (l "f" 31) [liftR] Nothing; tB = intB "t" 32
twiceBody = seqInt (MApp (binderIdent fB) [MVarArg (binderIdent xB)]) tB (MApp (binderIdent fB) [MVarArg (binderIdent tB)])
incLocalId = l "inc" 33
localInc = MstgBind (MstgBinder incLocalId [intR] Nothing) (MClosure "reentrant" "current" [] [xB] (op "+#" (MVarArg (binderIdent xB)) (litI 1)) (Just [intR]) Nothing)
hofMod = modOf [MBindGroup True [funBind twiceId [fB, xB] twiceBody, funBind kHof [] (MLet False [localInc] (MApp twiceId [MVarArg incLocalId, litI 10]))]]
wideMod = modOf [MBindGroup True [MstgBind (MstgBinder (g "wide") (replicate 9 intR) (Just False)) (MClosure "reentrant" "current" [] [intB "x" 40] (MApp (g "wide") [litI 1]) (Just (replicate 9 intR)) Nothing)]]
xxB = intB "xx" 50; shadowBody = MLet False [MstgBind xxB (MThunk (litE 7))] (MLet False [MstgBind xxB (MThunk (litE 9))] (MVar (binderIdent xxB)))
primLitBody = op "+#" (litI 1) (MLitArg (NumberLit "word64" "2")); badPass = MstgPass "bad" (\_ _ -> entryOf shadowBody)
needEval mm entry want = case (evalModule mm entry [], runD mm) of
  (Right (VInt a), Right out) | a == want -> case evalModule out entry [] of { Right (VInt b) | b == want -> pure (); other -> die ("eval-opt " ++ show other) }
  other -> die ("eval-raw " ++ show other)
posChecks = do
  needEval sumMod kSum 5050; putStrLn "SUM-EVAL-OK"; needEval hofMod kHof 12; putStrLn "HOF-OK"
  case runD dmMod of { Left e -> die ("dm-left " ++ show e); Right out -> need (evalModule out (g "main") [] == Right (VInt 16) && not ("quotInt#" `isInfixOf` show out)) "dm" >> putStrLn "DIVMOD-FOLD-OK" }
  case runD sumMod of { Left e -> die ("sum-left " ++ show e); Right out -> need ("MPureRecCall" `isInfixOf` show out || "MDirectCall" `isInfixOf` show out) "sum-nosat" >> putStrLn "SAT-TAIL-OK" }
negChecks = do
  case runD (entryOf shadowBody) of { Left e -> need ("shadows" `isInfixOf` show e) "neg-shadow" >> putStrLn "NEG-SHADOW-OK"; Right _ -> die "shadow-accepted" }
  case runD (entryOf primLitBody) of { Left e -> need ("primop literal operand types disagree" `isInfixOf` show e) "neg-prim" >> putStrLn "NEG-PRIMLIT-OK"; Right _ -> die "primlit-accepted" }
  case runMstgPipeline (defaultOptEnv jvm25Profile) [badPass] (entryOf (litE 42)) of { Left e -> need ("shadows" `isInfixOf` show e) "neg-badpass" >> putStrLn "NEG-BADPASS-OK"; Right _ -> die "badpass-accepted" }
loadMod path = do
  bytes <- BS.readFile path
  case do text <- utf8ToString bytes; val <- parseJson text; readAstDocWithEnvelope bootArchiveAstEnvelope val of
    Left e -> die ("parse " ++ path ++ ": " ++ e)
    Right doc -> case fromJstgDoc jvm25Profile doc of
      Left e -> die ("lift " ++ path ++ ": " ++ e)
      Right mm -> return mm
bootChecks dir = do
  entries <- listDirectory dir
  let paths = sort [dir </> e | e <- entries, ".jstg.json" `isSuffixOf` e]
  mods <- mapM loadMod paths
  let results = map (\mm -> (mstgName mm, runD mm)) mods; clean = [out | (_, Right out) <- results]
      introduced = [n | (n, Left errs) <- results, not (all (isPrefixOf "input:") (map lintScope errs))]
  need (null introduced) ("introduced-lint " ++ show (take 3 introduced)) >> need (not (null clean)) "no-clean-modules"
  putStrLn ("BOOT207 total=" ++ show (length results) ++ " clean=" ++ show (length clean) ++ " inputdirty=" ++ show (length results - length clean - length introduced))
  jarResults <- mapM (\mm -> return (mm, compileBootArchiveToJarOpt [mm])) clean
  let jarOk = length [1 :: Int | (_, Right _) <- jarResults]
      sizeRefused = [e | (_, Left e) <- jarResults, "method code exceeds 65535 bytes" `isInfixOf` e]
      jarBad = [e | (_, Left e) <- jarResults, not ("method code exceeds 65535 bytes" `isInfixOf` e)]
  need (null jarBad) ("jaropt-unexpected " ++ show (take 2 jarBad)) >> need (jarOk > 0) "no-jar-modules"
  putStrLn ("JAROPT-OK modules=" ++ show jarOk ++ " refused=" ++ show (length sizeRefused))
main = getArgs >>= \args -> case args of
  ["reg"] -> case runMstgPipeline (defaultOptEnv jvm25Profile) [passWorkerTier] wideMod of { Left e -> die ("reg-left " ++ show e); Right out -> need (not ("MPureRecCall" `isInfixOf` show out)) "reg-pureRec" >> putStrLn "REG-WIDE-LANE-OK" }
  ["pos"] -> posChecks; ["neg"] -> negChecks; ["boot", dir] -> bootChecks dir; _ -> die "usage"
'''
JAVA = """import java.nio.file.*;
public class ReceiptProbe { public static void main(String[] a) throws Exception { String s = Files.readString(Path.of(a[0])); int ok = 0;
for (String t : new String[]{"REG-WIDE-LANE-OK","SUM-EVAL-OK","SAT-TAIL-OK","DIVMOD-FOLD-OK","HOF-OK","NEG-SHADOW-OK","NEG-PRIMLIT-OK","NEG-BADPASS-OK","BOOT207","JAROPT-OK"}) { if (!s.contains(t)) throw new AssertionError("missing " + t); ok++; } System.out.println("JAVA-OK " + ok); } }
"""
def run(cmd, cwd, timeout=300): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def ghc_candidates() -> list[str]:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); stock = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    return list(dict.fromkeys([x for x in [os.environ.get("PINNED_GHC"), hits[-1] if hits else "", stock[-1] if stock else "", shutil.which("ghc") or ""] if x]))
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def find_boot_docs() -> Path | None:
    cands = (ROOT / ".build/demo-bootlib/docs", Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/demo-bootlib/docs"))
    return next((c for c in cands if c.is_dir() and len(list(c.glob("*.jstg.json"))) == 207), None)
def build_harness() -> Path:
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    dirs = ["native-hs/mstg", "native-hs/clr", "native-hs/jstg", "native-hs/driver", "native-hs/codegen", "native-hs/llvm", "native-hs/wasmgc"]
    pkgs = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"; env["LIBRARY_PATH"] = (sdk + os.pathsep + env.get("LIBRARY_PATH", "")) if Path(sdk).is_dir() else env.get("LIBRARY_PATH", ""); errs = ""
    for ghc in ghc_candidates():
        cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-hide-all-packages", *pkgs, *[f"-i{ROOT / d}" for d in dirs], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
        proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
        if proc.returncode == 0 and BIN.is_file(): (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
        errs = (proc.stdout + proc.stderr)[-1500:]
    raise AssertionError(f"all ghc candidates failed, last: {errs}")
class MstgOpt207TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w297-e01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.out = {m: run([str(cls.bin), m], cls.work, timeout=600) for m in ("reg", "pos", "neg")}; cls.boot_docs = find_boot_docs()
        if cls.boot_docs is not None: cls.out["boot"] = run([str(cls.bin), "boot", str(cls.boot_docs)], cls.work, timeout=1800)
    def check(self, mode, *tokens):
        p = self.out[mode]; self.assertEqual(p.returncode, 0, p.stderr[-1500:] + p.stdout[-500:])
        for t in tokens: self.assertIn(t, p.stdout)
    def test_regression_wide_lane_worker_tier(self) -> None:
        self.check("reg", "REG-WIDE-LANE-OK")  # pre-fix: Left "recursive call result lanes exceed target budget"
    def test_positive_kernels_and_boot207_jar(self) -> None:
        self.check("pos", "SUM-EVAL-OK", "SAT-TAIL-OK", "DIVMOD-FOLD-OK", "HOF-OK"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        if self.boot_docs is None: self.skipTest("demo-bootlib docs absent")
        self.check("boot", "BOOT207")
        m = re.search(r"BOOT207 total=(\d+) clean=(\d+) inputdirty=(\d+)", self.out["boot"].stdout); self.assertIsNotNone(m)
        total, clean, dirty = (int(x) for x in m.groups()); self.assertEqual((total, clean + dirty), (207, 207))
        mj = re.search(r"JAROPT-OK modules=(\d+) refused=(\d+)", self.out["boot"].stdout); self.assertIsNotNone(mj); self.assertEqual(int(mj.group(1)) + int(mj.group(2)), clean); self.assertGreater(int(mj.group(1)), 0)
        receipt = self.work / "receipt.txt"; receipt.write_text("\n".join(p.stdout for p in self.out.values()), encoding="utf-8")
        src = self.work / "ReceiptProbe.java"; src.write_text(JAVA, encoding="utf-8"); cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ReceiptProbe", str(receipt)], self.work, timeout=120); self.assertEqual((out.returncode, out.stdout.strip()), (0, "JAVA-OK 10"), out.stderr[-1000:])
    def test_negative_fail_closed(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140); self.check("neg", "NEG-SHADOW-OK", "NEG-PRIMLIT-OK", "NEG-BADPASS-OK")
if __name__ == "__main__": unittest.main()
