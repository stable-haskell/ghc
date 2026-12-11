#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g09: MstgOpt/PhasePipeline dead-let + FV triad.
Regression (pre-fix): Stg dead-chain needed one run per link (run1 /= run2);
stgShortTrivial left x dangling in case alts / let RHSs (uncaptured-xx lint).
Positive (+): MSTG lets converge multi-pass FV-closed; Stg live/shadow/local ok.
Negative (-): uncaptured closures refused by both linted pipelines."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w290-g09", ROOT / ".build/w290-g09/harness", ROOT / ".build/w290-g09/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgOpt.hs", "MstgOptGeneral.hs", "PhasePipeline.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import MstgAst
import MstgOpt
import PhaseIrs
import PhaseLinter (stgLint)
import PhasePipeline
die m = hPutStrLn stderr m >> exitFailure
need c m = if c then pure () else die m
g n = MstgIdent (Just "test") (Just "W290") "v" n Nothing Nothing
l n o = localIdent n o
intB n o = MstgBinder (l n o) [MstgRep "int"] Nothing
liftB n o = MstgBinder (l n o) [MstgRep "lifted"] Nothing
litI n = MLitArg (NumberLit "int" (show (n :: Integer))); litE n = MLit (NumberLit "int" (show (n :: Integer)))
entry b = MstgBind (MstgBinder (g "main") [MstgRep "int"] (Just False)) (MClosure "reentrant" "current" [] [] b Nothing Nothing)
modOfBody e = MstgModule "test" "W290" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [entry e]]
plus a b = MOp (MPrimOp "+#") [a, b] [MstgRep "int"] Nothing
has n m = ("miName = \"" ++ n ++ "\"") `isInfixOf` show m
runP e = runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole] (modOfBody e)
runD e = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline (modOfBody e)
chainBody = MLet True [MstgBind (intB "aa" 10) (MThunk (MVar (l "bb" 11))), MstgBind (intB "bb" 11) (MThunk (litE 7))] (litE 42)
liveBody = MLet True [MstgBind (intB "aa" 10) (MThunk (MVar (l "bb" 11))), MstgBind (intB "bb" 11) (MThunk (litE 7))] (MVar (l "aa" 10))
nestBody = MLet False [MstgBind (intB "bb" 11) (MThunk (litE 7))] (MLet False [MstgBind (intB "aa" 10) (MThunk (MVar (l "bb" 11)))] (litE 42))
staleBody = MLet True [MstgBind (intB "xx" 20) (MThunk (litE 7)), MstgBind (liftB "ff" 21) (MClosure "updatable" "current" [l "xx" 20] [intB "pp" 22] (litE 42) (Just [MstgRep "int"]) Nothing)] (MApp (l "ff" 21) [litI 1])
liveCapBody = MLet True [MstgBind (intB "xx" 20) (MThunk (litE 7)), MstgBind (liftB "ff" 21) (MClosure "updatable" "current" [l "xx" 20] [intB "pp" 22] (plus (MVarArg (l "pp" 22)) (MVarArg (l "xx" 20))) (Just [MstgRep "int"]) Nothing)] (MApp (l "ff" 21) [litI 1])
recDeadBody = MLet True [MstgBind (liftB "ff" 21) (MClosure "updatable" "current" [] [intB "pp" 22] (MApp (l "gg" 23) [MVarArg (l "pp" 22)]) (Just [MstgRep "int"]) Nothing), MstgBind (liftB "gg" 23) (MClosure "updatable" "current" [] [intB "qq" 24] (MApp (l "ff" 21) [MVarArg (l "qq" 24)]) (Just [MstgRep "int"]) Nothing)] (litE 42)
fvBadBody = MLet False [MstgBind (intB "xx" 20) (MThunk (litE 7))] (MLet False [MstgBind (liftB "ff" 21) (MClosure "updatable" "current" [] [intB "pp" 22] (MVar (l "xx" 20)) (Just [MstgRep "int"]) Nothing)] (MApp (l "ff" 21) [litI 1]))
sid n o = StgId n (Unique "v" o) (LitTy "int") [LiftedRep] stdIdInfo
sLit v = SLit (MachInt v IntRep)
sTB n o e = StgNonRec (sid n o) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) e)
sMain e = StgNonRec (sid "main" 3) (StgThunk (ClosureInfo Updatable [sid "yy" 30] [LiftedRep]) e)
yyBind = sTB "yy" 30 (sLit 7)
stgChainMod = StgModule "W290S" [] [sTB "bb" 11 (sLit 7), sTB "aa" 10 (SVar (sid "bb" 11)), sTB "main" 3 (sLit 42)]
stgLiveMod = StgModule "W290S" [] [sTB "bb" 11 (sLit 7), sTB "aa" 10 (SVar (sid "bb" 11)), sTB "main" 3 (SVar (sid "aa" 10))]
shortBody inner = SLet (StgNonRec (sid "xx" 31) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (sid "yy" 30)))) inner
stgShortCaseMod = StgModule "W290S" [] [yyBind, sMain (shortBody (SCase (SVar (sid "yy" 30)) (sid "scr" 32) [StgAlt DefaultAltCon [] (SVar (sid "xx" 31))]))]
stgShortLetMod = StgModule "W290S" [] [yyBind, sMain (shortBody (SLet (StgNonRec (sid "zz" 33) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (sid "xx" 31)))) (SVar (sid "zz" 33))))]
stgShadowMod = StgModule "W290S" [] [yyBind, sMain (shortBody (SLet (StgNonRec (sid "xx" 35) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (sLit 99))) (SVar (sid "xx" 35))))]
rfBind = (sid "rf" 41, StgFun (ClosureInfo Updatable [] [LiftedRep]) [sid "pp" 43] (SApp (sid "rg" 42) [StgVarArg (sid "pp" 43)]))
rgBind = (sid "rg" 42, StgFun (ClosureInfo Updatable [] [LiftedRep]) [sid "qq" 44] (SApp (sid "rf" 41) [StgVarArg (sid "qq" 44)]))
localBody = SLet (StgNonRec (sid "deadx" 40) (StgThunk (ClosureInfo Updatable [sid "yy" 30] [LiftedRep]) (SVar (sid "yy" 30)))) (SLet (StgRec [rfBind, rgBind]) (SLet (StgNonRec (sid "livex" 45) (StgThunk (ClosureInfo Updatable [sid "yy" 30] [LiftedRep]) (SOp "plus" [StgVarArg (sid "yy" 30), StgLitArg (MachInt 1 IntRep)]))) (SVar (sid "livex" 45))))
stgLocalMod = StgModule "W290S" [] [yyBind, sMain localBody]
stgFvBadMod = StgModule "W290S" [] [yyBind, StgNonRec (sid "main" 3) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (sid "yy" 30)))]
shas n m = ("sidName = \"" ++ n ++ "\"") `isInfixOf` show m
mstgChecks = do
  case runP chainBody of Left e -> die ("chain-left " ++ show e); Right m -> need (not (has "aa" m) && not (has "bb" m)) "chain-kept" >> putStrLn "CHAIN-DEAD-GONE"
  case runP liveBody of Left e -> die ("live-left " ++ show e); Right m -> need (has "aa" m && has "bb" m) "live-dropped" >> putStrLn "LIVE-KEPT"
  case runP nestBody of Left e -> die ("nest-left " ++ show e); Right m -> need (not (has "aa" m) && not (has "bb" m)) "nest-kept" >> putStrLn "NEST-DEAD-GONE"
  case runP staleBody of Left e -> die ("stale-left " ++ show e); Right m -> need (not (has "xx" m)) "stale-kept" >> putStrLn "STALE-GONE"
  case runP liveCapBody of Left e -> die ("livecap-left " ++ show e); Right m -> need (has "xx" m && has "ff" m) "livecap-dropped" >> putStrLn "LIVE-CAP-KEPT"
  case runP recDeadBody of Left e -> die ("recdead-left " ++ show e); Right m -> need (not (has "ff" m) && not (has "gg" m)) "recdead-kept" >> putStrLn "REC-DEAD-GONE"
  case runD chainBody of Left e -> die ("idem1-left " ++ show e); Right m1 -> case runD' m1 of Left e -> die ("idem2-left " ++ show e); Right m2 -> need (m1 == m2 && null (fvClosedErrors m1)) "not-idem" >> putStrLn "IDEM-OK"
  where runD' m = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline m
stgChecks = do
  let s1 = runToDos stgToDos stgChainMod; s2 = runToDos stgToDos s1
  need (s1 == s2 && not (shas "aa" s1) && not (shas "bb" s1) && shas "main" s1) "stg-chain" >> putStrLn "STG-CHAIN-FIXPOINT"
  let l1 = runToDos stgToDos stgLiveMod
  need (shas "aa" l1 && shas "bb" l1 && null (stgLint l1)) "stg-live" >> putStrLn "STG-LIVE-KEPT"
  let c1 = runToDos stgToDos stgShortCaseMod
  need (null (stgLint c1) && not (shas "xx" c1)) "stg-shortcase" >> putStrLn "STG-SHORT-CASE-OK"
  let t1 = runToDos stgToDos stgShortLetMod
  need (null (stgLint t1) && not (shas "xx" t1)) "stg-shortlet" >> putStrLn "STG-SHORT-LET-OK"
  let h1 = runToDos stgToDos stgShadowMod
  need (null (stgLint h1) && shas "xx" h1) "stg-shadow" >> putStrLn "STG-SHADOW-OK"
  let d1 = runToDos stgToDos stgLocalMod
  need (null (stgLint d1) && not (shas "deadx" d1) && not (shas "rf" d1) && shas "livex" d1) "stg-local" >> putStrLn "STG-LOCAL-DEAD-OK"
main = getArgs >>= \args -> case args of
  ["mstg"] -> mstgChecks
  ["stg"] -> stgChecks
  ["mstg-neg"] -> need ("uncaptured" `isInfixOf` show (fvClosedErrors (modOfBody fvBadBody))) "fv-empty" >> (case runP fvBadBody of Left e -> need ("fv-closed" `isInfixOf` show e) "fv-not-closed" >> putStrLn "MSTG-FV-REJECTED"; Right _ -> die "fv-accepted")
  ["stg-neg"] -> case runToDosLinted stgLint stgToDos stgFvBadMod of Left e -> need ("uncaptured" `isInfixOf` e) "stg-neg-msg" >> putStrLn "STG-FV-REJECTED"; Right _ -> die "stg-accepted"
  _ -> die "usage"
'''
JAVA = """import java.nio.file.*; import java.util.*;
public class ReceiptProbe { public static void main(String[] a) throws Exception { String s = Files.readString(Path.of(a[0])); int ok = 0;
for (String t : new String[]{"CHAIN-DEAD-GONE","LIVE-KEPT","STALE-GONE","LIVE-CAP-KEPT","REC-DEAD-GONE","IDEM-OK","STG-CHAIN-FIXPOINT","STG-LIVE-KEPT","STG-SHORT-CASE-OK","STG-SHORT-LET-OK","STG-SHADOW-OK","STG-LOCAL-DEAD-OK","MSTG-FV-REJECTED","STG-FV-REJECTED"}) { if (!s.contains(t)) throw new AssertionError("missing " + t); ok++; } System.out.println("JAVA-OK " + ok); } }
"""
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    dirs = ["native-hs/mstg", "native-hs/clr", "native-hs/jstg", "native-hs/driver", "native-hs/codegen"]
    pkgs = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"; env["LIBRARY_PATH"] = (sdk + os.pathsep + env.get("LIBRARY_PATH", "")) if Path(sdk).is_dir() else env.get("LIBRARY_PATH", "")
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-hide-all-packages", *pkgs, *[f"-i{ROOT / d}" for d in dirs], "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class MstgOptPipelineTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-g09-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.out = {m: run([str(cls.bin), m], cls.work, timeout=300) for m in ("mstg", "stg", "mstg-neg", "stg-neg")}
    def check(self, mode, *tokens):
        p = self.out[mode]; self.assertEqual(p.returncode, 0, p.stderr[-1500:])
        for t in tokens: self.assertIn(t, p.stdout)
    def test_regression_stg_chain_fixpoint_and_short_trivial(self) -> None:
        self.check("stg", "STG-CHAIN-FIXPOINT", "STG-SHORT-CASE-OK", "STG-SHORT-LET-OK")  # pre-fix: run1/=run2, uncaptured xx
    def test_positive_mstg_multipass_fv_closed_and_stg_live(self) -> None:
        self.check("mstg", "CHAIN-DEAD-GONE", "NEST-DEAD-GONE", "REC-DEAD-GONE", "STALE-GONE", "IDEM-OK"); self.check("mstg", "LIVE-KEPT", "LIVE-CAP-KEPT"); self.check("stg", "STG-LIVE-KEPT", "STG-SHADOW-OK", "STG-LOCAL-DEAD-OK")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        receipt = self.work / "receipt.txt"; receipt.write_text("\n".join(p.stdout for p in self.out.values()), encoding="utf-8")
        src = self.work / "ReceiptProbe.java"; src.write_text(JAVA, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ReceiptProbe", str(receipt)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "JAVA-OK 14"), out.stderr[-1000:])
    def test_negative_fv_closed_refusals(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.check("mstg-neg", "MSTG-FV-REJECTED"); self.check("stg-neg", "STG-FV-REJECTED")
if __name__ == "__main__": unittest.main()
