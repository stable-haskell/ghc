#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W287 triad (INV-QUAL-007): MstgOpt/PhasePipeline STG lint alignment.

Regression: an MSTG closure using an enclosing local without declaring it
free passed MstgLint clean (lintErrors == []) -- captureErr closedness in
PhaseLinter['s STG lint had no MSTG counterpart, so a dropped capture
reached backends silently. Positive: declared captures pass every
boundary, refreshFrees/lambdaLift keep modules FV-closed, defaultPipeline
order is exact, installToDos honours request order, runToDosLinted passes
clean STG. Negative: FV-open input refused at the input boundary,
malformed (shadowing) input refused even with envLint off, duplicate
installed pass names refused, a sabotage pass refused post-pass."""
from __future__ import annotations
import glob, io, os, shutil, subprocess, tarfile, tempfile, unittest
from pathlib import Path
import sys; sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
PROBE = r"""module Main where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import MstgAst
import MstgLint (LintError (..), lintErrors, malformedBinderInput)
import MstgOpt (MstgOptEnv (..), defaultOptEnv, defaultPipeline, passLambdaLift, passName, passPeephole, runMstgPipeline)
import MstgOptGeneral (fvClosedErrors, refreshFrees)
import PhaseIrs
import PhaseLinter (stgLint)
import PhasePipeline (IrToDo (..), installToDos, runToDosLinted)
import System.Exit (exitFailure)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref n ok d = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W287 " ++ n ++ if ok then " PASS" else " FAIL " ++ take 160 d)
gI :: String -> MstgIdent; gI n = MstgIdent (Just "u") (Just "M") "v" n Nothing Nothing
lB :: String -> Integer -> MstgBinder; lB n o = MstgBinder (localIdent n o) [] Nothing
gB :: String -> MstgBinder; gB n = MstgBinder (gI n) [] Nothing
xI, yI, zI :: MstgIdent; xI = localIdent "x" 1; yI = localIdent "y" 2; zI = localIdent "z" 3
mkMod :: [MstgIdent] -> MstgModule
mkMod innerFree = MstgModule "u" "M" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (gB "f") (MClosure "reentrant" "current" [] [lB "x" 1]
    (MLet False [MstgBind (lB "y" 2) (MClosure "reentrant" "current" innerFree [lB "z" 3] (MVar xI) Nothing Nothing)] (MVar yI)) Nothing Nothing)]]
shadowMod :: MstgModule
shadowMod = MstgModule "u" "M" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (gB "f") (MClosure "reentrant" "current" [] [lB "x" 1]
    (MLet False [MstgBind (lB "x" 1) (MThunk (MVar xI))] (MVar xI)) Nothing Nothing)]]
sid :: String -> Int -> StgId; sid n k = StgId n (Unique "v" k) (TyConApp intTyCon []) [LiftedRep] stdIdInfo
goodStg, badStg :: StgModule
goodStg = StgModule "W287" [] [StgNonRec (sid "f" 9) (StgFun (ClosureInfo ReEntrant [] [LiftedRep]) [sid "a" 1] (SVar (sid "a" 1)))]
badStg = StgModule "W287" [] [StgNonRec (sid "f" 9) (StgFun (ClosureInfo ReEntrant [] [LiftedRep]) [sid "a" 1] (SVar (sid "b" 2)))]
isLeft :: Either a b -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
main :: IO ()
main = do
  ref <- newIORef (0 :: Int); let env = defaultOptEnv jvm25Profile; open' = mkMod []; closed = mkMod [xI]
  report ref "r-open-lint-clean" (lintErrors open' == []) (show (lintErrors open'))
  report ref "r-fv-open-errors" (not (null (fvClosedErrors open')) && any ("uncaptured free var" `isInfixOf`) (fvClosedErrors open')) (show (fvClosedErrors open'))
  case runMstgPipeline env [] open' of
    Left errs -> report ref "r-pipeline-refuses-open" (any (\e -> ":fv-closed" `isInfixOf` lintScope e) errs) (show errs)
    Right _ -> report ref "r-pipeline-refuses-open" False "accepted FV-open module"
  report ref "p-closed-clean" (null (fvClosedErrors closed) && lintErrors closed == []) (show (fvClosedErrors closed))
  report ref "p-pipeline-closed-ok" (not (isLeft (runMstgPipeline env [passPeephole] closed))) "pipeline refused closed module"
  report ref "p-refresh-repairs" (null (fvClosedErrors (refreshFrees open'))) (show (fvClosedErrors (refreshFrees open')))
  case runMstgPipeline env [passLambdaLift] closed of
    Right m -> report ref "p-lambdalift-closed" (null (fvClosedErrors m)) (show (fvClosedErrors m))
    Left errs -> report ref "p-lambdalift-closed" False (show errs)
  let envOff = env {envLint = False}
  report ref "n-malformed-lint-off" (malformedBinderInput shadowMod && isLeft (runMstgPipeline envOff [passPeephole] shadowMod)) "accepted shadowing with lint off"
  let want = ["peephole","arith-reassoc","strength-reduce","float-out-dead-arm","local-cse","strict-primop-cse-join-float-in","single-entry-selector","virtual-con","nullary-join-inline","lambda-lift","contify","strict-fusion","tmc","worker-tier","general-worker-tier","strict-worker-wrapper","spec-constr","peephole","arith-reassoc","peephole","charge-coalesce"]
  report ref "p-pipeline-order-exact" (map passName defaultPipeline == want) (show (map passName defaultPipeline))
  case installToDos ["b", "a"] [IrToDo "a" id, IrToDo "b" id] of
    Right ps -> report ref "p-install-order" (map todoName ps == ["b", "a"]) (show (map todoName ps))
    Left e -> report ref "p-install-order" False e
  case installToDos ["a"] [IrToDo "a" id, IrToDo "a" id] of
    Left e -> report ref "n-install-duplicate" ("duplicate" `isInfixOf` e) e
    Right _ -> report ref "n-install-duplicate" False "accepted duplicate installed pass"
  report ref "p-linted-ok" (runToDosLinted stgLint [IrToDo "id" id] goodStg == Right goodStg) (show (runToDosLinted stgLint [IrToDo "id" id] goodStg))
  case runToDosLinted stgLint [IrToDo "sabotage" (\_ -> badStg)] goodStg of
    Left e -> report ref "n-linted-sabotage" ("sabotage" `isInfixOf` e && "uncaptured free var" `isInfixOf` e) e
    Right _ -> report ref "n-linted-sabotage" False "accepted uncaptured STG pass output"
  fails <- readIORef ref; putStrLn ("W287 SUMMARY failures=" ++ show fails); unless (fails == 0) exitFailure
"""
EXPECTED = ["r-open-lint-clean", "r-fv-open-errors", "r-pipeline-refuses-open", "p-closed-clean", "p-pipeline-closed-ok", "p-refresh-repairs", "p-lambdalift-closed", "n-malformed-lint-off", "p-pipeline-order-exact", "p-install-order", "n-install-duplicate", "p-linted-ok", "n-linted-sabotage"]
JAVA_SRC = "public final class W287Probe { public static int answer() { return 42; } }\n"
def find_ghc() -> str:
    e = os.environ.get("PINNED_GHC914", "")
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return e if e and Path(e).is_file() else (hits[-1] if hits else shutil.which("ghc") or "")
def _run(cmd, cwd, timeout=1200):
    return subprocess.run(cmd, cwd=str(cwd), text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/mstg/MstgOptGeneral.hs", ("fvClosedErrors", "uncaptured free var", "refreshFrees lifted")), ("native-hs/mstg/MstgOpt.hs", ("fv-closed", "malformedBinderInput")), ("native-hs/mstg/PhasePipeline.hs", ("runToDosLinted", "duplicate installed pass"))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w287g02-")); cls.obj = ROOT / ".build/w287g02/obj"; cls.bin = ROOT / ".build/w287g02/bin/probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W287Probe.hs"; probe.write_text(PROBE, encoding="utf-8")
        js = cls.tmp / "W287Probe.java"; js.write_text(JAVA_SRC, encoding="utf-8"); cls.vdir = cached_javac([js])
        cls.ghc = find_ghc(); env = dict(os.environ)
        pkgs = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/clr", "native-hs/codegen", "native-hs/llvm", "native-hs/wasmgc"], cwd=str(ROOT), capture_output=True, timeout=120)
        with tarfile.open(fileobj=io.BytesIO(arc.stdout), mode="r:") as tf: tf.extractall(cls.tmp)
        incs = [f"-i{ROOT / 'native-hs/mstg'}"] + [f"-i{cls.tmp / d}" for d in ("native-hs/jstg", "native-hs/clr", "native-hs/codegen", "native-hs/llvm", "native-hs/wasmgc")]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *incs, "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], ROOT) if cls.ghc else None
        cls.out = _run([str(cls.bin)], ROOT, 300).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue((self.vdir / "W287Probe.class").is_file(), "cached_javac produced no class")
        self.assertEqual(self.build.returncode, 0, msg=(self.build.stderr + self.build.stdout)[-12000:])
        self.assertIn("W287 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W287 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
