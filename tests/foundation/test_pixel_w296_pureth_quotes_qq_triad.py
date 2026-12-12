#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w296-p02): PureTH quotes/qq/splice refusals.

Regression: splices in view-pattern function position were never
expanded, non-integer splices ($(varE ..), qq007 shape) and custom
quasiquoters ([pq|..|], T13688 aQuoter shape) refused as
``unsupported``/``unknown quasi-quoter`` instead of deferring to the
frontend TH evaluator, and prefix/UInfixE/case-var integer splices
failed to lower. Positive (+): those shapes expand or evaluate.
Negative (-): impure splice/quasi bodies and over-deep patterns
still fail closed. A Java harness (cached_javac) runs the Haskell
probe binary, which is built -Wall -Werror.
"""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
PROBE = r'''
{-# LANGUAGE GHC2021 #-}
module Main (main) where
import PureThAst
import PureThBcoV2Eval
import PureThParser (SpliceUnit (..))
n :: String -> Name
n s = mkNameQ Nothing s
must :: Bool -> String -> IO ()
must ok w = if ok then pure () else error w
main :: IO ()
main = do
  let mul a b = InfixE (Just (LitE (IntegerL a))) (VarE (n "*")) (Just (LitE (IntegerL b)))
      vp = LamE [ViewP (SpliceE UntypedSplice "$" (mul 6 7)) (VarP (n "x"))] (VarE (n "x"))
  case expandExp defaultEvalConfig vp of
    Right (LamE [ViewP (LitE (IntegerL 42)) _] _) -> pure ()
    other -> error ("regression viewpat: " ++ show other)
  let sp = SpliceE UntypedSplice "$" (AppE (VarE (n "varE")) (AppE (VarE (n "mkName")) (LitE (StringL "x"))))
  case expandExp defaultEvalConfig sp of
    Right (SpliceE _ _ p) -> must (renderExp p == "(varE (mkName \"x\"))") "defer payload"
    other -> error ("regression defer-splice: " ++ show other)
  case expandExp defaultEvalConfig (QuasiE "pq" "blah") of
    Right (QuasiE "pq" "blah") -> pure ()
    other -> error ("regression custom-quasi: " ++ show other)
  case expandUnitPat (UnitQuotePat (ViewP (SpliceE UntypedSplice "$" (LitE (IntegerL 3))) (VarP (n "x")))) of
    Right (ViewP (LitE (IntegerL 3)) _) -> pure ()
    other -> error ("regression unitpat: " ++ show other)
  must (evalSpliceInt defaultEvalConfig (AppE (AppE (VarE (n "quot")) (LitE (IntegerL 10))) (LitE (IntegerL 3))) == Right 3) "prefix quot"
  must (evalSpliceInt defaultEvalConfig (UInfixE (LitE (IntegerL 6)) (VarE (n "*")) (LitE (IntegerL 7))) == Right 42) "uinfix"
  must (evalSpliceInt defaultEvalConfig (CaseE (LitE (IntegerL 5)) [Match (VarP (n "y")) (NormalB (InfixE (Just (VarE (n "y"))) (VarE (n "+")) (Just (LitE (IntegerL 1))))) []]) == Right 6) "case var"
  must (evalSpliceInt defaultEvalConfig (mul 6 7) == Right 42) "plain mul"
  case expandExp defaultEvalConfig (SpliceE UntypedSplice "$" (AppE (VarE (n "runIO")) (VarE (n "x")))) of
    Left e -> must ("impurity gate refused" `elem` [e] || "refused" `isInfixOf'` e) "neg runio kind"
    Right v -> error ("negative runio admitted: " ++ show v)
  case expandExp defaultEvalConfig (QuasiE "pq" "runIO x") of
    Left _ -> pure ()
    Right v -> error ("negative quasi admitted: " ++ show v)
  let deep = TupP [TupP [TupP [VarP (n "x")]]]
  case expandPat (defaultEvalConfig { ecMaxDepth = 2 }) deep of
    Left e -> must ("depth" `isInfixOf'` e) "neg deep kind"
    Right v -> error ("negative deep admitted: " ++ show v)
  putStrLn "W296_PURETH_OK"
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' a b = any (\k -> a == take (length a) (drop k b)) [0 .. length b]
'''
JAVA = r'''
public final class W296PureThProbe {
  public static void main(String[] a) throws Exception {
    var p = new ProcessBuilder(a).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    if (rc != 0 || !out.contains("W296_PURETH_OK")) throw new AssertionError("rc=" + rc + " out=" + out);
    System.out.println("W296_JAVA_OK");
  }
}
'''
def _ghcs() -> list[str]:
    out = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc"), reverse=True)[:2]
    w = shutil.which("ghc"); return out + ([w] if w else [])
def _build_probe(td: Path) -> Path:
    src = td / "Probe.hs"; src.write_text(PROBE)
    exe = td / "probe"; obj = td / "obj"
    pkgs = ["-hide-all-packages", "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "directory", "-package",
            "filepath", "-package", "process"]
    incs = ["-inative-hs/mstg", "-inative-hs/codegen", "-inative-hs/jstg"]
    last = ""
    for ghc in _ghcs():
        r = subprocess.run([ghc, "-O1", "-Wall", "-Werror", "-threaded", *pkgs, *incs,
                            str(src), "-outputdir", str(obj), "-o", str(exe)],
                           cwd=ROOT, capture_output=True, text=True, timeout=600)
        if r.returncode == 0 and exe.exists(): return exe
        last = r.stderr[-2000:]
    raise AssertionError(f"probe build failed under all GHCs: {last}")
class PureThQuotesQqTriad(unittest.TestCase):
    def test_probe_triad(self) -> None:
        if not _ghcs(): self.skipTest("no GHC 9.14/system ghc available")
        with tempfile.TemporaryDirectory() as td_s:
            td = Path(td_s); exe = _build_probe(td)
            if shutil.which("javac") and shutil.which("java"):
                jsrc = td / "W296PureThProbe.java"; jsrc.write_text(JAVA)
                classes = cached_javac([jsrc], classpath=[])
                run = subprocess.run([shutil.which("java"), "-cp", str(classes),
                                      "W296PureThProbe", str(exe)],
                                     capture_output=True, text=True, timeout=300)
                self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
                self.assertIn("W296_JAVA_OK", run.stdout)
            else:
                run = subprocess.run([str(exe)], capture_output=True, text=True, timeout=300)
                self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
                self.assertIn("W296_PURETH_OK", run.stdout)
    def test_source_pins(self) -> None:
        src = (ROOT / "native-hs/mstg/PureThBcoV2Eval.hs").read_text()
        for name in ("expandPat", "patDepth", "UnsupportedExp _", "QuoteE QuoteExp raw"):
            self.assertIn(name, src)
if __name__ == "__main__":
    unittest.main()
