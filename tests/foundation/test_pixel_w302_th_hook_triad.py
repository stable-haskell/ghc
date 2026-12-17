#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w302-02): StgToMstgThHook unit/splice parity.

Regression: SI34-shaped sources (TemplateHaskellQuotes only) were
invisible to thNeededForSource; the reify env reset per module/splice
so staged names (SI34M1->SI34M2, OneShotTH splice decls) could not be
reified later; T10279-shaped source-package unit-ids (rts-1.0.3,
ghc-internal-9.1300.0) never resolved to the real unit (rts,
ghc-internal). Positive (+): detection, unit resolution, cross-module
and post-splice reify succeed. Negative (-): unknown units/names and
blank ids fail closed (Nothing / Left), never a guessed match.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
PROBE = r'''
{-# LANGUAGE GHC2021 #-}
module Main (main) where
import Data.List (isInfixOf)
import StgToMstgThHook
must :: Bool -> String -> IO ()
must ok w = if ok then pure () else error w
main :: IO ()
main = do
  let quotes = "{-# LANGUAGE TemplateHaskellQuotes, ImplicitStagePersistence #-}\nmodule SI34M1 where\n"
  must (thNeededForSource quotes) "regression quotes-needed"
  must (hasTemplateHaskellQuotes quotes) "regression has-quotes"
  must (not (hasTemplateHaskell quotes)) "quotes is not plain TH"
  must (sourcePackageName "rts-1.0.3" == "rts") "pkg rts"
  must (sourcePackageName "ghc-internal-9.1300.0" == "ghc-internal") "pkg ghc-internal"
  must (sourcePackageName "rts" == "rts") "pkg bare"
  must (resolveUnitId "rts-1.0.3" ["rts-1.0.3-threaded-debug","rts-1.0.3-nonthreaded-debug","rts"] == Just "rts") "unit rts"
  must (resolveUnitId "ghc-internal-9.1300.0" ["ghc-internal"] == Just "ghc-internal") "unit ghc-internal"
  must (resolveUnitId "rts-1.0.3" [] == Nothing) "neg unit no candidates"
  must (resolveUnitId "bogus-9.9" ["rts"] == Nothing) "neg unit unknown pkg"
  must (resolveUnitId "" ["rts"] == Nothing) "neg unit blank"
  let m1 = unlines ["{-# LANGUAGE TemplateHaskellQuotes #-}", "module SI34M1 where",
          "-- @pureth-decs data T = MkT Int"]
      m2 = unlines ["{-# LANGUAGE TemplateHaskellQuotes #-}", "module SI34M2 where",
          "-- @pureth-reify T", "-- @pureth-reify rts-1.0.3.T"]
  case runThHookOnSources defaultThPolicy emptyThHookState [("SI34M1", m1), ("SI34M2", m2)] of
    (Right ms, _) -> must (any ("MkT" `isInfixOf`) (concatMap (map snd . thmExpanded) ms)) "cross-module reify"
    (Left e, _) -> error ("regression cross-module: " ++ renderThHookError e)
  let one = unlines ["{-# LANGUAGE TemplateHaskell #-}", "module OneShotTH where",
          "-- @pureth-splice $(6 * 7)", "-- @pureth-reify spliceL3"]
  case runThHookOnSource defaultThPolicy emptyThHookState "OneShotTH" one of
    (Right _, _) -> pure ()
    (Left e, _) -> error ("regression oneshot staged reify: " ++ renderThHookError e)
  let bad = "-- @pureth-reify NoSuchName\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Bad" bad of
    (Left _, _) -> pure ()
    (Right _, _) -> error "negative unknown reify admitted"
  putStrLn "W302_TH_HOOK_OK"
'''
JAVA = r'''
public final class W302ThHookProbe {
  public static void main(String[] a) throws Exception {
    var p = new ProcessBuilder(a).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    if (rc != 0 || !out.contains("W302_TH_HOOK_OK")) throw new AssertionError("rc=" + rc + " out=" + out);
    System.out.println("W302_JAVA_OK");
  }
}
'''
def _ghcs() -> list[str]:
    w = shutil.which("ghc-9.14.1") or shutil.which("ghc")
    return [w] if w else sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc"), reverse=True)[:1]
def _build_probe(td: Path) -> Path:
    src = td / "Probe.hs"; src.write_text(PROBE)
    exe = td / "probe"; obj = td / "obj"
    pkgs = ["-hide-all-packages", "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "directory", "-package", "filepath"]
    incs = ["-inative-hs/mstg", "-inative-hs/codegen", "-inative-hs/jstg"]
    last = ""
    for ghc in _ghcs():
        r = subprocess.run([ghc, "-O1", "-Wall", "-Werror", "-threaded", *pkgs, *incs,
                            str(src), "-outputdir", str(obj), "-o", str(exe)],
                           cwd=ROOT, capture_output=True, text=True, timeout=600)
        if r.returncode == 0 and exe.exists(): return exe
        last = r.stderr[-2000:]
    raise AssertionError(f"probe build failed: {last}")
class ThHookTriad(unittest.TestCase):
    def test_probe_triad(self) -> None:
        if not _ghcs(): self.skipTest("no GHC 9.14 available")
        with tempfile.TemporaryDirectory() as td_s:
            td = Path(td_s); exe = _build_probe(td)
            if shutil.which("javac") and shutil.which("java"):
                jsrc = td / "W302ThHookProbe.java"; jsrc.write_text(JAVA)
                classes = cached_javac([jsrc], classpath=[])
                env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
                run = subprocess.run([shutil.which("java"), "-cp", str(classes),
                                      "W302ThHookProbe", str(exe)], env=env,
                                     capture_output=True, text=True, timeout=300)
                self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
                self.assertIn("W302_JAVA_OK", run.stdout)
            else:
                run = subprocess.run([str(exe)], env={k: v for k, v in os.environ.items() if k != "GHCRTS"}, capture_output=True, text=True, timeout=300)
                self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
                self.assertIn("W302_TH_HOOK_OK", run.stdout)
    def test_source_pins(self) -> None:
        src = (ROOT / "native-hs/mstg/StgToMstgThHook.hs").read_text()
        for name in ("hasTemplateHaskellQuotes", "resolveUnitId", "mergeReifyEnv",
                     "runThHookOnSourceWithEnv", "thmEnv"):
            self.assertIn(name, src)
if __name__ == "__main__":
    unittest.main()
