#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w311 INV-QUAL-007 triad: bundle/capture/pipe audit (valid, fail-closed, regression)."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r'''
module Main (main) where
import BundleCliPath (runLegsCli)
import BundleCliVerify (bundleCliVerifySelfCheck, verifyLegsCli)
import Capture (CaptureState, captureCapped, captureKept, captureTotal, feedBytes, newCapture, validateCap, validateDrainBound)
import CompilerFrontendPipePolicy (frontendPipeFdReadRuleFor, matchesFrontendPipeFdPath)
import DriverBinding (readToolRecord)
import DriverBundle (Bundle (..), LegBuild (..), runBundle)
import DriverBundleAssembly (assembleBundle, driverBundleAssemblySelfCheck)
import DriverClosure (ClosureReceipt (..))
import DriverIncremental (IncrementalPlan (..))
import DriverIncrementalBuild (IncrementalBuild (..))
import InTreeMstgPipeline (DriverDiag (..), ExeReceipt (..), LinkReceipt (..), MstgInput (..), SelfCheckItem (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))
sample :: [MstgInput]
sample = [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]]
deps :: [(String, [String])]
deps = [("Main", ["LibA"])]
twoLegs :: [String]
twoLegs = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]
fresh :: String
fresh = case runLegsCli twoLegs sample deps ["Prelude"] of Just (Right l) -> l; _ -> ""
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
allSci :: [SelfCheckItem] -> Bool
allSci = all sciPassed
fedFull, fedExact :: CaptureState
fedFull = feedBytes (newCapture 3) [1, 2, 3, 4, 5]
fedExact = feedBytes (newCapture 5) [1, 2, 3, 4, 5]
jvmP, clrP :: UnifiedDriverPlan
jvmP = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrP = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
baseBundle :: Either DriverDiag Bundle
baseBundle = runBundle [(jvmP, Nothing), (clrP, Nothing)] sample deps ["Prelude"]
diagMsg :: Either DriverDiag a -> String
diagMsg = either ddMessage (const "ok")
fromBundle :: (Bundle -> String) -> String
fromBundle f = case baseBundle of Right b -> f b; Left d -> ddMessage d
dupBackendMsg :: String
dupBackendMsg = fromBundle (\b -> case bdLegs b of
  (j : l : _) -> diagMsg (assembleBundle b { bdLegs = [j, l { lbBackend = BackendJvm, lbBuild = (lbBuild l) { ibExe = forge (ibExe (lbBuild j)) } }] })
  _ -> "short")
  where forge e = e { erExecutable = "exe-target-jvm-3m1b.jar", erLink = (erLink e) { lrPackage = "target-jvm-3m1b.jar", lrHome = ["LibA", "Main", "LibB"] } }
setKey :: LegBuild -> LegBuild
setKey leg = leg { lbBuild = let b = lbBuild leg; p = ibPlan b in b { ibPlan = p { ipClosure = (ipClosure p) { crKey = "dupkey0123456789" } } } }
dupClosureMsg :: String
dupClosureMsg = fromBundle (\b -> diagMsg (assembleBundle b { bdLegs = map setKey (bdLegs b) }))
pos :: [(String, Bool)]
pos = [ ("capture-keeps-prefix", captureKept fedFull == [1, 2, 3] && captureTotal fedFull == 5)
  , ("exact-cap-not-capped", not (captureCapped fedExact))
  , ("pipe-bounds-accept", matchesFrontendPipeFdPath "/dev/fd/3" && matchesFrontendPipeFdPath "/dev/fd/4095")
  , ("verify-selfchecks", allSci bundleCliVerifySelfCheck)
  , ("assembly-selfchecks", allSci driverBundleAssemblySelfCheck) ]
neg :: [(String, Bool)]
neg = [ ("cap-below-one-refused", isLeft (validateCap 0) && isLeft (validateCap (-1)))
  , ("drain-negative-refused", isLeft (validateDrainBound (-1)))
  , ("pipe-rejects-noncanonical", not (any matchesFrontendPipeFdPath ["/dev/fd/2", "/dev/fd/4096", "/dev/fd/063", "/dev/fd/", "/dev/fd/3x", "/dev/fd/-3", "/dev/fd/+3", "/dev/fd/3 ", " /dev/fd/3", "/dev/fd/3\n"]))
  , ("pipe-rule-bounds", frontendPipeFdReadRuleFor 2 == Nothing && frontendPipeFdReadRuleFor 4096 == Nothing && frontendPipeFdReadRuleFor 63 == Just ["(allow file-read-data (regex #\"^/dev/fd/63$\"))"])
  , ("reformatted-claim-refused", verifyLegsCli twoLegs (" " ++ fresh ++ " ") sample deps ["Prelude"] == Just (Left "manifest: stale formatting"))
  , ("dup-backend-refused", dupBackendMsg == "assembly: legs share a backend")
  , ("dup-closure-refused", dupClosureMsg == "assembly: legs share a closure key") ]
reg :: [(String, Bool)]
reg = [ ("fresh-claim-verifies", verifyLegsCli twoLegs fresh sample deps ["Prelude"] == Just (Right ()))
  , ("stale-legs-named", verifyLegsCli twoLegs "manifest: legs=9 key=0 executables=x emitted=0 reused=0" sample deps ["Prelude"] == Just (Left "manifest: stale legs"))
  , ("malformed-claim-refused", verifyLegsCli twoLegs "manifest: legs=2" sample deps ["Prelude"] == Just (Left "manifest: malformed claimed line"))
  , ("feed-past-full-stable", captureKept (feedBytes fedFull [6, 7]) == [1, 2, 3] && captureTotal (feedBytes fedFull [6, 7]) == 7 && captureCapped fedFull) ]
ioChecks :: String -> IO [(String, Bool)]
ioChecks root = do
  good <- readToolRecord root "good.txt"
  spaced <- readToolRecord root "spaced.txt"
  plain <- readToolRecord root "plain.txt"
  bads <- mapM (readToolRecord root) ["../esc1.txt", "../../esc2.txt", "sub/good.txt", root ++ "/escabs.txt", "", ".."]
  blank2 <- readToolRecord root "blank2.txt"
  rootrec <- readToolRecord root "root.txt"
  return [ ("io-positive", good == Right "/abs/sup" && spaced == Right "/abs/with space/sup" && plain == Right "/abs/plain")
    , ("io-traversal-refused", all isLeft bads)
    , ("io-blankline-root-refused", isLeft blank2 && isLeft rootrec) ]
main :: IO ()
main = do
  (mode : root : _) <- getArgs
  io <- ioChecks root
  let checks = (case mode of "pos" -> pos; "neg" -> neg; _ -> reg) ++ io
      run (label, ok) = putStrLn ((if ok then "PASS " else "FAIL ") ++ label) >> pure ok
  results <- mapM run checks
  if and results then pure () else exitFailure
'''
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def ghc(): return os.environ.get("GHC") or shutil.which("ghc") or str(Path.home() / ".ghcup/bin/ghc-9.14.1")
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        base = Path(cls.tmp.name); cls.home = base / "home"
        rec = cls.home / "libexec" / "ghc-jvm"; rec.mkdir(parents=True)
        files = {rec / "good.txt": "/abs/sup\n", rec / "spaced.txt": "/abs/with space/sup\n", rec / "plain.txt": "/abs/plain", rec / "blank2.txt": "/abs/sup\n\n", rec / "root.txt": "/\n", cls.home / "libexec" / "esc1.txt": "/abs/escaped1\n", base / "esc2.txt": "/abs/escaped2\n", base / "escabs.txt": "/abs/escapedabs\n"}
        for path, text in files.items(): path.write_text(text)
        (base / "Probe.hs").write_text(PROBE); cls.bin = base / "probe"
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        pkgs = sum((["-package", x] for x in ["base", "containers", "directory", "filepath", "text", "bytestring", "unix", "ghc"]), [])
        incs = ["-i" + str(ROOT / d) for d in ["native-hs/driver", "native-hs/jstg", "native-hs/ghcd", "native-hs/native-cli"]]
        cmd = [ghc(), "--make", *STRICT, "-hide-all-packages", *pkgs, *incs, "-outputdir", cls.tmp.name, str(base / "Probe.hs"), "-o", str(cls.bin)]
        r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=600, env=env)
        assert r.returncode == 0, r.stdout + r.stderr
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def run_mode(self, mode):
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        r = subprocess.run([str(self.bin), mode, str(self.home)], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertNotIn("FAIL", r.stdout)
    def test_positive(self): self.run_mode("pos")
    def test_negative(self): self.run_mode("neg")
    def test_regression(self): self.run_mode("reg")
    def test_no_hadrian_or_python_runtime(self):
        for f in ["BundleCliPath.hs", "BundleCliVerify.hs", "DriverBinding.hs", "DriverBundleAssembly.hs", "Capture.hs", "CompilerFrontendPipePolicy.hs"]:
            t = (ROOT / "native-hs/driver" / f).read_text()
            self.assertNotIn("hadrian", t.lower()); self.assertNotIn("python", t.lower())
if __name__ == "__main__": unittest.main()
