#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 304 slot 01 triad: DriverClosure / DriverIncrementalBuild / CompilerPolicy.
Regression (failed pre-fix): forward home dependency reported as
"unresolved"; duplicate dep edges changed the unit key; unknown dep
edges were silently ignored; stale-unit order was misreported as a
stale interface hash; on Darwin /tmp (symlink to /private/tmp) TMPDIR
under a /private/tmp writable root was refused while a profile under
the /tmp alias of a writable root was accepted; duplicate PATH
entries were accepted; -O flags after ``--`` changed the opt tier.
Positive: deterministic closure, fresh verify, alias-aware withinRoot.
Negative: empty PATH entry, alias-duplicate path list, ``..`` profile,
stale receipt, forged tiered reuse all refuse fail-closed.
"""
from __future__ import annotations
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
STRICT = ["-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Wmissing-export-lists"]
HARNESS = r"""
module Main (main) where
import Data.Either (isLeft, isRight)
import System.Exit (exitFailure)
import CompilerPolicy
import DriverClosure
import DriverIncrementalBuild
import InTreeMstgPipeline (DriverDiag, MstgInput (..))
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))
chk :: String -> Bool -> IO Bool
chk n True = putStrLn ("[PASS] " ++ n) >> pure True
chk n False = putStrLn ("[FAIL] " ++ n) >> pure False
sample, rev :: [MstgInput]
sample = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
rev = [MstgInput "Main" ["main"], MstgInput "LibA" ["f", "g"]]
deps :: [(String, [String])]
deps = [("Main", ["LibA"])]
jvmJob, o2Job :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
o2Job = PlanCompileJob (CompilerJob BackendJvm ["-O2", "--make", "Foo.hs"])
closeIn :: [MstgInput] -> Either DriverDiag ClosureReceipt
closeIn ins = closeDriverPlan jvmJob ins deps ["Prelude"]
closeOr :: Either DriverDiag ClosureReceipt -> (ClosureReceipt -> Either String a) -> Either String a
closeOr (Left d) _ = Left (show d)
closeOr (Right c) f = f c
baseInputs, aliasInputs, dupPathInputs, emptyPathInputs :: StageInputs
baseInputs = StageInputs ["/nix/store/w304"] ["/private/tmp/w304/stage"]
  ["/usr/bin/env", "/usr/bin/sandbox-exec", "/nix/store/w304/ghc"]
  [("PATH", "/usr/bin:/bin"), ("LANG", "C"),
   ("HOME", "/private/tmp/w304/stage/home"), ("TMPDIR", "/private/tmp/w304/stage/tmp")]
aliasInputs = baseInputs { pinnedEnv =
  [("PATH", "/usr/bin:/bin"), ("LANG", "C"),
   ("HOME", "/tmp/w304/stage/home"), ("TMPDIR", "/tmp/w304/stage/tmp")] }
setPath :: String -> StageInputs -> StageInputs
setPath v i = i { pinnedEnv = [(k, if k == "PATH" then v else x) | (k, x) <- pinnedEnv i] }
dupPathInputs = setPath "/usr/bin:/usr/bin" baseInputs
emptyPathInputs = setPath "/usr/bin::/bin" baseInputs
tool :: [String]
tool = ["/nix/store/w304/ghc", "-c", "Foo.hs"]
profOk :: FilePath
profOk = "/private/tmp/w304/policy.sb"
main :: IO ()
main = do
  let closed = closeIn sample
      keyDup = fmap crKey (closeOr closed (\c -> closeDriverPackage (crExe c) sample
                   [("Main", ["LibA", "LibA"]), ("Main", ["LibA"])]))
      keyNorm = closeOr closed (\c -> Right (crKey c))
      revExe = closeDriverPlan jvmJob rev [] ["Prelude"]
      fwdMsg = closeOr revExe (\c -> closeDriverPackage (crExe c) rev deps)
      selfMsg = closeOr closed (\c -> closeDriverPackage (crExe c) sample [("Main", ["Main"])])
      unkMsg = closeOr closed (\c -> closeDriverPackage (crExe c) sample [("Ghost", ["LibA"])])
      swapped = fmap (\c -> c { crUnits = reverse (crUnits c) }) closed
      forgedReuse = case (closed >>= \c -> runIncrementalBuildTiered o2Job
            (Just (TieredClosure BuildO2 c)) sample deps ["Prelude"], closed) of
        (Right b, Right c) -> verifyIncrementalBuildTiered
          b { ibReused = [UnitKey "Ghost" "0" "0"] } o2Job
          (Just (TieredClosure BuildO2 c)) sample deps ["Prelude"]
        _ -> Right ()
  oks <- sequence
    [ chk "reg-forward-ordered-msg" (fwdMsg == Left "cache: module Main depends on module LibA ordered after it")
    , chk "reg-self-dep-msg" (selfMsg == Left "cache: module Main depends on itself")
    , chk "reg-unknown-edge-refuses" (unkMsg == Left "cache: dependency edge for unknown module Ghost")
    , chk "reg-dup-dep-key-stable" (keyDup == keyNorm && isRight keyNorm)
    , chk "reg-stale-order-msg" (either (const False) (\c -> verifyClosureReceipt c sample deps == Left "cache: stale unit order at module LibA") swapped)
    , chk "reg-tmp-alias-env-accepted" (isRight (wrapStageArgv aliasInputs profOk tool))
    , chk "reg-tmp-alias-profile-refused" (isLeft (wrapStageArgv aliasInputs "/tmp/w304/stage/policy.sb" tool))
    , chk "reg-dup-path-refuses" (isLeft (wrapStageArgv dupPathInputs profOk tool))
    , chk "reg-opt-after-terminator-ignored" (optTierOfArgv ["-O0", "--", "-O2"] == Right (BuildO0, True))
    , chk "pos-close-deterministic" (closed == closeIn sample)
    , chk "pos-verify-fresh" (either (const False) (\c -> verifyClosureReceipt c sample deps == Right ()) closed)
    , chk "pos-withinroot-alias" (withinRoot "/tmp/w304/stage/tmp" "/private/tmp/w304/stage" && not (withinRoot "/private/tmp2/x" "/tmp"))
    , chk "pos-opt-default-after-terminator" (optTierOfArgv ["--", "-O3"] == Right (defaultBuildOptTier, False))
    , chk "neg-empty-path-refuses" (isLeft (wrapStageArgv emptyPathInputs profOk tool))
    , chk "neg-alias-dup-pathlist-refuses" (not (validPathList ["/tmp/w304/x", "/private/tmp/w304/x"]))
    , chk "neg-dotdot-profile-refuses" (isLeft (wrapStageArgv baseInputs "/private/tmp/w304/stage/../policy.sb" tool))
    , chk "neg-stale-receipt-refuses" (either (const False) (\c -> verifyClosureReceipt c { crReceipt = "cache: forged" } sample deps == Left "cache: stale receipt line") closed)
    , chk "neg-forged-reuse-refuses" (forgedReuse == Left "build: reused unit not in previous closure")
    ]
  if and oks then pure () else exitFailure
"""
class W304TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("pinned GHC 9.14 not found")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w304-"))
        (cls.tmp / "Main.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "obj").mkdir()
        build = subprocess.run(
            [ghc, "--make", *STRICT, "-inative-hs/ghcd", "-inative-hs/driver",
             str(cls.tmp / "Main.hs"), "-outputdir", str(cls.tmp / "obj"),
             "-o", str(cls.tmp / "probe")],
            capture_output=True, timeout=600, cwd=str(ROOT))
        if build.returncode != 0:
            raise AssertionError(build.stderr.decode("utf-8", "replace")[-4000:])
        proc = subprocess.run([str(cls.tmp / "probe")], capture_output=True, timeout=120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        cls.rc = proc.returncode
    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_probe_green(self) -> None:
        self.assertEqual(self.rc, 0, self.output)
        self.assertEqual(self.output.count("[PASS]"), 18, self.output)
        self.assertNotIn("[FAIL]", self.output)
if __name__ == "__main__":
    unittest.main()
