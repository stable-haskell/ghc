# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W306 driver bundle/digest/incremental/help triad (INV-QUAL-007).

Regression: ``memberDigest`` passed fields as separate sorted
``interfaceHash`` declarations, so swapping executable/package names
digested identically; ``convergeManifest`` accepted duplicate/empty/
negative forged members; ``planIncrementalLegs`` accepted duplicate
plans; ``-Wno`` completed to nothing; dotted program names leaked
into shell function names. Positive (+): real bundle converges,
digests deterministic, fresh verify, ``-Wno``/sanitize/help correct,
self-checks pass. Negative (-): forged shapes refuse exactly.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OWNED = ["DriverIncremental.hs", "DriverBundle.hs", "DriverBundleAssembly.hs",
         "DriverBundleDigest.hs", "CliHelpAndCompletions.hs"]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
INCS = ["-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/jstg",
        "-inative-hs/native-cli"]

PROBE = r"""
module Main (main) where
import CliHelpAndCompletions
import Control.Monad (unless)
import Data.Either (isRight)
import Data.List (isInfixOf, isPrefixOf)
import DriverBundle (runBundle)
import DriverBundleAssembly (BundleManifest(..), BundleMember(..), assembleBundle)
import DriverBundleDigest
import DriverIncremental
import InTreeMstgPipeline (DriverDiag(..), MstgInput(..), sciPassed)
import System.Exit (exitFailure)
import UnifiedBackend (UnifiedBackend(..))
import UnifiedCli (CompilerJob(..), UnifiedDriverPlan(..))
ck n ok = putStrLn ((if ok then "PASS " else "FAIL ") ++ n) >> pure ok
plain = BundleMember BackendJvm "exe-a.jar" "a.jar" "0123456789abcdef" 0 2
swapd = BundleMember BackendJvm "a.jar" "exe-a.jar" "0123456789abcdef" 0 2
other = BundleMember BackendClr "exe-b.jar" "b.jar" "fedcba9876543210" 0 2
mf a b = BundleManifest [a, b] "k" "r"
main = do
  rs <- sequence
    [ ck "R1 field-swap digest differs" (memberDigest plain /= memberDigest swapd)
    , ck "P1 digest deterministic hex16"
        (let d = memberDigest plain in d == memberDigest plain && length d == 16)
    , ck "N1 duplicate executable refused"
        (err (mf plain (other {bmExecutable = "exe-a.jar"}))
          == "digest: bundle repeats an executable name")
    , ck "N2 duplicate package refused"
        (err (mf plain (other {bmPackage = "a.jar"}))
          == "digest: bundle repeats a package name")
    , ck "N3 duplicate closure key refused"
        (err (mf plain (other {bmClosureKey = "0123456789abcdef"}))
          == "digest: bundle repeats a closure key")
    , ck "N4 empty field refused"
        (err (mf plain {bmExecutable = ""} other) == "digest: bundle member has empty field")
    , ck "N5 negative count refused"
        (err (mf plain (other {bmReused = -1})) == "digest: bundle member has negative count")
    , ck "P2 valid manifest converges and verifies"
        (case convergeManifest (mf plain other) of
           Right d -> verifyBundleDigests d (mf plain other) == Right ()
           Left _ -> False)
    , ck "P3 real bundle converges" (isRight realDigests)
    , ck "N6 duplicate leg plan refused"
        (dupMsg == "cache: duplicate leg plan")
    , ck "P4 -Wno completes -Wno- warnings"
        (let cs = completeWord DriverUnified "-Wno"
         in length cs == length knownWarningNames
              && all ("-Wno-" `isPrefixOf`) cs)
    , ck "P5 sanitized completion function"
        ("_ghc_9_14_complete" `isInfixOf` bashCompletionScript "ghc-9.14"
          && not ("ghc-9.14_complete" `isInfixOf` bashCompletionScript "ghc-9.14"))
    , ck "P6 help/completion flag alignment"
        ("--completions" `isInfixOf` renderDefaultHelp DriverUnified "prog" False
          && "--completions" `elem` completeWord DriverUnified "--comp")
    , ck "P7 self-checks pass"
        (all sciPassed (driverBundleDigestSelfCheck
          ++ driverIncrementalSelfCheck ++ driverIncrementalLegsSelfCheck))
    ]
  unless (and rs) exitFailure
  where
    err m = case convergeManifest m of Left d -> ddMessage d; Right _ -> ""
    realDigests = do
      b <- runBundle [(job BackendJvm, Nothing), (job BackendClr, Nothing)]
             sample deps ["Prelude"]
      m <- assembleBundle b
      convergeManifest m
    job bk = PlanCompileJob (CompilerJob bk ["--make", "Foo.hs"])
    sample = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    deps = [("Main", ["LibA"])]
    dupMsg = case planIncrementalLegs [job BackendJvm, job BackendJvm]
                   [Nothing, Nothing] sample deps ["Prelude"] of
               Left d -> ddMessage d
               Right _ -> ""
"""


class W306Triad(unittest.TestCase):
    def test_owned_files_present(self) -> None:
        for name in OWNED:
            self.assertTrue((ROOT / "native-hs/driver" / name).is_file(), name)

    def test_probe_triad(self) -> None:
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc-9.14.1") \
            or shutil.which("ghc")
        self.assertIsNotNone(ghc, "no ghc-9.14.1 on PATH")
        env = {k: v for k, v in os.environ.items()
               if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Probe.hs"
            src.write_text(PROBE, encoding="utf-8")
            exe = Path(td) / "probe"
            build = subprocess.run(
                [ghc, "--make", *STRICT, "-Wno-missing-signatures", *INCS, str(src),
                 "-outputdir", td, "-hidir", td, "-odir", td, "-o", str(exe)],
                cwd=str(ROOT), env=env, capture_output=True, text=True,
                timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-3000:])
            run = subprocess.run([str(exe)], cwd=str(ROOT), env=env,
                                 capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            for leg in ("R1", "P1", "P2", "P3", "P4", "P5", "P6", "P7",
                        "N1", "N2", "N3", "N4", "N5", "N6"):
                self.assertIn("PASS " + leg, run.stdout)


if __name__ == "__main__":
    unittest.main()
