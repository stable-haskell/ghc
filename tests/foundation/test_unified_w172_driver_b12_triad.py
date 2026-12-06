# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B12 (unified:driver-bundle).

Regression: B12 builds one leg at a time, so a multi-target build had
no check that the legs agree on the sources and no account of which
modules changed their interface versus were rebuilt only through a
dependency. Pre-fix the probe does not build (no ``DriverBundle``
module). Post-fix ``native-hs/driver/DriverBundle.hs`` builds every leg
through the B12 executor, checks cross-leg consistency and reports the
interface delta per leg (see Note [Unified driver bundle consistency]).
B3..B12 sources stay untouched.

Positive (+): cold bundle emits every leg, unchanged bundle emits
nothing, leaf/library deltas, cold delta, legs agree on units,
determinism, verification, render, argv entry, per-leg equality with a
single-leg B12 build.

Negative (-): duplicate leg, no legs, serve leg, empty inputs,
unresolved dependency, bad argv, forged previous receipt, stale delta /
receipt line / leg build / leg count / sources, no process delegation,
B12 identifiers only in the new module.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
DRIVER_MAIN = DRIVER / "Main.hs"
INCR = DRIVER / "DriverBundle.hs"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

HARNESS_MAIN = r"""
module Main (main) where

import Data.Either (isLeft)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DriverBundle
import DriverClosure
import DriverIncremental
import DriverIncrementalBuild
import GHC.Driver.Daemon (DaemonMode (..))
import InTreeMstgPipeline
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo, changedLib, changedMain :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "x"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

boot :: [String]
boot = ["Prelude"]

jvmJob, clrJob, serveJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
serveJob = PlanServeDaemon DaemonLsp

type Leg = (UnifiedDriverPlan, Maybe ClosureReceipt)

cold :: [Leg]
cold = [(jvmJob, Nothing), (clrJob, Nothing)]

prevLegs :: Either DriverDiag [Leg]
prevLegs = do
  j <- closeDriverPlan jvmJob sampleTwo deps boot
  c <- closeDriverPlan clrJob sampleTwo deps boot
  return [(jvmJob, Just j), (clrJob, Just c)]

bundle :: [Leg] -> [MstgInput] -> Either DriverDiag Bundle
bundle legs ins = runBundle legs ins deps boot

warm :: [MstgInput] -> Either DriverDiag Bundle
warm ins = prevLegs >>= \legs -> bundle legs ins

emittedOf :: LegBuild -> Int
emittedOf = maybe 0 (length . laModules . deArtifact) . ibEmitted . lbBuild

deltas :: Either DriverDiag Bundle -> Either DriverDiag [InterfaceDelta]
deltas = fmap (map lbDelta . bdLegs)

withWarm :: (Bundle -> [Leg] -> Bool) -> [MstgInput] -> Bool
withWarm f ins = case (warm ins, prevLegs) of
  (Right b, Right legs) -> f b legs
  _ -> False

main :: IO ()
main = do
  r01 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r02 <- check "selfcheck-b10-preserved"
    (length driverIncrementalSelfCheck == 8 && all sciPassed driverIncrementalSelfCheck)
  r03 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r04 <- check "selfcheck-b8-preserved"
    (length driverAssembleSelfCheck == 17 && all sciPassed driverAssembleSelfCheck)
  r05 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p01 <- check "bundle-selfcheck-all-ok"
    (length driverBundleSelfCheck == 8 && all sciPassed driverBundleSelfCheck)
  p02 <- check "bundle-cold-emits-every-leg"
    (fmap (map emittedOf . bdLegs) (bundle cold sampleTwo) == Right [2, 2])
  p03 <- check "bundle-unchanged-emits-nothing"
    (fmap (map emittedOf . bdLegs) (warm sampleTwo) == Right [0, 0])
  p04 <- check "bundle-leaf-delta-is-leaf-only"
    (deltas (warm changedMain) == Right (replicate 2 (InterfaceDelta ["Main"] [] ["LibA"] [])))
  p05 <- check "bundle-lib-delta-propagates"
    (deltas (warm changedLib) == Right (replicate 2 (InterfaceDelta ["LibA"] ["Main"] [] [])))
  p06 <- check "bundle-cold-delta-all-changed"
    (deltas (bundle cold sampleTwo) == Right (replicate 2 (InterfaceDelta ["LibA", "Main"] [] [] [])))
  p07 <- check "bundle-legs-agree-on-units"
    (case bundle cold sampleTwo of
      Right b -> case map (crUnits . ipClosure . ibPlan . lbBuild) (bdLegs b) of
        [u1, u2] -> u1 == u2
        _ -> False
      Left _ -> False)
  p08 <- check "bundle-deterministic" (warm changedMain == warm changedMain)
  p09 <- check "bundle-verify-fresh"
    (withWarm (\b legs -> verifyBundle b legs changedMain deps boot == Right ()) changedMain)
  p10 <- check "bundle-render"
    (fmap (take 40 . renderBundle) (bundle cold sampleTwo) == Right "bundle: legs=2 targets=-fjvm,-fclr emitt")
  p11 <- check "bundle-argv-entry"
    (fmap (map emittedOf . bdLegs)
          (runBundleArgv [(["--make", "Foo.hs"], Nothing), (["-fclr", "Foo.hs"], Nothing)] sampleTwo deps boot)
       == Right [2, 2])
  p12 <- check "bundle-delta-matches-single-leg-build"
    (case (warm changedLib, prevLegs) of
      (Right b, Right ((_, prev) : _)) -> case (bdLegs b, runIncrementalBuild jvmJob prev changedLib deps boot) of
        (l : _, Right single) -> lbBuild l == single
        _ -> False
      _ -> False)
  n01 <- check "refuse-duplicate-leg"
    (either ddMessage (const "") (bundle [(jvmJob, Nothing), (jvmJob, Nothing)] sampleTwo) == "bundle: duplicate leg")
  n02 <- check "refuse-no-legs"
    (either ddMessage (const "") (bundle [] sampleTwo) == "bundle: no target legs")
  n03 <- check "refuse-serve-leg"
    (either ddStage (const "") (bundle [(jvmJob, Nothing), (serveJob, Nothing)] sampleTwo) == "mstg")
  n04 <- check "refuse-empty-inputs" (isLeft (bundle cold []))
  n05 <- check "refuse-unresolved-dependency"
    (either ddStage (const "") (runBundle cold sampleTwo [("Main", ["Ghost"])] boot) == "mstg")
  n06 <- check "refuse-bad-argv"
    (either ddStage (const "") (runBundleArgv [(["-fjvm", "-fclr", "x.hs"], Nothing)] sampleTwo deps boot) == "cli")
  n07 <- check "refuse-forged-previous"
    (case prevLegs of
      Right ((p, Just c) : rest) ->
        either ddStage (const "") (bundle ((p, Just c { crReceipt = "forged" }) : rest) sampleTwo) == "cache"
      _ -> False)
  n08 <- check "refuse-stale-delta"
    (withWarm (\b legs -> case bdLegs b of
        (l : ls) -> verifyBundle b { bdLegs = l { lbDelta = InterfaceDelta [] [] ["LibA", "Main"] [] } : ls } legs changedMain deps boot
                      == Left "bundle: stale interface delta"
        [] -> False) changedMain)
  n09 <- check "refuse-stale-receipt-line"
    (withWarm (\b legs -> verifyBundle b { bdReceipt = "x" } legs changedMain deps boot
                            == Left "bundle: stale receipt line") changedMain)
  n10 <- check "refuse-stale-leg-build"
    (withWarm (\b legs -> case bdLegs b of
        (l : ls) -> verifyBundle b { bdLegs = l { lbBuild = (lbBuild l) { ibReceipt = "x" } } : ls } legs changedMain deps boot
                      == Left "build: stale receipt line"
        [] -> False) changedMain)
  n11 <- check "refuse-stale-leg-count"
    (withWarm (\b legs -> verifyBundle b { bdLegs = take 1 (bdLegs b) } legs changedMain deps boot
                            == Left "bundle: stale leg count") changedMain)
  n12 <- check "refuse-stale-sources"
    (withWarm (\b legs -> verifyBundle b legs changedLib deps boot /= Right ()) sampleTwo)
  let oks = [r01, r02, r03, r04, r05, p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12]
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show (length oks))
  putStrLn ("failures: " ++ show bad)
  putStrLn "skips: 0"
  if bad == 0 then return () else exitFailure
"""


def _find_ghc() -> str:
    import os
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _run(args: list[str], timeout: int) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout, check=False, cwd=str(ROOT))


def _code_lines(path: Path) -> list[str]:
    return [ln for ln in path.read_text(encoding="utf-8").splitlines()
            if not ln.lstrip().startswith("--")]


B12_IDENTIFIERS = (
    "DriverBundle", "InterfaceDelta", "LegBuild", "interfaceDelta",
    "runBundle", "runBundleArgv", "verifyBundle", "renderBundle",
    "driverBundleSelfCheck",
)


class UnifiedW172DriverB12TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w172-b12-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B12 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B12 probe failed:\n" + cls.output[-4000:]
                                 + proc.stderr.decode("utf-8", "replace")[-2000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _passes(self, names: tuple[str, ...]) -> None:
        for name in names:
            self.assertIn(f"[PASS] {name}", self.output)

    # -- regression ------------------------------------------------------
    def test_regression_probe_green(self) -> None:
        counts = {k: re.search(rf"^{k}: (\d+)", self.output, re.M)
                  for k in ("assertions", "failures", "skips")}
        for k, m in counts.items():
            self.assertIsNotNone(m, f"probe did not report {k}")
        self.assertEqual(int(counts["assertions"].group(1)), 29)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b11-preserved", "selfcheck-b10-preserved",
                      "selfcheck-b9-preserved", "selfcheck-b8-preserved",
                      "selfcheck-b3-preserved"))

    def test_regression_lane_gate_compiles(self) -> None:
        """``Main.hs`` still typechecks under its ``-i DRIVER`` closure."""
        with tempfile.TemporaryDirectory() as tmp:
            res = _run([self.ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                        "-i" + str(DRIVER), "-outputdir", tmp,
                        str(DRIVER_MAIN)], 280)
            self.assertEqual(res.returncode, 0,
                             res.stderr.decode("utf-8", "replace")[-4000:])

    # -- positive (+) ----------------------------------------------------
    def test_positive_bundle_builds(self) -> None:
        self._passes(("bundle-selfcheck-all-ok", "bundle-cold-emits-every-leg",
                      "bundle-unchanged-emits-nothing",
                      "bundle-leaf-delta-is-leaf-only",
                      "bundle-lib-delta-propagates",
                      "bundle-cold-delta-all-changed",
                      "bundle-legs-agree-on-units", "bundle-deterministic",
                      "bundle-verify-fresh", "bundle-render",
                      "bundle-argv-entry",
                      "bundle-delta-matches-single-leg-build"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver bundle consistency\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver bundle consistency\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-duplicate-leg", "refuse-no-legs",
                      "refuse-serve-leg", "refuse-empty-inputs",
                      "refuse-unresolved-dependency", "refuse-bad-argv",
                      "refuse-forged-previous", "refuse-stale-delta",
                      "refuse-stale-receipt-line", "refuse-stale-leg-build",
                      "refuse-stale-leg-count", "refuse-stale-sources"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"DriverBundle references {token}")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER / "UnifiedCli.hs",
                     DRIVER / "InTreeMstgPipeline.hs",
                     DRIVER / "DriverClosure.hs", DRIVER / "DriverIncremental.hs",
                     DRIVER / "DriverIncrementalBuild.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B12_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B12 identifier {token}")


if __name__ == "__main__":
    unittest.main()
