# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B11 (unified:driver-incremental-build).

Regression: B10 planned which units are reusable but nothing acted on
the plan, so every build still emitted the whole roster. Pre-fix the
probe does not build (no ``DriverIncrementalBuild`` module). Post-fix
``native-hs/driver/DriverIncrementalBuild.hs`` reuses cached units from
the previous closure receipt, emits only the rebuilt subset, and returns
the full checked executable receipt (see Note [Unified driver
incremental execution]). B3..B10 sources stay untouched.

Positive (+): cold build emits all, unchanged build emits nothing, leaf
change emits only the leaf, executable receipt equals a cold build's,
determinism, verification, argv entry, chaining onto the new receipt.

Negative (-): dependent re-emitted, leg change re-emits all, forged
previous receipt, forged reused unit, stale emission/receipt/sources
refuse, serve plan, empty inputs, unresolved dependency, bad argv, no
process delegation, B11 identifiers only in the new module.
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
INCR = DRIVER / "DriverIncrementalBuild.hs"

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

prevOf :: UnifiedDriverPlan -> Either DriverDiag ClosureReceipt
prevOf job = closeDriverPlan job sampleTwo deps boot

build :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput] -> Either DriverDiag IncrementalBuild
build job prev ins = runIncrementalBuild job prev ins deps boot

warm :: UnifiedDriverPlan -> UnifiedDriverPlan -> [MstgInput] -> Either DriverDiag IncrementalBuild
warm prevJob job ins = prevOf prevJob >>= \c -> build job (Just c) ins

shape :: Either DriverDiag IncrementalBuild -> Either DriverDiag ([String], [String])
shape = fmap (\b -> ( map ukModule (ibReused b)
                    , maybe [] (laModules . deArtifact) (ibEmitted b) ))

main :: IO ()
main = do
  r01 <- check "selfcheck-b10-preserved"
    (length driverIncrementalSelfCheck == 8 && all sciPassed driverIncrementalSelfCheck)
  r02 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r03 <- check "selfcheck-b8-preserved"
    (length driverAssembleSelfCheck == 17 && all sciPassed driverAssembleSelfCheck)
  r04 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p01 <- check "build-selfcheck-all-ok"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  p02 <- check "build-cold-emits-all" (shape (build jvmJob Nothing sampleTwo) == Right ([], ["LibA", "Main"]))
  p03 <- check "build-unchanged-emits-nothing" (shape (warm jvmJob jvmJob sampleTwo) == Right (["LibA", "Main"], []))
  p04 <- check "build-leaf-change-emits-leaf" (shape (warm jvmJob jvmJob changedMain) == Right (["LibA"], ["Main"]))
  p05 <- check "build-exe-equals-cold-exe"
    (fmap ibExe (warm jvmJob jvmJob changedMain) == fmap ibExe (build jvmJob Nothing changedMain))
  p06 <- check "build-deterministic" (warm jvmJob jvmJob changedMain == warm jvmJob jvmJob changedMain)
  p07 <- check "build-verify-fresh"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right b, Right c) -> verifyIncrementalBuild b jvmJob (Just c) changedMain deps boot == Right ()
      _ -> False)
  p08 <- check "build-render"
    (fmap (take 40 . renderIncrementalBuild) (warm jvmJob jvmJob changedMain) == Right "build: incremental reused=1 emitted=1 ke")
  p09 <- check "build-argv-entry"
    (fmap (maybe 0 (length . laModules . deArtifact) . ibEmitted)
          (runIncrementalBuildArgv ["--make", "Foo.hs"] Nothing sampleTwo deps boot) == Right 2)
  p10 <- check "build-chain-next-previous"
    (case warm jvmJob jvmJob changedMain of
      Right b -> case build jvmJob (Just (ipClosure (ibPlan b))) changedMain of
        Right b2 -> ibEmitted b2 == Nothing && length (ibReused b2) == 2
        Left _ -> False
      Left _ -> False)
  n01 <- check "refuse-dependent-reemitted"
    (shape (warm jvmJob jvmJob changedLib) == Right ([], ["LibA", "Main"]))
  n02 <- check "refuse-reuse-across-legs"
    (shape (warm jvmJob clrJob sampleTwo) == Right ([], ["LibA", "Main"]))
  n03 <- check "refuse-forged-previous"
    (case prevOf jvmJob of
      Right c -> fmap ddStage (either Right (const (Left ())) (build jvmJob (Just c { crReceipt = "forged" }) sampleTwo)) == Right "cache"
      Left _ -> False)
  n04 <- check "refuse-forged-reused-unit"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right b, Right c) ->
        verifyIncrementalBuild b { ibReused = [UnitKey "Ghost" "0" "0"] } jvmJob (Just c) changedMain deps boot
          == Left "build: reused unit not in previous closure"
      _ -> False)
  n05 <- check "refuse-stale-emission"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right b, Right c) -> verifyIncrementalBuild b { ibEmitted = Nothing } jvmJob (Just c) changedMain deps boot
                              == Left "build: stale emission"
      _ -> False)
  n06 <- check "refuse-stale-receipt-line"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right b, Right c) -> verifyIncrementalBuild b { ibReceipt = "x" } jvmJob (Just c) changedMain deps boot
                              == Left "build: stale receipt line"
      _ -> False)
  n07 <- check "refuse-stale-sources"
    (case (warm jvmJob jvmJob sampleTwo, prevOf jvmJob) of
      (Right b, Right c) -> verifyIncrementalBuild b jvmJob (Just c) changedLib deps boot /= Right ()
      _ -> False)
  n08 <- check "refuse-serve-plan"
    (build serveJob Nothing sampleTwo == Left (DriverDiag "mstg" DiagError "mstg: plan serves lsp in-process; no compilation to verify"))
  n09 <- check "refuse-empty-inputs" (isLeft (build jvmJob Nothing []))
  n10 <- check "refuse-unresolved-dependency"
    (fmap ddStage (either Right (const (Left ())) (runIncrementalBuild jvmJob Nothing sampleTwo [("Main", ["Ghost"])] boot)) == Right "mstg")
  n11 <- check "refuse-bad-argv"
    (either ddStage (const "") (runIncrementalBuildArgv ["-fjvm", "-fclr", "x.hs"] Nothing sampleTwo deps boot) == "cli"
      && either ddStage (const "") (runIncrementalBuildArgv ["--lsp"] Nothing sampleTwo deps boot) == "mstg")
  let oks = [r01, r02, r03, r04, p01, p02, p03, p04, p05, p06, p07, p08, p09, p10
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11]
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


B11_IDENTIFIERS = (
    "DriverIncrementalBuild", "IncrementalBuild", "runIncrementalBuild",
    "runIncrementalBuildArgv", "verifyIncrementalBuild",
    "renderIncrementalBuild", "driverIncrementalBuildSelfCheck",
)


class UnifiedW171DriverB11TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w171-b11-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B11 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B11 probe failed:\n" + cls.output[-4000:]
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
        self.assertEqual(int(counts["assertions"].group(1)), 25)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b10-preserved", "selfcheck-b9-preserved",
                      "selfcheck-b8-preserved", "selfcheck-b3-preserved"))

    def test_regression_lane_gate_compiles(self) -> None:
        """``Main.hs`` still typechecks under its ``-i DRIVER`` closure."""
        with tempfile.TemporaryDirectory() as tmp:
            res = _run([self.ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                        "-i" + str(DRIVER), "-outputdir", tmp,
                        str(DRIVER_MAIN)], 280)
            self.assertEqual(res.returncode, 0,
                             res.stderr.decode("utf-8", "replace")[-4000:])

    # -- positive (+) ----------------------------------------------------
    def test_positive_incremental_plans(self) -> None:
        self._passes(("build-selfcheck-all-ok", "build-cold-emits-all",
                      "build-unchanged-emits-nothing",
                      "build-leaf-change-emits-leaf", "build-exe-equals-cold-exe",
                      "build-deterministic", "build-verify-fresh",
                      "build-render", "build-argv-entry",
                      "build-chain-next-previous"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver incremental execution\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver incremental execution\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-dependent-reemitted",
                      "refuse-reuse-across-legs", "refuse-forged-previous",
                      "refuse-forged-reused-unit", "refuse-stale-emission",
                      "refuse-stale-receipt-line", "refuse-stale-sources",
                      "refuse-serve-plan", "refuse-empty-inputs",
                      "refuse-unresolved-dependency", "refuse-bad-argv"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"DriverIncrementalBuild references {token}")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER / "UnifiedCli.hs",
                     DRIVER / "InTreeMstgPipeline.hs",
                     DRIVER / "DriverClosure.hs", DRIVER / "DriverIncremental.hs",
                     DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B11_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B11 identifier {token}")


if __name__ == "__main__":
    unittest.main()
