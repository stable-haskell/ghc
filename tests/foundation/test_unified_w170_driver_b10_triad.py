# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B10 (unified:driver-incremental).

Regression: after B9 closures had cache keys but nothing consumed them,
so a driver could not tell which units of a plan are reusable. Pre-fix
the probe does not build (no ``DriverIncremental`` module). Post-fix
``native-hs/driver/DriverIncremental.hs`` splits a plan into cached and
rebuilt subsets from a previous closure receipt (see Note [Unified
driver incremental planning]). B3..B9 sources stay untouched.

Positive (+): cold plan rebuilds all, unchanged plan is fully cached,
leaf change keeps its dependency cached, verification of a fresh plan.

Negative (-): dependent rebuilt after dependency change, leg change
rebuilds all, forged previous receipt refuses, stale subsets refuse,
plan refusals pass through, no process delegation, B10 identifiers only
in the new module.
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
INCR = DRIVER / "DriverIncremental.hs"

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

plan :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput] -> Either DriverDiag IncrementalPlan
plan job prev ins = planIncremental job prev ins deps boot

warm :: UnifiedDriverPlan -> UnifiedDriverPlan -> [MstgInput] -> Either DriverDiag IncrementalPlan
warm prevJob job ins = prevOf prevJob >>= \c -> plan job (Just c) ins

split :: Either DriverDiag IncrementalPlan -> Either DriverDiag ([String], [String])
split = fmap (\p -> (ipCached p, ipRebuilt p))

main :: IO ()
main = do
  r01 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r02 <- check "selfcheck-b8-preserved"
    (length driverAssembleSelfCheck == 17 && all sciPassed driverAssembleSelfCheck)
  r03 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p01 <- check "incr-selfcheck-all-ok"
    (length driverIncrementalSelfCheck == 8 && all sciPassed driverIncrementalSelfCheck)
  p02 <- check "incr-cold-rebuilds-all" (split (plan jvmJob Nothing sampleTwo) == Right ([], ["LibA", "Main"]))
  p03 <- check "incr-unchanged-all-cached" (split (warm jvmJob jvmJob sampleTwo) == Right (["LibA", "Main"], []))
  p04 <- check "incr-leaf-change-keeps-dependency" (split (warm jvmJob jvmJob changedMain) == Right (["LibA"], ["Main"]))
  p05 <- check "incr-deterministic" (warm jvmJob jvmJob changedMain == warm jvmJob jvmJob changedMain)
  p06 <- check "incr-verify-fresh"
    (case warm jvmJob jvmJob changedMain of
      Right p -> case prevOf jvmJob of
        Right c -> verifyIncrementalPlan p jvmJob (Just c) changedMain deps boot == Right ()
        Left _ -> False
      Left _ -> False)
  p07 <- check "incr-render"
    (fmap (take 33 . renderIncrementalPlan) (warm jvmJob jvmJob sampleTwo) == Right "cache: incremental cached=2 rebui")
  n01 <- check "refuse-dependent-stays-cached-never"
    (split (warm jvmJob jvmJob changedLib) == Right ([], ["LibA", "Main"]))
  n02 <- check "refuse-reuse-across-legs" (split (warm jvmJob clrJob sampleTwo) == Right ([], ["LibA", "Main"]))
  n03 <- check "refuse-forged-previous"
    (case prevOf jvmJob of
      Right c -> fmap ddStage (either Right (const (Left ())) (plan jvmJob (Just c { crReceipt = "forged" }) sampleTwo)) == Right "cache"
      Left _ -> False)
  n04 <- check "refuse-stale-rebuilt-subset"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right p, Right c) -> verifyIncrementalPlan p { ipRebuilt = [] } jvmJob (Just c) changedMain deps boot
                              == Left "cache: stale rebuilt subset"
      _ -> False)
  n05 <- check "refuse-stale-cached-subset"
    (case (warm jvmJob jvmJob changedMain, prevOf jvmJob) of
      (Right p, Right c) -> verifyIncrementalPlan p { ipCached = [] } jvmJob (Just c) changedMain deps boot
                              == Left "cache: stale cached subset"
      _ -> False)
  n06 <- check "refuse-stale-closure"
    (case (warm jvmJob jvmJob sampleTwo, prevOf jvmJob) of
      (Right p, Right c) -> verifyIncrementalPlan p jvmJob (Just c) changedLib deps boot /= Right ()
      _ -> False)
  n07 <- check "refuse-serve-plan"
    (plan serveJob Nothing sampleTwo == Left (DriverDiag "mstg" DiagError "mstg: plan serves lsp in-process; no compilation to verify"))
  n08 <- check "refuse-empty-inputs" (isLeft (plan jvmJob Nothing []))
  n09 <- check "refuse-unresolved-dependency"
    (fmap ddStage (either Right (const (Left ())) (planIncremental jvmJob Nothing sampleTwo [("Main", ["Ghost"])] boot)) == Right "mstg")
  let oks = [r01, r02, r03, p01, p02, p03, p04, p05, p06, p07
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09]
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


B10_IDENTIFIERS = (
    "DriverIncremental", "IncrementalPlan", "planIncremental",
    "verifyIncrementalPlan", "renderIncrementalPlan",
    "driverIncrementalSelfCheck",
)


class UnifiedW170DriverB10TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w170-b10-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B10 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B10 probe failed:\n" + cls.output[-4000:]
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
        self.assertEqual(int(counts["assertions"].group(1)), 19)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b9-preserved", "selfcheck-b8-preserved",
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
    def test_positive_incremental_plans(self) -> None:
        self._passes(("incr-selfcheck-all-ok", "incr-cold-rebuilds-all",
                      "incr-unchanged-all-cached",
                      "incr-leaf-change-keeps-dependency",
                      "incr-deterministic", "incr-verify-fresh", "incr-render"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver incremental planning\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver incremental planning\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-dependent-stays-cached-never",
                      "refuse-reuse-across-legs", "refuse-forged-previous",
                      "refuse-stale-rebuilt-subset", "refuse-stale-cached-subset",
                      "refuse-stale-closure", "refuse-serve-plan",
                      "refuse-empty-inputs", "refuse-unresolved-dependency"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"DriverIncremental references {token}")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER / "UnifiedCli.hs",
                     DRIVER / "InTreeMstgPipeline.hs",
                     DRIVER / "DriverClosure.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B10_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B10 identifier {token}")


if __name__ == "__main__":
    unittest.main()
