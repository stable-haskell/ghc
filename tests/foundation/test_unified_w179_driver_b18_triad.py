# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B18 (unified:driver-legs-incremental-cache).

Regression: B10 plans one leg at a time, so a ``--and`` bundle recomputes the
module graph per leg and has no interface-level view of what changed. Pre-fix
the probe does not build (``planIncrementalLegs`` is undefined). Post-fix
``DriverIncremental`` plans all legs over one shared module graph and
classifies each rebuilt module as interface-changed or merely recompiled (see
Note [Unified driver incremental legs]); ``UnifiedCli.planUnifiedLegs`` plans
the legs (see Note [Unified driver leg plans]).

Positive (+): cold/warm/dependency/leaf deltas, shared graph, verify fresh.

Negative (-): receipt-count mismatch, daemon leg, empty leg, no legs, stale
delta, no process delegation, B18 identifiers only in the owned modules.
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
CLI = DRIVER / "UnifiedCli.hs"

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

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import BundleCliReport
import DriverClosure
import DriverIncremental
import DriverIncrementalBuild
import InTreeMstgPipeline
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo, changedLib, changedMain :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

legArgv :: [[String]]
legArgv = [["--make", "Foo.hs"], ["-fclr", "Foo.hs"]]

jvmJob, clrJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])

closeOf :: UnifiedDriverPlan -> Either DriverDiag ClosureReceipt
closeOf job = closeDriverPlan job sampleTwo deps ["Prelude"]

legs :: [MstgInput] -> [Maybe ClosureReceipt] -> Either DriverDiag LegsIncremental
legs ins prevs = planIncrementalLegsArgv legArgv prevs ins deps ["Prelude"]

warm :: [MstgInput] -> Either DriverDiag LegsIncremental
warm ins = do
  j <- closeOf jvmJob
  c <- closeOf clrJob
  legs ins [Just j, Just c]

deltas :: LegsIncremental -> [([String], [String], [String])]
deltas l = [(ldChanged d, ldRecompiled d, ldReused d) | (_, d) <- liLegs l]

stage :: Either DriverDiag a -> String
stage = either ddStage (const "")

main :: IO ()
main = do
  r1 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r2 <- check "selfcheck-b10-preserved"
    (length driverIncrementalSelfCheck == 8 && all sciPassed driverIncrementalSelfCheck)
  r3 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r4 <- check "selfcheck-b17-preserved"
    (length bundleCliReceiptSelfCheck == 5 && all sciPassed bundleCliReceiptSelfCheck)
  r5 <- check "selfcheck-b16-preserved"
    (length bundleCliReportSelfCheck == 6 && all sciPassed bundleCliReportSelfCheck)
  p1 <- check "legs-selfcheck-all-ok"
    (length driverIncrementalLegsSelfCheck == 10 && all sciPassed driverIncrementalLegsSelfCheck)
  p2 <- check "legs-cold-all-changed"
    (fmap deltas (legs sampleTwo [Nothing, Nothing]) == Right (replicate 2 (["LibA", "Main"], [], [])))
  p3 <- check "legs-warm-all-reused"
    (fmap deltas (warm sampleTwo) == Right (replicate 2 ([], [], ["LibA", "Main"])))
  p4 <- check "legs-dependency-change-recompiles-dependent"
    (fmap deltas (warm changedLib) == Right (replicate 2 (["LibA"], ["Main"], [])))
  p5 <- check "legs-leaf-change-reuses-dependency"
    (fmap deltas (warm changedMain) == Right (replicate 2 (["Main"], [], ["LibA"])))
  p6 <- check "legs-graph-shared"
    (fmap liGraph (warm sampleTwo) == Right [(miModule i, interfaceHash i) | i <- sampleTwo])
  p7 <- check "legs-render-deterministic"
    (fmap renderIncrementalLegs (warm changedLib)
       == Right "cache: legs=2 graph=2 changed=2 recompiled=2 reused=0"
       && fmap renderIncrementalLegs (warm changedLib) == fmap renderIncrementalLegs (warm changedLib))
  p8 <- check "legs-verify-fresh"
    (case warm changedMain of
       Right l -> case (closeOf jvmJob, closeOf clrJob) of
         (Right j, Right c) ->
           verifyIncrementalLegs l [jvmJob, clrJob] [Just j, Just c] changedMain deps ["Prelude"] == Right ()
         _ -> False
       Left _ -> False)
  p9 <- check "legs-plan-matches-single-leg"
    (case (warm changedMain, closeOf jvmJob) of
       (Right l, Right j) ->
         fmap (\p -> (ipCached p, ipRebuilt p)) (planIncremental jvmJob (Just j) changedMain deps ["Prelude"])
           == Right (case liLegs l of ((p, _) : _) -> (ipCached p, ipRebuilt p); [] -> ([], []))
       _ -> False)
  n1 <- check "refuse-receipt-count-mismatch"
    (stage (legs sampleTwo [Nothing]) == "cache")
  n2 <- check "refuse-daemon-leg"
    (planUnifiedLegs [["--make", "Foo.hs"], ["--lsp"]] == Left "bundle: daemon leg in bundle"
       && stage (planIncrementalLegsArgv [["--lsp"]] [Nothing] sampleTwo deps ["Prelude"]) == "cli")
  n3 <- check "refuse-empty-leg"
    (planUnifiedLegs [["--make", "Foo.hs"], []] == Left "bundle: empty leg")
  n4 <- check "refuse-no-legs"
    (planUnifiedLegs [] == Left "bundle: no legs"
       && stage (planIncrementalLegs [] [] sampleTwo deps ["Prelude"]) == "cache")
  n5 <- check "refuse-conflicting-backends"
    (stage (planIncrementalLegsArgv [["-fjvm", "-fclr", "x.hs"]] [Nothing] sampleTwo deps ["Prelude"]) == "cli")
  n6 <- check "refuse-stale-delta"
    (case (warm sampleTwo, closeOf jvmJob, closeOf clrJob) of
       (Right l, Right j, Right c) ->
         verifyIncrementalLegs l { liLegs = [(p, d { ldReused = [] }) | (p, d) <- liLegs l] }
           [jvmJob, clrJob] [Just j, Just c] sampleTwo deps ["Prelude"] == Left "cache: stale interface delta"
       _ -> False)
  n7 <- check "refuse-stale-graph"
    (case (warm sampleTwo, closeOf jvmJob, closeOf clrJob) of
       (Right l, Right j, Right c) ->
         verifyIncrementalLegs l { liGraph = [] }
           [jvmJob, clrJob] [Just j, Just c] sampleTwo deps ["Prelude"] == Left "cache: stale module graph"
       _ -> False)
  n8 <- check "refuse-forged-previous"
    (case closeOf jvmJob of
       Right j -> stage (legs sampleTwo [Just j { crReceipt = "x" }, Nothing]) == "cache"
       Left _ -> False)
  let oks = [r1, r2, r3, r4, r5, p1, p2, p3, p4, p5, p6, p7, p8, p9, n1, n2, n3, n4, n5, n6, n7, n8]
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


B18_IDENTIFIERS = (
    "planIncrementalLegs", "legDelta", "planUnifiedLegs",
    "verifyIncrementalLegs", "driverIncrementalLegsSelfCheck",
)

EARLIER_UNTOUCHED = (
    "UnifiedBackend.hs", "InTreeMstgPipeline.hs", "DriverClosure.hs",
    "DriverIncrementalBuild.hs", "DriverBundle.hs", "DriverBundleAssembly.hs",
    "BundleCliPath.hs", "BundleCliVerify.hs", "BundleCliReport.hs", "Main.hs",
)


class UnifiedW179DriverB18TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-b18-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B18 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B18 probe failed:\n" + cls.output[-4000:]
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
        self.assertEqual(int(counts["assertions"].group(1)), 22)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b17-preserved", "selfcheck-b16-preserved",
                      "selfcheck-b11-preserved", "selfcheck-b10-preserved",
                      "selfcheck-b9-preserved"))

    def test_regression_lane_gate_compiles(self) -> None:
        """``Main.hs`` still typechecks strictly next to the new module."""
        with tempfile.TemporaryDirectory() as tmp:
            res = _run([self.ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                        "-inative-hs/ghcd", "-i" + str(DRIVER), "-outputdir", tmp,
                        str(DRIVER_MAIN)], 280)
            self.assertEqual(res.returncode, 0,
                             res.stderr.decode("utf-8", "replace")[-4000:])

    # -- positive (+) ----------------------------------------------------
    def test_positive_verify_path(self) -> None:
        self._passes(("legs-selfcheck-all-ok", "legs-cold-all-changed",
                      "legs-warm-all-reused",
                      "legs-dependency-change-recompiles-dependent",
                      "legs-leaf-change-reuses-dependency", "legs-graph-shared",
                      "legs-render-deterministic", "legs-verify-fresh",
                      "legs-plan-matches-single-leg"))

    def test_positive_notes_defined_once(self) -> None:
        for path, note, refs in ((INCR, "Unified driver incremental legs", 3),
                                 (CLI, "Unified driver leg plans", 2)):
            text = path.read_text(encoding="utf-8")
            self.assertEqual(len(re.findall(rf"^-- Note \[{note}\]", text, re.M)), 1)
            self.assertGreaterEqual(len(re.findall(rf"See Note \[{note}\]", text)), refs)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-receipt-count-mismatch", "refuse-daemon-leg",
                      "refuse-empty-leg", "refuse-no-legs",
                      "refuse-conflicting-backends", "refuse-stale-delta",
                      "refuse-stale-graph", "refuse-forged-previous"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR) + _code_lines(CLI)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"B18 owned modules reference {token}")

    def test_negative_slice_stays_in_owned_modules(self) -> None:
        for name in EARLIER_UNTOUCHED:
            src = (DRIVER / name).read_text(encoding="utf-8")
            for token in B18_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{name} carries B18 identifier {token}")


if __name__ == "__main__":
    unittest.main()
