# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B13 (unified:driver-bundle-assembly).

Regression: B12 proves a multi-target bundle is consistent but gives a
consumer no checked account of the produced executables/archives, and
two legs could silently claim one output file name. Pre-fix the probe
does not build (no ``DriverBundleAssembly`` module). Post-fix
``native-hs/driver/DriverBundleAssembly.hs`` folds a bundle into one
manifest with canonical executable/package names per leg and refuses
forged or colliding names (see Note [Unified driver bundle assembly]).
The only edit to an earlier module is exporting ``linkPackageName``.

Positive (+): manifest names every leg, canonical names, hex16 key that
follows sources and leg order, reuse/emit counts, determinism,
verification, render, argv entry.

Negative (-): forged package, forged executable, foreign backend
executable, colliding executable names, no legs, bad argv, serve leg,
stale members / key / receipt line, stale bundle sources, no process
delegation, B13 identifiers only in the new module.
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
INCR = DRIVER / "DriverBundleAssembly.hs"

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

import DriverBundle
import DriverBundleAssembly
import DriverClosure
import DriverIncrementalBuild
import GHC.Driver.Daemon (DaemonMode (..))
import InTreeMstgPipeline
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo, changedLib :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]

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

bundleOf :: [Leg] -> [MstgInput] -> Either DriverDiag Bundle
bundleOf legs ins = runBundle legs ins deps boot

coldBundle :: Either DriverDiag Bundle
coldBundle = bundleOf cold sampleTwo

warmBundle :: [MstgInput] -> Either DriverDiag Bundle
warmBundle ins = prevLegs >>= \legs -> bundleOf legs ins

manifestOf :: Either DriverDiag Bundle -> Either DriverDiag BundleManifest
manifestOf b = b >>= assembleBundle

onExe :: (ExeReceipt -> ExeReceipt) -> LegBuild -> LegBuild
onExe f leg = leg { lbBuild = (lbBuild leg) { ibExe = f (ibExe (lbBuild leg)) } }

forgeFirst :: (LegBuild -> LegBuild) -> Either DriverDiag Bundle -> Either DriverDiag BundleManifest
forgeFirst f b = b >>= \bd -> case bdLegs bd of
  (l : ls) -> assembleBundle bd { bdLegs = f l : ls }
  [] -> assembleBundle bd

msgOf :: Either DriverDiag a -> String
msgOf = either ddMessage (const "")

main :: IO ()
main = do
  r01 <- check "selfcheck-b12-preserved"
    (length driverBundleSelfCheck == 8 && all sciPassed driverBundleSelfCheck)
  r02 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r03 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r04 <- check "selfcheck-b8-preserved"
    (length driverAssembleSelfCheck == 17 && all sciPassed driverAssembleSelfCheck)
  r05 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p01 <- check "assembly-selfcheck-all-ok"
    (length driverBundleAssemblySelfCheck == 8 && all sciPassed driverBundleAssemblySelfCheck)
  p02 <- check "assembly-names-every-leg"
    (fmap (map bmBackend . bmMembers) (manifestOf coldBundle) == Right [BackendJvm, BackendClr])
  p03 <- check "assembly-canonical-names"
    (fmap (map (\m -> (bmExecutable m, bmPackage m)) . bmMembers) (manifestOf coldBundle)
       == Right [ ("exe-target-jvm-2m1b.jar", "target-jvm-2m1b.jar")
                , ("exe-target-clr-2m1b.dll", "target-clr-2m1b.dll") ])
  p04 <- check "assembly-key-hex16"
    (fmap (length . bmKey) (manifestOf coldBundle) == Right 16)
  p05 <- check "assembly-key-follows-sources"
    (fmap bmKey (manifestOf coldBundle) /= fmap bmKey (manifestOf (bundleOf cold changedLib)))
  p06 <- check "assembly-key-follows-leg-order"
    (fmap bmKey (manifestOf coldBundle) /= fmap bmKey (manifestOf (bundleOf (reverse cold) sampleTwo)))
  p07 <- check "assembly-cold-counts"
    (fmap (map (\m -> (bmReused m, bmEmitted m)) . bmMembers) (manifestOf coldBundle) == Right [(0, 2), (0, 2)])
  p08 <- check "assembly-warm-counts"
    (fmap (map (\m -> (bmReused m, bmEmitted m)) . bmMembers) (manifestOf (warmBundle sampleTwo)) == Right [(2, 0), (2, 0)])
  p09 <- check "assembly-deterministic" (manifestOf coldBundle == manifestOf coldBundle)
  p10 <- check "assembly-verify-fresh"
    (case (coldBundle, manifestOf coldBundle) of
      (Right b, Right m) -> verifyBundleManifest m b == Right ()
      _ -> False)
  p11 <- check "assembly-verify-full"
    (case (warmBundle changedLib, prevLegs) of
      (Right b, Right legs) -> case assembleBundle b of
        Right m -> verifyAssembledBundle m b legs changedLib deps boot == Right ()
        Left _ -> False
      _ -> False)
  p12 <- check "assembly-render"
    (fmap (take 21 . renderBundleManifest) (manifestOf coldBundle) == Right "manifest: legs=2 key=")
  p13 <- check "assembly-argv-entry"
    (fmap (map bmExecutable . bmMembers)
          (assembleBundleArgv [(["--make", "Foo.hs"], Nothing), (["-fclr", "Foo.hs"], Nothing)] sampleTwo deps boot)
       == Right ["exe-target-jvm-2m1b.jar", "exe-target-clr-2m1b.dll"])
  n01 <- check "refuse-forged-package"
    (msgOf (forgeFirst (onExe (\e -> e { erLink = (erLink e) { lrPackage = "other.jar" } })) coldBundle)
       == "assembly: non-canonical package name for -fjvm")
  n02 <- check "refuse-forged-executable"
    (msgOf (forgeFirst (onExe (\e -> e { erExecutable = "evil" })) coldBundle)
       == "assembly: non-canonical executable name for -fjvm")
  n03 <- check "refuse-foreign-backend-executable"
    (case (coldBundle, closeDriverPlan jvmJob sampleTwo deps boot) of
      (Right b, Right c) -> case bdLegs b of
        (j : l : rest) -> msgOf (assembleBundle b { bdLegs = j : onExe (const (crExe c)) l : rest })
                            == "assembly: executable receipt of another backend for -fclr"
        _ -> False
      _ -> False)
  n04 <- check "refuse-colliding-executables"
    (case coldBundle of
      Right b -> case bdLegs b of
        (j : _ : rest) -> msgOf (assembleBundle b { bdLegs = j : j : rest }) == "assembly: legs share an executable name"
        _ -> False
      Left _ -> False)
  n05 <- check "refuse-no-legs"
    (case coldBundle of
      Right b -> msgOf (assembleBundle b { bdLegs = [] }) == "assembly: no legs"
      Left _ -> False)
  n06 <- check "refuse-bad-argv"
    (either ddStage (const "") (assembleBundleArgv [(["-fjvm", "-fclr", "x.hs"], Nothing)] sampleTwo deps boot) == "cli")
  n07 <- check "refuse-serve-leg"
    (either ddStage (const "") (manifestOf (bundleOf [(jvmJob, Nothing), (serveJob, Nothing)] sampleTwo)) == "mstg")
  n08 <- check "refuse-stale-members"
    (case (coldBundle, manifestOf coldBundle) of
      (Right b, Right m) -> verifyBundleManifest m { bmMembers = take 1 (bmMembers m) } b == Left "manifest: stale members"
      _ -> False)
  n09 <- check "refuse-stale-key"
    (case (coldBundle, manifestOf coldBundle) of
      (Right b, Right m) -> verifyBundleManifest m { bmKey = "0000000000000000" } b == Left "manifest: stale key"
      _ -> False)
  n10 <- check "refuse-stale-receipt-line"
    (case (coldBundle, manifestOf coldBundle) of
      (Right b, Right m) -> verifyBundleManifest m { bmReceipt = "x" } b == Left "manifest: stale receipt line"
      _ -> False)
  n11 <- check "refuse-stale-bundle-sources"
    (case (warmBundle sampleTwo, prevLegs) of
      (Right b, Right legs) -> case assembleBundle b of
        Right m -> verifyAssembledBundle m b legs changedLib deps boot /= Right ()
        Left _ -> False
      _ -> False)
  let oks = [r01, r02, r03, r04, r05, p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13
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


B13_IDENTIFIERS = (
    "DriverBundleAssembly", "BundleMember", "BundleManifest", "assembleBundle",
    "assembleBundleArgv", "verifyBundleManifest", "verifyAssembledBundle",
    "renderBundleManifest", "driverBundleAssemblySelfCheck",
)


class UnifiedW173DriverB13TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w173-b13-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B13 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B13 probe failed:\n" + cls.output[-4000:]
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
        self._passes(("selfcheck-b12-preserved", "selfcheck-b11-preserved",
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
    def test_positive_assembly_builds(self) -> None:
        self._passes(("assembly-selfcheck-all-ok", "assembly-names-every-leg",
                      "assembly-canonical-names", "assembly-key-hex16",
                      "assembly-key-follows-sources",
                      "assembly-key-follows-leg-order",
                      "assembly-cold-counts", "assembly-warm-counts",
                      "assembly-deterministic", "assembly-verify-fresh",
                      "assembly-verify-full", "assembly-render",
                      "assembly-argv-entry"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver bundle assembly\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver bundle assembly\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-forged-package", "refuse-forged-executable",
                      "refuse-foreign-backend-executable",
                      "refuse-colliding-executables", "refuse-no-legs",
                      "refuse-bad-argv", "refuse-serve-leg",
                      "refuse-stale-members", "refuse-stale-key",
                      "refuse-stale-receipt-line",
                      "refuse-stale-bundle-sources"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"DriverBundleAssembly references {token}")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER / "UnifiedCli.hs",
                     DRIVER / "InTreeMstgPipeline.hs",
                     DRIVER / "DriverClosure.hs", DRIVER / "DriverIncremental.hs",
                     DRIVER / "DriverIncrementalBuild.hs",
                     DRIVER / "DriverBundle.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B13_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B13 identifier {token}")


if __name__ == "__main__":
    unittest.main()
