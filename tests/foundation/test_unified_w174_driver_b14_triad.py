# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B14 (unified:driver-bundle-cli-path).

Regression: B13 assembles bundles but no command line reached it; a
multi-target argv ended on the single-leg usage path. Pre-fix the probe
does not build (no ``BundleCliPath`` module). Post-fix
``native-hs/driver/BundleCliPath.hs`` splits ``--and``-joined legs, runs
the checked assembly, and ``Main.hs`` reports the legs on its refusal path
(see Note [Unified driver bundle CLI path]). Single-leg argv bytes are
unchanged.

Positive (+): split, manifest line, per-leg plan lines, determinism.

Negative (-): empty legs, conflicting backend leg, non-bundle argv,
no process delegation, B14 identifiers only in the new module and Main.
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
INCR = DRIVER / "BundleCliPath.hs"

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

import Data.List (isPrefixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import BundleCliPath
import DriverBundle
import DriverBundleAssembly
import DriverClosure
import DriverIncrementalBuild
import InTreeMstgPipeline

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sample :: [MstgInput]
sample = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

two :: [String]
two = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]

run :: [String] -> Maybe (Either DriverDiag String)
run a = runLegsCli a sample deps ["Prelude"]

main :: IO ()
main = do
  r1 <- check "selfcheck-b13-preserved"
    (length driverBundleAssemblySelfCheck == 8 && all sciPassed driverBundleAssemblySelfCheck)
  r2 <- check "selfcheck-b12-preserved"
    (length driverBundleSelfCheck == 8 && all sciPassed driverBundleSelfCheck)
  r3 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r4 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r5 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p1 <- check "cli-selfcheck-all-ok"
    (length bundleCliPathSelfCheck == 5 && all sciPassed bundleCliPathSelfCheck)
  p2 <- check "cli-split-two"
    (splitLegs two == Just (Right [["--make", "Foo.hs"], ["-fclr", "Foo.hs"]]))
  p3 <- check "cli-manifest-line"
    (fmap (fmap (isPrefixOf "manifest: legs=2 key=")) (run two) == Just (Right True))
  p4 <- check "cli-matches-direct-assembly"
    (fmap (either (const "") id) (run two)
       == Just (either (const "") renderBundleManifest
                  (assembleBundleArgv [(["--make", "Foo.hs"], Nothing), (["-fclr", "Foo.hs"], Nothing)] sample deps ["Prelude"])))
  p5 <- check "cli-describe-lines"
    (fmap (length . lines) (describeLegsSelection two) == Just 3)
  p6 <- check "cli-deterministic" (run two == run two)
  n1 <- check "refuse-not-a-bundle"
    (describeLegsSelection ["-fjvm", "Foo.hs"] == Nothing && run ["-fjvm", "Foo.hs"] == Nothing)
  n2 <- check "refuse-empty-leading-leg"
    (fmap (either ddMessage id) (run ["--and", "Foo.hs"]) == Just "bundle: empty leg around --and")
  n3 <- check "refuse-empty-trailing-leg"
    (fmap (either ddStage id) (run ["Foo.hs", "--and"]) == Just "cli")
  n4 <- check "refuse-empty-doubled-leg"
    (fmap (either ddStage id) (run ["a", "--and", "--and", "b"]) == Just "cli")
  n5 <- check "refuse-conflicting-leg"
    (fmap (either ddStage id) (run ["-fjvm", "-fclr", "x.hs", "--and", "-fclr", "x.hs"]) == Just "cli")
  n6 <- check "refuse-same-backend-twice"
    (fmap (either (const "refused") id) (run ["-fclr", "a.hs", "--and", "-fclr", "a.hs"]) == Just "refused")
  n7 <- check "describe-refuses-empty-leg"
    (fmap (isPrefixOf "plan: refuse:") (describeLegsSelection ["--and"]) == Just True)
  let oks = [r1, r2, r3, r4, r5, p1, p2, p3, p4, p5, p6, n1, n2, n3, n4, n5, n6, n7]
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


B14_IDENTIFIERS = (
    "BundleCliPath", "legSeparator", "splitLegs", "describeLegsSelection",
    "runLegsCli", "bundleCliPathSelfCheck",
)

EARLIER_UNTOUCHED = (
    "UnifiedBackend.hs", "UnifiedCli.hs", "InTreeMstgPipeline.hs",
    "DriverClosure.hs", "DriverIncremental.hs", "DriverIncrementalBuild.hs",
    "DriverBundle.hs", "DriverBundleAssembly.hs",
)


class UnifiedW174DriverB14TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w174-b14-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B14 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B14 probe failed:\n" + cls.output[-4000:]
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
        self.assertEqual(int(counts["assertions"].group(1)), 18)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b13-preserved", "selfcheck-b12-preserved",
                      "selfcheck-b11-preserved", "selfcheck-b9-preserved",
                      "selfcheck-b3-preserved"))

    def test_regression_lane_gate_compiles(self) -> None:
        """``Main.hs`` typechecks strictly with the new CLI wiring."""
        with tempfile.TemporaryDirectory() as tmp:
            res = _run([self.ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                        "-inative-hs/ghcd", "-i" + str(DRIVER), "-outputdir", tmp,
                        str(DRIVER_MAIN)], 280)
            self.assertEqual(res.returncode, 0,
                             res.stderr.decode("utf-8", "replace")[-4000:])

    def test_regression_single_leg_usage_unchanged(self) -> None:
        """Main source calls the bundle path only through the optional line."""
        src = DRIVER_MAIN.read_text(encoding="utf-8")
        self.assertIn("mapM_ (hPutStrLn stderr) (describeLegsSelection args)", src)

    # -- positive (+) ----------------------------------------------------
    def test_positive_cli_path(self) -> None:
        self._passes(("cli-selfcheck-all-ok", "cli-split-two",
                      "cli-manifest-line", "cli-matches-direct-assembly",
                      "cli-describe-lines", "cli-deterministic"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver bundle CLI path\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver bundle CLI path\]", src)), 3)

    def test_positive_main_end_to_end(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            exe = Path(tmp) / "linkmeta"
            build = _run([self.ghc, "--make", "-O0", "-i" + str(DRIVER),
                          "-inative-hs/ghcd", "-outputdir", tmp,
                          str(DRIVER_MAIN), "-o", str(exe)], 280)
            self.assertEqual(build.returncode, 0,
                             build.stderr.decode("utf-8", "replace")[-3000:])
            res = _run([str(exe), "-fjvm", "Foo.hs", "--and", "-fclr", "Foo.hs"], 30)
            err = res.stderr.decode("utf-8", "replace")
            self.assertNotEqual(res.returncode, 0)
            self.assertIn("bundle: legs=2", err)
            self.assertIn("plan: compile -fclr", err)
            single = _run([str(exe), "-fjvm", "Foo.hs"], 30)
            self.assertNotIn("bundle:", single.stderr.decode("utf-8", "replace"))

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-not-a-bundle", "refuse-empty-leading-leg",
                      "refuse-empty-trailing-leg", "refuse-empty-doubled-leg",
                      "refuse-conflicting-leg", "refuse-same-backend-twice",
                      "describe-refuses-empty-leg"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"BundleCliPath references {token}")

    def test_negative_slice_stays_in_owned_modules(self) -> None:
        for name in EARLIER_UNTOUCHED:
            src = (DRIVER / name).read_text(encoding="utf-8")
            for token in B14_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{name} carries B14 identifier {token}")


if __name__ == "__main__":
    unittest.main()
