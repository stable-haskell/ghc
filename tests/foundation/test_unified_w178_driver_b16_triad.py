# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B16 (unified:driver-bundle-cli-report).

Regression: B14 prints a manifest and B15 verifies one, but no single
entrypoint joins plan, manifest and verdict. Pre-fix the probe does not
build (no ``BundleCliReport`` module). Post-fix
``native-hs/driver/BundleCliReport.hs`` renders them together and refuses
a stale claim before any report line (see Note [Unified driver bundle CLI
report]).

Positive (+): plan+manifest report, fresh claim verified, determinism.

Negative (-): stale/malformed/repeated/empty claim, empty leg, non-bundle argv,
no process delegation, B16 identifiers only in the new module.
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
INCR = DRIVER / "BundleCliReport.hs"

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

import BundleCliPath
import BundleCliReport
import BundleCliVerify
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

fresh :: String
fresh = case runLegsCli two sample deps ["Prelude"] of
  Just (Right l) -> l
  _ -> ""

report :: [String] -> Maybe (Either String [String])
report a = bundleCliReport a sample deps ["Prelude"]

main :: IO ()
main = do
  r1 <- check "selfcheck-b15-preserved"
    (length bundleCliVerifySelfCheck == 5 && all sciPassed bundleCliVerifySelfCheck)
  r2 <- check "selfcheck-b14-preserved"
    (length bundleCliPathSelfCheck == 5 && all sciPassed bundleCliPathSelfCheck)
  r3 <- check "selfcheck-b13-preserved"
    (length driverBundleAssemblySelfCheck == 8 && all sciPassed driverBundleAssemblySelfCheck)
  r4 <- check "selfcheck-b12-preserved"
    (length driverBundleSelfCheck == 8 && all sciPassed driverBundleSelfCheck)
  r5 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r6 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r7 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p1 <- check "report-selfcheck-all-ok"
    (length bundleCliReportSelfCheck == 6 && all sciPassed bundleCliReportSelfCheck)
  p2 <- check "report-plan-and-manifest"
    (fmap (fmap length) (report two) == Just (Right 4)
       && fmap (fmap last) (report two) == Just (Right fresh))
  p3 <- check "report-verifies-fresh"
    (fmap (fmap last) (report (two ++ [verifyFlag ++ fresh])) == Just (Right "verify: ok"))
  p4 <- check "report-deterministic"
    (report (two ++ [verifyFlag ++ fresh]) == report (two ++ [verifyFlag ++ fresh]))
  p5 <- check "report-claim-position-independent"
    (report ([verifyFlag ++ fresh] ++ two) == report (two ++ [verifyFlag ++ fresh]))
  n1 <- check "refuse-stale-claim"
    (report (two ++ [verifyFlag ++ "manifest: legs=9 key=0 executables=x emitted=0 reused=0"])
       == Just (Left "manifest: stale legs"))
  n2 <- check "refuse-malformed-claim"
    (report (two ++ [verifyFlag ++ "garbage"]) == Just (Left "manifest: malformed claimed line"))
  n3 <- check "refuse-repeated-claim"
    (report (two ++ [verifyFlag ++ fresh, verifyFlag ++ fresh])
       == Just (Left "report: repeated --verify-manifest"))
  n4 <- check "refuse-empty-claim"
    (report (two ++ [verifyFlag]) == Just (Left "report: empty --verify-manifest claim"))
  n5 <- check "refuse-empty-leg"
    (fmap (either (const True) (const False)) (report ["a", "--and"]) == Just True)
  n6 <- check "refuse-not-a-bundle"
    (report ["-fjvm", "Foo.hs"] == Nothing
       && report ["-fjvm", "Foo.hs", verifyFlag ++ fresh] == Nothing)
  n7 <- check "refuse-repeated-claim-needs-bundle"
    (report ["-fjvm", verifyFlag ++ "a", verifyFlag ++ "b"] == Nothing)
  let oks = [r1, r2, r3, r4, r5, r6, r7, p1, p2, p3, p4, p5, n1, n2, n3, n4, n5, n6, n7]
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


B16_IDENTIFIERS = (
    "BundleCliReport", "bundleCliReport", "extractVerifyClaim", "verifyFlag",
    "bundleCliReportSelfCheck",
)

EARLIER_UNTOUCHED = (
    "UnifiedBackend.hs", "UnifiedCli.hs", "InTreeMstgPipeline.hs",
    "DriverClosure.hs", "DriverIncremental.hs", "DriverIncrementalBuild.hs",
    "DriverBundle.hs", "DriverBundleAssembly.hs", "BundleCliPath.hs",
    "BundleCliVerify.hs", "Main.hs",
)


class UnifiedW178DriverB16TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w178-b16-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B16 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B16 probe failed:\n" + cls.output[-4000:]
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
        self._passes(("selfcheck-b15-preserved", "selfcheck-b14-preserved",
                      "selfcheck-b13-preserved",
                      "selfcheck-b12-preserved", "selfcheck-b11-preserved",
                      "selfcheck-b9-preserved", "selfcheck-b3-preserved"))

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
        self._passes(("report-selfcheck-all-ok", "report-plan-and-manifest",
                      "report-verifies-fresh", "report-deterministic",
                      "report-claim-position-independent"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver bundle CLI report\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver bundle CLI report\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-stale-claim", "refuse-malformed-claim",
                      "refuse-repeated-claim", "refuse-empty-claim",
                      "refuse-empty-leg", "refuse-not-a-bundle",
                      "refuse-repeated-claim-needs-bundle"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"BundleCliReport references {token}")

    def test_negative_slice_stays_in_owned_modules(self) -> None:
        for name in EARLIER_UNTOUCHED:
            src = (DRIVER / name).read_text(encoding="utf-8")
            for token in B16_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{name} carries B16 identifier {token}")


if __name__ == "__main__":
    unittest.main()
