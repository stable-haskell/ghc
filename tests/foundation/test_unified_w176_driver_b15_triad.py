# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B15 (unified:driver-bundle-cli-verify).

Regression: B14 prints a bundle manifest line but nothing re-checks a
claimed line against the argv that produced it. Pre-fix the probe does
not build (no ``BundleCliVerify`` module). Post-fix
``native-hs/driver/BundleCliVerify.hs`` re-derives the line through the
checked assembly and names the first stale field (see Note [Unified
driver bundle CLI verification]).

Positive (+): fresh line accepted, parse round-trip, determinism.

Negative (-): changed sources, forged key/legs/executables, malformed
line, empty leg, non-bundle argv, no process delegation, B15 identifiers
only in the new module.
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
INCR = DRIVER / "BundleCliVerify.hs"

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

verify :: String -> Maybe (Either String ())
verify line = verifyLegsCli two line sample deps ["Prelude"]

replace :: String -> String -> String -> String
replace _ _ [] = []
replace old new s@(c : cs)
  | old `isPrefixOf` s = new ++ replace old new (drop (length old) s)
  | otherwise = c : replace old new cs

main :: IO ()
main = do
  r1 <- check "selfcheck-b14-preserved"
    (length bundleCliPathSelfCheck == 5 && all sciPassed bundleCliPathSelfCheck)
  r2 <- check "selfcheck-b13-preserved"
    (length driverBundleAssemblySelfCheck == 8 && all sciPassed driverBundleAssemblySelfCheck)
  r3 <- check "selfcheck-b12-preserved"
    (length driverBundleSelfCheck == 8 && all sciPassed driverBundleSelfCheck)
  r4 <- check "selfcheck-b11-preserved"
    (length driverIncrementalBuildSelfCheck == 8 && all sciPassed driverIncrementalBuildSelfCheck)
  r5 <- check "selfcheck-b9-preserved"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  r6 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p1 <- check "verify-selfcheck-all-ok"
    (length bundleCliVerifySelfCheck == 5 && all sciPassed bundleCliVerifySelfCheck)
  p2 <- check "verify-accepts-fresh" (verify fresh == Just (Right ()))
  p3 <- check "verify-parse-fields"
    (fmap mlLegs (parseManifestLine fresh) == Just "2" && fmap (length . mlKey) (parseManifestLine fresh) == Just 16)
  p4 <- check "verify-deterministic" (verify fresh == verify fresh)
  n1 <- check "refuse-forged-key"
    (verify (replace "key=" "key=0" fresh) == Just (Left "manifest: stale key"))
  n2 <- check "refuse-forged-legs"
    (verify (replace "legs=2" "legs=3" fresh) == Just (Left "manifest: stale legs"))
  n3 <- check "refuse-forged-executables"
    (verify (replace "executables=" "executables=x," fresh) == Just (Left "manifest: stale executables"))
  n4 <- check "refuse-changed-sources"
    (verifyLegsCli two fresh [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]] deps ["Prelude"]
       == Just (Left "manifest: stale key"))
  n5 <- check "refuse-malformed-line"
    (verify "garbage" == Just (Left "manifest: malformed claimed line")
       && verify "" == Just (Left "manifest: malformed claimed line")
       && verify (fresh ++ " extra=1") == Just (Left "manifest: malformed claimed line"))
  n6 <- check "refuse-empty-field"
    (verify (replace "key=" "key= " fresh) == Just (Left "manifest: malformed claimed line"))
  n7 <- check "refuse-empty-leg"
    (fmap (either (const True) (const False)) (verifyLegsCli ["a", "--and"] fresh sample deps ["Prelude"]) == Just True)
  n8 <- check "refuse-not-a-bundle"
    (verifyLegsCli ["-fjvm", "Foo.hs"] fresh sample deps ["Prelude"] == Nothing)
  let oks = [r1, r2, r3, r4, r5, r6, p1, p2, p3, p4, n1, n2, n3, n4, n5, n6, n7, n8]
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


B15_IDENTIFIERS = (
    "BundleCliVerify", "ManifestLine", "parseManifestLine", "verifyLegsCli",
    "bundleCliVerifySelfCheck",
)

EARLIER_UNTOUCHED = (
    "UnifiedBackend.hs", "UnifiedCli.hs", "InTreeMstgPipeline.hs",
    "DriverClosure.hs", "DriverIncremental.hs", "DriverIncrementalBuild.hs",
    "DriverBundle.hs", "DriverBundleAssembly.hs", "BundleCliPath.hs", "Main.hs",
)


class UnifiedW176DriverB15TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w176-b15-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B15 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B15 probe failed:\n" + cls.output[-4000:]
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
        self._passes(("selfcheck-b14-preserved", "selfcheck-b13-preserved",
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
        self._passes(("verify-selfcheck-all-ok", "verify-accepts-fresh",
                      "verify-parse-fields", "verify-deterministic"))

    def test_positive_note_defined_once(self) -> None:
        src = INCR.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver bundle CLI verification\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver bundle CLI verification\]", src)), 3)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-forged-key", "refuse-forged-legs",
                      "refuse-forged-executables", "refuse-changed-sources",
                      "refuse-malformed-line", "refuse-empty-field",
                      "refuse-empty-leg", "refuse-not-a-bundle"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(INCR)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"BundleCliVerify references {token}")

    def test_negative_slice_stays_in_owned_modules(self) -> None:
        for name in EARLIER_UNTOUCHED:
            src = (DRIVER / name).read_text(encoding="utf-8")
            for token in B15_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{name} carries B15 identifier {token}")


if __name__ == "__main__":
    unittest.main()
