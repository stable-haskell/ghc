# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B9 (unified:driver-closure).

Regression: after B8 an executable receipt named its package but no
fold gave it a deterministic cache identity, so a stale interface or
a dependency change could not be detected and two legs of one source
had nothing to tell their cache entries apart. Pre-fix the probe below
does not build (no ``DriverClosure`` module). Post-fix
``native-hs/driver/DriverClosure.hs`` adds per-module interface hashes,
dependency-propagating unit keys, a closure key, ``verifyClosureReceipt``
and ``verifyClosureChain`` (see Note [Unified driver closure keys]).
The Phase B3..B8 folds, ``Main.hs`` and the linkmeta lane stay
untouched and green.

Positive (+): determinism, declaration-order insensitivity, 16-digit
keys, change propagation to dependents, per-leg key separation, fresh
verification, chain naming.

Negative (-): stale interface/key/receipt, unresolved dependency,
roster mismatch, empty chain, duplicate package, plan refusals tagged
through the diagnostic bridge, no process delegation, B9 identifiers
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
CLOSURE = DRIVER / "DriverClosure.hs"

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

import Data.Either (isLeft, isRight)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DriverClosure
import GHC.Driver.Daemon (DaemonMode (..))
import InTreeMstgPipeline
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

boot :: [String]
boot = ["Prelude"]

jvmJob, clrJob, nocodeJob, serveJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
nocodeJob = PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])
serveJob = PlanServeDaemon DaemonLsp

closeIn :: UnifiedDriverPlan -> [MstgInput] -> Either DriverDiag ClosureReceipt
closeIn plan inputs = closeDriverPlan plan inputs deps boot

keyOf :: Either DriverDiag ClosureReceipt -> Either DriverDiag String
keyOf = fmap crKey

main :: IO ()
main = do
  r01 <- check "selfcheck-b8-preserved"
    (length driverAssembleSelfCheck == 17 && all sciPassed driverAssembleSelfCheck)
  r02 <- check "selfcheck-b7-preserved"
    (length driverLinkSelfCheck == 14 && all sciPassed driverLinkSelfCheck)
  r03 <- check "selfcheck-b3-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  p01 <- check "closure-selfcheck-all-ok"
    (length driverClosureSelfCheck == 14 && all sciPassed driverClosureSelfCheck)
  p02 <- check "closure-deterministic" (closeIn jvmJob sampleTwo == closeIn jvmJob sampleTwo)
  p03 <- check "closure-decl-order-insensitive"
    (keyOf (closeIn jvmJob [MstgInput "LibA" ["g", "f"], MstgInput "Main" ["main"]]) == keyOf (closeIn jvmJob sampleTwo))
  p04 <- check "closure-key-hex16"
    (either (const False) (\c -> length (crKey c) == 16 && all (`elem` "0123456789abcdef") (crKey c)) (closeIn jvmJob sampleTwo))
  p05 <- check "closure-change-propagates"
    (case (closeIn jvmJob sampleTwo, closeIn jvmJob [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]) of
      (Right a, Right b) -> map ukKey (crUnits a) /= map ukKey (crUnits b)
                              && ukInterface (last (crUnits a)) == ukInterface (last (crUnits b))
      _ -> False)
  p06 <- check "closure-legs-differ" (keyOf (closeIn jvmJob sampleTwo) /= keyOf (closeIn clrJob sampleTwo))
  p07 <- check "closure-verify-fresh"
    (either (const False) (\c -> verifyClosureReceipt c sampleTwo deps == Right ()) (closeIn jvmJob sampleTwo))
  p08 <- check "closure-receipt-line"
    (either (const False) (\c -> take 17 (renderClosureReceipt c) == "cache: -fjvm key=" && ' ' `elem` renderClosureReceipt c) (closeIn jvmJob sampleTwo))
  p09 <- check "chain-two-legs"
    (case (closeIn jvmJob sampleTwo, closeIn clrJob sampleTwo) of
      (Right a, Right b) -> fmap (take 25) (verifyClosureChain [a, b]) == Right "cache: chain closures=2 k"
      _ -> False)
  n01 <- check "refuse-stale-interface"
    (either (const False) (\c -> verifyClosureReceipt c [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]] deps
                                  == Left "cache: stale interface hash for module LibA") (closeIn jvmJob sampleTwo))
  n02 <- check "refuse-stale-key"
    (either (const False) (\c -> verifyClosureReceipt c { crKey = "0000000000000000" } sampleTwo deps
                                  == Left "cache: stale closure key") (closeIn jvmJob sampleTwo))
  n03 <- check "refuse-stale-receipt"
    (either (const False) (\c -> verifyClosureReceipt c { crReceipt = "cache: forged" } sampleTwo deps
                                  == Left "cache: stale receipt line") (closeIn jvmJob sampleTwo))
  n04 <- check "refuse-stale-dependency-unit"
    (either (const False) (\c -> verifyClosureReceipt c sampleTwo [] == Left "cache: stale unit key for module Main"
                                 ) (closeIn jvmJob sampleTwo))
  n05 <- check "refuse-unresolved-dependency"
    (either (const False) (\c -> closeDriverPackage (crExe c) sampleTwo [("Main", ["Ghost"])]
                                  == Left "cache: module Main depends on unresolved module Ghost") (closeIn jvmJob sampleTwo))
  n06 <- check "refuse-roster-mismatch"
    (either (const False) (\c -> closeDriverPackage (crExe c) [MstgInput "Main" ["main"]] []
                                  == Left "cache: source roster does not match linked home roster") (closeIn jvmJob sampleTwo))
  n07 <- check "refuse-empty-chain" (verifyClosureChain [] == Left "cache: no closure receipts")
  n08 <- check "refuse-duplicate-package"
    (either (const False) (\c -> isLeft (verifyClosureChain [c, c])) (closeIn jvmJob sampleTwo))
  n09 <- check "refuse-forged-chain-receipt"
    (either (const False) (\c -> isLeft (verifyClosureChain [c { crReceipt = "x" }])) (closeIn jvmJob sampleTwo))
  n10 <- check "refuse-plan-stage-tagged"
    (fmap ddStage (either Right (const (Left ())) (closeIn nocodeJob sampleTwo)) == Right "plan")
  n11 <- check "refuse-link-stage-tagged"
    (fmap ddStage (either Right (const (Left ())) (closeDriverPlan jvmJob [MstgInput "Prelude" ["f"]] [] boot)) == Right "link")
  n12 <- check "refuse-empty-inputs" (isLeft (closeIn jvmJob []))
  n13 <- check "refuse-chain-order-sensitive"
    (case (closeIn jvmJob sampleTwo, closeIn clrJob sampleTwo) of
      (Right a, Right b) -> isRight (verifyClosureChain [a, b]) && verifyClosureChain [a, b] /= verifyClosureChain [b, a]
      _ -> False)
  n14 <- check "refuse-serve-plan-tagged"
    (closeIn serveJob sampleTwo
      == Left (DriverDiag "mstg" DiagError "mstg: plan serves lsp in-process; no compilation to verify"))
  let oks = [r01, r02, r03, p01, p02, p03, p04, p05, p06, p07, p08, p09
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14]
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


B9_IDENTIFIERS = (
    "DriverClosure", "ClosureReceipt", "UnitKey", "interfaceHash",
    "closeDriverPackage", "closeDriverPlan", "verifyClosureReceipt",
    "verifyClosureChain", "driverClosureSelfCheck",
)


class UnifiedW169DriverB9TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w169-b9-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 300)
        if build.returncode != 0:
            raise AssertionError("B9 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B9 probe failed:\n" + cls.output[-4000:]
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
        self.assertEqual(int(counts["assertions"].group(1)), 26)  # type: ignore[union-attr]
        self.assertEqual(int(counts["failures"].group(1)), 0)  # type: ignore[union-attr]
        self.assertEqual(int(counts["skips"].group(1)), 0)  # type: ignore[union-attr]

    def test_regression_earlier_phases_preserved(self) -> None:
        self._passes(("selfcheck-b8-preserved", "selfcheck-b7-preserved",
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
    def test_positive_closure_keys(self) -> None:
        self._passes(("closure-selfcheck-all-ok", "closure-deterministic",
                      "closure-decl-order-insensitive", "closure-key-hex16",
                      "closure-change-propagates", "closure-legs-differ",
                      "closure-verify-fresh", "closure-receipt-line",
                      "chain-two-legs"))

    def test_positive_note_defined_once(self) -> None:
        src = CLOSURE.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[Unified driver closure keys\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            r"See Note \[Unified driver closure keys\]", src)), 4)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-stale-interface", "refuse-stale-key",
                      "refuse-stale-receipt", "refuse-stale-dependency-unit",
                      "refuse-unresolved-dependency", "refuse-roster-mismatch",
                      "refuse-empty-chain", "refuse-duplicate-package",
                      "refuse-forged-chain-receipt", "refuse-plan-stage-tagged",
                      "refuse-link-stage-tagged", "refuse-empty-inputs",
                      "refuse-chain-order-sensitive", "refuse-serve-plan-tagged"))

    def test_negative_no_spawn(self) -> None:
        code = "\n".join(_code_lines(CLOSURE)).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"DriverClosure references {token}")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER / "UnifiedCli.hs",
                     DRIVER / "InTreeMstgPipeline.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B9_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B9 identifier {token}")


if __name__ == "__main__":
    unittest.main()
