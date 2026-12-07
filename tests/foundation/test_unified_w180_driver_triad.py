# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B21 (unified:driver-bundle-digest-binding).

Regression: a B13 ``BundleManifest`` names per-leg output files but nothing
binds those names to the compilation that produced them: a manifest line can
be repointed at a forged executable, a stale closure, or a truncated leg set
without changing shape. Pre-fix the probe fails to build
(``DriverBundleDigest`` is undefined); post-fix ``memberDigest`` binds every
member to its artifact digest, ``convergeManifest`` proves cross-backend
convergence across ``-fjvm``/``-fclr``/``-fllvm``/``-fwasmgc``, and the
verifiers refuse every forgery fail-closed (see Note [Unified driver bundle
digest binding]).

Positive (+): four-leg convergence over the managed emission set, distinct
digests per leg, determinism, key follows sources and leg order, strict
typecheck under ``-Wall -Werror ... -Wmissing-export-lists``.

Negative (-): single leg, no legs, duplicate backend, forged executable,
stale sources, conflicting argv (``cli`` stage), daemon argv (``mstg``
stage); the new module carries no process/Python/file glue, no partial
Prelude calls, and no catch-all wildcard branches.
"""

from __future__ import annotations

import glob
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
SRC = DRIVER / "DriverBundleDigest.hs"
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
PARTIAL = re.compile(
    r"(?<![\w'.])(?:last|init|foldr1|foldl1|fromJust)\s+[a-z(]"
    r"|(?<![\w'])read\s+[a-z(]|\s!!\s|\bText\.head\b")
WILDCARD = re.compile(r"(?<![\w'])_(?![\w'])")
NOTE = "Unified driver bundle digest binding"
NEW_IDENTIFIERS = (
    "memberDigest", "digestManifest", "verifyBundleDigests",
    "convergeManifest", "convergeBundleArgv", "verifyConvergedInputs",
    "managedEmissionLegs", "driverBundleDigestSelfCheck",
)
EARLIER_MODULES = (
    "DriverBundle.hs", "DriverBundleAssembly.hs", "DriverClosure.hs",
    "DriverIncremental.hs", "DriverIncrementalBuild.hs",
    "InTreeMstgPipeline.hs", "UnifiedBackend.hs", "UnifiedCli.hs",
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


HARNESS_MAIN = r"""
module Main (main) where

import Data.List (nub)

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DriverBundle (runBundle)
import DriverBundleAssembly
  ( BundleManifest (..)
  , BundleMember (..)
  , assembleBundle
  )
import DriverBundleDigest
import DriverClosure (ClosureReceipt)
import InTreeMstgPipeline
  ( DriverDiag (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  )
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

jvmJob, clrJob, llvmJob, wasmgcJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
llvmJob = PlanCompileJob (CompilerJob BackendLlvm ["-fllvm", "Foo.hs"])
wasmgcJob = PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])

legs :: [(UnifiedDriverPlan, Maybe ClosureReceipt)]
legs = [(jvmJob, Nothing), (clrJob, Nothing), (llvmJob, Nothing), (wasmgcJob, Nothing)]

swappedLegs :: [(UnifiedDriverPlan, Maybe ClosureReceipt)]
swappedLegs = [(wasmgcJob, Nothing), (llvmJob, Nothing), (clrJob, Nothing), (jvmJob, Nothing)]

argvLegs :: [([String], Maybe ClosureReceipt)]
argvLegs =
  [ (["--make", "Foo.hs"], Nothing)
  , (["-fclr", "Foo.hs"], Nothing)
  , (["-fllvm", "Foo.hs"], Nothing)
  , (["-fwasmgc", "Foo.hs"], Nothing)
  ]

manifestOf :: [MstgInput] -> Either DriverDiag BundleManifest
manifestOf ins = runBundle legs ins deps ["Prelude"] >>= assembleBundle

fourManifest :: Either DriverDiag BundleManifest
fourManifest = manifestOf sampleTwo

fourDigests :: Either DriverDiag BundleDigests
fourDigests = fourManifest >>= convergeManifest

swappedDigests :: Either DriverDiag BundleDigests
swappedDigests = runBundle swappedLegs sampleTwo deps ["Prelude"] >>= assembleBundle >>= convergeManifest

singleManifest :: Either DriverDiag BundleManifest
singleManifest = runBundle [(jvmJob, Nothing)] sampleTwo deps ["Prelude"] >>= assembleBundle

doubleManifest :: Either DriverDiag BundleManifest
doubleManifest = fmap doubleBundle fourManifest
  where
    doubleBundle :: BundleManifest -> BundleManifest
    doubleBundle manifest =
      BundleManifest (bmMembers manifest ++ bmMembers manifest) (bmKey manifest) (bmReceipt manifest)

forgeExecutable :: BundleMember -> BundleMember
forgeExecutable member =
  BundleMember (bmBackend member) "forged.exe" (bmPackage member)
    (bmClosureKey member) (bmReused member) (bmEmitted member)

forgeManifest :: BundleManifest -> BundleManifest
forgeManifest manifest =
  BundleManifest (map forgeExecutable (bmMembers manifest)) (bmKey manifest) (bmReceipt manifest)

nubDigests :: BundleDigests -> [String]
nubDigests digests = nub (map mdDigest (bdsMembers digests))

messageOf :: Either DriverDiag BundleDigests -> String
messageOf result = either ddMessage (const "") result

stageOf :: Either DriverDiag BundleDigests -> String
stageOf result = either ddStage (const "") result

checkFresh :: BundleManifest -> Bool
checkFresh manifest =
  verifyConvergedInputs (digestManifest manifest) manifest legs sampleTwo deps ["Prelude"] == Right ()

checkForged :: BundleManifest -> Bool
checkForged manifest =
  verifyBundleDigests (digestManifest manifest) (forgeManifest manifest)
    == Left "digest: stale member digests"

checkStale :: BundleManifest -> Bool
checkStale manifest =
  verifyConvergedInputs (digestManifest manifest) manifest legs changedLib deps ["Prelude"]
    == Left "manifest: stale members"

main :: IO ()
main = do
  r1 <- check "selfcheck-all-ok"
    (length driverBundleDigestSelfCheck == 14 && all sciPassed driverBundleDigestSelfCheck)
  p1 <- check "four-legs-converge"
    (either (const False) (\d -> length (bdsMembers d) == 4) fourDigests)
  p2 <- check "digests-distinct-per-leg"
    (either (const False) (\d -> length (nubDigests d) == 4) fourDigests)
  p3 <- check "digest-deterministic"
    (fmap bdsKey fourDigests == fmap bdsKey (fourManifest >>= convergeManifest))
  p4 <- check "managed-set-exact"
    (managedEmissionLegs == [BackendJvm, BackendClr, BackendLlvm, BackendWasmGc])
  p5 <- check "key-follows-sources"
    (fmap bdsKey fourDigests /= fmap bdsKey (manifestOf changedLib >>= convergeManifest))
  p6 <- check "key-follows-leg-order"
    (fmap bdsKey fourDigests /= fmap bdsKey swappedDigests)
  p7 <- check "argv-converges"
    (either (const False) (\d -> length (bdsMembers d) == 4)
      (convergeBundleArgv argvLegs sampleTwo deps ["Prelude"]))
  p8 <- check "inputs-verify-fresh"
    (either (const False) checkFresh fourManifest)
  n1 <- check "refuse-single-leg"
    (messageOf (singleManifest >>= convergeManifest) == "digest: bundle has fewer than two legs")
  n2 <- check "refuse-no-legs"
    (messageOf (convergeManifest (BundleManifest [] "key" "receipt")) == "digest: bundle has no legs")
  n3 <- check "refuse-duplicate-backend"
    (messageOf (doubleManifest >>= convergeManifest) == "digest: bundle repeats a backend leg")
  n4 <- check "refuse-forged-executable"
    (either (const False) checkForged fourManifest)
  n5 <- check "refuse-stale-sources"
    (either (const False) checkStale fourManifest)
  n6 <- check "refuse-conflict-argv"
    (stageOf (convergeBundleArgv [(["-fjvm", "-fclr", "Foo.hs"], Nothing)] sampleTwo deps ["Prelude"]) == "cli")
  n7 <- check "refuse-daemon-argv"
    (stageOf (convergeBundleArgv [(["--lsp"], Nothing)] sampleTwo deps ["Prelude"]) == "mstg")
  let oks = [r1, p1, p2, p3, p4, p5, p6, p7, p8, n1, n2, n3, n4, n5, n6, n7]
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show (length oks))
  putStrLn ("failures: " ++ show bad)
  if bad == 0 then return () else exitFailure
"""


def _find_ghc() -> str:
    import os
    cands = []
    if os.environ.get("PINNED_GHC"):
        cands.append(os.environ["PINNED_GHC"])
    cands.extend(sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    cands.append("ghc")
    for cand in cands:
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _run(args: list[str], timeout: int) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout, check=False, cwd=str(ROOT))


class UnifiedW180DriverTriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w180-driver-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", "-j4", *STRICT_FLAGS,
                      "-inative-hs/ghcd", "-inative-hs/driver",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 580)
        if build.returncode != 0:
            raise AssertionError("B21 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B21 probe failed:\n" + cls.output[-4000:]
                                 + proc.stderr.decode("utf-8", "replace")[-2000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _passes(self, names: tuple[str, ...]) -> None:
        for name in names:
            self.assertIn(f"[PASS] {name}", self.output)

    # -- regression ------------------------------------------------------
    def test_regression_probe_green(self) -> None:
        self.assertRegex(self.output, r"(?m)^assertions: 16$")
        self.assertRegex(self.output, r"(?m)^failures: 0$")

    def test_regression_identifiers_defined(self) -> None:
        src = SRC.read_text(encoding="utf-8")
        for ident in NEW_IDENTIFIERS:
            self.assertIn(ident, src, ident)

    # -- positive (+) ----------------------------------------------------
    def test_positive_convergence(self) -> None:
        self._passes(("selfcheck-all-ok", "four-legs-converge",
                      "digests-distinct-per-leg", "digest-deterministic",
                      "managed-set-exact"))

    def test_positive_key_binding(self) -> None:
        self._passes(("key-follows-sources", "key-follows-leg-order",
                      "argv-converges", "inputs-verify-fresh"))

    def test_positive_note_defined_once(self) -> None:
        src = SRC.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            rf"^-- Note \[{re.escape(NOTE)}\]", src, re.M)), 1)
        self.assertGreaterEqual(len(re.findall(
            rf"See Note \[{re.escape(NOTE)}\]", src)), 3)

    def test_positive_module_strict_clean(self) -> None:
        proc = _run([self.ghc, "-fno-code", *STRICT_FLAGS,
                     "-inative-hs/ghcd", "-inative-hs/driver",
                     "-outputdir", str(self.tmp / "chk"), str(SRC)], 580)
        self.assertEqual(proc.returncode, 0,
                         proc.stderr.decode("utf-8", "replace")[-4000:])

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-single-leg", "refuse-no-legs",
                      "refuse-duplicate-backend", "refuse-forged-executable",
                      "refuse-stale-sources", "refuse-conflict-argv",
                      "refuse-daemon-argv"))

    def test_negative_no_spawn(self) -> None:
        code = strip_noise(SRC.read_text(encoding="utf-8")).lower()
        for token in ("system.process", "createprocess", "readprocess",
                      "callprocess", "spawnprocess", "subprocess", "python",
                      "readfile", "system.io"):
            self.assertNotIn(token, code, f"B21 module references {token}")

    def test_negative_no_wildcards_or_partials(self) -> None:
        code = strip_noise(SRC.read_text(encoding="utf-8"))
        self.assertEqual(WILDCARD.findall(code), [])
        self.assertEqual(PARTIAL.findall(code), [])
        # The scanners themselves stay sighted: they catch injected shapes
        # while ignoring noise.
        self.assertTrue(WILDCARD.search(strip_noise("f _ = 1\n")))
        self.assertEqual(WILDCARD.findall(strip_noise("member_name = 1\n")), [])
        self.assertTrue(PARTIAL.search(strip_noise("f xs = last xs\n")))
        self.assertEqual(PARTIAL.findall(strip_noise('s = "last word"\n')), [])

    def test_negative_slice_stays_in_owned_module(self) -> None:
        for name in EARLIER_MODULES:
            src = (DRIVER / name).read_text(encoding="utf-8")
            for token in NEW_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{name} carries B21 identifier {token}")


if __name__ == "__main__":
    unittest.main()
