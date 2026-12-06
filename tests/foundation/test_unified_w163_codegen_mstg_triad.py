#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 w163 ``native-hs/codegen/`` + ``native-hs/mstg/``.

Multi-target verification and advancement: the four gates
``check-mstg-canonical-rts``, ``check-mstg-phase0-cutover``,
``check-multiarch-native`` and ``check-stg-multitarget`` are verified via
``make``; this test pins the exact failing-first defects repaired in the
owned files so they cannot regress:

* regression: the build-breaking defects caught by this slice -- a
  three-argument ``go`` worklist with a two-argument signature in
  ``MstgToRv64Atoms`` (``rv64LinkReachable`` never compiled), ``-Wname-shadowing``
  accumulators in ``UnifiedGhcdDaemon``/``UnifiedMstgDriverMain``,
  ``-Widentities`` conversions in ``Arm64MstgCodegen``/``JvmProductionLower``/
  ``MstgToArm64Atoms``/``ClassFileWriter``, the phantom
  ``GhcJvm.Frontend.Paths`` import in ``StgMultiTargetDriver`` (the module
  ships in ``frontend/src``, outside every recipe ``-i`` path), the in-tree
  ``GHC.Driver.Backend`` shadow hijacking ``backendName``, and the stale
  ``opt:default-is-6pass`` pin after the deliberate ``MstgOpt`` growth to
  12 passes -- plus a scope guard proving no ``native-hs/plan/`` or
  ``native-hs/driver/`` file is touched.
* positive (+): valid boundary inputs through the repaired code paths --
  the owned ``MultiArchTarget`` matrix (all six targets, ``all`` expansion,
  per-ISA epoch isolation, cross-OS config sharing) and the real
  12-pass ``defaultPipeline`` inventory execute via a tiny compiled harness,
  the strict warning family stays green over the repaired driver closure,
  and one bounded ``stg-multitarget-check --only fib20`` leg runs the
  repaired driver end to end across all six targets with live execution.
* negative (-): malformed inputs fail closed deterministically -- unknown
  and empty ``--target`` spellings are refused with the byte-exact
  canonical diagnostic (exit 1 in the harness, exit 2 through the real
  driver binary), and an unknown ``--only`` fixture fails the suite
  closed with the valid-name list.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
MSTG = ROOT / "native-hs" / "mstg"
BUILD_BIN = ROOT / ".build" / "native-cli" / "bin"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# The exact warning family the slice must compile clean under.
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

STG_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-package", "array",
    "-package", "ghc",
    "-package", "ghc-boot",
]

STG_INCLUDES = [
    "-inative-hs/mstg",
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/jstg",
]

UNKNOWN_TARGET_MSG = (
    "unknown --target: bogus-target "
    "(want darwin-arm64|linux-arm64|win-arm64|"
    "linux-x86_64|win-amd64|linux-riscv64|all)"
)

EXPECTED_PASS_NAMES = [
    "peephole",
    "single-entry-selector",
    "virtual-con",
    "nullary-join-inline",
    "lambda-lift",
    "contify",
    "strict-fusion",
    "tmc",
    "worker-tier",
    "general-worker-tier",
    "peephole",
    "charge-coalesce",
]

HARNESS_SRC = r"""
module Main (main) where

import MultiArchTarget
import MstgOpt (defaultPipeline, passName)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["matrix"] -> do
      putStrLn ("count=" ++ show (length allTargets))
      putStrLn ("names=" ++ show (map targetName allTargets))
      putStrLn ("all-expands=" ++ show (parseTargets "all" == Right allTargets))
      let eps = BackendPassEpoch 1 2 3
      putStrLn ("epoch-arm64=" ++ show (targetEpoch eps TgtDarwinArm64))
      putStrLn ("epoch-x86_64=" ++ show (targetEpoch eps TgtLinuxX86_64))
      putStrLn ("epoch-rv64=" ++ show (targetEpoch eps TgtLinuxRv64))
      let bumped = eps { epArm64 = 9 }
      putStrLn ("epoch-isolated=" ++ show
        (targetEpoch bumped TgtLinuxX86_64 == 2
         && targetEpoch bumped TgtLinuxRv64 == 3
         && targetEpoch bumped TgtDarwinArm64 == 9))
      putStrLn ("cfg=" ++ show (map codegenConfig allTargets))
      putStrLn ("family=" ++ show (map (show . targetFamily) allTargets))
    ["opt"] -> do
      putStrLn ("passes=" ++ show (length defaultPipeline))
      putStrLn ("names=" ++ show (map passName defaultPipeline))
    ["parse", name] ->
      case parseTargets name of
        Right ts -> putStrLn ("PARSE-OK " ++ show (map targetName ts))
        Left err -> do
          putStrLn ("PARSE-FAIL " ++ err)
          exitWith (ExitFailure 1)
    _ -> do
      hPutStrLn stderr "usage: harness (matrix | opt | parse NAME)"
      exitWith (ExitFailure 2)
"""


def _find_ghc() -> str:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _required_binary(name: str, make_target: str) -> Path:
    candidate = BUILD_BIN / name
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(
        "built binary missing at %s; run `make %s` first" % (candidate, make_target)
    )


class UnifiedW163CodegenMstgTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w163-codegen-mstg-"))
        # -- regression core: the repaired driver closure typechecks under
        # the full mandated strict family (-fno-code: no code emitted).
        objdir = cls.tmp / "stg-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        probe = subprocess.run(
            [cls.ghc, "--make", "-fno-code", *STRICT_FLAGS,
             *STG_PKGS, *STG_INCLUDES,
             "-main-is", "Main", "native-hs/mstg/StgMultiTargetDriver.hs",
             "-outputdir", str(objdir)],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        assert probe.returncode == 0, (
            "strict -Wall -Werror probe of StgMultiTargetDriver failed:\n%s\n%s"
            % (probe.stdout[-2000:], probe.stderr[-4000:])
        )
        # -- positive harness: the real MultiArchTarget + MstgOpt closures.
        harness_dir = cls.tmp / "harness"
        harness_dir.mkdir(parents=True, exist_ok=True)
        (harness_dir / "Harness.hs").write_text(HARNESS_SRC)
        hobj = cls.tmp / "harness-obj"
        hobj.mkdir(parents=True, exist_ok=True)
        cls.harness = harness_dir / "harness"
        build = subprocess.run(
            [cls.ghc, "--make", "-O1", "-Wall", "-Werror",
             "-hide-all-packages",
             "-package", "base",
             "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/codegen", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(harness_dir / "Harness.hs"),
             "-outputdir", str(hobj), "-o", str(cls.harness)],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        assert build.returncode == 0, (
            "harness build failed:\n%s\n%s"
            % (build.stdout[-2000:], build.stderr[-4000:])
        )
        # -- live legs need the make-built binaries (verified via make).
        cls.driver = _required_binary(
            "ghc-stg-multitarget", "check-stg-multitarget")
        cls.check = _required_binary(
            "stg-multitarget-check", "check-stg-multitarget")
        for name, target in (
            ("jvm-unknown-java25-ghc-canonical", "check-mstg-canonical-rts"),
            ("mstg-canonical-rts-check", "check-mstg-canonical-rts"),
            ("mstg-phase0-cutover-check", "check-mstg-phase0-cutover"),
            ("mstg-multiarch-native", "check-multiarch-native"),
            ("multiarch-native-check", "check-multiarch-native"),
        ):
            _required_binary(name, target)
        java = shutil.which("java")
        if java is None:
            cls.live_out = None
            cls.live_err = "no java on PATH"
            return
        live = subprocess.run(
            [str(cls.check), "--driver", str(cls.driver),
             "--ghc", cls.ghc, "--java", java, "--only", "fib20"],
            capture_output=True, text=True, timeout=900, cwd=str(cls.tmp),
        )
        cls.live_out = live.stdout
        cls.live_err = live.stderr
        cls.live_code = live.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _harness(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.harness), *args],
            capture_output=True, text=True, timeout=120, cwd=str(self.tmp),
        )

    # -- regression: exact failing-first defects --------------------------

    def test_regression_shadowing_repairs(self) -> None:
        """The ``-Wname-shadowing`` accumulators keep their repaired names."""
        daemon = (MSTG / "UnifiedGhcdDaemon.hs").read_text(encoding="utf-8")
        self.assertIn("stripPadEnd rest = case BS.findIndexEnd", daemon)
        self.assertNotIn("stripPadEnd bs = case", daemon)
        main = (MSTG / "UnifiedMstgDriverMain.hs").read_text(encoding="utf-8")
        self.assertIn("collectItems [] acc = acc", main)
        self.assertIn("collectExpr _ acc = acc", main)
        self.assertIn("collectAlts (MstgAlt _ _ ae : rest) acc =", main)
        self.assertNotIn("collectItems [] tail = tail", main)
        self.assertNotIn("collectExpr _ tail = tail", main)

    def test_regression_rv64_worklist_arity(self) -> None:
        """``rv64LinkReachable``'s three-argument worklist keeps its arity."""
        src = (CODEGEN / "MstgToRv64Atoms.hs").read_text(encoding="utf-8")
        self.assertIn(
            "go :: Set.Set String -> [String] -> [String] -> Either String [String]",
            src,
        )
        self.assertIn("seen <- go Set.empty [] (entryId : gotIds)", src)

    def test_regression_identities_removed(self) -> None:
        """The seven ``-Widentities`` sites keep their direct spellings."""
        arm64 = (CODEGEN / "Arm64MstgCodegen.hs").read_text(encoding="utf-8")
        self.assertIn("(((lsb + width - 1) .&. 0x3F) `shiftL` 10)", arm64)
        self.assertNotIn("fromIntegral lsb", arm64)
        self.assertNotIn("fromIntegral width", arm64)
        lower = (MSTG / "JvmProductionLower.hs").read_text(encoding="utf-8")
        self.assertIn("251 : putU2 delta", lower)
        self.assertIn("252 : putU2 delta ++ putU2 (length locals)", lower)
        self.assertIn('[7] ++ putU2 objIdx', lower)
        self.assertNotIn("putU2 (fromIntegral delta)", lower)
        self.assertNotIn("putU2 (fromIntegral (length locals))", lower)
        self.assertNotIn("putU2 (fromIntegral objIdx)", lower)
        atoms = (CODEGEN / "MstgToArm64Atoms.hs").read_text(encoding="utf-8")
        self.assertIn("(slot .&. 0xFFFF)", atoms)
        self.assertNotIn("fromIntegral slot .&. 0xFFFF", atoms)
        writer = (CODEGEN / "ClassFileWriter.hs").read_text(encoding="utf-8")
        self.assertIn("KInt n -> 0x03 : u4 (toWord32 n)", writer)
        self.assertNotIn("toInteger (toWord32 n)", writer)

    def test_regression_phantom_paths_removed(self) -> None:
        """The ``frontend/src``-only shim import is gone from the driver."""
        src = (MSTG / "StgMultiTargetDriver.hs").read_text(encoding="utf-8")
        self.assertNotIn("import qualified GhcJvm.Frontend.Paths", src)
        self.assertNotIn("Paths.ghcLibdir", src)
        self.assertIn("{-# LANGUAGE PackageImports #-}", src)
        self.assertIn('import "ghc" GHC.Driver.Backend (backendName)', src)
        self.assertIn("pure (optLibdir opts)", src)

    def test_regression_backend_note_defined_once(self) -> None:
        """The shadowing ``Note`` is defined once and cross-referenced."""
        src = (MSTG / "StgMultiTargetDriver.hs").read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(
                r"^-- Note \[Oracle BackendName under the in-tree Backend shadow\]",
                src, re.M)), 1)
        self.assertIn(
            "See Note [Oracle BackendName under the in-tree Backend shadow]",
            src)
        registry = (MSTG / "GHC" / "Driver" / "Backend.hs").read_text(
            encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified Backend Registration\]",
                           registry, re.M)), 1)

    def test_regression_pipeline_count_pin(self) -> None:
        """The stale ``6``-pass pin tracks the real 12-pass pipeline."""
        check = (MSTG / "MstgCanonicalRtsCheck.hs").read_text(encoding="utf-8")
        self.assertIn('checkEq ref "opt:default-is-12pass" 12 (length passes)',
                      check)
        self.assertNotIn("default-is-6pass", check)
        pipe = (MSTG / "MstgDriverPipeline.hs").read_text(encoding="utf-8")
        self.assertIn("shared 12-pass 'defaultPipeline'", pipe)
        self.assertIn("-- 12-pass pipeline;", pipe)
        cas = (CODEGEN / "MultiArchCasStore.hs").read_text(encoding="utf-8")
        self.assertIn("run the 12-pass 'MstgOpt' pipeline", cas)
        self.assertIn("runs the 12-pass 'MstgOpt' pipeline", cas)

    def test_regression_owned_scope_only(self) -> None:
        """Only owned paths change: no ``plan/`` or ``driver/`` edits.

        Only *tracked* modifications count: untracked runner artifacts
        (``__pycache__``, ``.pytest_cache``, ``.build``) are not changes.
        """
        tracked = subprocess.run(
            ["git", "diff", "--name-only"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        ).stdout.split()
        staged = subprocess.run(
            ["git", "diff", "--cached", "--name-only"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        ).stdout.split()
        allowed = ("native-hs/codegen/", "native-hs/mstg/",
                   "tests/foundation/test_unified_w163_codegen_mstg_triad.py")
        changed = tracked + staged
        self.assertGreater(len(changed), 0, "no tracked changes found")
        for path in changed:
            self.assertTrue(
                path.startswith(allowed),
                "out-of-scope change: %s" % path,
            )
            self.assertFalse(path.startswith("native-hs/plan/"), path)
            self.assertFalse(path.startswith("native-hs/driver/"), path)
        self.assertTrue(
            (ROOT / "tests" / "foundation"
             / "test_unified_w163_codegen_mstg_triad.py").is_file())

    # -- positive (+): valid boundary inputs ------------------------------

    def test_positive_target_matrix(self) -> None:
        """All six targets parse, epochs isolate, configs share."""
        proc = self._harness("matrix")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("count=6", proc.stdout)
        self.assertIn(
            "names=[\"darwin-arm64\",\"linux-arm64\",\"win-arm64\","
            "\"linux-x86_64\",\"win-amd64\",\"linux-riscv64\"]",
            proc.stdout)
        self.assertIn("all-expands=True", proc.stdout)
        self.assertIn("epoch-arm64=1", proc.stdout)
        self.assertIn("epoch-x86_64=2", proc.stdout)
        self.assertIn("epoch-rv64=3", proc.stdout)
        self.assertIn("epoch-isolated=True", proc.stdout)
        self.assertIn("cfg=[0,1,0,2,2,3]", proc.stdout)
        self.assertIn(
            "family=[\"FamArm64\",\"FamArm64\",\"FamArm64\","
            "\"FamX86_64\",\"FamX86_64\",\"FamRv64\"]",
            proc.stdout)

    def test_positive_pipeline_inventory(self) -> None:
        """The real ``defaultPipeline`` is 12 general-purpose passes."""
        proc = self._harness("opt")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("passes=12", proc.stdout)
        self.assertIn(
            "names=[\"peephole\",\"single-entry-selector\",\"virtual-con\","
            "\"nullary-join-inline\",\"lambda-lift\",\"contify\","
            "\"strict-fusion\",\"tmc\",\"worker-tier\","
            "\"general-worker-tier\",\"peephole\",\"charge-coalesce\"]",
            proc.stdout)

    def test_positive_stg_only_fib20(self) -> None:
        """The repaired driver runs ``fib20`` end to end, 0 failures."""
        if self.live_out is None:
            self.skipTest("no java on PATH: %s" % self.live_err)
        assert self.live_out is not None
        m = re.search(r"(\d+) passed, 0 failed", self.live_out)
        self.assertIsNotNone(
            m, "no passing summary:\n%s\n%s"
            % (self.live_out[-2000:], (self.live_err or "")[-2000:]))
        assert m is not None
        self.assertGreaterEqual(int(m.group(1)), 50, self.live_out[-2000:])
        self.assertEqual(getattr(self, "live_code", 1), 0, self.live_err)

    # -- negative (-): malformed inputs fail closed -----------------------

    def test_negative_unknown_target_harness(self) -> None:
        """Unknown targets refuse with the byte-exact canonical text."""
        proc = self._harness("parse", "bogus-target")
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("PARSE-FAIL " + UNKNOWN_TARGET_MSG, proc.stdout)

    def test_negative_empty_target_harness(self) -> None:
        """The empty spelling refuses; ``all`` keeps working."""
        proc = self._harness("parse", "")
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("PARSE-FAIL unknown --target:  (want ", proc.stdout)
        ok_proc = self._harness("parse", "all")
        self.assertEqual(ok_proc.returncode, 0, ok_proc.stderr)
        self.assertIn("PARSE-OK ", ok_proc.stdout)

    def test_negative_driver_unknown_target(self) -> None:
        """The real driver binary refuses ``--target=bogus`` (exit 2)."""
        proc = subprocess.run(
            [str(self.driver), "--target=bogus-target", "T.hs"],
            capture_output=True, text=True, timeout=120, cwd=str(self.tmp),
        )
        self.assertEqual(proc.returncode, 2, proc.stderr)
        # The real driver speaks its own artifact-kind vocabulary.
        self.assertIn(
            "unknown --target: bogus-target (want jvm-jar|cil-dll|"
            "arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|all)",
            proc.stderr,
        )

    def test_negative_only_unknown_fixture(self) -> None:
        """An unknown ``--only`` fixture fails closed with valid names."""
        proc = subprocess.run(
            [str(self.check), "--driver", str(self.driver),
             "--ghc", self.ghc, "--java", "java", "--only", "nosuch"],
            capture_output=True, text=True, timeout=300, cwd=str(self.tmp),
        )
        self.assertNotEqual(proc.returncode, 0, proc.stdout[-2000:])
        combined = proc.stdout + proc.stderr
        self.assertIn("unknown --only fixture", combined)
        self.assertIn("fib20", combined)


if __name__ == "__main__":
    unittest.main()