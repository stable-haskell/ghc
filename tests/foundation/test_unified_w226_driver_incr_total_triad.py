#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: `w226` unified-driver incremental totality audit.

Across the eight owned `native-hs/driver` incremental-driver modules
(`DriverBinding`, `DriverBundle`, `DriverBundleAssembly`,
`DriverClosure`, `DriverIncremental`, `DriverIncrementalBuild`, `Main`,
`NativeDriverMain`):

* the one code-level lazy `foldl` (`DriverClosure.fnv1a64`) becomes the
  strict qualified `Data.List.foldl'` behind
  `import qualified Data.List (foldl')` (sibling-driver spelling, so GHC
  9.8.4 and 9.14 agree); the FNV-1a step is already strict in the
  accumulator, so emitted hashes are byte-identical;
* no other partial Prelude calls (`head`/`tail`/`init`/`last`/
  `fromJust`/`!!`/`read`) remain in code (comments and string literals
  stripped first); `readMaybe` is the total reader and stays.

This triad pins:

* regression: the exact repaired shape (qualified strict fold, zero
  bare `foldl'`/partials) plus a strict `-Wall -Werror` build of all
  eight modules on BOTH GHC 9.8.4 and 9.14 with tempdir `-outputdir` /
  `-hidir` / `-odir` and zero `.hi`/`.o` under `native-hs/`; the
  compiled probe additionally runs every `driver*SelfCheck` row of the
  five owned suites (56 rows) end to end;
* positive (+): valid boundary and real-corpus behavior through the
  repaired path -- cold builds emit every unit, warm builds reuse every
  unit, leaf changes reuse the dependency, bundle deltas propagate
  through dependents, manifests round-trip, two-leg closure chains
  verify order-sensitively, and interface hashes are decl-order
  insensitive 16-hex;
* negative (-): fail-closed refusal of unresolved dependencies,
  duplicate modules, roster mismatches, stale interface hashes / unit
  keys / receipts, duplicate legs, empty leg rosters, forged reused
  units, tampered manifest keys, empty/duplicate closure chains,
  receipt-count mismatches, and daemon/conflicting argv.

No `make` target is used: the strict builds are driven directly so the
exact warning flags are asserted here.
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
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "DriverBinding.hs",
    "DriverBundle.hs",
    "DriverBundleAssembly.hs",
    "DriverClosure.hs",
    "DriverIncremental.hs",
    "DriverIncrementalBuild.hs",
    "Main.hs",
    "NativeDriverMain.hs",
]

# The only owned module whose Haskell code performs a strict fold: it
# must carry the qualified import and spell every use qualified.
FOLD_MODULES = [
    "DriverClosure.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [name for name in OWNED if name not in FOLD_MODULES]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _is_file_guarded(cand: Path) -> bool:
    """Guard every `.ghcup` candidate probe against OS errors."""
    try:
        return cand.is_file()
    except OSError:
        return False


def find_ghc(version: str) -> str | None:
    """Locate `ghc-<version>` under `.ghcup`, else None (caller skips)."""
    cands = [
        Path.home() / ".ghcup" / "bin" / ("ghc-" + version),
    ]
    if version == "9.14":
        cands.append(Path.home() / ".ghcup" / "bin" / "ghc-9.14.1")
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    which = shutil.which("ghc-" + version)
    if which is not None:
        return which
    return None


GHC_984 = find_ghc("9.8.4")
GHC_914 = find_ghc("9.14")

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]
INCLUDES = [
    "-package",
    "ghc",
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
    "-inative-hs/ghcd",
]

LIB_MODULES = [
    "DriverBinding.hs",
    "DriverBundle.hs",
    "DriverBundleAssembly.hs",
    "DriverClosure.hs",
    "DriverIncremental.hs",
    "DriverIncrementalBuild.hs",
]
MAIN_MODULES = ["Main.hs", "NativeDriverMain.hs"]

# Every self-check row the Haskell probe must report PASS for
# (regression: exact repaired total shapes, run end to end).
REGRESSION_SELFCHECKS = [
    "closure-deterministic",
    "closure-decl-order-insensitive",
    "closure-key-hex16",
    "closure-decl-change-moves-key",
    "closure-change-propagates-to-dependent",
    "closure-legs-differ",
    "closure-verify-fresh",
    "closure-verify-stale-iface",
    "closure-verify-stale-key",
    "closure-unresolved-refuses",
    "closure-roster-mismatch-refuses",
    "chain-empty-refuses",
    "chain-duplicate-refuses",
    "chain-order-sensitive",
    "incr-cold-rebuilds-all",
    "incr-unchanged-all-cached",
    "incr-dependent-rebuilt",
    "incr-leaf-change-keeps-dependency",
    "incr-leg-change-rebuilds-all",
    "incr-forged-previous-refuses",
    "incr-verify-fresh",
    "incr-verify-stale-subset",
    "legs-cold-all-changed",
    "legs-warm-all-reused",
    "legs-dependency-change-recompiles-dependent",
    "legs-leaf-change-reuses-dependency",
    "legs-other-leg-receipt-recompiles-without-interface-change",
    "legs-graph-shared-interface-hashes",
    "legs-refuse-receipt-count-mismatch",
    "legs-argv-refuses-daemon-leg",
    "legs-verify-fresh",
    "legs-verify-stale-delta",
    "build-cold-emits-all",
    "build-unchanged-emits-nothing",
    "build-leaf-change-emits-leaf",
    "build-exe-covers-full-roster",
    "build-exe-independent-of-reuse",
    "build-argv-refusal-is-cli-diag",
    "build-verify-fresh",
    "build-verify-forged-reuse",
    "bundle-cold-emits-every-leg",
    "bundle-legs-agree-on-interfaces",
    "bundle-closure-keys-differ-per-leg",
    "bundle-leaf-delta-is-leaf-only",
    "bundle-lib-delta-propagates",
    "bundle-removed-module-reported",
    "bundle-refuses-duplicate-leg",
    "bundle-refuses-no-legs",
    "assembly-names-every-leg",
    "assembly-executables-distinct",
    "assembly-key-is-hex16",
    "assembly-key-follows-sources",
    "assembly-key-follows-leg-order",
    "assembly-verifies-fresh",
    "assembly-refuses-forged-package",
    "assembly-refuses-foreign-executable",
]

# Direct positive assertions through the repaired path.
POSITIVE = [
    "p-cold-emits-all",
    "p-warm-reuses-all",
    "p-leaf-change-emits-leaf",
    "p-bundle-delta-propagates",
    "p-manifest-roundtrip",
    "p-closure-chain-two-legs",
    "p-legs-graph-shared",
    "p-interface-hash-stable",
]

# Direct fail-closed refusal assertions.
NEGATIVE = [
    "n-unresolved-dep",
    "n-duplicate-module",
    "n-roster-mismatch",
    "n-stale-iface",
    "n-stale-key",
    "n-duplicate-leg",
    "n-no-legs",
    "n-forged-reuse",
    "n-manifest-stale-key",
    "n-chain-empty",
    "n-leg-count-mismatch",
    "n-argv-daemon",
    "n-build-argv-cli",
]

EXPECTED = REGRESSION_SELFCHECKS + POSITIVE + NEGATIVE


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    # `nix develop` exports SDKROOT/DEVELOPER_DIR at the nix Apple SDK,
    # which breaks the /usr/bin/gcc shim that .ghcup GHC shells out to
    # for assemble/link (`error: tool 'gcc' not found`). The owned
    # modules need no nix SDK, so drop both vars to restore the ambient
    # Xcode toolchain for every GHC child process below.
    env.pop("SDKROOT", None)
    env.pop("DEVELOPER_DIR", None)
    return env


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import DriverBundle
  ( Bundle (..)
  , InterfaceDelta (..)
  , LegBuild (..)
  , driverBundleSelfCheck
  , runBundle
  )
import DriverBundleAssembly
  ( BundleManifest (..)
  , assembleBundle
  , driverBundleAssemblySelfCheck
  , verifyBundleManifest
  )
import DriverClosure
  ( ClosureReceipt (..)
  , UnitKey (..)
  , closeDriverPackage
  , closeDriverPlan
  , driverClosureSelfCheck
  , interfaceHash
  , verifyClosureChain
  , verifyClosureReceipt
  )
import DriverIncremental
  ( IncrementalPlan (..)
  , LegsIncremental (..)
  , driverIncrementalLegsSelfCheck
  , driverIncrementalSelfCheck
  , planIncrementalLegs
  , planIncrementalLegsArgv
  )
import DriverIncrementalBuild
  ( IncrementalBuild (..)
  , driverIncrementalBuildSelfCheck
  , runIncrementalBuild
  , runIncrementalBuildArgv
  , verifyIncrementalBuild
  )
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DriverEmission (..)
  , LegArtifact (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  )
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W226 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

expectDiagSub
  :: IORef Int -> String -> String -> Either DriverDiag a -> IO ()
expectDiagSub ref name sub got = case got of
  Left d
    | sub `isInfixOf` ddMessage d -> report ref name True (ddMessage d)
    | otherwise ->
        report ref name False
          ("missing " ++ show sub ++ " in: " ++ ddMessage d)
  Right _ -> report ref name False "want Left, got Right"

expectStage
  :: IORef Int -> String -> String -> Either DriverDiag a -> IO ()
expectStage ref name wantStage got = case got of
  Left d -> expectEq ref name wantStage (ddStage d)
  Right _ -> report ref name False "want Left, got Right"

runSelfChecks :: IORef Int -> [SelfCheckItem] -> IO ()
runSelfChecks ref items = mapM_ one items
  where
    one :: SelfCheckItem -> IO ()
    one (SelfCheckItem name passed) =
      report ref name passed
        (if passed then "selfcheck holds" else "selfcheck FAILED")

sampleTwo, changedLib, changedMain :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

boot :: [String]
boot = ["Prelude"]

jvmJob, clrJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])

emittedCount :: IncrementalBuild -> Int
emittedCount b = maybe 0 (length . laModules . deArtifact) (ibEmitted b)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: every owned self-check row, run end to end -------
  runSelfChecks ref driverClosureSelfCheck
  runSelfChecks ref driverIncrementalSelfCheck
  runSelfChecks ref driverIncrementalLegsSelfCheck
  runSelfChecks ref driverIncrementalBuildSelfCheck
  runSelfChecks ref driverBundleSelfCheck
  runSelfChecks ref driverBundleAssemblySelfCheck
  -- -- positive: valid behavior through the repaired path ------------
  case runIncrementalBuild jvmJob Nothing sampleTwo deps boot of
    Left d -> report ref "p-cold-emits-all" False (ddMessage d)
    Right b ->
      expectEq ref "p-cold-emits-all" (0, 2, ["LibA", "Main"])
        (length (ibReused b), emittedCount b, ipRebuilt (ibPlan b))
  case closeDriverPlan jvmJob sampleTwo deps boot of
    Left d -> report ref "p-warm-reuses-all" False (ddMessage d)
    Right c -> case runIncrementalBuild jvmJob (Just c) sampleTwo deps boot of
      Left d2 -> report ref "p-warm-reuses-all" False (ddMessage d2)
      Right b ->
        expectEq ref "p-warm-reuses-all" (["LibA", "Main"], [], True)
          (ipCached (ibPlan b), ipRebuilt (ibPlan b), ibEmitted b == Nothing)
  case closeDriverPlan jvmJob sampleTwo deps boot of
    Left d -> report ref "p-leaf-change-emits-leaf" False (ddMessage d)
    Right c ->
      case runIncrementalBuild jvmJob (Just c) changedMain deps boot of
        Left d2 ->
          report ref "p-leaf-change-emits-leaf" False (ddMessage d2)
        Right b ->
          expectEq ref "p-leaf-change-emits-leaf" (["LibA"], ["Main"], 1)
            (map ukModule (ibReused b), ipRebuilt (ibPlan b)
            , emittedCount b)
  case (closeDriverPlan jvmJob sampleTwo deps boot
       , closeDriverPlan clrJob sampleTwo deps boot) of
    (Right pj, Right pc) ->
      case runBundle [(jvmJob, Just pj), (clrJob, Just pc)] changedLib deps boot of
        Left d -> report ref "p-bundle-delta-propagates" False (ddMessage d)
        Right b ->
          expectEq ref "p-bundle-delta-propagates"
            (replicate 2 (["LibA"], ["Main"], []))
            (map (deltaOf . lbDelta) (bdLegs b))
    _ -> report ref "p-bundle-delta-propagates" False "setup failed"
  case runBundle [(jvmJob, Nothing), (clrJob, Nothing)] sampleTwo deps boot of
    Left d -> report ref "p-manifest-roundtrip" False (ddMessage d)
    Right b -> case assembleBundle b of
      Left d2 -> report ref "p-manifest-roundtrip" False (ddMessage d2)
      Right m ->
        expectEq ref "p-manifest-roundtrip" (Right ())
          (verifyBundleManifest m b)
  case (closeDriverPlan jvmJob sampleTwo deps boot
       , closeDriverPlan clrJob sampleTwo deps boot) of
    (Right a, Right b) ->
      case (verifyClosureChain [a, b], verifyClosureChain [b, a]) of
        (Right x, Right y) ->
          expectEq ref "p-closure-chain-two-legs" True (x /= y)
        _ -> report ref "p-closure-chain-two-legs" False "chain refused"
    _ -> report ref "p-closure-chain-two-legs" False "setup failed"
  case planIncrementalLegs [jvmJob, clrJob] [Nothing, Nothing] sampleTwo deps boot of
    Left d -> report ref "p-legs-graph-shared" False (ddMessage d)
    Right l ->
      expectEq ref "p-legs-graph-shared"
        [(miModule i, interfaceHash i) | i <- sampleTwo] (liGraph l)
  let h1 = interfaceHash (MstgInput "LibA" ["f", "g"])
      h2 = interfaceHash (MstgInput "LibA" ["g", "f"])
  expectEq ref "p-interface-hash-stable" (h1, True)
    (h2, length h1 == 16)
  -- -- negative: fail-closed refusals --------------------------------
  expectDiagSub ref "n-unresolved-dep" "unknown module"
    (closeDriverPlan jvmJob sampleTwo [("Main", ["Ghost"])] boot)
  expectDiagSub ref "n-duplicate-module" "duplicate module"
    (closeDriverPlan jvmJob
      [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]] [] [])
  case closeDriverPlan jvmJob sampleTwo deps boot of
    Left d -> report ref "n-roster-mismatch" False (ddMessage d)
    Right c ->
      expectLeftSub ref "n-roster-mismatch" "does not match"
        (fmap (const ()) (closeDriverPackage (crExe c) [MstgInput "Main" ["main"]] deps))
  expectLeftSub ref "n-stale-iface" "stale interface hash"
    (case closeDriverPlan jvmJob sampleTwo deps boot of
      Left d -> Left (ddMessage d)
      Right c ->
        verifyClosureReceipt c [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]] deps)
  expectLeftSub ref "n-stale-key" "stale closure key"
    (case closeDriverPlan jvmJob sampleTwo deps boot of
      Left d -> Left (ddMessage d)
      Right c ->
        verifyClosureReceipt (c { crKey = "0000000000000000" }) sampleTwo deps)
  expectDiagSub ref "n-duplicate-leg" "duplicate leg"
    (runBundle [(jvmJob, Nothing), (jvmJob, Nothing)] sampleTwo deps boot)
  expectDiagSub ref "n-no-legs" "no target legs"
    (runBundle [] sampleTwo deps boot)
  case closeDriverPlan jvmJob sampleTwo deps boot of
    Left d -> report ref "n-forged-reuse" False (ddMessage d)
    Right c ->
      case runIncrementalBuild jvmJob (Just c) changedMain deps boot of
        Left d2 -> report ref "n-forged-reuse" False (ddMessage d2)
        Right b ->
          expectLeftSub ref "n-forged-reuse" "reused unit not in previous closure"
            (verifyIncrementalBuild
              (b { ibReused = [UnitKey "Ghost" "0" "0"] })
              jvmJob (Just c) changedMain deps boot)
  case runBundle [(jvmJob, Nothing), (clrJob, Nothing)] sampleTwo deps boot of
    Left d -> report ref "n-manifest-stale-key" False (ddMessage d)
    Right b -> case assembleBundle b of
      Left d2 -> report ref "n-manifest-stale-key" False (ddMessage d2)
      Right m ->
        expectLeftSub ref "n-manifest-stale-key" "stale key"
          (verifyBundleManifest (m { bmKey = "deadbeefdeadbeef" }) b)
  expectLeftSub ref "n-chain-empty" "no closure receipts"
    (verifyClosureChain [])
  expectDiagSub ref "n-leg-count-mismatch" "previous receipts"
    (planIncrementalLegs [jvmJob, clrJob] [Nothing] sampleTwo deps boot)
  expectStage ref "n-argv-daemon" "cli"
    (planIncrementalLegsArgv [["--make", "Foo.hs"], ["--lsp"]]
      [Nothing, Nothing] sampleTwo deps boot)
  expectStage ref "n-build-argv-cli" "cli"
    (runIncrementalBuildArgv ["-fjvm", "-fclr", "x.hs"] Nothing sampleTwo deps boot)
  fails <- readIORef ref
  putStrLn ("W226 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w226-driver-incr-probe: FAILURES" >> exitFailure
    else return ()

deltaOf :: InterfaceDelta -> ([String], [String], [String])
deltaOf d = (idChanged d, idPropagated d, idStable d)
"""


def owned_text(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified strict fold and zero partials in owned code."""

    def test_closure_uses_qualified_foldl(self) -> None:
        text = owned_text("DriverClosure.hs")
        self.assertIn(
            "import qualified Data.List (foldl')", text,
            "qualified foldl' import missing in DriverClosure.hs")
        self.assertIn(
            "Data.List.foldl'", text,
            "qualified foldl' use missing in DriverClosure.hs")

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            stripped = clean.replace("Data.List.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_no_foldl_in_nofold_modules(self) -> None:
        for name in NOFOLD_MODULES:
            clean = strip_noise(owned_text(name))
            self.assertNotIn("foldl'", clean, "foldl' in " + name)

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_note_blocks_preserved(self) -> None:
        pins = {
            "DriverClosure.hs": "Note [Unified driver closure keys]",
            "DriverIncremental.hs": "Note [Unified driver incremental planning]",
            "DriverIncrementalBuild.hs": "Note [Unified driver incremental execution]",
            "DriverBundle.hs": "Note [Unified driver bundle consistency]",
            "DriverBundleAssembly.hs": "Note [Unified driver bundle assembly]",
        }
        for name, note in pins.items():
            text = owned_text(name)
            self.assertIn(note, text, "Note missing in " + name)
            self.assertIn("See " + note, text,
                          "Note reference missing in " + name)


class StrictBuildProbeTest(unittest.TestCase):
    """Strict dual-GHC build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w226-driver-incr-"))
        cls.tmp = tmp
        (tmp / "probe").mkdir(parents=True)
        probe = tmp / "probe" / "W226DriverIncrProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        cls.env = base_env()
        cls.builds: dict[str, subprocess.CompletedProcess[str]] = {}
        ghcs = [("9.8.4", GHC_984), ("9.14", GHC_914)]
        for label, ghc in ghcs:
            if ghc is None:
                continue
            obj = tmp / ("obj-" + label)
            obj.mkdir(parents=True)
            lib_proc = run(
                [ghc, "--make", *STRICT_FLAGS, *INCLUDES,
                 *["native-hs/driver/" + m for m in LIB_MODULES],
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env,
                timeout=1200,
            )
            cls.builds["lib-" + label] = lib_proc
            for main in MAIN_MODULES:
                mobj = tmp / ("obj-" + label + "-" + main.replace(".hs", ""))
                mobj.mkdir(parents=True)
                cls.builds[main + "-" + label] = run(
                    [ghc, "--make", *STRICT_FLAGS, *INCLUDES,
                     "native-hs/driver/" + main,
                     "-outputdir", str(mobj), "-hidir", str(mobj),
                     "-odir", str(mobj), "-o", str(mobj / "probe")],
                    cls.env,
                    timeout=1200,
                )
        cls.probe_ghc = GHC_914 if GHC_914 is not None else GHC_984
        cls.probe_bin = tmp / "probe" / "w226-driver-incr-probe"
        cls.probe_obj = tmp / "probe" / "obj"
        cls.probe_obj.mkdir(parents=True)
        if cls.probe_ghc is not None:
            cls.probe_build = run(
                [cls.probe_ghc, "--make", *STRICT_FLAGS, *INCLUDES,
                 "-i" + str(tmp / "probe"), str(probe),
                 "-outputdir", str(cls.probe_obj),
                 "-hidir", str(cls.probe_obj),
                 "-odir", str(cls.probe_obj),
                 "-o", str(cls.probe_bin)],
                cls.env,
                timeout=1200,
            )
            if cls.probe_build.returncode == 0:
                cls.probe_proc = run([str(cls.probe_bin)], cls.env,
                                     timeout=600)
                cls.probe_output = cls.probe_proc.stdout
            else:
                cls.probe_proc = None
                cls.probe_output = ""
        else:
            cls.probe_build = None
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact repaired shapes ----------------------------
    def test_regression_strict_builds_clean_984(self) -> None:
        if GHC_984 is None:
            self.skipTest("ghc-9.8.4 not installed under .ghcup")
        for key in ("lib-9.8.4", "Main.hs-9.8.4",
                    "NativeDriverMain.hs-9.8.4"):
            with self.subTest(build=key):
                self.assertEqual(
                    self.builds[key].returncode, 0,
                    msg="strict -Wall -Werror build failed for " + key
                    + ":\n" + self.builds[key].stdout[-4000:],
                )

    def test_regression_strict_builds_clean_914(self) -> None:
        if GHC_914 is None:
            self.skipTest("ghc-9.14 not installed under .ghcup")
        for key in ("lib-9.14", "Main.hs-9.14",
                    "NativeDriverMain.hs-9.14"):
            with self.subTest(build=key):
                self.assertEqual(
                    self.builds[key].returncode, 0,
                    msg="strict -Wall -Werror build failed for " + key
                    + ":\n" + self.builds[key].stdout[-4000:],
                )

    def test_regression_probe_build_clean(self) -> None:
        if self.probe_ghc is None:
            self.skipTest("no GHC available for probe build")
        assert self.probe_build is not None
        self.assertEqual(
            self.probe_build.returncode,
            0,
            msg="strict -Wall -Werror probe build failed:\n"
            + self.probe_build.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every owned self-check row holds."""
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w226 driver-incr probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W226 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No probe case may silently disappear."""
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W226 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_selfchecks_pass(self) -> None:
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        for name in REGRESSION_SELFCHECKS:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdirs: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: valid behavior through the repaired path ------------
    def test_positive_cases_pass(self) -> None:
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        for name in POSITIVE:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        for name in NEGATIVE:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        if self.probe_proc is None:
            self.skipTest("strict probe build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


