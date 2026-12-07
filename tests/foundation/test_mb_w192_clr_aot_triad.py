#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w192-06` CLR ILC/AOT value-type hardening.

`native-hs/clr/ClrIlcPipeline.hs` gains fail-closed validation of
ILC/AOT capability flags (`validateIlcCapFlags`: non-empty, no blank
or duplicated tokens, exactly `--trimmode:full`, at most one known
`--runtimeidentifier:`), assembly/target paths (`validateAssemblyName`
/ `validateTargetAssembly`: non-empty, build-directory-confined, no
path separators or binary suffixes, exact RID spellings), and
explicit-layout struct/`ValueTuple` bounds (`validateStructLayout` /
`validateValueTupleLayout`: `Integer` extent arithmetic with no
wraparound, overlap refusal, arity and size bounds).

`native-hs/clr/ClrAotSingleCapOpt.hs` gains fail-closed
single-capability reconciliation (`checkLinkSingleCap` /
`checkSingleCapConsistency` / `optimizeCilForAotSingleCapChecked`):
the legacy gate is existential (any `-N1` token freezes the image),
so a missing `-N1` silently degrades to the identity and
`["-N1", "-N2"]` still strips barriers despite the self-contradictory
link line. The checked entries refuse non-AOT builds, missing `-N1`,
bare `-N`, `-N<k>` with `k /= 1`, and distinct-capability mixes with
a diagnostic instead of emitting an un-stripped image.

This triad pins:

* regression: the exact failing-first shapes (new validators accept
  their canonical inputs; the checked optimizer strips the barrier
  and stamps the guard) plus a strict `-Wall -Werror` build of both
  modules;
* positive: valid flag lists, names, RIDs, boundary layouts, and
  capability spellings (including `-N01` and repeated `-N1`);
* negative: fail-closed refusal of missing/corrupt/conflicting
  inputs, past-the-end and overlapping fields, `maxBound` wraparound
  probes, oversize layouts, and conflicting single-cap constraints.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SELF = Path("tests/foundation/test_mb_w192_clr_aot_triad.py")


def find_ghc() -> str:
    """Pinned GHC if present, else any matching nix store GHC, else PATH."""
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
        return env
    default = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(default).is_file():
        return default
    store = Path("/nix/store")
    if store.is_dir():
        cands = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        for cand in cands:
            if cand.is_file():
                return str(cand)
    return "ghc"


NIX_GHC = find_ghc()

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact failing-first shapes -------------------
    "r-ilc-capflags-ok",
    "r-asm-name-ok",
    "r-target-pair-ok",
    "r-struct-ok",
    "r-vt-ok",
    "r-linkcap-ok",
    "r-consistency-ok",
    "r-checked-opt-ok",
    # -- positive: valid inputs accepted ---------------------------
    "p-ilc-realistic",
    "p-ilc-order",
    "p-asm-dotted",
    "p-asm-dash",
    "p-target-all-rids",
    "p-struct-single",
    "p-struct-adjacent",
    "p-struct-maxsize",
    "p-struct-unsorted",
    "p-vt-arity8",
    "p-vt-single",
    "p-linkcap-dup",
    "p-linkcap-mixed",
    "p-linkcap-n01",
    "p-consistency-nonrts",
    "p-consistency-rt-n1",
    "p-checked-telemetry",
    # -- negative: fail-closed refusals -----------------------------
    "n-ilc-empty",
    "n-ilc-blank",
    "n-ilc-dup",
    "n-ilc-badtrim",
    "n-ilc-trimconflict",
    "n-ilc-missingtrim",
    "n-ilc-badrid",
    "n-ilc-duprid",
    "n-asm-empty",
    "n-asm-abs",
    "n-asm-dots",
    "n-asm-sep",
    "n-asm-dll",
    "n-asm-exe",
    "n-target-unknown",
    "n-target-empty",
    "n-target-case",
    "n-struct-noname",
    "n-struct-zero",
    "n-struct-neg",
    "n-struct-huge",
    "n-struct-nofields",
    "n-struct-toomany",
    "n-struct-negoff",
    "n-struct-zerosize",
    "n-struct-pastend",
    "n-struct-overlap",
    "n-struct-wrap",
    "n-vt-empty",
    "n-vt-arity9",
    "n-vt-zero",
    "n-vt-neg",
    "n-vt-huge",
    "n-linkcap-missing",
    "n-linkcap-bare",
    "n-linkcap-n2",
    "n-linkcap-conflict",
    "n-linkcap-n0",
    "n-consistency-noaot",
    "n-consistency-missing",
    "n-consistency-rt",
    "n-consistency-rtbare",
    "n-checked-noaot",
    "n-checked-missing",
    "n-checked-conflict",
]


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
    ghc_dir = str(Path(NIX_GHC).parent)
    if Path(ghc_dir).is_dir():
        env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  , version0000
  )
import ClrAotSingleCapOpt
import ClrIlcPipeline

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W192 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectRight
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> Either String a -> IO ()
expectRight ref name want got = case got of
  Right actual
    | actual == want -> report ref name True (show actual)
    | otherwise ->
        report ref name False ("want " ++ show want ++ " got " ++ show actual)
  Left err -> report ref name False ("want Right, got Left: " ++ err)

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

mkMethod :: String -> [CilInstr] -> CilMethod
mkMethod name body =
  CilMethod name TInt32 [] True True False True [] Nothing body Nothing False

mkType :: String -> [CilMethod] -> CilTypeDef
mkType name ms = CilTypeDef "W192" name True False False sysObject [] ms

barrierBody :: [CilInstr]
barrierBody = [IVolatile (ILdLoc 0), IRet]

fixtureAsm :: CilAssembly
fixtureAsm =
  CilAssembly "w192aot" version0000 [mkType "K" [mkMethod "run" barrierBody]]
    Nothing

fld :: Int -> Int -> StructFieldLayout
fld off size = StructFieldLayout off size

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact failing-first shapes ----------------------
  expectRight ref "r-ilc-capflags-ok"
    ["--trimmode:full", "--zeroinitall"]
    (validateIlcCapFlags ["--trimmode:full", "--zeroinitall"])
  expectRight ref "r-asm-name-ok" "hello" (validateAssemblyName "hello")
  expectRight ref "r-target-pair-ok" ("hello", RidLinuxX64)
    (validateTargetAssembly "hello" "linux-x64")
  expectRight ref "r-struct-ok" 16
    (validateStructLayout "Pair" 16 [fld 0 8, fld 8 8])
  expectRight ref "r-vt-ok" 12 (validateValueTupleLayout [4, 8])
  expectRight ref "r-linkcap-ok" () (checkLinkSingleCap ["-N1"])
  expectRight ref "r-consistency-ok" ()
    (checkSingleCapConsistency True ["-N1"] [])
  case optimizeCilForAotSingleCapChecked True ["-N1"] fixtureAsm of
    Right asm'
      | hasSingleCapGuard asm' && countVolatileBarriers asm' == 0 ->
          report ref "r-checked-opt-ok" True "stripped and guarded"
      | otherwise ->
          report ref "r-checked-opt-ok" False "barrier survives or no guard"
    Left err -> report ref "r-checked-opt-ok" False err
  -- -- positive: valid inputs accepted -----------------------------
  let realistic =
        [ "--trimmode:full"
        , "--zeroinitall"
        , "--initonlyfields:strict"
        , "--rootdescriptor:app.rd.xml"
        , "--native"
        , "-r:a.dll"
        , "--deterministic"
        , "--os:linux"
        , "--arch:x64"
        , "--runtimeidentifier:linux-x64"
        ]
  expectRight ref "p-ilc-realistic" realistic (validateIlcCapFlags realistic)
  expectRight ref "p-ilc-order" (reverse realistic)
    (validateIlcCapFlags (reverse realistic))
  expectRight ref "p-asm-dotted" "my.app" (validateAssemblyName "my.app")
  expectRight ref "p-asm-dash" "my-app_2" (validateAssemblyName "my-app_2")
  let ridTexts =
        ["osx-arm64", "osx-x64", "linux-x64", "linux-arm64", "win-x64",
          "win-arm64"]
  expectRight ref "p-target-all-rids" (map Just allTargetRids)
    (fmap (map (Just . snd)) (mapM (validateTargetAssembly "app") ridTexts))
  expectRight ref "p-struct-single" 1 (validateStructLayout "One" 1 [fld 0 1])
  expectRight ref "p-struct-adjacent" 16
    (validateStructLayout "Adj" 16 [fld 0 8, fld 8 8])
  expectRight ref "p-struct-maxsize" maxStructTotalBytes
    (validateStructLayout "Big" maxStructTotalBytes
      [fld 0 maxStructTotalBytes])
  expectRight ref "p-struct-unsorted" 16
    (validateStructLayout "Un" 16 [fld 8 8, fld 0 8])
  expectRight ref "p-vt-arity8" 36
    (validateValueTupleLayout [1, 2, 3, 4, 5, 6, 7, 8])
  expectRight ref "p-vt-single" 1 (validateValueTupleLayout [1])
  expectRight ref "p-linkcap-dup" () (checkLinkSingleCap ["-N1", "-N1"])
  expectRight ref "p-linkcap-mixed" ()
    (checkLinkSingleCap ["--foo", "-N1", "-rtsopts"])
  expectRight ref "p-linkcap-n01" () (checkLinkSingleCap ["-N01"])
  expectRight ref "p-consistency-nonrts" ()
    (checkSingleCapConsistency True ["-N1"] ["--foo"])
  expectRight ref "p-consistency-rt-n1" ()
    (checkSingleCapConsistency True ["-N1"] ["-N1"])
  expectRight ref "p-checked-telemetry" (1 :: Int, Right ())
    (Right (singleCapSavings True ["-N1"] fixtureAsm
           , optimizeCilForAotSingleCapChecked True ["-N1"] fixtureAsm
              >>= verifySingleCapImage True ["-N1"] []))
  -- -- negative: fail-closed refusals ------------------------------
  expectLeftSub ref "n-ilc-empty" "empty" (validateIlcCapFlags [])
  expectLeftSub ref "n-ilc-blank" "blank"
    (validateIlcCapFlags ["--trimmode:full", ""])
  expectLeftSub ref "n-ilc-dup" "duplicated"
    (validateIlcCapFlags ["--trimmode:full", "--trimmode:full"])
  expectLeftSub ref "n-ilc-badtrim" "non-full"
    (validateIlcCapFlags ["--trimmode:partial"])
  expectLeftSub ref "n-ilc-trimconflict" "non-full"
    (validateIlcCapFlags ["--trimmode:full", "--trimmode:partial"])
  expectLeftSub ref "n-ilc-missingtrim" "without --trimmode:full"
    (validateIlcCapFlags ["--zeroinitall"])
  expectLeftSub ref "n-ilc-badrid" "unknown"
    (validateIlcCapFlags
      ["--trimmode:full", "--runtimeidentifier:plan9-x64"])
  expectLeftSub ref "n-ilc-duprid" "conflicting"
    (validateIlcCapFlags
      ["--trimmode:full", "--runtimeidentifier:linux-x64",
        "--runtimeidentifier:win-x64"])
  expectLeftSub ref "n-asm-empty" "empty" (validateAssemblyName "")
  expectLeftSub ref "n-asm-abs" "unconfined" (validateAssemblyName "/abs/app")
  expectLeftSub ref "n-asm-dots" "unconfined" (validateAssemblyName "a/../b")
  expectLeftSub ref "n-asm-sep" "separator" (validateAssemblyName "sub/app")
  expectLeftSub ref "n-asm-dll" "suffix" (validateAssemblyName "app.dll")
  expectLeftSub ref "n-asm-exe" "suffix" (validateAssemblyName "app.EXE")
  expectLeftSub ref "n-target-unknown" "unknown"
    (validateTargetAssembly "hello" "plan9-x64")
  expectLeftSub ref "n-target-empty" "unknown"
    (validateTargetAssembly "hello" "")
  expectLeftSub ref "n-target-case" "unknown"
    (validateTargetAssembly "hello" "Linux-x64")
  expectLeftSub ref "n-struct-noname" "empty type name"
    (validateStructLayout "" 16 [fld 0 8, fld 8 8])
  expectLeftSub ref "n-struct-zero" "non-positive"
    (validateStructLayout "Z" 0 [fld 0 1])
  expectLeftSub ref "n-struct-neg" "non-positive"
    (validateStructLayout "N" (-1) [fld 0 1])
  expectLeftSub ref "n-struct-huge" "exceeding size bound"
    (validateStructLayout "H" maxBound [fld 0 1])
  expectLeftSub ref "n-struct-nofields" "no fields"
    (validateStructLayout "E" 16 [])
  expectLeftSub ref "n-struct-toomany" "field-count"
    (validateStructLayout "M" maxStructTotalBytes
      (replicate (maxStructFieldCount + 1) (fld 0 1)))
  expectLeftSub ref "n-struct-negoff" "negative offset"
    (validateStructLayout "O" 16 [fld (-1) 8, fld 8 8])
  expectLeftSub ref "n-struct-zerosize" "non-positive size"
    (validateStructLayout "S" 16 [fld 0 0, fld 8 8])
  expectLeftSub ref "n-struct-pastend" "past the end"
    (validateStructLayout "P" 16 [fld 0 8, fld 9 8])
  expectLeftSub ref "n-struct-overlap" "overlapping"
    (validateStructLayout "V" 16 [fld 0 12, fld 8 8])
  expectLeftSub ref "n-struct-wrap" "past the end"
    (validateStructLayout "W" 16 [fld (maxBound - 1) 2])
  expectLeftSub ref "n-vt-empty" "empty" (validateValueTupleLayout [])
  expectLeftSub ref "n-vt-arity9" "arity"
    (validateValueTupleLayout [1, 2, 3, 4, 5, 6, 7, 8, 9])
  expectLeftSub ref "n-vt-zero" "non-positive"
    (validateValueTupleLayout [4, 0])
  expectLeftSub ref "n-vt-neg" "non-positive"
    (validateValueTupleLayout [4, -2])
  expectLeftSub ref "n-vt-huge" "exceeding size bound"
    (validateValueTupleLayout [maxBound, 1])
  expectLeftSub ref "n-linkcap-missing" "miss -N1"
    (checkLinkSingleCap ["--foo"])
  expectLeftSub ref "n-linkcap-bare" "conflicting"
    (checkLinkSingleCap ["-N"])
  expectLeftSub ref "n-linkcap-n2" "conflicting"
    (checkLinkSingleCap ["-N2"])
  expectLeftSub ref "n-linkcap-conflict" "conflicting"
    (checkLinkSingleCap ["-N1", "-N2"])
  expectLeftSub ref "n-linkcap-n0" "conflicting"
    (checkLinkSingleCap ["-N0"])
  expectLeftSub ref "n-consistency-noaot" "non-AOT"
    (checkSingleCapConsistency False ["-N1"] [])
  expectLeftSub ref "n-consistency-missing" "miss -N1"
    (checkSingleCapConsistency True [] [])
  expectLeftSub ref "n-consistency-rt" "refusing -N2"
    (checkSingleCapConsistency True ["-N1"] ["-N2"])
  expectLeftSub ref "n-consistency-rtbare" "refusing -N"
    (checkSingleCapConsistency True ["-N1"] ["-N"])
  expectLeftSub ref "n-checked-noaot" "non-AOT"
    (optimizeCilForAotSingleCapChecked False ["-N1"] fixtureAsm)
  expectLeftSub ref "n-checked-missing" "miss -N1"
    (optimizeCilForAotSingleCapChecked True [] fixtureAsm)
  expectLeftSub ref "n-checked-conflict" "conflicting"
    (optimizeCilForAotSingleCapChecked True ["-N1", "-N4"] fixtureAsm)
  fails <- readIORef ref
  putStrLn ("W192 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w192-clr-aot-probe: FAILURES" >> exitFailure
    else return ()
"""


class ClrAotValuetypeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w192-clr-aot-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W192ClrAotProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        cls.probe_bin = tmp / "bin" / "w192-clr-aot-probe"
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact failing-first shapes ----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w192-06 probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new validator must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w192 clr-aot probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W192 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W192 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    # -- positive: valid inputs accepted ------------------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W192 {name} PASS", self.probe_output)

    def test_positive_exact_refusal_spellings(self) -> None:
        """Spot-check the fail-closed diagnostics in PASS detail lines."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertIn("--trimmode:full", self.probe_output)
        self.assertIn("SingleCapFrozen", self.probe_output)
        self.assertIn("past the end", self.probe_output)

    # -- negative: fail-closed refusals --------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W192 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
