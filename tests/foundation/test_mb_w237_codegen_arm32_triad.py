#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w237` Arm32 codegen strict totality (INV-QUAL-004).

Defect: six owned ``native-hs/codegen`` Arm32 modules spelled the strict
left fold as qualified ``Data.List.foldl'`` behind
``import qualified Data.List (foldl')``. The pinned GHC 9.14 Prelude
already provides the strict ``foldl'``, so the qualified spelling is
redundant import noise, and the same audit removes every other
INV-QUAL-004 violation surface: partial ``head``/``tail``/``init``/
``last``/``fromJust``/``read``/``(!!)`` calls and lazy ``foldl`` are
absent from code (strings/comments stripped first).

Fix: every ``Data.List.foldl'`` use becomes bare Prelude ``foldl'``;
the now-redundant ``Data.List (foldl')`` imports are deleted
(``sortBy``-only ``Data.List`` imports are preserved); ``Set.foldl'``
(the strict container fold) is untouched. Behaviour is unchanged:
folds, sort order, allocation, and refusal strings are identical.

Triad (INV-QUAL-007):

* regression: the ancestor pin ``9d51e9bd6`` still carries the qualified
  defect in all six fold modules (proving the pin is pre-fix); the
  working tree carries zero ``Data.List.foldl'``; the eight modules
  compile ``-Wall -Werror`` strict-clean into a temp ``-outputdir``
  with zero ``.hi``/``.o`` left under ``native-hs/``; runtime pins
  (width table, halves roundtrip, proof hook, empty pack/alloc) hold.
* positive (+): disjoint allocation spills nothing, overlapping FF32
  singles share one D, spill-bound arithmetic matches, and a fully
  assigned ``VAddF32`` lowers to ``vadd.f32`` with ``lowOddOk``.
* negative (-): missing lookups and spilled operands return ``Nothing``,
  oversubscription spills (never crashes), and degenerate empty/zero-
  length inputs terminate with empty results.

No ``make`` target is used: the strict build is driven directly so the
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
CODEGEN = ROOT / "native-hs" / "codegen"

# Pre-fix ancestor pin. This is intentionally the literal pre-fix SHA,
# NOT HEAD: the regression legs verify the defect is present in this
# ancestor's blobs and absent from the working tree.
ANCESTOR = "9d51e9bd6"

OWNED = (
    "native-hs/codegen/Arm32CmmAst.hs",
    "native-hs/codegen/Arm32DirectCodegenCheck.hs",
    "native-hs/codegen/Arm32ElfSimRunner.hs",
    "native-hs/codegen/Arm32FloatPack.hs",
    "native-hs/codegen/Arm32GraphColorRegAlloc.hs",
    "native-hs/codegen/Arm32LinearRegAlloc.hs",
    "native-hs/codegen/Arm32SimOracle.hs",
    "native-hs/codegen/MstgToArm32Atoms.hs",
)

# Modules whose Haskell code performs a strict list fold: every use must
# be the bare Prelude `foldl'` with no Data.List qualified spelling.
FOLD_MODULES = (
    "native-hs/codegen/Arm32DirectCodegenCheck.hs",
    "native-hs/codegen/Arm32ElfSimRunner.hs",
    "native-hs/codegen/Arm32FloatPack.hs",
    "native-hs/codegen/Arm32GraphColorRegAlloc.hs",
    "native-hs/codegen/Arm32LinearRegAlloc.hs",
    "native-hs/codegen/Arm32SimOracle.hs",
)

# Modules with no code-level list fold: `foldl'` must be absent from code.
NOFOLD_MODULES = (
    "native-hs/codegen/Arm32CmmAst.hs",
    "native-hs/codegen/MstgToArm32Atoms.hs",
)

# Modules that keep an unqualified `sortBy` import (unchanged by the fix).
SORTBY_MODULES = (
    "native-hs/codegen/Arm32FloatPack.hs",
    "native-hs/codegen/Arm32GraphColorRegAlloc.hs",
    "native-hs/codegen/Arm32LinearRegAlloc.hs",
    "native-hs/codegen/MstgToArm32Atoms.hs",
)

PARTIAL_WORDS = ("head", "tail", "init", "last", "fromJust", "read")

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

STRICT_FLAGS = [
    "-O0",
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
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]


def _strip_code(line: str) -> str:
    """Remove string literals then ``--`` comments for source checks."""
    out: list[str] = []
    in_str = False
    i = 0
    while i < len(line):
        c = line[i]
        if in_str:
            if c == "\\" and i + 1 < len(line):
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_text(path: Path) -> str:
    stripped = []
    for ln in path.read_text(encoding="utf-8").splitlines():
        stripped.append(_strip_code(ln))
    text = "\n".join(stripped)
    # Drop {- ... -} block comments (non-nested; these modules use flat ones).
    return re.sub(r"\{-.*?-\}", "", text, flags=re.S)


def _ghc() -> str | None:
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    store = Path("/nix/store")
    if store.is_dir():
        for cand in sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc")):
            if cand.is_file() and os.access(str(cand), os.X_OK):
                return str(cand)
    return None


def _git(args: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", *args],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )


def _ancestor_text(rel: str) -> str:
    proc = _git(["show", ANCESTOR + ":" + rel])
    if proc.returncode != 0:
        raise AssertionError(
            "ancestor blob missing for %s:\n%s" % (rel, proc.stderr[-2000:]))
    return proc.stdout


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w237 probe: Arm32 codegen strict-totality runtime pins.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import Data.Either (isRight)
import Data.Maybe (isJust, isNothing)

import qualified Arm32CmmAst as Cmm
import qualified Arm32FloatPack as FP
import qualified Arm32LinearRegAlloc as LR

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

cfg :: LR.AllocConfig
cfg = LR.defaultAllocConfig False False

vint :: Int -> Int -> Int -> LR.LiveRange
vint v s e = LR.LiveRange (LR.VInt v) s e

fvirt :: Int -> FP.Virt
fvirt v = FP.Virt v FP.FF32

frange :: Int -> Int -> Int -> FP.LiveRange
frange v s e = FP.LiveRange (fvirt v) s e

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/width-bytes"
          ([ Cmm.widthBytes Cmm.W8, Cmm.widthBytes Cmm.W16
            , Cmm.widthBytes Cmm.W32, Cmm.widthBytes Cmm.W64
            , Cmm.widthBytes Cmm.F32, Cmm.widthBytes Cmm.F64
            ] == [1, 2, 4, 8, 4, 8])
      , check "regression/float-class"
          (Cmm.isFloatWidth Cmm.F32 && Cmm.isFloatWidth Cmm.F64
            && Cmm.isIntWidth Cmm.W32 && Cmm.isIntWidth Cmm.W64
            && not (Cmm.isFloatWidth Cmm.W8)
            && not (Cmm.isIntWidth Cmm.F64))
      , check "regression/halves-roundtrip"
          (and [ FP.halvesOfD k == (2 * k, 2 * k + 1)
                 && FP.dOfS (2 * k) == k && FP.dOfS (2 * k + 1) == k
               | k <- [0 .. 15 :: Int]
               ])
      , check "regression/empty-pack-misses"
          (isNothing (FP.lookupAssign (FP.packFloats []) (fvirt 0)))
      , check "regression/empty-alloc"
          (LR.allocRegs cfg [] == LR.AllocResult [] 0)
      , check "regression/proof-hook"
          (FP.proofHookHolds && length FP.packingProofTable == 9)
      , check "positive/disjoint-nospill"
          (let r = LR.allocRegs cfg [vint 0 0 1, vint 1 2 3]
           in LR.arSpillBytes r == 0
                && length (LR.arAssign r) == 2
                && all (isRight . snd) (LR.arAssign r))
      , check "positive/pair-shares-d"
          (let p = FP.packFloats [frange 0 0 10, frange 1 0 10]
               a0 = FP.lookupAssign p (fvirt 0)
               a1 = FP.lookupAssign p (fvirt 1)
           in case (a0, a1) of
                (Just (FP.SHalf s0), Just (FP.SHalf s1)) ->
                  FP.dOfS s0 == FP.dOfS s1
                _ -> False)
      , check "positive/spill-bounds"
          (FP.spillCountUnpacked 16 == 4 && FP.spillCountPacked 16 == 0)
      , check "positive/lower-vadd"
          (let p = FP.packFloats [frange 0 0 10, frange 1 0 10, frange 2 0 10]
           in case FP.lowerFloatOp p
                     (FP.VAddF32 (fvirt 0) (fvirt 1) (fvirt 2)) of
                Just lw -> FP.lowOddOk lw
                  && take 8 (FP.lowAsm lw) == "vadd.f32"
                Nothing -> False)
      , check "negative/missing-lookup"
          (isNothing (FP.lookupAssign
            (FP.packFloats [frange 0 0 10]) (fvirt 99)))
      , check "negative/oversub-spills"
          (let rs = [vint v 0 100 | v <- [0 .. 7]]
               r = LR.allocRegs cfg rs
           in LR.arSpillBytes r > 0
                && LR.arSpillBytes r `mod` LR.acSlotBytes cfg == 0
                && length (LR.arAssign r) == 8)
      , check "negative/spill-operand-refuses"
          (let p = FP.packFloats [frange 0 0 10]
           in isNothing (FP.lowerFloatOp p
                          (FP.VAddF32 (fvirt 0) (fvirt 1) (fvirt 2)))
              && isNothing (FP.lowerFloatOp p
                             (FP.VLdr (fvirt 7) 0)))
      , check "negative/degenerate-terminates"
          (isJust (FP.lookupAssign
            (FP.packFloats [frange 0 5 5]) (fvirt 0))
            && LR.arSpillBytes (LR.allocRegs cfg [vint 0 5 5]) == 0)
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w237 arm32 totality"
      exitFailure
"""

REGRESSION_LINES = (
    "PASS regression/width-bytes",
    "PASS regression/float-class",
    "PASS regression/halves-roundtrip",
    "PASS regression/empty-pack-misses",
    "PASS regression/empty-alloc",
    "PASS regression/proof-hook",
)

POSITIVE_LINES = (
    "PASS positive/disjoint-nospill",
    "PASS positive/pair-shares-d",
    "PASS positive/spill-bounds",
    "PASS positive/lower-vadd",
)

NEGATIVE_LINES = (
    "PASS negative/missing-lookup",
    "PASS negative/oversub-spills",
    "PASS negative/spill-operand-refuses",
    "PASS negative/degenerate-terminates",
)


def _run_probe(ghc: str, tmp: Path) -> tuple[
    subprocess.CompletedProcess[str], subprocess.CompletedProcess[str]]:
    src = tmp / "MbW237Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *INCLUDES,
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _strict_gate(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / "gate-obj"
    objdir.mkdir()
    return subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *INCLUDES,
         "-no-link",
         *[str(ROOT / rel) for rel in OWNED],
         "-outputdir", str(objdir)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )


class AncestorPinTest(unittest.TestCase):
    """Regression: the literal pre-fix pin carries the defect (NOT HEAD)."""

    def test_pin_is_pre_fix_commit(self) -> None:
        self.assertEqual(ANCESTOR, "9d51e9bd6")
        proc = _git(["cat-file", "-t", ANCESTOR])
        self.assertEqual(proc.stdout.strip(), "commit",
                         msg="ancestor pin is not a commit:\n" + proc.stderr)

    def test_ancestor_carries_qualified_defect(self) -> None:
        for rel in FOLD_MODULES:
            with self.subTest(file=rel):
                blob = _ancestor_text(rel)
                self.assertIn("import qualified Data.List (foldl')", blob,
                              msg="pin is not pre-fix for " + rel)
                self.assertIn("Data.List.foldl'", blob,
                              msg="pin lacks qualified uses in " + rel)

    def test_ancestor_nofold_modules_have_no_fold(self) -> None:
        for rel in NOFOLD_MODULES:
            with self.subTest(file=rel):
                blob = _ancestor_text(rel)
                self.assertNotIn("foldl'", blob,
                                 msg="pin unexpected fold in " + rel)

    def test_fix_changes_every_fold_module(self) -> None:
        for rel in FOLD_MODULES:
            with self.subTest(file=rel):
                current = (ROOT / rel).read_text(encoding="utf-8")
                self.assertNotEqual(_ancestor_text(rel), current,
                                    msg=rel + " identical to ancestor pin")


class SourceShapeTest(unittest.TestCase):
    """Regression: working tree uses bare strict `foldl'` only."""

    def test_no_qualified_foldl_anywhere(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                self.assertNotIn("Data.List.foldl'", text,
                                 msg="qualified foldl' in " + rel)
                self.assertNotIn("qualified Data.List", text,
                                 msg="qualified Data.List import in " + rel)

    def test_no_unqualified_foldl_import(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                self.assertNotRegex(
                    text, r"(?m)^import Data\.List \(.*foldl'",
                    msg="Data.List foldl' import in " + rel)

    def test_bare_strict_fold_preserved(self) -> None:
        for rel in FOLD_MODULES:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                self.assertIn("foldl'", code,
                              msg="strict fold deleted from " + rel)

    def test_no_fold_in_nofold_modules(self) -> None:
        for rel in NOFOLD_MODULES:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                self.assertNotIn("foldl'", code, msg="foldl' in " + rel)

    def test_no_lazy_foldl_in_code(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for m in re.finditer(r"(?<![A-Za-z0-9_'])foldl(?![A-Za-z0-9_'])",
                                     code):
                    self.fail("%s has lazy foldl at code offset %d"
                              % (rel, m.start()))

    def test_zero_partial_calls_in_code(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for name in PARTIAL_WORDS:
                    for m in re.finditer(
                            r"(?<![A-Za-z0-9_'])%s(?![A-Za-z0-9_'])" % name,
                            code):
                        self.fail("%s still uses partial %s" % (rel, name))
                self.assertNotIn("!!", code,
                                 msg="partial (!!) in " + rel)

    def test_sortby_imports_preserved(self) -> None:
        for rel in SORTBY_MODULES:
            with self.subTest(file=rel):
                text = (ROOT / rel).read_text(encoding="utf-8")
                self.assertIn("import Data.List (sortBy)", text,
                              msg="sortBy import lost in " + rel)

    def test_strict_container_fold_preserved(self) -> None:
        text = (ROOT / "native-hs/codegen/Arm32GraphColorRegAlloc.hs"
                ).read_text(encoding="utf-8")
        self.assertIn("Set.foldl'", text,
                      msg="strict Set.foldl' must stay (not a list fold)")


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.gate = _strict_gate(ghc, tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression -----------------------------------------------

    def test_strict_gate_clean(self) -> None:
        self.assertEqual(
            self.gate.returncode, 0,
            msg="strict gate failed:\n" + (self.gate.stderr[-4000:]))

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n" + self.probe_build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n%s" % self.probe_out[-4000:])

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_no_artifacts_in_tree(self) -> None:
        found = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        found += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(found, [], msg="stray artifacts: %s" % found[:5])

    # -- positive (+) ---------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ---------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)


if __name__ == "__main__":
    unittest.main(verbosity=2)


