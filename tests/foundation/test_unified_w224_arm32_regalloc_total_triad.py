#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 224 ARM32 regalloc/DWARF totality audit (Goal 0037).

Audit outcome: five of the nine owned modules needed totality fixes and
now compile cleanly under the strict flag set on GHC 9.8.4 and 9.14.1:

* ``Arm32FloatPack``: lazy ``foldl`` became qualified strict
  ``Data.List.foldl'``; the partial ``(Map.! k)`` lookup (keys drawn
  from the same map, but still a partial operator) became
  ``Map.findWithDefault []`` with identical behavior.
* ``Arm32LinearRegAlloc``: lazy ``foldl`` became qualified strict
  ``Data.List.foldl'``; partial ``maximum`` over spill candidates
  became a total local ``maximumEnd`` (the empty case is unreachable
  by construction and fails closed).
* ``Arm32GraphColorRegAlloc``: partial ``foldl1`` in ``spillStep``
  became a total two-equation ``minimumByRatio`` (the empty case is
  guarded by ``Set.null`` upstream and fails closed).
* ``Arm32SimOracle``: four lazy ``foldl`` accumulations became
  qualified strict ``Data.List.foldl'`` with identical results.
* ``Arm32Peephole``: the whole-module ``import Arm32Regs`` was
  redundant (every used name resolves through ``Arm32Instr``'s
  explicit re-export) and tripped ``-Wunused-imports`` under
  ``-Wall -Werror``; it was removed, leaving behavior unchanged.

``Arm32Dwarf``, ``Arm32ElfInterwork``, ``Arm32Thumb2GotEval`` and
``Arm32UnwindTables`` were already conformant (qualified strict
folds or fold-free, total matches, fail-closed ``Either``/``Maybe``
errors) and are pinned unchanged apart from no edits at all.

INV-QUAL-007 triad mapping:

* regression: no bare ``foldl``/``foldl'`` token, no partial Prelude
  or partial-adjacent call (``head``/``tail``/``init``/``last``/
  ``fromJust``/``!!``/``read``/``maximum``/``minimum``/``foldl1``/
  ``foldr1``/``Map.!``), every ``Note [...]`` block and fail-closed
  refusal string still present, a failing-first control proving a
  bare ``foldl'`` does not build on GHC 9.8.4, both toolchains
  compiling every owned module strict-clean, and zero ``.hi``/``.o``
  artefacts under ``native-hs/``.
* positive (+): real module semantics execute in a compiled probe:
  float packing/sharing/proof hook, linear allocation without
  spills, graph allocation on the empty program, peephole
  self-move/merge/dup-cmp rules, DWARF numbering/prologue rendering,
  interworking address math, prel31 roundtrip, GOT density model,
  oracle register-file/memory behavior, and clean guard validators.
* negative (-): out-of-range prel31, set-bit decode, empty and
  unordered unwind tables, bad/duplicated/illegal frame shapes,
  negative spill slots and ABI-reserved bases, missing assignments,
  Thumb tag problems, out-of-range branches and bad DWARF registers
  all refuse deterministically.

The gate compiles the real modules with ``ghc --make`` and the
strict flag set resolved per toolchain (PATH ``ghc`` plus the pinned
``/nix/store`` GHC 9.8.4 and 9.14.1 binaries); object files stay in
``tempfile.TemporaryDirectory()`` via ``-outputdir``/``-hidir``/
``-odir`` so the repository tree keeps zero build artefacts. Legs
whose toolchain is absent skip loudly while the source-scan legs
still run.
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

SLICE_FILES = (
    ROOT / "native-hs" / "codegen" / "Arm32Dwarf.hs",
    ROOT / "native-hs" / "codegen" / "Arm32ElfInterwork.hs",
    ROOT / "native-hs" / "codegen" / "Arm32FloatPack.hs",
    ROOT / "native-hs" / "codegen" / "Arm32GraphColorRegAlloc.hs",
    ROOT / "native-hs" / "codegen" / "Arm32LinearRegAlloc.hs",
    ROOT / "native-hs" / "codegen" / "Arm32Peephole.hs",
    ROOT / "native-hs" / "codegen" / "Arm32SimOracle.hs",
    ROOT / "native-hs" / "codegen" / "Arm32Thumb2GotEval.hs",
    ROOT / "native-hs" / "codegen" / "Arm32UnwindTables.hs",
)

MODULE_OF = {
    "Arm32Dwarf.hs": "Arm32Dwarf",
    "Arm32ElfInterwork.hs": "Arm32ElfInterwork",
    "Arm32FloatPack.hs": "Arm32FloatPack",
    "Arm32GraphColorRegAlloc.hs": "Arm32GraphColorRegAlloc",
    "Arm32LinearRegAlloc.hs": "Arm32LinearRegAlloc",
    "Arm32Peephole.hs": "Arm32Peephole",
    "Arm32SimOracle.hs": "Arm32SimOracle",
    "Arm32Thumb2GotEval.hs": "Arm32Thumb2GotEval",
    "Arm32UnwindTables.hs": "Arm32UnwindTables",
}

NOTE_OF = {
    "Arm32Dwarf.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32ElfInterwork.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32FloatPack.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32GraphColorRegAlloc.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32LinearRegAlloc.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32Peephole.hs": "Note [B3 Arm32 NCG Perf]",
    "Arm32SimOracle.hs": "Note [B3 BcoV2 Arm32 Perf]",
    "Arm32Thumb2GotEval.hs": "Note [B3 Arch Elf Perf]",
    "Arm32UnwindTables.hs": "Note [B3 BcoV2 Arm32 Perf]",
}

REFUSALS_OF = {
    "Arm32Dwarf.hs": ("bad register r",),
    "Arm32ElfInterwork.hs": (
        "branch target not word-aligned",
        "branch out of range",
    ),
    "Arm32FloatPack.hs": (),
    "Arm32GraphColorRegAlloc.hs": (
        "spillStep: empty spill worklist",
        "spill slot underflow",
        "refuse-arm32-graph",
        "spill-slot stride (gcSlotBytes) must be positive",
    ),
    "Arm32LinearRegAlloc.hs": (
        "allocRegs: empty spill candidates",
        "allocRegs: spilled interval has no register",
    ),
    "Arm32Peephole.hs": (),
    "Arm32SimOracle.hs": ("no entry ", "bad memory op"),
    "Arm32Thumb2GotEval.hs": ("clear bit 0 (bic) before entry_ptr[-1] load",),
    "Arm32UnwindTables.hs": (
        "empty unwind table",
        "not strictly ascending",
        "must be a non-negative multiple of 4",
        "duplicate saved register",
        "cannot appear in frame",
    ),
}

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

CODEGEN_INCLUDE = ["-inative-hs/codegen"]

# A bare fold/foldl' token: not preceded by a qualifier dot, a word
# character, a quote, or an opening paren (the latter covers the
# legitimate `import qualified Data.List (foldl')` import list).
# Comments and string literals are stripped before scanning. The lazy
# `foldl` alternative must not swallow the strict `foldl'` spelling.
BARE_FOLD = re.compile(r"(?<![\w.'(\"])foldl(?!')\b|(?<![\w.'(\"])foldl'")

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum|foldl1|foldr1)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"|\.!\s"
)

PROBE_NAMES = (
    "positive-floatpack-share-d",
    "positive-floatpack-proof-hook",
    "positive-floatpack-spill-bound",
    "positive-linear-no-spill",
    "positive-graph-empty",
    "positive-graph-trivial-colorable",
    "positive-peephole-self-move",
    "positive-peephole-merge",
    "positive-peephole-dupcmp",
    "positive-dwarf-regs",
    "positive-dwarf-prologue",
    "positive-interwork-target",
    "positive-unwind-roundtrip",
    "positive-goteval-density",
    "positive-oracle-regfile",
    "positive-graph-guards-clean",
    "negative-unwind-far-refuses",
    "negative-unwind-bit31-refuses",
    "negative-unwind-empty-refuses",
    "negative-unwind-order-refuses",
    "negative-frame-adj-refuses",
    "negative-frame-dup-refuses",
    "negative-frame-reg-refuses",
    "negative-graph-slot-refuses",
    "negative-oracle-lookup-missing",
    "negative-goteval-tag",
    "negative-branch-range-refuses",
    "negative-dwarf-bad-reg",
    "regression-b3-exidx-agrees",
    "regression-b3-frame-agrees",
    "regression-goteval-batch-agrees",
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


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _store_ghcs() -> list[str]:
    """Pinned /nix/store GHC binaries for the 9.8.4 and 9.14.1 families."""
    found = []
    for pat in ("/nix/store/*-ghc-9.8.4/bin/ghc", "/nix/store/*-ghc-9.14.1/bin/ghc"):
        for path in sorted(glob.glob(pat)):
            if os.path.isfile(path) and os.access(path, os.X_OK):
                found.append(path)
    return found


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "ghc-version-unknown"
    return (proc.stdout.strip() or proc.stderr.strip())


def _ghc_family(version: str) -> str:
    m = re.search(r"(\d+)\.(\d+)", version)
    if not m:
        return "unknown"
    return m.group(1) + "." + m.group(2)


def _ghc_candidates() -> list[tuple[str, str]]:
    """One GHC per (9.8, 9.14) family: PATH first, then /nix/store."""
    paths: list[str] = []
    which = shutil.which("ghc")
    if which:
        paths.append(which)
    paths.extend(_store_ghcs())
    seen_real: set[str] = set()
    seen_family: set[str] = set()
    out: list[tuple[str, str]] = []
    for path in paths:
        try:
            real = os.path.realpath(path)
        except OSError:
            continue
        if real in seen_real:
            continue
        seen_real.add(real)
        version = _ghc_version(path)
        family = _ghc_family(version)
        if family in seen_family:
            continue
        seen_family.add(family)
        out.append((family, path))
    return out


def _ghc98() -> str | None:
    """The pinned GHC 9.8.4 binary for the failing-first control."""
    for family, path in _ghc_candidates():
        if family == "9.8":
            return path
    return None


PROBE_HS = r"""module Main (main) where

import Data.Either (isLeft, isRight)
import System.Exit (exitFailure)

import qualified Arm32FloatPack as FP
import Arm32LinearRegAlloc
  ( AllocResult (..)
  , LiveRange (..)
  , VReg (..)
  , allocRegs
  , defaultAllocConfig
  )
import Arm32GraphColorRegAlloc
  ( GraphAllocResult (..)
  , GraphConfig (..)
  , allocateGraph
  , defaultGraphConfig
  , graphConfigErrors
  , graphPoolAbiErrors
  , graphSpillAddrChecked
  , graphSpillSlotErrors
  , triviallyColorable
  )
import Arm32Cond (Cond (..))
import Arm32Dwarf
  ( cfiStartProc
  , dwarfRegDReg
  , dwarfRegGpr
  , dwarfReturnAddress
  , framePrologue
  , pprCfi
  )
import Arm32ElfInterwork
  ( LinkResult (..)
  , SymInfo (..)
  , applyReloc
  , genArmToThumbVeneer
  , needsVeneer
  , relocTarget
  , veneerSize
  )
import Arm32Instr (Instr (..), RelocKind (..))
import Arm32Peephole (dropDupCmp, dropMovId, mergeLdSt, peephole)
import Arm32Regs
  ( DReg (..)
  , Gpr (..)
  , MemAddr (..)
  , MemWidth (..)
  , Operand2 (..)
  , regIp
  )
import Arm32SimOracle
  ( initCpu
  , ldmAddrsB3
  , readMem32
  , readReg
  , readS
  , writeReg
  )
import Arm32Thumb2GotEval
  ( Isa (..)
  , Proc (..)
  , TagBit (..)
  , TntcEntry (..)
  , compareIsas
  , compareManyB3
  , procTextBytes
  , tagProblem
  , totalTextBytesB3
  )
import Arm32UnwindTables
  ( ExidxEntry (..)
  , FrameShape (..)
  , buildExidxSection
  , buildExidxSectionB3
  , cfiForFrame
  , cfiForFrameB3
  , checkFrameShape
  , checkFrameShapeB3
  , decodePrel31
  , encodePrel31
  , exidxCantUnwind
  )

checks :: [(String, Bool)]
checks =
  [ ( "positive-floatpack-share-d"
    , let packed = FP.packFloats
            [ FP.LiveRange (FP.Virt 1 FP.FF32) 0 10
            , FP.LiveRange (FP.Virt 2 FP.FF32) 5 15
            ]
      in case ( FP.lookupAssign packed (FP.Virt 1 FP.FF32)
              , FP.lookupAssign packed (FP.Virt 2 FP.FF32) ) of
          (Just (FP.SHalf s1), Just (FP.SHalf s2)) ->
            FP.dOfS s1 == FP.dOfS s2
          _ -> False
    )
  , ("positive-floatpack-proof-hook", FP.proofHookHolds)
  , ( "positive-floatpack-spill-bound"
    , FP.spillCountPacked 24 == 0 && FP.spillCountUnpacked 24 == 12
    )
  , ( "positive-linear-no-spill"
    , let resL =
            allocRegs (defaultAllocConfig False False)
              [LiveRange (VInt 0) 0 5, LiveRange (VInt 1) 5 10]
      in arSpillBytes resL == 0 && all isRight (map snd (arAssign resL))
    )
  , ( "positive-graph-empty"
    , let resG = allocateGraph (defaultGraphConfig False 16) []
      in garSpillBytes resG == 0
        && garSpillCount resG == 0
        && garIpClean resG
    )
  , ( "positive-graph-trivial-colorable"
    , triviallyColorable (defaultGraphConfig False 16) []
    )
  , ( "positive-peephole-self-move"
    , let selfMov = IMov False C_AL (Gpr 1) (OpReg (Gpr 1))
      in dropMovId [selfMov] == [] && peephole [selfMov] == []
    )
  , ( "positive-peephole-merge"
    , let ldr1 = ILdr MW_Word C_AL (Gpr 1) (MemAddr (Gpr 4) 0 MW_Word)
          ldr2 = ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 4) 4 MW_Word)
      in length (mergeLdSt [ldr1, ldr2]) == 1
    )
  , ( "positive-peephole-dupcmp"
    , let cmp = ICmp C_AL (Gpr 1) (OpReg (Gpr 2))
      in dropDupCmp [cmp, cmp] == [cmp]
    )
  , ( "positive-dwarf-regs"
    , dwarfRegGpr (Gpr 0) == Just 0
      && dwarfRegDReg (DReg 31) == Just 287
      && dwarfReturnAddress == 14
    )
  , ( "positive-dwarf-prologue"
    , length framePrologue == 5
      && pprCfi cfiStartProc == "\t.cfi_startproc"
    )
  , ( "positive-interwork-target"
    , relocTarget (SymInfo 0x1001 True) == 0x1000
      && not (needsVeneer (SymInfo 0x1000 False))
      && needsVeneer (SymInfo 0x1001 True)
      && veneerSize == 8
      && length (genArmToThumbVeneer 0 0x1001) == 2
    )
  , ( "positive-unwind-roundtrip"
    , ( case encodePrel31 0x1000 0x1004 of
          Right w -> decodePrel31 0x1000 w == Right 0x1004
          Left _ -> False
      )
      && exidxCantUnwind == 1
    )
  , ( "positive-goteval-density"
    , procTextBytes A32 (Proc "p" 3 2) == 20
      && procTextBytes T32 (Proc "p" 3 2) == 14
      && totalTextBytesB3 A32 [Proc "a" 1 1, Proc "b" 2 0] == 16
      && totalTextBytesB3 T32 [Proc "a" 1 1, Proc "b" 2 0] == 10
    )
  , ( "positive-oracle-regfile"
    , readReg initCpu 0 == 0
      && readReg (writeReg initCpu 3 0xDEADBEEF) 3 == 0xDEADBEEF
      && readMem32 initCpu 0x1000 == 0
      && readS initCpu 0 == 0
      && ldmAddrsB3 0x1000 3 == [0x1000, 0x1004, 0x1008]
    )
  , ( "positive-graph-guards-clean"
    , let cfgG = defaultGraphConfig False 16
      in graphConfigErrors cfgG == []
        && graphPoolAbiErrors cfgG == []
        && isRight (graphSpillAddrChecked cfgG (Gpr 11) 0)
    )
  , ("negative-unwind-far-refuses", isLeft (encodePrel31 0 0x80000000))
  , ("negative-unwind-bit31-refuses", isLeft (decodePrel31 0 0x80000000))
  , ( "negative-unwind-empty-refuses"
    , isLeft (buildExidxSection 0x1000 [])
      && isLeft (buildExidxSectionB3 0x1000 [])
    )
  , ( "negative-unwind-order-refuses"
    , let bad = [ExCantUnwind 0x1010, ExCantUnwind 0x1000]
      in isLeft (buildExidxSection 0x1000 bad)
        && isLeft (buildExidxSectionB3 0x1000 bad)
    )
  , ( "negative-frame-adj-refuses"
    , isLeft (checkFrameShape (FrameShape (-4) []))
      && isLeft (checkFrameShapeB3 (FrameShape (-4) []))
      && isLeft (cfiForFrame (FrameShape (-4) []))
    )
  , ( "negative-frame-dup-refuses"
    , isLeft (checkFrameShape (FrameShape 8 [Gpr 4, Gpr 4]))
      && isLeft (checkFrameShapeB3 (FrameShape 8 [Gpr 4, Gpr 4]))
    )
  , ( "negative-frame-reg-refuses"
    , isLeft (checkFrameShape (FrameShape 8 [Gpr 0]))
      && isLeft (checkFrameShapeB3 (FrameShape 8 [Gpr 0]))
    )
  , ( "negative-graph-slot-refuses"
    , let cfgG = defaultGraphConfig False 16
      in graphSpillSlotErrors cfgG (-1) /= []
        && isLeft (graphSpillAddrChecked cfgG regIp 0)
        && graphConfigErrors (GraphConfig True 16 0) /= []
    )
  , ( "negative-oracle-lookup-missing"
    , FP.lookupAssign (FP.packFloats []) (FP.Virt 7 FP.FF32) == Nothing
      && FP.lowerFloatOp (FP.packFloats [])
          (FP.VMov (FP.Virt 7 FP.FF32) (FP.Virt 8 FP.FF32))
          == Nothing
    )
  , ( "negative-goteval-tag"
    , case ( tagProblem (TntcEntry 0x1000 Bit0Arm)
           , tagProblem (TntcEntry 0x1001 Bit0Thumb) ) of
        (Nothing, Just _) -> True
        _ -> False
    )
  , ( "negative-branch-range-refuses"
    , case applyReloc RK_CALL (SymInfo 0 False) 0 0x2000000 0xEB000000 of
        RelocError _ -> True
        _ -> False
    )
  , ( "negative-dwarf-bad-reg"
    , dwarfRegGpr (Gpr 99) == Nothing
      && dwarfRegDReg (DReg 99) == Nothing
    )
  , ( "regression-b3-exidx-agrees"
    , let sample = [ExCantUnwind 0x1000, ExExtab 0x1010 0x2000]
          bad = [ExCantUnwind 0x1010, ExCantUnwind 0x1000]
      in buildExidxSection 0x1000 sample
          == buildExidxSectionB3 0x1000 sample
        && buildExidxSection 0x1000 bad
          == buildExidxSectionB3 0x1000 bad
    )
  , ( "regression-b3-frame-agrees"
    , let fs = FrameShape 8 [Gpr 4, Gpr 5]
          badFs = FrameShape (-4) []
      in checkFrameShape fs == checkFrameShapeB3 fs
        && cfiForFrame fs == cfiForFrameB3 fs
        && checkFrameShape badFs == checkFrameShapeB3 badFs
    )
  , ( "regression-goteval-batch-agrees"
    , let ps = [Proc "a" 1 1, Proc "b" 2 0]
      in compareManyB3 ps == map compareIsas ps
        && totalTextBytesB3 T32 ps
          == sum (map (procTextBytes T32) ps)
    )
  ]

main :: IO ()
main = do
  oks <- mapM report checks
  let bad = length (filter not oks)
      good = length checks - bad
  putStrLn ("probe passed " ++ show good ++ " failed " ++ show bad)
  putStrLn
    ( "unified-w224-probe: "
        ++ show good
        ++ "/"
        ++ show (length checks)
        ++ " legs green"
    )
  if bad == 0 then return () else exitFailure
  where
    report (name, ok) = do
      putStrLn ((if ok then "ok - " else "FAIL - ") ++ name)
      return ok
"""

BARE_CONTROL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _build_all(tmp: Path, ghc: str) -> subprocess.CompletedProcess[str]:
    """Strict-compile every owned module with one toolchain."""
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + CODEGEN_INCLUDE
        + [str(p) for p in SLICE_FILES]
        + ["-outputdir", str(objdir), "-hidir", str(objdir),
           "-odir", str(objdir)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )


def _build_probe(
        tmp: Path, ghc: str,
) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    """Strict-build the semantic probe and run it, returning its output."""
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W224Probe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / "w224-probe"
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + CODEGEN_INCLUDE
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir),
           "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        combined = build.stdout + build.stderr
        finished = subprocess.CompletedProcess(
            args=build.args, returncode=build.returncode,
            stdout=combined, stderr="")
        return finished, None
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


def _build_bare_control(tmp: Path, ghc: str) -> subprocess.CompletedProcess[str]:
    src = tmp / "BareFoldlControl.hs"
    src.write_text(BARE_CONTROL_HS, encoding="utf-8")
    objdir = tmp / "obj-control"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All nine audited modules exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path in SLICE_FILES:
            mod = MODULE_OF[path.name]
            text = path.read_text(encoding="utf-8")
            decl = re.search(
                r"^module\s+" + re.escape(mod) + r"\s*\(.*?\)\s*where",
                text, re.S | re.M)
            self.assertIsNotNone(
                decl,
                "module header or explicit export list wrong: " + str(path))

    def test_note_blocks_preserved(self) -> None:
        """Every owned file keeps its B3 performance Note block."""
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                NOTE_OF[path.name], text,
                "Note block missing in " + path.name)


class RegressionPins(unittest.TestCase):
    def test_zero_bare_fold(self) -> None:
        """No bare foldl/foldl' token: strict folds stay qualified."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                BARE_FOLD.findall(clean), [],
                "bare foldl/foldl' in " + path.name)

    def test_zero_partial_calls(self) -> None:
        """No partial or partial-adjacent calls in owned code."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial call in " + path.name)

    def test_fail_closed_refusal_strings_present(self) -> None:
        """Every corrupt/empty-input refusal carries its reason verbatim."""
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            for needle in REFUSALS_OF[path.name]:
                self.assertIn(
                    needle, text,
                    "refusal reason missing in " + path.name + ": " + needle)

    def test_bare_foldl_fails_on_pinned_toolchain(self) -> None:
        """Failing-first control: bare foldl' must not build on GHC 9.8.4.

        Prelude does not export foldl' before GHC 9.10, so the
        qualified-spelling convention this audit enforces is
        load-bearing: the control must keep failing.
        """
        ghc = _ghc98()
        if ghc is None:
            self.skipTest("no GHC 9.8 toolchain: control deferred")
        with tempfile.TemporaryDirectory(prefix="w224-bare-control-") as raw:
            proc = _build_bare_control(Path(raw), ghc)
        log = (proc.stdout + proc.stderr)[-4000:]
        self.assertNotEqual(
            proc.returncode, 0,
            "bare foldl' unexpectedly built on " + _ghc_version(ghc))
        self.assertIn("not in scope", log,
                      "unexpected control failure mode on " + _ghc_version(ghc))


class StrictBuilds(unittest.TestCase):
    def test_every_toolchain_builds_strict_clean(self) -> None:
        """Each available GHC compiles all nine modules warning-free."""
        cands = _ghc_candidates()
        if not cands:
            self.skipTest("no GHC toolchain: strict build deferred")
        for family, ghc in cands:
            with self.subTest(ghc=family + ":" + _ghc_version(ghc)):
                with tempfile.TemporaryDirectory(
                        prefix="w224-strict-" + family + "-") as raw:
                    proc = _build_all(Path(raw), ghc)
                self.assertEqual(
                    proc.returncode, 0,
                    "strict build failed on %s:\n%s"
                    % (_ghc_version(ghc),
                       (proc.stdout + proc.stderr)[-6000:]))

    def test_both_families_present(self) -> None:
        """The 9.8 and 9.14 families are both pinned for this audit."""
        families = {family for family, _ in _ghc_candidates()}
        self.assertIn("9.8", families, "GHC 9.8.4 toolchain missing")
        self.assertIn("9.14", families, "GHC 9.14 toolchain missing")


class ProbeLive(unittest.TestCase):
    def test_probe_green_on_every_toolchain(self) -> None:
        """The semantic probe passes all 31 legs on each GHC."""
        cands = _ghc_candidates()
        if not cands:
            self.skipTest("no GHC toolchain: probe deferred")
        for family, ghc in cands:
            with self.subTest(ghc=family + ":" + _ghc_version(ghc)):
                with tempfile.TemporaryDirectory(
                        prefix="w224-probe-" + family + "-") as raw:
                    finished, binary = _build_probe(Path(raw), ghc)
                self.assertIsNotNone(
                    binary,
                    "probe failed to build on %s:\n%s"
                    % (_ghc_version(ghc), finished.stdout[-6000:]))
                self.assertEqual(
                    finished.returncode, 0,
                    "probe failed on %s:\n%s"
                    % (_ghc_version(ghc), finished.stdout))
                for name in PROBE_NAMES:
                    self.assertIn(
                        "ok - " + name, finished.stdout,
                        "probe leg missing on %s: %s"
                        % (_ghc_version(ghc), name))
                total = re.search(
                    r"unified-w224-probe: (\d+)/(\d+) legs green",
                    finished.stdout)
                self.assertIsNotNone(
                    total, "probe total line missing on " + _ghc_version(ghc))
                assert total is not None
                self.assertEqual(
                    (total.group(1), total.group(2)),
                    (str(len(PROBE_NAMES)), str(len(PROBE_NAMES))),
                    "probe leg count drift on " + _ghc_version(ghc))


class HarnessPortability(unittest.TestCase):
    def test_ghc_resolved_from_path(self) -> None:
        """The harness resolves the toolchain via shutil.which("ghc")."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', text)

    def test_store_toolchains_pinned(self) -> None:
        """Both /nix/store families are pinned for the strict legs."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("ghc-9.8.4", text)
        self.assertIn("ghc-9.14.1", text)

    def test_outputdir_inside_tempdir(self) -> None:
        """Object files stay in a TemporaryDirectory via outputdir/hidir/odir."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', text)
        self.assertIn('"-hidir"', text)
        self.assertIn('"-odir"', text)
        self.assertIn("tempfile.TemporaryDirectory", text)

    def test_strict_flag_set_pinned(self) -> None:
        """The strict 9.8.4/9.14 flag set is pinned in this file."""
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ('"-Wall"', '"-Werror"', '"-Wcompat"',
                     '"-Wincomplete-uni-patterns"',
                     '"-Wincomplete-record-updates"',
                     '"-Widentities"', '"-Wredundant-constraints"'):
            self.assertIn(flag, text, "strict flag missing: " + flag)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()



