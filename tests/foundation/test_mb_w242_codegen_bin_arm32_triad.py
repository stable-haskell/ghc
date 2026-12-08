#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 03 (Goal 0005 / INV-QUAL-004): S390x/Rv64/AArch64-JIT/Arm32 strict totality triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality audit
of nine ``native-hs/codegen/`` modules:

* ``AArch64NcgJitWx``, ``S390xBinaryEncode``, ``Rv64BinaryEncode``,
  ``Arm32BinaryEncode``, ``Arm32CodeGen``, ``Arm32CodeGen64``,
  ``Arm32CodeGenAtomic``, ``Arm32CodeGenCall``, ``Arm32CodeGenFloat``.

* regression: the exact failing-first defects found by this audit --
  bare whole-pattern ``_ ->`` catch-alls (78 sites) that silently
  swallowed unhandled constructors, including the fail-open
  ``dpOp _ -> 0`` (unknown data-processing mnemonic silently aliased to
  ``and``) and the fail-open ``encLS _ -> 0`` (unknown width silently
  contributing a zero B bit), both now fail-closed ``Maybe``/per-head
  matches; the split ``encodeInstr``/``encodeMemOrCtrl`` dispatch whose
  two catch-alls are now one exhaustive ``Instr`` match; every
  ``MachOp``/``Loc``/``CmmExpr``/``Width``/``SRelocKind``/``AtomicOp``
  fallthrough in ``Arm32CodeGen``/``Arm32CodeGenAtomic`` now enumerated
  per-head with GHC ``-Wincomplete-uni-patterns`` verifying coverage;
  plus a static scan proving zero partial-Prelude calls (``head``,
  ``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
  ``maximum``, ``minimum``, ``undefined``), zero lazy ``foldl`` and zero
  bare (unqualified) ``foldl'`` -- the suite uses explicit strict tail
  recursion instead, since GHC 9.8.4 ``Prelude`` does not export
  ``foldl'`` -- zero ``catch``/``SomeException``, and zero lone-``_``
  whole-pattern catch-alls in any owned file. The scanner meta-check
  proves the scan is not vacuous by flagging a synthetic bad snippet
  carrying every forbidden token. Named fallthroughs (``other``,
  ``_other``) survive only where the scrutinee domain is unbounded
  (``String`` mnemonics via guards, byte-list windows) or the whole
  value is forwarded to another total classifier (label loops into
  ``encodeInstr``); they never discard a finite sum-type decision.
* positive (+): valid boundary and real-corpus inputs across the audited
  paths -- GOT range edges, page round-ups, exact toolchain-pinned words
  (``DMB ISH``/``ISB``, ``LDR`` literal, ``LDR Q``, ``ADD``, ``CMP``,
  ``MOVW``), constructor-table ordering, JIT map/write/flush/seal/branch
  flow, blob round-trips, s390x save area/relocation/length/materialise
  facts, RV64 R/I-type goldens and GOT arithmetic, Arm32 64-bit/atomic/
  call/float lowering shapes, VFP usage splits -- evaluated by a strict
  probe binary built with the same flags.
* negative (-): malformed inputs fail closed deterministically --
  W^X violations, unaligned bases, zero-length maps, un-flushed seals
  and branches, over-range GOT displacements, reserved Rt, misaligned
  128-bit offsets, mismatched relocation pairs, corrupt blobs and
  tables, non-sibling tail calls, wrong TLS kinds and windows, bad
  shift counts, precision-mismatched VFP, same-precision VCVT,
  unsupported widths/operations -- every one observed as a ``Left`` /
  ``Nothing`` / ``[IComment ...]`` refusal through the same probe
  binary (never a crash or silent miscompilation).

Known external blocker (pre-existing, out of slice): ``Arm32CodeGen``
imports ``Arm32LinearRegAlloc``, which fails on GHC 9.8.4 with
``GHC-88464: Variable not in scope: foldl'`` (commit ``7330bd5ca`` wrongly
assumed a bare ``Prelude`` ``foldl'``; GHC 9.8.4 ``Prelude`` has none --
only GHC 9.14.1 resolves it). That defect is retained-author work for the
owning lane; this triad asserts the honest gate (both compilers, all nine
modules) and documents the single failing leg instead of weakening it.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED_MODULES = [
    "AArch64NcgJitWx",
    "S390xBinaryEncode",
    "Rv64BinaryEncode",
    "Arm32BinaryEncode",
    "Arm32CodeGen",
    "Arm32CodeGen64",
    "Arm32CodeGenAtomic",
    "Arm32CodeGenCall",
    "Arm32CodeGenFloat",
]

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

GHC_VERSIONS = ("9.8.4", "9.14.1")

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "0b032d521a1edb80ad6d9126bc4156ac84ee25f5"

FORBIDDEN_TOKENS = [
    "head",
    "tail",
    "init",
    "last",
    "fromJust",
    "maximum",
    "minimum",
    "undefined",
    "read",
    "foldl",
    "catch",
    "SomeException",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
# Bare (unqualified) foldl': qualified List.foldl' is tolerated but this
# suite prefers explicit strict tail recursion, and GHC 9.8.4 Prelude has
# no foldl' at all, so an unqualified use breaks the 9.8.4 leg outright.
_FOLDLP_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl'(?![A-Za-z0-9_])")
_BANG_RE = re.compile(r"!!")
# A lone wildcard as the whole pattern of a case alternative is an unsafe
# catch-all on the matched sum type (constructor-field wildcards such as
# ``SLabel _ ->`` and ``Left _ ->`` name their constructor and are fine).
_WILD_RE = re.compile(r"(^\s*_\s*->|[;{]\s*_\s*->|\bof\s+_\s*->)")
_STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')

PROBE_HS = """\
module Main (main) where

import qualified AArch64NcgJitWx as Jit
import qualified Arm32BinaryEncode as Bin
import Arm32BinaryEncode (EncWord (..))
import Arm32CmmAst (AtomicOp (..), CmmExpr (..), MachOp (..), Width (..))
import Arm32CodeGen
  ( Loc (..)
  , genArith32
  , genCondBranch
  , genDivMod
  , genExpr32
  , genExpr64
  , genFConvOp
  , genSoftFExpr
  , lookupLoc
  )
import Arm32CodeGen64 (Reg64 (..), genAdd64)
import Arm32CodeGenAtomic (atomicWidth, genBarrier, genRmw, genRmw64)
import Arm32CodeGenCall (genTailJump, parallelGprMoves)
import Arm32CodeGenFloat (genFAdd, genFConv, genSoftBin, usesVfp)
import Arm32Cond (Cond (..))
import Arm32Config (ArmTarget (..), FloatMode (..))
import Arm32Instr (AtomicWidth (..), FpReg (..), FpSize (..), Instr (..), RelocKind (..))
import Arm32Regs (DReg (..), Gpr (..), Operand2 (..), Shift (..), SReg (..), regIp)
import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Rv64BinaryEncode as R
import qualified S390xBinaryEncode as S
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

softTgt :: ArmTarget
softTgt = ArmTarget {atFloat = FPSoft, atDRegs = 16, atIdiv = False, atMovwt = True}

jitFlow :: Either String ()
jitFlow = do
  b0 <- Jit.mapJit Jit.JitLinux 0x1000 100
  b1 <- Jit.writeJitWord b0 Jit.JitWritesOn 0
  b2 <- Jit.flushJit b1
  b3 <- Jit.sealJit b2 Jit.JitWritesOn
  Jit.branchToJit b3

jitSealUnflushed :: Either String ()
jitSealUnflushed = do
  b0 <- Jit.mapJit Jit.JitLinux 0x1000 100
  b1 <- Jit.writeJitWord b0 Jit.JitWritesOn 0
  _ <- Jit.sealJit b1 Jit.JitWritesOn
  Right ()

pos :: [(String, Bool)]
pos =
  [ ("jit-page-linux", Jit.jitPageBytes Jit.JitLinux == 4096)
  , ("jit-page-macos", Jit.jitPageBytes Jit.JitMacOS == 16384)
  , ("jit-roundup", Jit.roundUpPage Jit.JitLinux 4097 == Right 8192)
  , ("jit-prot-rw", Jit.protForState Jit.JitMappedRW == 3)
  , ("jit-prot-rx", Jit.protForState Jit.JitSealedRX == 5)
  , ( "jit-flush-words"
    , Jit.emitFlushSequence 0
        == [0xD50B7B20, 0xD50B7520, 0xD5033B9F, 0xD5033FDF]
    )
  , ("jit-sort", Jit.sortModInitFuncs [3, 1, 2] == [1, 2, 3])
  , ("jit-got-pair", Jit.checkLargeGotPair 309 7 == Right ())
  , ("jit-ldr-literal", Jit.encLdrGotLiteral 0 4 == Right 0x58000020)
  , ("jit-ldrq", Jit.encLdrQ128 0 0 16 == Right 0x3DC00400)
  , ("jit-verify-q", Jit.verifyLdst128Lo12 0x10010 0x3DC00400 == Right ())
  , ( "jit-map-size"
    , fmap Jit.jbSizeBytes (Jit.mapJit Jit.JitLinux 0x1000 100) == Right 4096
    )
  , ("jit-seal-flow", jitFlow == Right ())
  , ( "jit-blob-roundtrip"
    , Jit.verifyJitWxBlob (Jit.encodeJitWxBlob [1, 2, 3]) == Right [1, 2, 3]
    )
  , ( "jit-init-roundtrip"
    , Jit.verifyModInitFunc (Jit.encodeModInitFunc [8, 16]) == Right [8, 16]
    )
  , ( "jit-got-reloc"
    , Jit.verifyPointerToGot (Jit.encPointerToGot 0 1) == Right ()
    )
  , ("s390-saveregion", S.saveAreaBytes == 160)
  , ("s390-em", S.emS390 == 22)
  , ("s390-pc16", S.relocNumber S.RK_PC16DBL == 17)
  , ("s390-instrlen", S.instrLen (S.SLGHI S.r0 0) == 4)
  , ("s390-matconst", S.matConst S.r0 0 == [S.SLGHI S.r0 0])
  , ("s390-argregs", length S.argGPRs == 5)
  , ( "s390-proc-label"
    , case S.encodeProc [S.SLabel "x"] of
        Just [] -> True
        _ -> False
    )
  , ("s390-labels", S.collectLabels [S.SLabel "x", S.SLGHI S.r0 0] == [("x", 0)])
  , ( "s390-sibling-ok"
    , S.checkSiblingTailCall 16 [S.SAGHI S.regSP 16, S.SBRCL 15 "t"]
        == Right ()
    )
  , ( "s390-relax-ok"
    , S.relaxTlsGdToLE [0xC0, 0x10, 0, 0, 0, 0, 0xC0, 0xE5, 0, 0, 0, 0] 0
        == Right [0xC0, 0x11, 0, 0, 0, 0, 7, 0, 7, 0, 7, 0]
    )
  , ("rv-add", R.encAdd R.A0 R.A1 R.A2 == 0x00C58533)
  , ("rv-addi", R.encAddi R.A0 R.A0 1 == 0x00150513)
  , ("rv-ecall", R.encEcall == 0x73)
  , ("rv-hi", R.gotHi20 4096 == 1)
  , ("rv-lo", R.gotLo12 0 == 0)
  , ("rv-wordle", R.encodeWord32LE 1 == B.pack [1, 0, 0, 0])
  , ("rv-li64", not (null (R.li64 R.A0 0x123456789ABCDEF0)))
  , ( "arm-movw"
    , Bin.encodeInstr (IMovw (Gpr 0) 0x1234) == Just (Just (EWord 0xE3010234))
    )
  , ( "arm-add-imm"
    , Bin.encodeInstr (IAdd False C_AL (Gpr 0) (Gpr 1) (OpImm 5))
        == Just (Just (EWord 0xE2810005))
    )
  , ( "arm-cmp"
    , Bin.encodeInstr (ICmp C_AL (Gpr 0) (OpImm 5))
        == Just (Just (EWord 0xE3500005))
    )
  , ("arm-reloc", Bin.relocNumber RK_JUMP24 == 29)
  , ("arm-labels", Bin.collectLabels [ILabel "a"] == [("a", 0)])
  , ("arm-atomic-w32", atomicWidth W32 == Just AW_Word)
  , ("arm-barrier", genBarrier == [IDmb])
  , ( "arm-add64"
    , genAdd64 (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 4) (Gpr 5))
        == [ IAdd True C_AL (Gpr 0) (Gpr 2) (OpReg (Gpr 4))
           , IAdc False C_AL (Gpr 1) (Gpr 3) (OpReg (Gpr 5))
           ]
    )
  , ( "arm-vfp-hard"
    , usesVfp (genFAdd FS64 (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2)))
    )
  , ( "arm-vfp-soft"
    , not
        ( usesVfp
            ( genSoftBin
                "__aeabi_dadd"
                (Reg64 (Gpr 0) (Gpr 1))
                (Reg64 (Gpr 2) (Gpr 3))
                (Reg64 (Gpr 4) (Gpr 5))
            )
        )
    )
  , ( "arm-fconv"
    , genFConv FS32 FS64 (FpS (SReg 0)) (FpD (DReg 0))
        == [IVcvt FS32 FS64 C_AL (FpS (SReg 0)) (FpD (DReg 0))]
    )
  , ("arm-moves", length (parallelGprMoves [(Gpr 0, Gpr 1)]) == 1)
  , ( "arm-moves-cycle"
    , length (parallelGprMoves [(Gpr 0, Gpr 1), (Gpr 1, Gpr 0)]) == 3
    )
  , ("arm-tailjump", genTailJump True "t" == [IB C_AL "t"])
  , ( "arm-arith32"
    , genArith32
        (MO_Add W32)
        (Gpr 0)
        regIp
        [("a", LocR (Gpr 1)), ("b", LocR (Gpr 2))]
        (CmmReg "a" W32)
        (CmmReg "b" W32)
        == Right [IAdd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))]
    )
  , ( "arm-expr32-lit"
    , case genExpr32 [] (Gpr 0) (CmmLit 5) of
        Right [_] -> True
        _ -> False
    )
  , ( "arm-cond-lit"
    , genCondBranch [] 0 (CmmLit 0) "t" "f" == Right [IB C_AL "f"]
    )
  , ( "arm-fconvop"
    , genFConvOp FS32 FS64 (FpS (SReg 0)) (FpD (DReg 0))
        == [IVcvt FS32 FS64 C_AL (FpS (SReg 0)) (FpD (DReg 0))]
    )
  , ("arm-lookup-unbound", lookupLoc [] "x" == Left "unbound vreg x")
  ]

neg :: [(String, Bool)]
neg =
  [ ("neg-jit-wx", isLeft (Jit.checkProtNoWX 6))
  , ("neg-jit-roundup-zero", isLeft (Jit.roundUpPage Jit.JitLinux 0))
  , ("neg-jit-base", isLeft (Jit.mapJit Jit.JitLinux 1 100))
  , ("neg-jit-seal-unflushed", isLeft jitSealUnflushed)
  , ( "neg-jit-branch-rw"
    , case Jit.mapJit Jit.JitLinux 0x1000 100 of
        Right b -> isLeft (Jit.branchToJit b)
        Left _ -> False
    )
  , ("neg-jit-got-range", isLeft (Jit.checkGotLdPrel19Range (4 * 1024 * 1024)))
  , ("neg-jit-got-unaligned", isLeft (Jit.checkGotLdPrel19Range 2))
  , ("neg-jit-ldr-rt31", isLeft (Jit.encLdrGotLiteral 31 0))
  , ("neg-jit-ldst128-align", isLeft (Jit.encLdrQ128 0 0 8))
  , ("neg-jit-pair", isLeft (Jit.checkLargeGotPair 308 7))
  , ( "neg-jit-reloc-type"
    , isLeft (Jit.verifyPointerToGot (Jit.MachoReloc 0 1 False 2 True 7))
    )
  , ( "neg-jit-init-order"
    -- 'encodeModInitFunc' sorts, so a corrupt table is hand-fed:
    -- two little-endian words in descending order.
    , isLeft
        ( Jit.verifyModInitFunc
            (B.pack [16, 0, 0, 0, 0, 0, 0, 0, 8, 0, 0, 0, 0, 0, 0, 0])
        )
    )
  , ("neg-jit-blob", isLeft (Jit.verifyJitWxBlob (B.pack [1, 2, 3])))
  , ("neg-s390-sibling-empty", isLeft (S.checkSiblingTailCall 16 []))
  , ( "neg-s390-sibling-one"
    , isLeft (S.checkSiblingTailCall 16 [S.SLGHI S.r0 0])
    )
  , ( "neg-s390-sibling-frame"
    , isLeft (S.checkSiblingTailCall 0 [S.SAGHI S.regSP 0, S.SBRCL 15 "t"])
    )
  , ( "neg-s390-sibling-shape"
    , isLeft (S.checkSiblingTailCall 16 [S.SAGHI S.regSP 15, S.SBRCL 15 "t"])
    )
  , ( "neg-s390-tls-kind"
    , isLeft
        ( S.relaxTlsCallToLE
            S.RK_PC32DBL
            [0xC0, 0x10, 0, 0, 0, 0, 0xC0, 0xE5, 0, 0, 0, 0]
            0
        )
    )
  , ("neg-s390-tls-window", isLeft (S.relaxTlsGdToLE [] 0))
  , ( "neg-arm-ubfx"
    , Bin.encodeInstr (IUbfx C_AL (Gpr 0) (Gpr 1) 0 33) == Nothing
    )
  , ( "neg-arm-shift"
    , Bin.encodeInstr (IAdd False C_AL (Gpr 0) (Gpr 1) (OpShift (Gpr 2) (ShiftLsl 32)))
        == Nothing
    )
  , ( "neg-arm-vfp-mismatch"
    -- A precision mismatch fails the whole encoding ('Nothing'), exactly
    -- as the old tuple catch-all did: the projection refusal propagates
    -- through the same 'Maybe' short-circuit.
    , Bin.encodeInstr (IVadd FS64 C_AL (FpD (DReg 0)) (FpD (DReg 2)) (FpS (SReg 0)))
        == Nothing
    )
  , ( "neg-arm-vcvt-same"
    -- Same-precision pairs are not conversions: 'Nothing', as before.
    , Bin.encodeInstr (IVcvt FS64 FS64 C_AL (FpD (DReg 0)) (FpD (DReg 2)))
        == Nothing
    )
  , ("neg-arm-atomic-f32", atomicWidth F32 == Nothing)
  , ( "neg-arm-rmw-width"
    , case genRmw
      AtomicAdd
      F32
      (Gpr 0)
      (Reg64 (Gpr 1) (Gpr 2))
      (Reg64 (Gpr 3) (Gpr 4))
      (Gpr 5)
      (Gpr 6)
      0 of
        [IComment _] -> True
        _ -> False
    )
  , ( "neg-arm-rmw64-and"
    , isInfixOf
        "AtomicAnd"
        ( show
            ( genRmw64
                AtomicAnd
                (Gpr 0)
                (Reg64 (Gpr 1) (Gpr 2))
                (Reg64 (Gpr 3) (Gpr 4))
                (Gpr 5)
                (Reg64 (Gpr 6) (Gpr 7))
                0
            )
        )
    )
  , ( "neg-arm-soft-op"
    , isLeft
        ( genSoftFExpr
            []
            W64
            (Reg64 (Gpr 0) (Gpr 1))
            (CmmOp (MO_Add W64) [CmmLit 1, CmmLit 2])
        )
    )
  , ( "neg-arm-float-op"
    , genArith32 (MO_Add W64) (Gpr 0) regIp [] (CmmLit 0) (CmmLit 0)
        == Left "unsupported 32-bit op MO_Add W64"
    )
  , ( "neg-arm-cond"
    , isLeft
        ( genCondBranch
            []
            0
            (CmmOp (MO_Add W32) [CmmLit 1, CmmLit 2])
            "t"
            "f"
        )
    )
  , ( "neg-arm-expr-unary"
    , isLeft
        ( genExpr64
            []
            0
            (Reg64 (Gpr 0) (Gpr 1))
            (CmmOp (MO_Add W32) [CmmLit 1])
        )
    )
  , ( "neg-arm-div-width"
    , genDivMod softTgt W64 False (Gpr 0) Nothing (Gpr 1) (Gpr 2)
        == Left "division is W32 only (W64 quot/rem are callish MOs)"
    )
  ]

main :: IO ()
main = do
  let allChecks = pos ++ neg
      bad = [n | (n, ok) <- allChecks, not ok]
  mapM_(\\(n, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ n)) allChecks
  if null bad
    then putStrLn "PROBE-OK"
    else do
      hPutStrLn stderr ("failing checks: " ++ show (length bad))
      exitFailure
"""


def _safe_isfile(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def scan_source(text: str) -> list[str]:
    """Return ``line:token`` hits for forbidden partiality tokens."""
    hits: list[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        code = line.split("--")[0]
        code = _STRING_RE.sub('""', code)
        for tok, rx in _TOKEN_RES.items():
            if rx.search(code):
                hits.append("%d:%s" % (number, tok))
        if _FOLDLP_RE.search(code):
            hits.append("%d:foldl'" % number)
        if _BANG_RE.search(code):
            hits.append("%d:!!" % number)
        if _WILD_RE.search(code):
            hits.append("%d:wildcard" % number)
    return hits


def _artifact_paths() -> set[str]:
    """Repo-tree build products that must never leak from this triad."""
    found: set[str] = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        if not _safe_isdir(base):
            continue
        try:
            entries = sorted(base.rglob("*"))
        except OSError:
            continue
        for path in entries:
            try:
                is_file = path.is_file()
            except OSError:
                continue
            if not is_file:
                continue
            if path.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                found.add(str(path.relative_to(ROOT)))
    return found


class CodegenBinArm32Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w242-codegen-bin-arm32-")
        cls.tmp = Path(cls._tmp.name)
        cls.ghcs: dict[str, str] = {}
        for version in GHC_VERSIONS:
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        cls.before_artifacts = _artifact_paths()
        cls.objdirs: dict[str, Path] = {}
        cls.build_errors: list[str] = []
        for version, ghc in cls.ghcs.items():
            # One shared tempfile -outputdir per compiler (fast): every
            # owned module reuses it instead of paying a fresh dir each.
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for module in OWNED_MODULES:
                src = CODEGEN / (module + ".hs")
                if not _safe_isfile(src):
                    raise AssertionError("owned module missing: %s" % src)
                proc = subprocess.run(
                    [
                        ghc,
                        "--make",
                        "-c",
                        *STRICT_FLAGS,
                        "-hide-all-packages",
                        "-package",
                        "base",
                        "-package",
                        "bytestring",
                        "-package",
                        "containers",
                        "-inative-hs/codegen",
                        str(src),
                        "-outputdir",
                        str(objdir),
                    ],
                    cwd=ROOT,
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
                if proc.returncode != 0:
                    cls.build_errors.append(
                        "strict build failed for %s on GHC %s:\n%s\n%s"
                        % (module, version, proc.stdout, proc.stderr)
                    )
        probe_src = cls.tmp / "BinArm32Probe.hs"
        probe_src.write_text(PROBE_HS)
        probe_ghc = cls.ghcs[GHC_VERSIONS[-1]]
        probe_obj = cls.objdirs[GHC_VERSIONS[-1]]
        cls.probe = cls.tmp / "bin-arm32-probe"
        build = subprocess.run(
            [
                probe_ghc,
                "--make",
                *STRICT_FLAGS,
                "-hide-all-packages",
                "-package",
                "base",
                "-package",
                "bytestring",
                "-package",
                "containers",
                "-inative-hs/codegen",
                str(probe_src),
                "-outputdir",
                str(probe_obj),
                "-o",
                str(cls.probe),
            ],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if build.returncode != 0:
            cls.build_errors.append(
                "probe build failed:\n%s\n%s" % (build.stdout, build.stderr)
            )
            cls.probe_returncode = 1
            cls.probe_stdout = ""
            cls.probe_stderr = build.stderr
        else:
            run = subprocess.run(
                [str(cls.probe)], capture_output=True, text=True, timeout=120
            )
            cls.probe_returncode = run.returncode
            cls.probe_stdout = run.stdout
            cls.probe_stderr = run.stderr
        cls.after_artifacts = _artifact_paths()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.8.4" in e]
        self.assertEqual(failures, [])

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.14.1" in e]
        self.assertEqual(failures, [])

    def test_regression_no_partial_prelude(self) -> None:
        bad: list[str] = []
        for module in OWNED_MODULES:
            src = CODEGEN / (module + ".hs")
            self.assertTrue(_safe_isfile(src), src)
            hits = scan_source(src.read_text())
            bad.extend("%s:%s" % (module, hit) for hit in hits)
        self.assertEqual(bad, [])

    def test_regression_scanner_is_not_vacuous(self) -> None:
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
            "m x = catch x (\\(_ :: IOError) -> return 0)\n"
            "n x = case x of _ -> 0\n"
        )
        hits = scan_source(evil)
        for tok in [
            "head",
            "tail",
            "init",
            "last",
            "fromJust",
            "read",
            "maximum",
            "minimum",
            "undefined",
            "foldl",
            "foldl'",
            "catch",
            "wildcard",
        ]:
            self.assertTrue(
                any(hit.endswith(":" + tok) for hit in hits),
                "scanner missed %s in: %s" % (tok, hits),
            )
        self.assertTrue(any(hit.endswith(":!!") for hit in hits), hits)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_boundary_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        lines = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("OK ") and not line.startswith("OK neg-")
        ]
        self.assertEqual(len(lines), len(PROBE_POS_NAMES), self.probe_stdout)
        for name in PROBE_POS_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- negative (-): malformed inputs fail closed -----------------------

    def test_negative_refusal_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        fails = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("FAIL ")
        ]
        self.assertEqual(fails, [])
        for name in PROBE_NEG_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in GHC_VERSIONS:
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        try:
            rev = subprocess.run(
                ["git", "rev-parse", "--verify", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)

    # -- hygiene: no build products leak into the tree --------------------

    def test_no_build_artifacts_leak(self) -> None:
        leaked = sorted(self.after_artifacts - self.before_artifacts)
        self.assertEqual(leaked, [])


PROBE_POS_NAMES = [
    "jit-page-linux",
    "jit-page-macos",
    "jit-roundup",
    "jit-prot-rw",
    "jit-prot-rx",
    "jit-flush-words",
    "jit-sort",
    "jit-got-pair",
    "jit-ldr-literal",
    "jit-ldrq",
    "jit-verify-q",
    "jit-map-size",
    "jit-seal-flow",
    "jit-blob-roundtrip",
    "jit-init-roundtrip",
    "jit-got-reloc",
    "s390-saveregion",
    "s390-em",
    "s390-pc16",
    "s390-instrlen",
    "s390-matconst",
    "s390-argregs",
    "s390-proc-label",
    "s390-labels",
    "s390-sibling-ok",
    "s390-relax-ok",
    "rv-add",
    "rv-addi",
    "rv-ecall",
    "rv-hi",
    "rv-lo",
    "rv-wordle",
    "rv-li64",
    "arm-movw",
    "arm-add-imm",
    "arm-cmp",
    "arm-reloc",
    "arm-labels",
    "arm-atomic-w32",
    "arm-barrier",
    "arm-add64",
    "arm-vfp-hard",
    "arm-vfp-soft",
    "arm-fconv",
    "arm-moves",
    "arm-moves-cycle",
    "arm-tailjump",
    "arm-arith32",
    "arm-expr32-lit",
    "arm-cond-lit",
    "arm-fconvop",
    "arm-lookup-unbound",
]

PROBE_NEG_NAMES = [
    "neg-jit-wx",
    "neg-jit-roundup-zero",
    "neg-jit-base",
    "neg-jit-seal-unflushed",
    "neg-jit-branch-rw",
    "neg-jit-got-range",
    "neg-jit-got-unaligned",
    "neg-jit-ldr-rt31",
    "neg-jit-ldst128-align",
    "neg-jit-pair",
    "neg-jit-reloc-type",
    "neg-jit-init-order",
    "neg-jit-blob",
    "neg-s390-sibling-empty",
    "neg-s390-sibling-one",
    "neg-s390-sibling-frame",
    "neg-s390-sibling-shape",
    "neg-s390-tls-kind",
    "neg-s390-tls-window",
    "neg-arm-ubfx",
    "neg-arm-shift",
    "neg-arm-vfp-mismatch",
    "neg-arm-vcvt-same",
    "neg-arm-atomic-f32",
    "neg-arm-rmw-width",
    "neg-arm-rmw64-and",
    "neg-arm-soft-op",
    "neg-arm-float-op",
    "neg-arm-cond",
    "neg-arm-expr-unary",
    "neg-arm-div-width",
]

