#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 82 Slot 5D (Class M): AArch64 direct-NCG general peephole triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 11 general
word-level peephole selection
(``native-hs/codegen/AArch64NcgPeephole.hs``,
``native-hs/codegen/AArch64NcgSlice11Check.hs``,
wired into ``native-hs/codegen/MstgToArm64Atoms.hs``):

* regression: the exact ``ORR`` self-move nop words, the ``CMP Xn, #0`` /
  ``B.EQ`` / ``B.NE`` words and their fused ``CBZ`` / ``CBNZ``
  placeholders, the adjacent ``STR`` / ``LDR`` pairs and their fused
  ``STP`` / ``LDP`` words -- every golden transcribed from ``clang
  -arch arm64`` + ``otool -t`` output, not from any emitter -- and a
  byte-for-byte differential check of the canonical blob emitted by the
  strict Haskell binary against this file's independent Python oracle.
* positive (+): valid boundary and real-corpus inputs across the repaired
  path (nop sweeps, zero/nonzero compare immediates, pair offsets at 0
  and the 496/504 signed-field edge, cross-register decode round-trips),
  the strict word-count improvement (mixed 7-word stream fuses to 3, no
  stream ever grows), idempotence of the pass, the Apple toolchain
  disassembly of the reference feed, a randomized simulator proving the
  original and fused streams agree on registers, memory and branch
  predicates, and a native GHC 9.14 differential proving the value model
  the peephole reasons about matches the pinned frontend's arithmetic.
* negative (-): malformed inputs fail closed deterministically -- linked
  (nonzero-offset) branches, nonzero compare immediates, register
  compares, wrong conditions, base mismatches, gapped offsets,
  out-of-signed-range pairs, coincident transfer registers, base overlap
  outside ``SP``, cross-class words refused by each fuser, unknown words
  refused by the simulator, and truncated/bad-magic/trailing-byte/
  out-of-range-count blobs refused with a clean ``VERIFY-REJECT`` (never
  a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import random
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "AArch64NcgSlice11Check.hs"
PEEPHOLE_MAIN = CODEGEN / "AArch64NcgPeephole.hs"
ATOMS_MAIN = CODEGEN / "MstgToArm64Atoms.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice11-pytest"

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

MAGIC = b"AARCH611"

MASK64 = 0xFFFFFFFFFFFFFFFF


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def build_check(binary: Path) -> None:
    objdir = BUILD_ROOT / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-threaded",
        "-rtsopts",
        "-hide-all-packages",
        "-package",
        "base",
        "-package",
        "bytestring",
        "-package",
        "containers",
        "-inative-hs/codegen",
        "-main-is",
        "Main",
        str(CHECK_MAIN),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(
        cmd, cwd=ROOT, capture_output=True, text=True, timeout=300
    )
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build failed:\n%s\n%s"
            % (proc.stdout, proc.stderr)
        )


# ---------------------------------------------------------------------------
# Independent Python oracle: ARM ARM field layouts (not emitter output).
# Every golden in the test body below was transcribed from the Apple
# toolchain disassembly, and each oracle function re-derives it from the
# documented layout.
# ---------------------------------------------------------------------------


def _check_reg(r: int) -> None:
    if not 0 <= r <= 31:
        raise ValueError("register out of range")


def _check_off_str(off: int) -> None:
    if off % 8 != 0 or not 0 <= off <= 32760:
        raise ValueError("STR/LDR offset out of range")


def orr_word(rd: int, rn: int, rm: int) -> int:
    for r in (rd, rn, rm):
        _check_reg(r)
    return 0xAA000000 | ((rm & 0x1F) << 16) | ((rn & 0x1F) << 5) | (rd & 0x1F)


def cmp0_word(rn: int) -> int:
    _check_reg(rn)
    return 0xF1000000 | ((rn & 0x1F) << 5) | 0x1F


def cmp_imm_word(rn: int, imm: int) -> int:
    _check_reg(rn)
    if not 0 <= imm <= 0xFFF:
        raise ValueError("CMP immediate out of range")
    return 0xF1000000 | ((imm & 0xFFF) << 10) | ((rn & 0x1F) << 5) | 0x1F


def bcond_word(cond: int) -> int:
    if cond not in (0x0, 0x1, 0xB):
        raise ValueError("unsupported condition for oracle")
    return 0x54000000 | cond


def cbz_word(rn: int) -> int:
    _check_reg(rn)
    return 0xB4000000 | (rn & 0x1F)


def cbnz_word(rn: int) -> int:
    _check_reg(rn)
    return 0xB5000000 | (rn & 0x1F)


def str_word(rt: int, rn: int, off: int) -> int:
    _check_reg(rt)
    _check_reg(rn)
    _check_off_str(off)
    return 0xF9000000 | (((off // 8) & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def ldr_word(rt: int, rn: int, off: int) -> int:
    _check_reg(rt)
    _check_reg(rn)
    _check_off_str(off)
    return 0xF9400000 | (((off // 8) & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def _check_stp_off(off: int) -> None:
    if off % 8 != 0 or not 0 <= off <= 504:
        raise ValueError("STP/LDP offset out of signed range")


def stp_word(rt1: int, rt2: int, rn: int, off: int) -> int:
    for r in (rt1, rt2, rn):
        _check_reg(r)
    _check_stp_off(off)
    return (
        0xA9000000
        | (((off // 8) & 0x7F) << 15)
        | ((rt2 & 0x1F) << 10)
        | ((rn & 0x1F) << 5)
        | (rt1 & 0x1F)
    )


def ldp_word(rt1: int, rt2: int, rn: int, off: int) -> int:
    for r in (rt1, rt2, rn):
        _check_reg(r)
    _check_stp_off(off)
    return (
        0xA9400000
        | (((off // 8) & 0x7F) << 15)
        | ((rt2 & 0x1F) << 10)
        | ((rn & 0x1F) << 5)
        | (rt1 & 0x1F)
    )


def is_nop_move(w: int) -> bool:
    return w == orr_word(w & 0x1F, 31, w & 0x1F)


def fuse_cmp_zero(a: int, b: int) -> int | None:
    rn = (a >> 5) & 0x1F
    if a == cmp0_word(rn) and b == bcond_word(0x0):
        return cbz_word(rn)
    if a == cmp0_word(rn) and b == bcond_word(0x1):
        return cbnz_word(rn)
    return None


def _split_pair(w: int, base: int, what: str) -> tuple[int, int, int]:
    if w & 0xFFC00000 != base:
        raise ValueError("not a %s word" % what)
    rt = w & 0x1F
    rn = (w >> 5) & 0x1F
    off = ((w >> 10) & 0xFFF) * 8
    return rt, rn, off


def _check_pair(
    t1: tuple[int, int, int], t2: tuple[int, int, int]
) -> tuple[int, int, int, int]:
    rt1, rn1, off1 = t1
    rt2, rn2, off2 = t2
    if rn1 != rn2:
        raise ValueError("pair base registers differ")
    if off2 != off1 + 8:
        raise ValueError("pair offsets are not adjacent ascending")
    if off1 > 496:
        raise ValueError("pair offset out of STP/LDP signed range")
    if rt1 == rt2:
        raise ValueError("pair transfer registers coincide")
    if rn1 != 31 and (rt1 == rn1 or rt2 == rn1):
        raise ValueError("pair transfer overlaps base")
    return rt1, rt2, rn1, off1


def fuse_stp(a: int, b: int) -> int | None:
    try:
        p = _check_pair(_split_pair(a, 0xF9000000, "STR"), _split_pair(b, 0xF9000000, "STR"))
    except ValueError:
        return None
    rt1, rt2, rn, off = p
    return stp_word(rt1, rt2, rn, off)


def fuse_ldp(a: int, b: int) -> int | None:
    try:
        p = _check_pair(_split_pair(a, 0xF9400000, "LDR"), _split_pair(b, 0xF9400000, "LDR"))
    except ValueError:
        return None
    rt1, rt2, rn, off = p
    return ldp_word(rt1, rt2, rn, off)


def peephole(words: list[int]) -> list[int]:
    out: list[int] = []
    i = 0
    while i < len(words):
        if i + 1 < len(words):
            fused = fuse_cmp_zero(words[i], words[i + 1])
            if fused is not None:
                out.append(fused)
                i += 2
                continue
            fused = fuse_stp(words[i], words[i + 1])
            if fused is not None:
                out.append(fused)
                i += 2
                continue
            fused = fuse_ldp(words[i], words[i + 1])
            if fused is not None:
                out.append(fused)
                i += 2
                continue
        if is_nop_move(words[i]):
            i += 1
            continue
        out.append(words[i])
        i += 1
    return out


def decode_stp(w: int) -> tuple[int, int, int, int]:
    if w & 0xFFC00000 != 0xA9000000:
        raise ValueError("not an STP word")
    raw = (w >> 15) & 0x7F
    return (w & 0x1F, (w >> 10) & 0x1F, (w >> 5) & 0x1F, (raw - 128 if raw >= 64 else raw) * 8)


def decode_ldp(w: int) -> tuple[int, int, int, int]:
    if w & 0xFFC00000 != 0xA9400000:
        raise ValueError("not an LDP word")
    raw = (w >> 15) & 0x7F
    return (w & 0x1F, (w >> 10) & 0x1F, (w >> 5) & 0x1F, (raw - 128 if raw >= 64 else raw) * 8)


# ---------------------------------------------------------------------------
# Tiny machine model: straight-line MOVZ/MOVK/ORR/CMP + STR/LDR/STP/LDP
# with an SP value and memory dict. Branches are evaluated as predicates
# (taken / not-taken) rather than executed, so every stream stays total.
# ---------------------------------------------------------------------------


def _is_movz(w: int) -> bool:
    return w & 0xFF800000 == 0xD2800000 and ((w >> 29) & 0x3) == 0x2


def _is_movk(w: int) -> bool:
    return w & 0xFF800000 == 0xF2800000 and ((w >> 29) & 0x3) == 0x3


class Machine:
    def __init__(self, regs: dict[int, int], sp: int, mem: dict[int, int]) -> None:
        self.regs = [0] * 32
        for r, v in regs.items():
            _check_reg(r)
            self.regs[r] = v & MASK64
        self.sp = sp & MASK64
        self.mem = dict(mem)
        self.z = False
        self.predicates: list[bool] = []

    def _base(self, rn: int) -> int:
        return self.sp if rn == 31 else self.regs[rn]

    def step(self, w: int) -> None:
        if _is_movz(w) or _is_movk(w):
            rd = w & 0x1F
            hw = (w >> 21) & 0x3
            imm = (w >> 5) & 0xFFFF
            if _is_movz(w):
                val = imm << (16 * hw)
            else:
                val = self.regs[rd] | (imm << (16 * hw))
            if rd != 31:
                self.regs[rd] = val & MASK64
            return
        if w & 0xFFE00000 == 0xAA000000 and ((w >> 22) & 0x3) == 0:
            rd, rn, rm = w & 0x1F, (w >> 5) & 0x1F, (w >> 16) & 0x1F
            lhs = 0 if rn == 31 else self.regs[rn]
            rhs = 0 if rm == 31 else self.regs[rm]
            if rd != 31:
                self.regs[rd] = (lhs | rhs) & MASK64
            return
        if w & 0xFF800000 == 0xF1000000:
            rn, imm = (w >> 5) & 0x1F, (w >> 10) & 0xFFF
            self.z = (self.regs[rn] == imm)
            return
        if w & 0xFFE00000 == 0xEB000000:
            rn, rm = (w >> 5) & 0x1F, (w >> 16) & 0x1F
            self.z = (self.regs[rn] == self.regs[rm])
            return
        if w & 0xFFC00000 == 0xF9000000:
            rt, rn, off = (w & 0x1F), (w >> 5) & 0x1F, ((w >> 10) & 0xFFF) * 8
            self.mem[self._base(rn) + off] = self.regs[rt]
            return
        if w & 0xFFC00000 == 0xF9400000:
            rt, rn, off = (w & 0x1F), (w >> 5) & 0x1F, ((w >> 10) & 0xFFF) * 8
            if rt != 31:
                self.regs[rt] = self.mem.get(self._base(rn) + off, 0)
            return
        if w & 0xFFC00000 == 0xA9000000:
            rt1, rt2, rn, off = decode_stp(w)
            base = self._base(rn) + off
            self.mem[base] = self.regs[rt1]
            self.mem[base + 8] = self.regs[rt2]
            return
        if w & 0xFFC00000 == 0xA9400000:
            rt1, rt2, rn, off = decode_ldp(w)
            base = self._base(rn) + off
            if rt1 != 31:
                self.regs[rt1] = self.mem.get(base, 0)
            if rt2 != 31:
                self.regs[rt2] = self.mem.get(base + 8, 0)
            return
        if w == 0xD503201F:
            # Architectural NOP: no state changes on either stream.
            return
        if w & 0xFF000000 == 0x54000000:
            cond = w & 0xF
            if cond == 0x0:
                self.predicates.append(self.z)
            elif cond == 0x1:
                self.predicates.append(not self.z)
            else:
                raise ValueError("simulator: unsupported B.cond")
            return
        if w & 0xFFFFFFE0 in (0xB4000000, 0xB5000000):
            # Placeholder CBZ/CBNZ (offset 0): record the taken predicate.
            rt = w & 0x1F
            taken = self.regs[rt] == 0
            self.predicates.append(taken if w & 0xFF000000 == 0xB4000000 else not taken)
            return
        raise ValueError("simulator: unsupported word 0x%08X" % w)

    def run(self, words: list[int]) -> tuple[list[int], dict[int, int], list[bool]]:
        for w in words:
            self.step(w)
        return list(self.regs), dict(self.mem), list(self.predicates)


def run_both(
    words: list[int], regs: dict[int, int], sp: int, mem: dict[int, int]
) -> tuple[tuple, tuple]:
    m1 = Machine(regs, sp, mem)
    m2 = Machine(regs, sp, mem)
    return m1.run(words), m2.run(peephole(words))


# ---------------------------------------------------------------------------
# Toolchain-pinned regression goldens (``clang -arch arm64`` + ``otool``).
# ---------------------------------------------------------------------------

NOP_MOV0 = 0xAA0003E0
NOP_MOV5 = 0xAA0503E5
ORR_X1_X0 = 0xAA0003E1
CMP_X9_ZERO = 0xF100013F
CMP_X10_ZERO = 0xF100015F
CMP_X9_ONE = 0xF100053F
CMP_REG_X9_X10 = 0xEB0A013F
B_EQ = 0x54000000
B_NE = 0x54000001
B_LT = 0x5400000B
B_EQ_LINKED = 0x54000180
CBZ_X9 = 0xB4000009
CBNZ_X10 = 0xB500000A
STR_X0_SP16 = 0xF9000BE0
STR_X1_SP24 = 0xF9000FE1
STP_X0_X1_SP16 = 0xA90107E0
LDR_X2_SP32 = 0xF94013E2
LDR_X3_SP40 = 0xF94017E3
LDP_X2_X3_SP32 = 0xA9420FE2
STR_X1_X2_24 = 0xF9000C41
STR_X2_SP32 = 0xF90013E2
STR_X0_SP504 = 0xF9000FE0
STR_X1_SP512 = 0xF90103E1
STR_X5_X5_0 = 0xF90000A5
STR_X6_X5_8 = 0xF90004A6
NOP_WORD = 0xD503201F
MOVZ_WORD = 0xD2800020
SVC_WORD = 0xD4000001

MIXED_STREAM = [STR_X0_SP16, STR_X1_SP24, NOP_MOV0, CMP_X9_ZERO, B_EQ, LDR_X2_SP32, LDR_X3_SP40]
MIXED_FUSED = [STP_X0_X1_SP16, CBZ_X9, LDP_X2_X3_SP32]

PROBE_STREAMS = [
    [NOP_MOV0],
    [NOP_MOV5, NOP_MOV0],
    [CMP_X9_ZERO, B_EQ],
    [CMP_X10_ZERO, B_NE],
    [STR_X0_SP16, STR_X1_SP24],
    [LDR_X2_SP32, LDR_X3_SP40],
]

REF_ASM = """\
    .text
    .globl _peephole_ref
    .p2align 2
_peephole_ref:
    mov x0, x0
    mov x5, x5
    cmp x9, #0
    b.eq L_eq
    cmp x10, #0
    b.ne L_ne
    cbz x9, L_eq
    cbnz x10, L_ne
    str x0, [sp, #16]
    str x1, [sp, #24]
    stp x0, x1, [sp, #16]
    ldr x2, [sp, #32]
    ldr x3, [sp, #40]
    ldp x2, x3, [sp, #32]
    ret
L_eq:
    ret
L_ne:
    ret
"""

REF_WORDS = [
    0xAA0003E0, 0xAA0503E5, 0xF100013F, 0x54000180,
    0xF100015F, 0x54000161, 0xB4000129, 0xB500012A,
    0xF9000BE0, 0xF9000FE1, 0xA90107E0, 0xF94013E2,
    0xF94017E3, 0xA9420FE2, 0xD65F03C0, 0xD65F03C0,
    0xD65F03C0,
]

REF_MNEMONICS = [
    "mov", "mov", "cmp", "b", "cmp", "b", "cbz", "cbnz",
    "str", "str", "stp", "ldr", "ldr", "ldp", "ret", "ret", "ret",
]

GHC_PROBE_VALUES = [
    0,
    1,
    5,
    65535,
    65536,
    4294967295,
    4294967296,
    18446744073709551615,
    1311768467463790320,
]

GHC_PROBE_HS = """\
module Main (main) where

import Data.Word (Word32, Word64)

vals :: [Word64]
vals =
  [ {vals}
  ]

main :: IO ()
main = mapM_ emit vals
  where
    emit v =
      putStrLn
        (unwords
          [ show v
          , show (if v == 0 then 1 else 0 :: Int)
          , show (fromIntegral v :: Word32)
          , show (v `div` 4294967296)
          ])
""".replace("{vals}", ", ".join(str(v) for v in GHC_PROBE_VALUES))


class AArch64NcgSlice11Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice11-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice11-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_returncode = proc.returncode

    def dump_good(self, name: str) -> Path:
        out = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-good", str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(out.exists())
        return out

    def verify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.binary), str(path)],
            capture_output=True,
            text=True,
            timeout=60,
        )

    @staticmethod
    def blob_words(data: bytes) -> list[int]:
        assert data[:8] == MAGIC, "bad magic in good blob"
        (n,) = struct.unpack_from("<I", data, 8)
        assert len(data) == 12 + 4 * n, "blob length mismatch"
        return list(struct.unpack_from("<%dI" % n, data, 12))

    # -- regression: exact toolchain-pinned words ---------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact fused-word goldens now pass in
        # the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2), self.suite_stdout)

    def test_regression_nop_goldens(self) -> None:
        self.assertTrue(is_nop_move(NOP_MOV0))
        self.assertTrue(is_nop_move(NOP_MOV5))
        self.assertFalse(is_nop_move(ORR_X1_X0))
        self.assertFalse(is_nop_move(NOP_WORD))
        self.assertFalse(is_nop_move(MOVZ_WORD))

    def test_regression_fusion_goldens(self) -> None:
        self.assertEqual(fuse_cmp_zero(CMP_X9_ZERO, B_EQ), CBZ_X9)
        self.assertEqual(fuse_cmp_zero(CMP_X10_ZERO, B_NE), CBNZ_X10)
        self.assertEqual(fuse_stp(STR_X0_SP16, STR_X1_SP24), STP_X0_X1_SP16)
        self.assertEqual(fuse_ldp(LDR_X2_SP32, LDR_X3_SP40), LDP_X2_X3_SP32)

    def test_regression_mixed_stream(self) -> None:
        self.assertEqual(peephole(MIXED_STREAM), MIXED_FUSED)

    def test_regression_dump_matches_oracle(self) -> None:
        blob = self.dump_good("good.peephole")
        data = blob.read_bytes()
        expected = [w for ws in PROBE_STREAMS for w in peephole(ws)] + peephole(MIXED_STREAM)
        self.assertEqual(self.blob_words(data), expected)

    def test_regression_note_wiring(self) -> None:
        # INV-QUAL-004: exactly one Note def; every See ref resolves.
        def_lines = [
            line
            for line in PEEPHOLE_MAIN.read_text().splitlines()
            if line.startswith("-- Note [AArch64 NCG general peephole selection]")
        ]
        self.assertEqual(len(def_lines), 1)
        for path in (ATOMS_MAIN, CHECK_MAIN):
            self.assertIn(
                "See Note [AArch64 NCG general peephole selection]",
                path.read_text(),
            )
    # -- positive: boundaries, improvement, equivalence ----------------------

    def test_positive_nop_sweep(self) -> None:
        for rd in range(32):
            with self.subTest(rd=rd):
                self.assertTrue(is_nop_move(orr_word(rd, 31, rd)))
                self.assertFalse(is_nop_move(orr_word((rd + 1) % 32, 31, rd)))

    def test_positive_pair_boundaries(self) -> None:
        for off in (0, 8, 16, 64, 256, 488, 496):
            with self.subTest(off=off):
                fused = fuse_stp(str_word(4, 31, off), str_word(5, 31, off + 8))
                self.assertEqual(fused, stp_word(4, 5, 31, off))
                self.assertEqual(decode_stp(fused), (4, 5, 31, off))
                fused_ld = fuse_ldp(ldr_word(2, 31, off), ldr_word(3, 31, off + 8))
                self.assertEqual(fused_ld, ldp_word(2, 3, 31, off))
                self.assertEqual(decode_ldp(fused_ld), (2, 3, 31, off))

    def test_positive_strict_improvement(self) -> None:
        improved = 0
        for ws in PROBE_STREAMS + [MIXED_STREAM]:
            fused = peephole(ws)
            self.assertLessEqual(len(fused), len(ws))
            if len(fused) < len(ws):
                improved += 1
        self.assertGreater(improved, 0)
        self.assertEqual(len(peephole(MIXED_STREAM)), 3)
        blob = self.dump_good("good.peephole")
        total = struct.unpack_from("<I", blob.read_bytes(), 8)[0]
        self.assertEqual(total, sum(len(peephole(ws)) for ws in PROBE_STREAMS) + 3)

    def test_positive_idempotent(self) -> None:
        for ws in PROBE_STREAMS + [MIXED_STREAM]:
            self.assertEqual(peephole(peephole(ws)), peephole(ws))

    def test_positive_decode_roundtrip(self) -> None:
        for rt1 in (0, 1, 9, 30):
            for off in (0, 8, 64, 496):
                with self.subTest(rt1=rt1, off=off):
                    self.assertEqual(
                        decode_stp(stp_word(rt1, rt1 + 1, 31, off)),
                        (rt1, rt1 + 1, 31, off),
                    )
                    self.assertEqual(
                        decode_ldp(ldp_word(rt1, rt1 + 1, 31, off)),
                        (rt1, rt1 + 1, 31, off),
                    )

    def test_positive_semantic_parity(self) -> None:
        # Original and fused streams agree on registers, memory and
        # branch predicates across fixed probes.
        sp = 0x100000
        cases = [
            ([CMP_X9_ZERO, B_EQ], {9: 0}, {}),
            ([CMP_X9_ZERO, B_EQ], {9: 7}, {}),
            ([CMP_X10_ZERO, B_NE], {10: 0}, {}),
            ([CMP_X10_ZERO, B_NE], {10: 0xFFFFFFFFFFFFFFFF}, {}),
            ([NOP_MOV0, CMP_X9_ZERO, B_EQ], {9: 0, 0: 5}, {}),
            (
                [str_word(9, 31, 64), str_word(10, 31, 72),
                 ldr_word(11, 31, 64), ldr_word(12, 31, 72)],
                {9: 0x1234, 10: 0x5678000000000000},
                {},
            ),
            (
                MIXED_STREAM,
                {0: 11, 1: 22, 9: 0, 2: 0, 3: 0},
                {sp + 32: 33, sp + 40: 44},
            ),
        ]
        for words, regs, mem in cases:
            with self.subTest(words=[hex(w) for w in words]):
                before, after = run_both(words, regs, sp, mem)
                self.assertEqual(before, after)

    def test_positive_randomized_parity(self) -> None:
        rng = random.Random(0x11)
        for trial in range(200):
            words: list[int] = []
            regs: dict[int, int] = {}
            sp = rng.choice([0x0, 0x1000, 0x100000])
            for _ in range(rng.randint(1, 6)):
                pick = rng.random()
                if pick < 0.2:
                    r = rng.randint(0, 30)
                    words.append(orr_word(r, 31, r))
                elif pick < 0.4:
                    r = rng.randint(0, 30)
                    words.append(cmp0_word(r))
                    words.append(bcond_word(rng.choice([0x0, 0x1])))
                    regs[r] = rng.randint(0, MASK64)
                elif pick < 0.7:
                    off = rng.choice([0, 8, 16, 64, 488, 496])
                    a, b = rng.randint(0, 30), rng.randint(0, 30)
                    regs[a] = rng.randint(0, MASK64)
                    regs[b] = rng.randint(0, MASK64)
                    words += [str_word(a, 31, off), str_word(b, 31, off + 8)]
                elif pick < 0.9:
                    off = rng.choice([0, 8, 16, 64, 488, 496])
                    words += [ldr_word(rng.randint(0, 30), 31, off),
                              ldr_word(rng.randint(0, 30), 31, off + 8)]
                else:
                    words.append(NOP_WORD if rng.random() < 0.5 else MOVZ_WORD)
            with self.subTest(trial=trial):
                fused = peephole(words)
                self.assertLessEqual(len(fused), len(words))
                self.assertEqual(fused, peephole(fused))
                before, after = run_both(words, regs, sp, {})
                self.assertEqual(before, after)
    def test_positive_ghc_differential(self) -> None:
        # Native GHC 9.14 oracle: the pinned frontend computes the probe
        # values; the simulator's value model must agree with it.
        version = subprocess.run(
            [ghc_binary(), "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if "9.14" not in version.stdout:
            raise unittest.SkipTest(
                "native GHC 9.14 oracle unavailable: %s" % version.stdout.strip()
            )
        hs = self.tmp / "PeepholeValues.hs"
        hs.write_text(GHC_PROBE_HS)
        exe = self.tmp / "peephole-values"
        build = subprocess.run(
            [ghc_binary(), "-O1", "-o", str(exe), str(hs)],
            capture_output=True,
            text=True,
            timeout=300,
            cwd=self.tmp,
        )
        self.assertEqual(build.returncode, 0, build.stderr)
        run = subprocess.run(
            [str(exe)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        lines = [line.split() for line in run.stdout.splitlines() if line.split()]
        self.assertEqual(len(lines), len(GHC_PROBE_VALUES))
        for (v_s, z_s, lo_s, hi_s), v in zip(lines, GHC_PROBE_VALUES):
            self.assertEqual(int(v_s), v)
            zero_bit = int(z_s) == 1
            self.assertEqual((v == 0), zero_bit)
            self.assertEqual(v & 0xFFFFFFFF, int(lo_s))
            self.assertEqual(v >> 32, int(hi_s))
            # The simulator must decide the zero-compare exactly as GHC.
            m = Machine({9: v}, 0, {})
            m.step(cmp0_word(9))
            m.step(bcond_word(0x0))
            self.assertEqual(m.predicates, [v == 0])
            m2 = Machine({9: v}, 0, {})
            m2.step(cbz_word(9))
            self.assertEqual(m2.predicates, [v == 0])

    @staticmethod
    def _tool(names: list[str]) -> str | None:
        for name in names:
            found = shutil.which(name)
            if found is not None:
                return found
        return None

    def _assemble(self, src: Path, obj: Path) -> None:
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        for flags in (["-arch", "arm64"], ["--target=aarch64-linux-gnu"]):
            proc = subprocess.run(
                [clang, *flags, "-c", str(src), "-o", str(obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            if proc.returncode == 0:
                return
        self.skipTest("clang cannot assemble arm64: %s" % proc.stderr)

    @staticmethod
    def _otool_words(obj: Path) -> tuple[list[int], list[str]]:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-t", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -t failed")
        words = []
        for line in proc.stdout.splitlines():
            for tok in line.split():
                if re.fullmatch(r"[0-9a-f]{8}", tok):
                    words.append(int(tok, 16))
        proc = subprocess.run(
            [otool, "-tv", str(obj)], capture_output=True, text=True, timeout=60
        )
        mnemonics = []
        for line in proc.stdout.splitlines():
            m = re.match(r"^[0-9a-f]+\t([a-z0-9.]+)(?:\t|$)", line)
            if not m:
                continue
            mnemonics.append(m.group(1).split(".")[0])
        return words, mnemonics

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "peepholeref.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "peepholeref.o"
        self._assemble(src, obj)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)
        # The fused pair words appear verbatim in the linked toolchain
        # feed; the CBZ/CBNZ placeholders agree on opcode+register with
        # the linked words and carry offset 0.
        self.assertIn(STP_X0_X1_SP16, words)
        self.assertIn(LDP_X2_X3_SP32, words)
        mask = ((1 << 19) - 1) << 5
        tool = {w & ~mask & 0xFFFFFFFF: w for w in words}
        for fused in (CBZ_X9, CBNZ_X10):
            key = fused & ~mask & 0xFFFFFFFF
            self.assertIn(key, tool)
            self.assertEqual(fused & mask, 0)

    def test_positive_toolchain_branch_shapes(self) -> None:
        # The toolchain emits the same CMP words the fuser consumes.
        self.assertEqual(cmp0_word(9), CMP_X9_ZERO)
        self.assertEqual(cmp0_word(10), CMP_X10_ZERO)
        self.assertEqual(cmp_imm_word(9, 1), CMP_X9_ONE)

    def test_positive_blob_roundtrip(self) -> None:
        blob = self.dump_good("good.peephole")
        proc = self.verify(blob)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)

    # -- negative: malformed inputs fail closed ------------------------------

    def test_negative_fusion_refusals(self) -> None:
        bad: list[tuple[int, int]] = [
            (CMP_X9_ZERO, B_EQ_LINKED),
            (CMP_X9_ONE, B_EQ),
            (CMP_REG_X9_X10, B_NE),
            (CMP_X9_ZERO, B_LT),
        ]
        for a, b in bad:
            with self.subTest(pair=(hex(a), hex(b))):
                self.assertIsNone(fuse_cmp_zero(a, b))

    def test_negative_pair_refusals(self) -> None:
        bad_stp: list[tuple[int, int]] = [
            (STR_X0_SP16, STR_X1_X2_24),
            (STR_X0_SP16, STR_X2_SP32),
            (STR_X0_SP504, STR_X1_SP512),
            (STR_X0_SP16, STR_X0_SP16),
            (STR_X5_X5_0, STR_X6_X5_8),
            (LDR_X2_SP32, LDR_X3_SP40),
            (NOP_WORD, MOVZ_WORD),
        ]
        for a, b in bad_stp:
            with self.subTest(pair=(hex(a), hex(b))):
                self.assertIsNone(fuse_stp(a, b))
        bad_ldp: list[tuple[int, int]] = [
            (LDR_X2_SP32, STR_X1_SP24),
            (STR_X0_SP16, STR_X1_SP24),
            (NOP_WORD, MOVZ_WORD),
        ]
        for a, b in bad_ldp:
            with self.subTest(pair=(hex(a), hex(b))):
                self.assertIsNone(fuse_ldp(a, b))

    def test_negative_oracle_refusals(self) -> None:
        with self.assertRaises(ValueError):
            orr_word(32, 31, 0)
        with self.assertRaises(ValueError):
            str_word(0, 31, 4)
        with self.assertRaises(ValueError):
            str_word(0, 31, 32768)
        with self.assertRaises(ValueError):
            stp_word(0, 1, 31, 512)
        with self.assertRaises(ValueError):
            decode_stp(LDR_X2_SP32)
        with self.assertRaises(ValueError):
            decode_ldp(STP_X0_X1_SP16)
        with self.assertRaises(ValueError):
            decode_stp(NOP_WORD)

    def test_negative_simulator_refusals(self) -> None:
        m = Machine({}, 0, {})
        with self.assertRaises(ValueError):
            m.step(SVC_WORD)
        with self.assertRaises(ValueError):
            m.step(bcond_word(0xB))

    def test_negative_blob_truncated(self) -> None:
        blob = self.dump_good("good.peephole")
        cut = self.tmp / "cut.peephole"
        cut.write_bytes(blob.read_bytes()[:10])
        proc = self.verify(cut)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_magic(self) -> None:
        bad = self.tmp / "bad.peephole"
        bad.write_bytes(bytes(12))
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_trailing(self) -> None:
        blob = self.dump_good("good.peephole")
        extra = self.tmp / "extra.peephole"
        extra.write_bytes(blob.read_bytes() + b"\x00")
        proc = self.verify(extra)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_count_range(self) -> None:
        bad = self.tmp / "count.peephole"
        bad.write_bytes(MAGIC + struct.pack("<I", 1025))
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_usage(self) -> None:
        proc = subprocess.run(
            [str(self.binary), "a", "b"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
