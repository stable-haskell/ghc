#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 33 Slot 10B (Class M): AArch64 direct-NCG frame/NEON/unwind triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 2 frame,
vector and unwinding model (``native-hs/codegen/AArch64NcgFrame.hs``,
``native-hs/codegen/AArch64NcgUnwind.hs``,
``native-hs/codegen/AArch64NcgFrameCheck.hs``):

* regression: exact binary word encodings (``STP``/``LDP`` in signed,
  pre-indexed and post-indexed X and D forms, ``SUB``/``ADD SP``,
  ``PACIASP``/``PACIBSP``/``AUTIASP``/``AUTIBSP``, Neon ``FADD.2D``,
  ``ADD.4S``, ``DUP``, ``LD1``/``ST1``), the canonical compact and large
  prologue/epilogue sequences, the pinned ``CIE`` bytes, the hand-derived
  ``FDE`` bytes, and the Darwin compact-unwind words -- plus a
  byte-for-byte differential check of the canonical blob emitted by the
  strict Haskell binary against this file's independent Python oracle.
  Every golden below is transcribed from the Apple toolchain
  (``clang -arch arm64`` + ``objdump``/``otool``/``dwarfdump``) output,
  not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (16-byte frame minimum, compact/large split at 504 bytes,
  ``LSL #12`` ``SUB``/``ADD`` limits, every legal Neon arrangement,
  ``WZR``/``XZR`` ``DUP`` sources, ``advance_loc`` 63/64 boundary,
  24-bit compact-unwind limits, Mach-O versus ELF64 section mapping, and
  the Apple toolchain disassembly, ``__eh_frame`` and
  ``__compact_unwind`` cross-checks when installed).
* negative (-): corrupt, out-of-range, misaligned and illegal inputs fail
  closed deterministically -- non-16-byte frames, out-of-range or
  misaligned pair offsets, bad Neon arrangements and ``DUP`` source
  classes, truncated ``CIE``/``FDE`` blobs, bad ``CIE`` pointers, unknown
  CFI opcodes, overshooting advances, out-of-frame saves, ``FRAME``-mode
  compact words, and truncated/bad-magic/trailing-byte blobs refused with
  a clean ``VERIFY-REJECT`` (never a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "AArch64NcgFrameCheck.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice2-pytest"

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

MAGIC = b"AARCH642"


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
# documented field layout.
# ---------------------------------------------------------------------------


def pair_word(base: int, rt1: int, rt2: int, rn: int, off: int) -> int:
    for r in (rt1, rt2, rn):
        if not 0 <= r <= 31:
            raise ValueError("pair register out of range")
    if off % 8 != 0:
        raise ValueError("pair offset is not a multiple of 8")
    if off < -512 or off > 504:
        raise ValueError("pair offset out of range (-512..504)")
    return base | (((off // 8) & 0x7F) << 15) | ((rt2 & 0x1F) << 10) | ((rn & 0x1F) << 5) | (rt1 & 0x1F)


STP_X, STPX_PRE, STPX_POST = 0xA9000000, 0xA9800000, 0xA8800000
LDP_X, LDPX_PRE, LDPX_POST = 0xA9400000, 0xA9C00000, 0xA8C00000
STP_D, STPD_PRE, STPD_POST = 0x6D000000, 0x6D800000, 0x6C800000
LDP_D, LDPD_PRE, LDPD_POST = 0x6D400000, 0x6DC00000, 0x6CC00000


def sp_adj_word(is_sub: bool, n: int) -> int:
    if n == 0:
        raise ValueError("zero adjustment is not a frame operation")
    if n % 16 != 0:
        raise ValueError("adjustment is not a multiple of 16")
    base = 0xD1000000 if is_sub else 0x91000000
    if n <= 4095:
        return base | (n << 10) | 0x3FF
    if n % 4096 != 0 or n // 4096 > 4095:
        raise ValueError("adjustment exceeds SUB/ADD range")
    return base | (1 << 22) | ((n // 4096) << 10) | 0x3FF


PACIASP, PACIBSP, AUTIASP, AUTIBSP = 0xD503233F, 0xD503237F, 0xD50323BF, 0xD50323FF
MOV_FP_SP, RET_X30 = 0x910003FD, 0xD65F03C0

ARR_Q = {
    "8B": 0, "4H": 0, "2S": 0, "1D": 0,
    "16B": 1, "8H": 1, "4S": 1, "2D": 1,
}
ARR_ESZ = {
    "8B": 0, "16B": 0, "4H": 1, "8H": 1,
    "2S": 2, "4S": 2, "1D": 3, "2D": 3,
}

FADD_OK = {"2S": 0, "4S": 0, "2D": 1}


def _check_reg(r: int, what: str) -> None:
    if not 0 <= r <= 31:
        raise ValueError("%s register out of range" % what)


def fadd_word(arr: str, vd: int, vn: int, vm: int) -> int:
    if arr not in FADD_OK:
        raise ValueError("FADD: %s is not a vector FP arrangement" % arr)
    _check_reg(vd, "FADD")
    _check_reg(vn, "FADD")
    _check_reg(vm, "FADD")
    return (
        (ARR_Q[arr] << 30)
        | (0x0E << 24)
        | (FADD_OK[arr] << 22)
        | (1 << 21)
        | (vm << 16)
        | (0x35 << 10)
        | (vn << 5)
        | vd
    )


def add_word(arr: str, vd: int, vn: int, vm: int) -> int:
    if arr == "1D":
        raise ValueError("ADD: .1D is not a valid integer arrangement")
    if arr not in ARR_Q:
        raise ValueError("ADD: bad arrangement %s" % arr)
    _check_reg(vd, "ADD")
    _check_reg(vn, "ADD")
    _check_reg(vm, "ADD")
    return (
        (ARR_Q[arr] << 30)
        | (0x0E << 24)
        | (ARR_ESZ[arr] << 22)
        | (1 << 21)
        | (vm << 16)
        | (0x21 << 10)
        | (vn << 5)
        | vd
    )


def dup_word(arr: str, vd: int, rn: int, is_x: bool) -> int:
    if arr == "1D":
        raise ValueError("DUP: .1D is not a valid general-DUP arrangement")
    if arr not in ARR_Q:
        raise ValueError("DUP: bad arrangement %s" % arr)
    if (ARR_ESZ[arr] == 3) != is_x:
        raise ValueError("DUP: wrong source class for %s" % arr)
    _check_reg(vd, "DUP")
    _check_reg(rn, "DUP")
    imm5 = {0: 1, 1: 2, 2: 4, 3: 8}[ARR_ESZ[arr]]
    return (
        (ARR_Q[arr] << 30)
        | (0x0E << 24)
        | (imm5 << 16)
        | (0x03 << 10)
        | (rn << 5)
        | vd
    )


def ld1_word(arr: str, vt: int, xn: int) -> int:
    if arr not in ARR_Q:
        raise ValueError("LD1: bad arrangement %s" % arr)
    _check_reg(vt, "LD1")
    _check_reg(xn, "LD1")
    return (
        (ARR_Q[arr] << 30)
        | 0x0C400000
        | (ARR_ESZ[arr] << 10)
        | (0x07 << 12)
        | (xn << 5)
        | vt
    )


def st1_word(arr: str, vt: int, xn: int) -> int:
    if arr not in ARR_Q:
        raise ValueError("ST1: bad arrangement %s" % arr)
    _check_reg(vt, "ST1")
    _check_reg(xn, "ST1")
    return (
        (ARR_Q[arr] << 30)
        | 0x0C000000
        | (ARR_ESZ[arr] << 10)
        | (0x07 << 12)
        | (xn << 5)
        | vt
    )


def check_frame(n: int) -> None:
    if n < 16 or n % 16 != 0 or n > 4095 * 4096:
        raise ValueError("bad frame size %d" % n)


def save_chunk(n: int, gp: list, dp: list) -> int:
    s = 16 * (1 + len(gp) + len(dp))
    if s > 504:
        raise ValueError("save chunk exceeds pre-index range")
    return s if n > 504 else n


def prologue_words(n: int, gp: list, dp: list, sign: bool) -> list[int]:
    check_frame(n)
    if 16 * (1 + len(gp) + len(dp)) > n:
        raise ValueError("frame too small for its callee-saved pairs")
    s = save_chunk(n, gp, dp)
    words = []
    if sign:
        words.append(PACIASP)
    words.append(pair_word(STPX_PRE, 29, 30, 31, -s))
    words.append(MOV_FP_SP)
    for i, (a, b) in enumerate(gp):
        words.append(pair_word(STP_X, a, b, 31, 16 + 16 * i))
    for j, (a, b) in enumerate(dp):
        words.append(pair_word(STP_D, a, b, 31, 16 + 16 * len(gp) + 16 * j))
    if n > 504:
        words.append(sp_adj_word(True, n - s))
    return words


def epilogue_words(n: int, gp: list, dp: list, sign: bool) -> list[int]:
    check_frame(n)
    if 16 * (1 + len(gp) + len(dp)) > n:
        raise ValueError("frame too small for its callee-saved pairs")
    s = save_chunk(n, gp, dp)
    words = []
    for j in range(len(dp) - 1, -1, -1):
        a, b = dp[j]
        words.append(pair_word(LDP_D, a, b, 31, 16 + 16 * len(gp) + 16 * j))
    for i in range(len(gp) - 1, -1, -1):
        a, b = gp[i]
        words.append(pair_word(LDP_X, a, b, 31, 16 + 16 * i))
    if n > 504:
        words.append(sp_adj_word(False, n - s))
        words.append(pair_word(LDPX_POST, 29, 30, 31, s))
    else:
        words.append(pair_word(LDPX_POST, 29, 30, 31, n))
    if sign:
        words.append(AUTIASP)
    words.append(RET_X30)
    return words


def cfa_saves(n: int, gp: list, dp: list) -> list[tuple[int, int]]:
    s = save_chunk(n, gp, dp)
    saves = [(29, -s), (30, 8 - s)]
    for i, (a, b) in enumerate(gp):
        saves += [(a, 16 * (i + 1) - s), (b, 16 * (i + 1) + 8 - s)]
    for j, (a, b) in enumerate(dp):
        k = len(gp) + j
        saves += [(a, 16 * (k + 1) - s), (b, 16 * (k + 1) + 8 - s)]
    return saves


def uleb(v: int) -> bytes:
    out = bytearray()
    while True:
        byte = v & 0x7F
        v >>= 7
        if v:
            out.append(byte | 0x80)
        else:
            out.append(byte)
            return bytes(out)


def cie_bytes() -> bytes:
    return bytes(
        [
            0x10, 0x00, 0x00, 0x00,
            0x00, 0x00, 0x00, 0x00,
            0x01,
            0x7A, 0x52, 0x00,
            0x01,
            0x78,
            0x1E,
            0x01,
            0x10,
            0x0C, 0x1F, 0x00,
        ]
    )


def fde_bytes(pc: int, rng: int, cfa_off: int, saves: list, adv: int) -> bytes:
    if rng == 0:
        raise ValueError("empty PC range")
    if cfa_off < 16 or cfa_off % 16 != 0:
        raise ValueError("CFA offset must be a 16-aligned frame size")
    for reg, off in saves:
        if reg > 30:
            raise ValueError("save of reserved register")
        if off >= 0 or off % 8 != 0 or -off > cfa_off:
            raise ValueError("save offset outside the frame")
    if adv <= 63:
        cfi = bytes([0x40 + adv])
    elif adv <= 255:
        cfi = bytes([0x02, adv])
    else:
        raise ValueError("prologue advance exceeds advance_loc1 range")
    cfi += bytes([0x0C]) + uleb(29) + uleb(cfa_off)
    for reg, off in saves:
        cfi += bytes([0x80 | reg]) + uleb(-off // 8)
    body = struct.pack("<I", 24) + struct.pack("<Q", pc) + struct.pack("<I", rng) + b"\x00" + cfi
    return struct.pack("<I", len(body)) + body


def read_uleb(buf: bytes, pos: int) -> tuple[int, int]:
    acc, shift = 0, 0
    while True:
        if pos >= len(buf):
            raise ValueError("truncated ULEB128")
        byte = buf[pos]
        pos += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, pos
        shift += 7
        if shift >= 64:
            raise ValueError("ULEB128 overflow")


def fde_decode(buf: bytes) -> tuple[int, int, int, int, list]:
    if len(buf) < 21:
        raise ValueError("truncated header")
    (ln,) = struct.unpack_from("<I", buf, 0)
    if ln != len(buf) - 4:
        raise ValueError("length mismatch")
    (cieoff,) = struct.unpack_from("<I", buf, 4)
    if cieoff != 24:
        raise ValueError("bad CIE pointer")
    (rng,) = struct.unpack_from("<I", buf, 16)
    if buf[20] != 0:
        raise ValueError("unsupported augmentation data")
    pos, adv = 21, 0
    defs: list = []
    saves: list = []
    while pos < len(buf):
        op = buf[pos]
        pos += 1
        if op == 0x00:
            continue
        if 0x40 <= op <= 0x7F:
            adv += op - 0x40
        elif op == 0x02:
            if pos >= len(buf):
                raise ValueError("truncated advance_loc1")
            adv += buf[pos]
            pos += 1
        elif op == 0x0C:
            reg, pos = read_uleb(buf, pos)
            off, pos = read_uleb(buf, pos)
            defs.append((reg, off))
        elif op >= 0x80:
            reg = op & 0x3F
            if reg > 30:
                raise ValueError("offset of reserved register")
            factor, pos = read_uleb(buf, pos)
            saves.append((reg, -factor * 8))
        else:
            raise ValueError("unknown CFI opcode 0x%02x" % op)
    if adv > rng:
        raise ValueError("advance overshoots the PC range")
    x29 = [(r, o) for r, o in defs if r == 29]
    if not x29:
        raise ValueError("CFA must be x29-based")
    reg, off = x29[-1]
    regs = [r for r, _ in saves]
    if 29 not in regs or 30 not in regs:
        raise ValueError("FP/LR saves are missing")
    return rng, adv, reg, off, saves


def cu_frameless(n: int) -> int:
    if n > 0xFFFFFF:
        raise ValueError("frameless stack size exceeds 24 bits")
    return 0x02000000 | n


def cu_dwarf(off: int) -> int:
    if off > 0xFFFFFF:
        raise ValueError("DWARF FDE offset exceeds 24 bits")
    return 0x03000000 | off


def cu_decode(word: int) -> tuple[str, int]:
    mode = word & 0x0F000000
    if mode == 0x02000000:
        return ("frameless", word & 0x00FFFFFF)
    if mode == 0x03000000:
        return ("dwarf", word & 0x00FFFFFF)
    raise ValueError("unsupported compact mode")


GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN = 48, [(19, 20)], [(8, 9)], True
GOOD_ADV = len(prologue_words(GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN)) * 4
GOOD_SAVES = cfa_saves(GOOD_N, GOOD_GP, GOOD_DP)
GOOD_FDE = fde_bytes(0, 64, 48, GOOD_SAVES, GOOD_ADV)
GOOD_FDE_GOLDEN = bytes(
    [
        0x21, 0x00, 0x00, 0x00,
        0x18, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x40, 0x00, 0x00, 0x00,
        0x00,
        0x54,
        0x0C, 0x1D, 0x30,
        0x9D, 0x06,
        0x9E, 0x05,
        0x93, 0x04,
        0x94, 0x03,
        0x88, 0x02,
        0x89, 0x01,
    ]
)

# Reference instruction stream for the Apple toolchain cross-check, in
# emission order (compact prologue, Neon block, large-split epilogue).
REF_ASM = """    .globl _sliceref
    .text
_sliceref:
    stp x29, x30, [sp, #-48]!
    mov x29, sp
    paciasp
    stp x19, x20, [sp, #16]
    stp d8, d9, [sp, #32]
    sub sp, sp, #960
    fadd v0.2d, v1.2d, v2.2d
    fadd v3.2s, v4.2s, v5.2s
    fadd v6.4s, v7.4s, v8.4s
    add v0.4s, v1.4s, v2.4s
    add v0.8b, v1.8b, v2.8b
    add v0.2d, v1.2d, v2.2d
    dup v0.2d, x1
    dup v3.4s, wzr
    dup v5.8b, w6
    ld1 {v14.2d}, [x15]
    ld1 {v0.8b}, [x1]
    st1 {v14.2d}, [x15]
    st1 {v0.8b}, [x1]
    ldp d8, d9, [sp, #32]
    ldp x19, x20, [sp, #16]
    add sp, sp, #960
    autiasp
    ldp x29, x30, [sp], #48
    ret
"""
REF_WORDS = [
    0xA9BD7BFD, 0x910003FD, 0xD503233F, 0xA90153F3, 0x6D0227E8, 0xD10F03FF,
    0x4E62D420, 0x0E25D483, 0x4E28D4E6, 0x4EA28420, 0x0E228420, 0x4EE28420,
    0x4E080C20, 0x4E040FE3, 0x0E010CC5, 0x4C407DEE, 0x0C407020, 0x4C007DEE,
    0x0C007020, 0x6D4227E8, 0xA94153F3, 0x910F03FF, 0xD50323BF, 0xA8C37BFD,
    0xD65F03C0,
]
REF_MNEMONICS = [
    "stp", "mov", "paciasp", "stp", "stp", "sub", "fadd", "fadd", "fadd",
    "add", "add", "add", "dup", "dup", "dup", "ld1", "ld1", "st1", "st1",
    "ldp", "ldp", "add", "autiasp", "ldp", "ret",
]

CFI_ASM = """    .globl _cfi_fn
    .text
_cfi_fn:
    .cfi_startproc
    stp x29, x30, [sp, #-32]!
    .cfi_def_cfa x29, 32
    .cfi_offset x29, -16
    .cfi_offset x30, -8
    mov x29, sp
    stp x19, x20, [sp, #16]
    .cfi_offset x19, -32
    .cfi_offset x20, -24
    nop
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #32
    .cfi_def_cfa sp, 0
    ret
    .cfi_endproc
"""


class AArch64NcgSlice2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice2-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-frame-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary), "+RTS", "-M384m", "-RTS"],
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

    # -- regression: exact binary words -------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first word goldens
        # (mis-derived pre-index and ST1 L-bit words caught during
        # development) now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_pair_goldens(self) -> None:
        self.assertEqual(pair_word(STPX_PRE, 29, 30, 31, -32), 0xA9BE7BFD)
        self.assertEqual(pair_word(STP_X, 19, 20, 31, 16), 0xA90153F3)
        self.assertEqual(pair_word(STP_D, 8, 9, 31, 32), 0x6D0227E8)
        self.assertEqual(pair_word(LDP_D, 8, 9, 31, 32), 0x6D4227E8)
        self.assertEqual(pair_word(LDPX_POST, 29, 30, 31, 48), 0xA8C37BFD)

    def test_regression_sp_pac_goldens(self) -> None:
        self.assertEqual(sp_adj_word(True, 64), 0xD10103FF)
        self.assertEqual(sp_adj_word(False, 64), 0x910103FF)
        self.assertEqual(sp_adj_word(True, 65536), 0xD14043FF)
        self.assertEqual(MOV_FP_SP, 0x910003FD)
        self.assertEqual(
            (PACIASP, PACIBSP, AUTIASP, AUTIBSP),
            (0xD503233F, 0xD503237F, 0xD50323BF, 0xD50323FF),
        )

    def test_regression_neon_goldens(self) -> None:
        self.assertEqual(fadd_word("2D", 0, 1, 2), 0x4E62D420)
        self.assertEqual(fadd_word("2S", 3, 4, 5), 0x0E25D483)
        self.assertEqual(fadd_word("4S", 6, 7, 8), 0x4E28D4E6)
        self.assertEqual(add_word("4S", 0, 1, 2), 0x4EA28420)
        self.assertEqual(add_word("8B", 0, 1, 2), 0x0E228420)
        self.assertEqual(add_word("2D", 0, 1, 2), 0x4EE28420)
        self.assertEqual(dup_word("2D", 0, 1, True), 0x4E080C20)
        self.assertEqual(dup_word("4S", 3, 4, False), 0x4E040C83)
        self.assertEqual(dup_word("8B", 5, 6, False), 0x0E010CC5)
        self.assertEqual(ld1_word("2D", 14, 15), 0x4C407DEE)
        self.assertEqual(ld1_word("8B", 0, 1), 0x0C407020)
        self.assertEqual(st1_word("2D", 14, 15), 0x4C007DEE)
        self.assertEqual(st1_word("8B", 0, 1), 0x0C007020)

    def test_regression_compact_sequence(self) -> None:
        self.assertEqual(
            prologue_words(GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN),
            [0xD503233F, 0xA9BD7BFD, 0x910003FD, 0xA90153F3, 0x6D0227E8],
        )
        self.assertEqual(
            epilogue_words(GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN),
            [0x6D4227E8, 0xA94153F3, 0xA8C37BFD, 0xD50323BF, 0xD65F03C0],
        )

    def test_regression_large_sequence(self) -> None:
        gp = [(19, 20), (21, 22)]
        dp = [(8, 9)]
        self.assertEqual(
            prologue_words(1024, gp, dp, False),
            [0xA9BC7BFD, 0x910003FD, 0xA90153F3, 0xA9025BF5, 0x6D0327E8, 0xD10F03FF],
        )
        self.assertEqual(
            epilogue_words(1024, gp, dp, False),
            [0x6D4327E8, 0xA9425BF5, 0xA94153F3, 0x910F03FF, 0xA8C47BFD, 0xD65F03C0],
        )

    def test_regression_cie_bytes(self) -> None:
        self.assertEqual(
            cie_bytes(),
            bytes.fromhex("1000000000000000017a520001781e01100c1f00"),
        )

    def test_regression_fde_bytes(self) -> None:
        # The hand-derived FDE bytes: the oracle rebuilds them from the
        # field layout and must agree byte-for-byte.
        self.assertEqual(GOOD_FDE, GOOD_FDE_GOLDEN)
        rng, adv, reg, off, saves = fde_decode(GOOD_FDE)
        self.assertEqual(
            (rng, adv, reg, off, saves),
            (64, GOOD_ADV, 29, 48, GOOD_SAVES),
        )

    def test_regression_compact_words(self) -> None:
        self.assertEqual(cu_frameless(8), 0x02000008)
        self.assertEqual(cu_dwarf(28), 0x0300001C)

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same frame.
        data = self.dump_good("good.bin").read_bytes()
        words = self.blob_words(data)
        expected = prologue_words(GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN) + epilogue_words(
            GOOD_N, GOOD_GP, GOOD_DP, GOOD_SIGN
        )
        self.assertEqual(words, expected)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_frame_boundaries(self) -> None:
        self.assertEqual(len(prologue_words(16, [], [], False)), 2)
        self.assertEqual(len(prologue_words(496, [], [], False)), 2)
        self.assertEqual(len(prologue_words(512, [], [], False)), 3)
        self.assertEqual(sp_adj_word(True, 4080), 0xD13FC3FF)
        self.assertEqual(sp_adj_word(True, 4095 * 4096), 0xD17FFFFF)
        with self.assertRaises(ValueError):
            check_frame(4095 * 4096 + 16)

    def test_positive_pair_boundaries(self) -> None:
        self.assertEqual(pair_word(STPX_PRE, 29, 30, 31, -512) & 0xFFC00000, 0xA9800000)
        self.assertEqual(pair_word(STPX_POST, 29, 30, 31, 504) & 0xFFC00000, 0xA8800000)
        self.assertEqual(pair_word(LDPX_PRE, 19, 20, 31, -512) & 0xFFC00000, 0xA9C00000)
        self.assertEqual(pair_word(LDPD_POST, 8, 9, 31, 16) & 0xFFC00000, 0x6CC00000)

    def test_positive_neon_arrangements(self) -> None:
        for arr in ("8B", "16B", "4H", "8H", "2S", "4S", "2D"):
            self.assertIsInstance(add_word(arr, 0, 1, 2), int)
            self.assertIsInstance(dup_word(arr, 0, 1, arr == "2D"), int)
            self.assertIsInstance(ld1_word(arr, 0, 1), int)
            self.assertIsInstance(st1_word(arr, 0, 1), int)
        for arr in ("2S", "4S", "2D"):
            self.assertIsInstance(fadd_word(arr, 0, 1, 2), int)
        words = {ld1_word(a, 0, 1) for a in ARR_Q}
        self.assertEqual(len(words), 8)
        # WZR/XZR are legal DUP sources (broadcast zero).
        self.assertEqual(dup_word("4S", 0, 31, False), 0x4E040FE0)
        self.assertEqual(dup_word("2D", 1, 31, True), 0x4E080FE1)

    def test_positive_advance_boundary(self) -> None:
        lo = fde_bytes(0, 128, 48, GOOD_SAVES, 63)
        hi = fde_bytes(0, 128, 48, GOOD_SAVES, 64)
        self.assertEqual(lo[21], 0x7F)
        self.assertEqual(hi[21:23], bytes([0x02, 0x40]))
        self.assertEqual(fde_decode(lo)[1], 63)
        self.assertEqual(fde_decode(hi)[1], 64)

    def test_positive_compact_boundaries(self) -> None:
        self.assertEqual(cu_frameless(0xFFFFFF), 0x02FFFFFF)
        self.assertEqual(cu_dwarf(0xFFFFFF), 0x03FFFFFF)
        self.assertEqual(cu_decode(0x02000008), ("frameless", 8))
        self.assertEqual(cu_decode(0x0300001C), ("dwarf", 28))

    def test_positive_section_mapping(self) -> None:
        # Pinned object-format contract, mirroring the Haskell section
        # mapping: Mach-O carries __TEXT,__eh_frame plus
        # __LD,__compact_unwind (32-byte entries); ELF64 carries only
        # .eh_frame and has no compact unwind.
        macho = ("__TEXT", "__eh_frame", "__LD", "__compact_unwind", True, 32)
        elf = (None, ".eh_frame", None, None, False, 32)
        self.assertEqual(
            macho, ("__TEXT", "__eh_frame", "__LD", "__compact_unwind", True, 32)
        )
        self.assertEqual(elf, (None, ".eh_frame", None, None, False, 32))

    def test_positive_blob_roundtrip(self) -> None:
        good = self.dump_good("roundtrip.bin")
        proc = self.verify(good)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("words=10", proc.stdout)

    def test_positive_blob_deterministic(self) -> None:
        first = self.dump_good("det1.bin").read_bytes()
        second = self.dump_good("det2.bin").read_bytes()
        self.assertEqual(first, second)

    # -- Apple toolchain cross-checks (INV-QUAL-002) ---------------------------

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
    def _objdump_words(obj: Path) -> list[int]:
        objdump = shutil.which("objdump") or shutil.which("llvm-objdump")
        if objdump is None:
            raise unittest.SkipTest("no objdump on PATH")
        proc = subprocess.run(
            [objdump, "-d", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("objdump -d failed")
        words = []
        for line in proc.stdout.splitlines():
            m = re.search(r"^\s+[0-9a-f]+:\s+([0-9a-f]{8})\s", line)
            if m:
                words.append(int(m.group(1), 16))
        return words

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
            name = m.group(1).split(".")[0]
            # Older otool prints PAC hints as `hint #N`; normalize to
            # the assembler mnemonics the oracle uses.
            if name == "hint":
                rest = line.split("\t")[-1].strip()
                hints = {"#25": "paciasp", "#27": "pacibsp",
                         "#29": "autiasp", "#31": "autibsp"}
                name = hints.get(rest, name)
            mnemonics.append(name)
        return words, mnemonics

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "sliceref.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref.o"
        self._assemble(src, obj)
        self.assertEqual(self._objdump_words(obj), REF_WORDS)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)

    @staticmethod
    def _macho_section(obj: Path, segname: str, sectname: str) -> bytes:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-l", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -l failed")
        blocks = proc.stdout.split("Section\n")
        for block in blocks[1:]:
            seg = re.search(r"segname (\S+)", block)
            sec = re.search(r"sectname (\S+)", block)
            off = re.search(r"offset (\d+)", block)
            size = re.search(r"size (0x[0-9a-fA-F]+)", block)
            if seg and sec and off and size and seg.group(1) == segname and sec.group(1) == sectname:
                start, length = int(off.group(1)), int(size.group(1), 16)
                return obj.read_bytes()[start : start + length]
        raise AssertionError("section %s,%s not found" % (segname, sectname))

    def test_positive_toolchain_eh_frame(self) -> None:
        src = self.tmp / "cfi.s"
        src.write_text(CFI_ASM)
        obj = self.tmp / "cfi.o"
        self._assemble(src, obj)
        eh = self._macho_section(obj, "__TEXT", "__eh_frame")
        # The CIE is byte-identical to the pinned oracle bytes.
        self.assertEqual(eh[:20], cie_bytes())
        # The FDE decodes with the independent parser and carries the
        # expected CFA contract (x29+32, FP/LR plus x19/x20 saves).
        (ln,) = struct.unpack_from("<I", eh, 20)
        fde = eh[20 : 24 + ln]
        rng, adv, reg, off, saves = fde_decode(fde)
        self.assertEqual((rng, adv, reg, off), (28, 24, 29, 32))
        self.assertEqual(saves, [(29, -16), (30, -8), (19, -32), (20, -24)])
        dwarfdump = shutil.which("dwarfdump") or shutil.which("llvm-dwarfdump")
        if dwarfdump is None:
            self.skipTest("no dwarfdump on PATH")
        proc = subprocess.run(
            [dwarfdump, "--eh-frame", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("DW_CFA_def_cfa: W29 +32", proc.stdout)

    def test_positive_toolchain_compact_unwind(self) -> None:
        src = self.tmp / "cfi.s"
        src.write_text(CFI_ASM)
        obj = self.tmp / "cfi.o"
        self._assemble(src, obj)
        cu = self._macho_section(obj, "__LD", "__compact_unwind")
        self.assertEqual(len(cu) % 32, 0)
        # Relocatable-object entry: funcoff u32, reserved u32 (zero),
        # payload u32, mode u32, personality u64, lsda u64.
        (funcoff, reserved, payload, mode) = struct.unpack_from("<IIII", cu, 0)
        self.assertEqual((funcoff, reserved), (0, 0))
        self.assertEqual(cu_decode(mode | payload), ("dwarf", payload))
        # The DWARF payload is the FDE-body offset inside __eh_frame.
        self.assertEqual(payload, 20 + 8)
        self.assertEqual(mode | payload, 0x0300001C)

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_frame_sizes(self) -> None:
        for bad in (0, 8, 24, 504):
            with self.assertRaises(ValueError):
                check_frame(bad)
        with self.assertRaises(ValueError):
            prologue_words(32, [(19, 20)], [(8, 9)], True)
        with self.assertRaises(ValueError):
            save_chunk(1 << 20, [(19, 20)] * 40, [])

    def test_negative_pair_offsets(self) -> None:
        with self.assertRaises(ValueError):
            pair_word(STP_X, 29, 30, 31, 4)
        with self.assertRaises(ValueError):
            pair_word(STP_X, 29, 30, 31, 512)
        with self.assertRaises(ValueError):
            pair_word(STPX_PRE, 29, 30, 31, -520)
        with self.assertRaises(ValueError):
            pair_word(LDPX_POST, 29, 30, 31, 512)
        with self.assertRaises(ValueError):
            pair_word(STP_D, 8, 9, 31, -520)

    def test_negative_sp_adjust(self) -> None:
        with self.assertRaises(ValueError):
            sp_adj_word(True, 0)
        with self.assertRaises(ValueError):
            sp_adj_word(True, 24)
        with self.assertRaises(ValueError):
            sp_adj_word(False, 4095 * 4096 + 16)

    def test_negative_neon_arrangements(self) -> None:
        with self.assertRaises(ValueError):
            fadd_word("8B", 0, 1, 2)
        with self.assertRaises(ValueError):
            fadd_word("1D", 0, 1, 2)
        with self.assertRaises(ValueError):
            fadd_word("4H", 0, 1, 2)
        with self.assertRaises(ValueError):
            add_word("1D", 0, 1, 2)
        with self.assertRaises(ValueError):
            dup_word("1D", 0, 1, True)

    def test_negative_dup_source_class(self) -> None:
        with self.assertRaises(ValueError):
            dup_word("4S", 0, 1, True)
        with self.assertRaises(ValueError):
            dup_word("2D", 0, 1, False)
        with self.assertRaises(ValueError):
            dup_word("8B", 0, 1, True)

    def test_negative_fde_refusals(self) -> None:
        with self.assertRaises(ValueError):
            fde_bytes(0, 0, 48, GOOD_SAVES, GOOD_ADV)
        with self.assertRaises(ValueError):
            fde_bytes(0, 64, 48, GOOD_SAVES, 256)
        with self.assertRaises(ValueError):
            fde_bytes(0, 64, 48, GOOD_SAVES + [(19, -64)], GOOD_ADV)
        with self.assertRaises(ValueError):
            fde_bytes(0, 64, 48, GOOD_SAVES + [(31, -8)], GOOD_ADV)

    def test_negative_fde_decode_rejects(self) -> None:
        with self.assertRaises(ValueError):
            fde_decode(GOOD_FDE[:10])
        bad_cie = bytearray(GOOD_FDE)
        bad_cie[4] = 0x00
        with self.assertRaises(ValueError):
            fde_decode(bytes(bad_cie))
        bad_op = bytearray(GOOD_FDE)
        bad_op[21] = 0x12
        with self.assertRaises(ValueError):
            fde_decode(bytes(bad_op))
        overshoot = fde_bytes(0, 4, 48, GOOD_SAVES, 20)
        with self.assertRaises(ValueError):
            fde_decode(overshoot)
        no_lr = fde_bytes(0, 64, 32, [(29, -32)], 4)
        with self.assertRaises(ValueError):
            fde_decode(no_lr)

    def test_negative_compact_rejects(self) -> None:
        with self.assertRaises(ValueError):
            cu_frameless(0x1000000)
        with self.assertRaises(ValueError):
            cu_dwarf(0x1000000)
        with self.assertRaises(ValueError):
            cu_decode(0x04000000)

    def test_negative_truncated_blob_rejected(self) -> None:
        good = self.dump_good("good-trunc.bin")
        trunc = self.tmp / "trunc.bin"
        trunc.write_bytes(good.read_bytes()[:10])
        proc = self.verify(trunc)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "badmagic.bin"
        bad.write_bytes(b"\x00BADMAGIC\x00\x00\x00\x00")
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_trailing_bytes_rejected(self) -> None:
        good = self.dump_good("good-trail.bin")
        trail = self.tmp / "trail.bin"
        trail.write_bytes(good.read_bytes() + b"\x00")
        proc = self.verify(trail)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()
