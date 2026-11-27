#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 38 Slot 10A (Class M): AArch64 direct-NCG jump-table triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 4 dense
switch lowering, short-branch encoders and data-in-code separation
(``native-hs/codegen/AArch64NcgJumpTable.hs``,
``native-hs/codegen/AArch64NcgSlice4Check.hs``):

* regression: exact binary instruction words (``CBZ``/``CBNZ``,
  ``TBZ``/``TBNZ``, ``CMP``, ``B.HI``, ``LDRSW``, ``ADD``, ``BR``), the
  canonical six-word ``ADR`` dispatch sequence and seven-word
  ``ADRP``+``ADD`` sequence, the inverted-test trampoline words, the
  canonical ``data_in_code_entry`` bytes (kind 1 ``DICE_KIND_DATA``),
  plus a byte-for-byte differential check of the canonical blob emitted
  by the strict Haskell binary against this file's independent Python
  oracle. Every golden below was transcribed from the Apple/LLVM
  toolchain (``clang -arch arm64`` + ``otool``) output, not from any
  emitter.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (hi registers, 19-bit and 14-bit range limits,
  in-range single-word relaxation, out-of-range trampolines,
  ``B.cond`` inversion pairs, ``ADR``/``ADRP`` base selection, table
  offset recording, simulated dispatch hits and default fallbacks,
  Mach-O/ELF64 placement rules, and the Apple/LLVM toolchain
  disassembly, ``LC_DATA_IN_CODE`` and ELF ``.rodata`` cross-checks when
  installed).
* negative (-): corrupt, out-of-range, misaligned and illegal inputs
  fail closed deterministically -- out-of-range ``TBZ`` bit indices
  (``>= 64`` or ``>= 32`` with 32-bit ``sf = 0``), ``sf``/bit mismatch,
  unrelaxed ``CBZ``/``TBZ`` displacement overflows, veneer-range
  relaxations, unsorted/gapped/empty/oversized arm lists, unaligned
  table addresses, overflowing 32-bit offsets, non-``DATA`` and unknown
  ``DICE`` kinds, truncated entries, writable-executable ``.text``
  tables without ``LC_DATA_IN_CODE`` (Mach-O), any in-``.text`` table
  (ELF64), plus truncated/trailing-byte blobs refused with a clean
  ``VERIFY-REJECT`` (never a crash or silent miscompilation).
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
CHECK_MAIN = CODEGEN / "AArch64NcgSlice4Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice4-pytest"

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

MAGIC = b"AARCH644"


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
# Every golden in the test body below was transcribed from the Apple/LLVM
# toolchain disassembly, and each oracle function re-derives it from the
# documented field layout.
# ---------------------------------------------------------------------------


def check_cb_range(d: int) -> int:
    if d % 4 != 0:
        raise ValueError("CondBranch19: target not 4-byte aligned")
    q = d // 4
    if q < -262144 or q > 262143:
        raise ValueError("CondBranch19: range overflow (+/-1 MB)")
    return q


def check_tb_range(d: int) -> int:
    if d % 4 != 0:
        raise ValueError("TbzBranch14: target not 4-byte aligned")
    q = d // 4
    if q < -8192 or q > 8191:
        raise ValueError("TbzBranch14: range overflow (+/-32 KB)")
    return q


def check_tb_bit(is64: bool, bit: int) -> int:
    if not 0 <= bit <= 255:
        raise ValueError("TBZ: bit index out of byte range")
    if bit >= 64:
        raise ValueError("TBZ: bit index out of range (want 0..63)")
    if is64 != (bit >= 32):
        raise ValueError("TBZ: sf must match bit index (b5 selects X/W)")
    return bit


def cb_needs_relax(d: int) -> bool:
    try:
        check_cb_range(d)
        return False
    except ValueError:
        return True


def tb_needs_relax(d: int) -> bool:
    try:
        check_tb_range(d)
        return False
    except ValueError:
        return True


def _reg5(r: int, what: str) -> int:
    if not 0 <= r <= 31:
        raise ValueError("%s: register out of range" % what)
    return r


def enc_cb(is64: bool, is_nz: bool, rt: int, d: int) -> int:
    _reg5(rt, "CBZ")
    q = check_cb_range(d)
    sf = (1 << 31) if is64 else 0
    opc = (1 << 24) if is_nz else 0
    return sf | 0x34000000 | opc | ((q & 0x7FFFF) << 5) | rt


def enc_tb(is_nz: bool, is64: bool, rt: int, bit: int, d: int) -> int:
    _reg5(rt, "TBZ")
    check_tb_bit(is64, bit)
    q = check_tb_range(d)
    b5 = ((bit >> 5) << 31)
    b40 = ((bit & 0x1F) << 19)
    opc = (1 << 24) if is_nz else 0
    return b5 | 0x36000000 | opc | b40 | ((q & 0x3FFF) << 5) | rt


def enc_branch(link: bool, d: int) -> int:
    if d % 4 != 0:
        raise ValueError("Branch26: target not 4-byte aligned")
    q = d // 4
    if q < -(1 << 25) or q > (1 << 25) - 1:
        raise ValueError("Branch26: range overflow (+/-128 MB)")
    base = 0x94000000 if link else 0x14000000
    return base | (q & 0x3FFFFFF)


def relax_cb(is64: bool, is_nz: bool, rt: int, d: int) -> list[int]:
    try:
        return [enc_cb(is64, is_nz, rt, d)]
    except ValueError:
        pass
    skip = enc_cb(is64, not is_nz, rt, 8)
    far = enc_branch(False, d - 4)
    return [skip, far]


def relax_tb(is_nz: bool, is64: bool, rt: int, bit: int, d: int) -> list[int]:
    try:
        return [enc_tb(is_nz, is64, rt, bit, d)]
    except ValueError as first:
        try:
            check_tb_bit(is64, bit)
        except ValueError:
            raise first
        skip = enc_tb(not is_nz, is64, rt, bit, 8)
        far = enc_branch(False, d - 4)
        return [skip, far]


COND_EQ, COND_NE, COND_HI, COND_LS = 0, 1, 8, 9


def check_cond(c: int) -> int:
    if not 0 <= c <= 14:
        raise ValueError("B.cond: NV (15) is reserved")
    return c


def invert_cond(c: int) -> int:
    check_cond(c)
    return c ^ 1


def enc_bcond(c: int, d: int) -> int:
    check_cond(c)
    q = check_cb_range(d)
    return 0x54000000 | ((q & 0x7FFFF) << 5) | c


def enc_cmp_w_imm(rn: int, imm: int) -> int:
    _reg5(rn, "CMP")
    if rn == 31:
        raise ValueError("CMP: Rn=31 (SP) is not an index register")
    if imm == 0 or imm > 4095:
        raise ValueError("CMP: arm count out of imm12 range (want 1..4095)")
    return 0x71000000 | ((imm & 0xFFF) << 10) | ((rn & 0x1F) << 5) | 0x1F


def enc_ldrsw_reg(rt: int, rn: int, rm: int) -> int:
    for r, w in ((rt, "LDRSW"), (rn, "LDRSW"), (rm, "LDRSW")):
        _reg5(r, w)
    if rt == 31 or rn == 31 or rm == 31:
        raise ValueError("LDRSW: register 31 is reserved (no XZR/SP form)")
    return 0xB8A07800 | ((rm & 0x1F) << 16) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def enc_add_reg(rd: int, rn: int, rm: int) -> int:
    for r in (rd, rn, rm):
        _reg5(r, "ADD")
    if rd == 31 or rn == 31 or rm == 31:
        raise ValueError("ADD: register 31 is reserved (no XZR/SP form)")
    return 0x8B000000 | ((rm & 0x1F) << 16) | ((rn & 0x1F) << 5) | (rd & 0x1F)


def enc_br(rn: int) -> int:
    _reg5(rn, "BR")
    if rn == 31:
        raise ValueError("BR: Rn=31 (SP) is reserved")
    return 0xD61F0000 | ((rn & 0x1F) << 5)


def enc_adr(rd: int, d: int) -> int:
    if not 0 <= rd <= 30:
        raise ValueError("ADR: Rd=31 (XZR/SP) is reserved")
    if d < -1048576 or d > 1048575:
        raise ValueError("Adr21: range overflow (+/-1 MB)")
    imm = d & 0x1FFFFF
    return 0x10000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def enc_adrp(rd: int, place: int, target: int) -> int:
    if not 0 <= rd <= 30:
        raise ValueError("ADRP: Rd=31 (XZR/SP) is reserved")
    pd = (target >> 12) - (place >> 12)
    if pd < -(1 << 20) or pd > (1 << 20) - 1:
        raise ValueError("Page21: range overflow (+/-4 GB)")
    imm = pd & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def enc_add_imm(rd: int, rn: int, imm: int) -> int:
    if imm > 4095:
        raise ValueError("ADD: imm12 out of range")
    return 0x91000000 | ((imm & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rd & 0x1F)


def check_jump_arms(arms: list[tuple[int, int]]) -> list[tuple[int, int]]:
    if not arms:
        raise ValueError("jump-table: empty arm list")
    if len(arms) > 4095:
        raise ValueError("jump-table: arm count exceeds CMP imm12 range")
    for (ka, _), (kb, _) in zip(arms, arms[1:]):
        if not ka < kb:
            raise ValueError("jump-table: arms are not strictly ascending")
    keys = [k for k, _ in arms]
    if max(keys) - min(keys) + 1 != len(arms):
        raise ValueError("jump-table: keys are not dense (gaps in the case span)")
    return arms


def check_table_align(addr: int) -> int:
    if addr % 4 != 0:
        raise ValueError("jump-table: table address is not 4-aligned")
    return addr


def encode_jump_offsets(table_addr: int, arms: list[tuple[int, int]]) -> list[int]:
    check_table_align(table_addr)
    check_jump_arms(arms)
    out = []
    for _, target in arms:
        d = target - table_addr
        if d < -(1 << 31) or d > (1 << 31) - 1:
            raise ValueError("jump-table: target offset exceeds signed 32-bit range")
        out.append(d % (1 << 32))
    return out


def table_bytes_encode(words: list[int]) -> bytes:
    return b"".join(struct.pack("<I", w) for w in words)


def table_bytes_decode(buf: bytes) -> list[int]:
    if len(buf) == 0 or len(buf) % 4 != 0:
        raise ValueError("jump-table: truncated or empty table bytes")
    return list(struct.unpack_from("<%dI" % (len(buf) // 4), buf, 0))


def check_jump_regs(base: int, idx: int, tmp: int) -> tuple[int, int, int]:
    for r in (base, idx, tmp):
        _reg5(r, "jump-table")
    if base == 31 or idx == 31 or tmp == 31:
        raise ValueError("jump-table: register 31 is reserved (no XZR/SP form)")
    if base == idx or base == tmp or idx == tmp:
        raise ValueError("jump-table: dispatch registers must be distinct")
    return base, idx, tmp


def base_fits_adr(place: int, table_addr: int) -> bool:
    return -1048576 <= table_addr - place <= 1048575


def emit_jump_seq(
    regs: tuple[int, int, int],
    place: int,
    table_addr: int,
    arms: list[tuple[int, int]],
    default_addr: int,
) -> list[int]:
    base, idx, tmp = check_jump_regs(*regs)
    check_jump_arms(arms)
    check_table_align(table_addr)
    n = len(arms)
    if base_fits_adr(place, table_addr):
        base_words = [enc_adr(base, table_addr - place)]
    else:
        base_words = [
            enc_adrp(base, place, table_addr),
            enc_add_imm(base, base, table_addr & 0xFFF),
        ]
    nb = len(base_words)
    d_hi = default_addr - (place + 4 * nb + 4)
    if not -1048576 <= d_hi <= 1048575:
        raise ValueError("jump-table: default target exceeds B.cond range")
    return base_words + [
        enc_cmp_w_imm(idx, n),
        enc_bcond(COND_HI, d_hi),
        enc_ldrsw_reg(tmp, base, idx),
        enc_add_reg(tmp, base, tmp),
        enc_br(tmp),
    ]


def simulate_jump(
    table_addr: int, offsets: list[int], idx: int, default_addr: int
) -> int:
    if not offsets:
        raise ValueError("jump-table: cannot simulate an empty offset table")
    if idx < 0 or idx >= len(offsets):
        return default_addr
    w = offsets[idx]
    signed = w - (1 << 32) if w >= (1 << 31) else w
    return (table_addr + signed) % (1 << 64)


DICE_KIND_DATA = 1
KNOWN_DICE_KINDS = frozenset({1, 2, 3, 4, 5})


def check_dice_kind(k: int) -> int:
    if k == DICE_KIND_DATA:
        return k
    if k in KNOWN_DICE_KINDS:
        raise ValueError("data-in-code: kind is not DATA (not an NCG table)")
    raise ValueError("data-in-code: unknown DICE kind")


def dice_encode(off: int, length: int, kind: int) -> bytes:
    return struct.pack("<IHH", off, length, kind)


def dice_decode(buf: bytes) -> tuple[int, int, int]:
    if len(buf) != 8:
        raise ValueError("data-in-code: truncated entry (want exactly 8 bytes)")
    off, length, kind = struct.unpack_from("<IHH", buf, 0)
    if kind not in KNOWN_DICE_KINDS:
        raise ValueError("data-in-code: unknown DICE kind")
    return off, length, kind


def check_table_placement(
    fmt: str, table_in_text: bool, text_writable: bool, dice_present: bool
) -> None:
    if fmt == "macho":
        if table_in_text and text_writable and not dice_present:
            raise ValueError(
                "data-in-code: writable executable .text table without LC_DATA_IN_CODE"
            )
        if table_in_text and not dice_present:
            raise ValueError("data-in-code: in-text table without LC_DATA_IN_CODE")
        return None
    if fmt == "elf64":
        if table_in_text:
            raise ValueError(
                "data-in-code: ELF jump table must live in .rodata, not .text"
            )
        return None
    raise ValueError("data-in-code: unknown object format")


def const_sec(fmt: str) -> str:
    if fmt == "macho":
        return "__const"
    if fmt == "elf64":
        return ".rodata"
    raise ValueError("data-in-code: unknown object format")


GOOD_PLACE, GOOD_TABLE, GOOD_DEFAULT = 0x100000000, 0x100000040, 0x100000800
GOOD_REGS = (16, 0, 2)
GOOD_ARMS = [
    (0, GOOD_TABLE + 0x100),
    (1, GOOD_TABLE + 0x200),
    (2, GOOD_TABLE + 0x300),
    (3, GOOD_TABLE + 0x400),
]
GOOD_SEQ = emit_jump_seq(GOOD_REGS, GOOD_PLACE, GOOD_TABLE, GOOD_ARMS, GOOD_DEFAULT)
GOOD_WORDS = [
    enc_cb(True, False, 0, 8),
    enc_cb(False, True, 1, 12),
    enc_tb(False, False, 2, 5, 16),
    enc_tb(True, True, 3, 40, -32),
    enc_cmp_w_imm(4, 7),
    enc_bcond(COND_HI, 20),
    enc_ldrsw_reg(5, 6, 7),
    enc_add_reg(8, 9, 10),
    enc_br(11),
] + GOOD_SEQ
GOOD_OFFSETS = encode_jump_offsets(GOOD_TABLE, GOOD_ARMS)
GOOD_TABLE_BYTES = table_bytes_encode(GOOD_OFFSETS)
GOOD_DICE = dice_encode(64, 16, DICE_KIND_DATA)
# The Apple toolchain's own `.data_region jt32` entry (offset 80,
# length 16, kind 4), parsed from `otool -l` on `clang -arch arm64`
# output: the same 8-byte shape, a kind the NCG never claims.
TOOLCHAIN_JT32 = bytes.fromhex("5000000010000400")

# Reference instruction stream for the Apple toolchain cross-check.
REF_ASM = """    .text
    .globl _sliceref4
_sliceref4:
    cbz w0, _Lcb
    cbnz x1, _Lcb
    tbz w2, #5, _Ltb
    tbnz x3, #40, _Ltb
    cmp w4, #7
    b.hi _Lhi
    ldrsw x5, [x6, x7, lsl #2]
    add x8, x9, x10
    br x11
    adr x12, _jttab
    adrp x13, _jttab@PAGE
    cmp w0, #4
    b.hi _Ldef
    ldrsw x2, [x16, x0, lsl #2]
    add x2, x16, x2
    br x2
    ret
_Lcb:
    ret
_Ltb:
    ret
_Lhi:
    ret
    .data_region jt32
_jttab:
    .long 0x100
    .long 0x200
    .long 0x300
    .long 0x400
    .end_data_region
_Ldef:
    ret
"""
REF_WORDS = [
    0x34000220, 0xB5000201, 0x36280202, 0xB74001E3,
    0x71001C9F, 0x540001C8, 0xB8A778C5, 0x8B0A0128,
    0xD61F0160, 0x1000016C, 0x9000000D, 0x7100101F,
    0x54000188, 0xB8A07A02, 0x8B020202, 0xD61F0040,
    0xD65F03C0, 0xD65F03C0, 0xD65F03C0, 0xD65F03C0,
    0x00000100, 0x00000200, 0x00000300, 0x00000400,
    0xD65F03C0,
]
REF_MNEMONICS = [
    "cbz", "cbnz", "tbz", "tbnz", "cmp", "b", "ldrsw", "add",
    "br", "adr", "adrp", "cmp", "b", "ldrsw", "add", "br",
    "ret", "ret", "ret", "ret", "udf", "udf", "udf", "udf", "ret",
]

# Minimal ELF jump-table object for the `.rodata` cross-check.
ELF_ASM = """    .text
    .globl jtfn
jtfn:
    adrp x0, _jttab
    add x0, x0, :lo12:_jttab
    ldrsw x1, [x0, x2, lsl #2]
    ret
    .section .rodata
_jttab:
    .long 0x100
    .long 0x200
"""


def decode_cb_q(word: int) -> int:
    q = (word >> 5) & 0x7FFFF
    return q - (1 << 19) if q >= (1 << 18) else q


def decode_branch_q(word: int) -> int:
    q = word & 0x3FFFFFF
    return q - (1 << 26) if q >= (1 << 25) else q


class AArch64NcgSlice4Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice4-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice4-check"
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

    # -- regression: exact binary words --------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first word goldens
        # (mis-derived ADD-tail and ADRP words caught during development)
        # now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_branch_goldens(self) -> None:
        self.assertEqual(enc_cb(True, False, 0, 8), 0xB4000040)
        self.assertEqual(enc_cb(False, True, 1, 12), 0x35000061)
        self.assertEqual(enc_tb(False, False, 2, 5, 16), 0x36280082)
        self.assertEqual(enc_tb(True, True, 3, 40, -32), 0xB747FF03)

    def test_regression_switch_goldens(self) -> None:
        self.assertEqual(enc_cmp_w_imm(4, 7), 0x71001C9F)
        self.assertEqual(enc_bcond(COND_HI, 20), 0x540000A8)
        self.assertEqual(enc_ldrsw_reg(5, 6, 7), 0xB8A778C5)
        self.assertEqual(enc_add_reg(8, 9, 10), 0x8B0A0128)
        self.assertEqual(enc_br(11), 0xD61F0160)

    def test_regression_seq_goldens(self) -> None:
        self.assertEqual(
            GOOD_SEQ,
            [0x10000210, 0x7100101F, 0x54003FC8, 0xB8A07A02, 0x8B020202, 0xD61F0040],
        )
        self.assertEqual(len(GOOD_SEQ), 6)
        far = emit_jump_seq(GOOD_REGS, GOOD_PLACE, 0x102000000, GOOD_ARMS, GOOD_DEFAULT)
        self.assertEqual(len(far), 7)
        self.assertEqual(far[:2], [0x90010010, 0x91000210])

    def test_regression_relax_goldens(self) -> None:
        self.assertEqual(relax_cb(True, False, 0, 0x200000), [0xB5000040, 0x1407FFFF])
        self.assertEqual(
            relax_tb(False, False, 2, 5, 0x10000), [enc_tb(True, False, 2, 5, 8),
                                                    enc_branch(False, 0x10000 - 4)]
        )

    def test_regression_dice_goldens(self) -> None:
        self.assertEqual(GOOD_DICE, bytes.fromhex("4000000010000100"))
        self.assertEqual(dice_decode(GOOD_DICE), (64, 16, 1))
        self.assertEqual(DICE_KIND_DATA, 1)
        self.assertEqual(TOOLCHAIN_JT32, bytes.fromhex("5000000010000400"))
        self.assertEqual(dice_decode(TOOLCHAIN_JT32), (80, 16, 4))

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(self.blob_words(data), GOOD_WORDS)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_hi_registers(self) -> None:
        self.assertEqual(enc_cb(True, True, 30, 8), 0xB500005E)
        self.assertEqual(enc_tb(True, True, 30, 63, 8), 0xB7F8005E)
        self.assertEqual(enc_ldrsw_reg(30, 29, 28), 0xB8BC7BBE)

    def test_positive_range_limits(self) -> None:
        self.assertEqual(enc_cb(True, False, 0, 1048572), 0xB47FFFE0)
        self.assertEqual(enc_cb(False, False, 0, -1048576), 0x34800000)
        self.assertEqual(enc_tb(False, False, 2, 5, 32764), 0x362BFFE2)
        self.assertEqual(enc_tb(True, True, 3, 40, -32768), 0xB7440003)

    def test_positive_relax_in_range(self) -> None:
        self.assertEqual(relax_cb(True, False, 0, 8), [0xB4000040])
        self.assertEqual(relax_tb(False, False, 2, 5, 16), [0x36280082])
        self.assertFalse(cb_needs_relax(8))
        self.assertTrue(cb_needs_relax(0x200000))
        self.assertFalse(tb_needs_relax(16))
        self.assertTrue(tb_needs_relax(0x10000))

    def test_positive_invert_pairs(self) -> None:
        self.assertEqual(invert_cond(COND_EQ), COND_NE)
        self.assertEqual(invert_cond(COND_NE), COND_EQ)
        self.assertEqual(invert_cond(COND_HI), COND_LS)
        self.assertEqual(invert_cond(COND_LS), COND_HI)

    def test_positive_trampoline_semantics(self) -> None:
        # Simulated execution of the two-word trampoline: the inverted
        # test skips the far branch when taken (S -> S+8), otherwise the
        # unconditional branch carries the full distance (S+4 -> S+d).
        site, dist = GOOD_PLACE, 0x200000
        skip, far = relax_cb(True, False, 0, dist)
        self.assertEqual(site + decode_cb_q(skip) * 4, site + 8)
        self.assertEqual(site + 4 + decode_branch_q(far) * 4, site + dist)

    def test_positive_offsets_table(self) -> None:
        self.assertEqual(GOOD_OFFSETS, [0x100, 0x200, 0x300, 0x400])
        self.assertEqual(table_bytes_decode(GOOD_TABLE_BYTES), GOOD_OFFSETS)
        self.assertEqual(
            GOOD_TABLE_BYTES,
            bytes.fromhex("00010000000200000003000000040000"),
        )

    def test_positive_simulated_dispatch(self) -> None:
        self.assertEqual(simulate_jump(GOOD_TABLE, GOOD_OFFSETS, 2, GOOD_DEFAULT),
                         GOOD_TABLE + 0x300)
        self.assertEqual(simulate_jump(GOOD_TABLE, GOOD_OFFSETS, 0, GOOD_DEFAULT),
                         GOOD_TABLE + 0x100)
        self.assertEqual(simulate_jump(GOOD_TABLE, GOOD_OFFSETS, 9, GOOD_DEFAULT),
                         GOOD_DEFAULT)
        self.assertEqual(simulate_jump(GOOD_TABLE, GOOD_OFFSETS, -1, GOOD_DEFAULT),
                         GOOD_DEFAULT)
        neg_off = encode_jump_offsets(0x1000, [(0, 0x800)])
        self.assertEqual(simulate_jump(0x1000, neg_off, 0, 0x9000), 0x800)

    def test_positive_base_selection(self) -> None:
        self.assertTrue(base_fits_adr(GOOD_PLACE, GOOD_TABLE))
        self.assertFalse(base_fits_adr(GOOD_PLACE, 0x102000000))

    def test_positive_placements(self) -> None:
        self.assertIsNone(check_table_placement("macho", True, False, True))
        self.assertIsNone(check_table_placement("macho", False, False, True))
        self.assertIsNone(check_table_placement("elf64", False, False, False))
        self.assertEqual(check_dice_kind(1), 1)
        self.assertEqual(const_sec("macho"), "__const")
        self.assertEqual(const_sec("elf64"), ".rodata")

    def test_positive_blob_roundtrip(self) -> None:
        good = self.dump_good("roundtrip.bin")
        proc = self.verify(good)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("words=%d" % len(GOOD_WORDS), proc.stdout)

    def test_positive_blob_deterministic(self) -> None:
        first = self.dump_good("det1.bin").read_bytes()
        second = self.dump_good("det2.bin").read_bytes()
        self.assertEqual(first, second)

    # -- Apple/LLVM toolchain cross-checks (INV-QUAL-002) ---------------------

    @staticmethod
    def _tool(names: list[str]) -> str | None:
        for name in names:
            found = shutil.which(name)
            if found is not None:
                return found
        return None

    def _assemble(self, src: Path, obj: Path, target: list[str]) -> None:
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, *target, "-c", str(src), "-o", str(obj)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot assemble: %s" % proc.stderr)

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
            mnemonics.append(name)
        return words, mnemonics

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "sliceref4.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref4.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        self.assertEqual(self._objdump_words(obj), REF_WORDS)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)

    def test_positive_toolchain_oracle_words(self) -> None:
        # The independent Python oracle re-derives the toolchain words
        # from field layouts: short branches, the ADR base, the
        # bounds check, and the full in-reference dispatch sequence.
        self.assertEqual(enc_cb(False, False, 0, 0x44), 0x34000220)
        self.assertEqual(enc_cb(True, True, 1, 0x40), 0xB5000201)
        self.assertEqual(enc_tb(False, False, 2, 5, 0x40), 0x36280202)
        self.assertEqual(enc_tb(True, True, 3, 40, 0x3C), 0xB74001E3)
        self.assertEqual(enc_bcond(COND_HI, 0x38), 0x540001C8)
        self.assertEqual(enc_adr(12, 44), 0x1000016C)
        self.assertEqual(enc_bcond(COND_HI, 48), 0x54000188)
        self.assertEqual(enc_ldrsw_reg(2, 16, 0), 0xB8A07A02)
        self.assertEqual(enc_add_reg(2, 16, 2), 0x8B020202)
        self.assertEqual(enc_br(2), 0xD61F0040)

    @staticmethod
    def _macho_dice_entries(obj: Path) -> list[tuple[int, int, int]]:
        data = obj.read_bytes()
        if data[:4] != b"\xcf\xfa\xed\xfe":
            raise unittest.SkipTest("not a 64-bit little-endian Mach-O object")
        (_, _, _, _, ncmds, _, _) = struct.unpack_from("<7I", data, 0)
        off = 32
        entries = []
        for _ in range(ncmds):
            cmd, cmdsize = struct.unpack_from("<2I", data, off)
            if cmd == 0x29:  # LC_DATA_IN_CODE
                dataoff, datasize = struct.unpack_from("<2I", data, off + 8)
                for e in range(0, datasize, 8):
                    o, length, kind = struct.unpack_from("<IHH", data, dataoff + e)
                    entries.append((o, length, kind))
            off += cmdsize
        return entries

    def test_positive_toolchain_macho_dice(self) -> None:
        src = self.tmp / "sliceref4.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref4.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        # The toolchain records its `.data_region jt32` table at section
        # offset 80, length 16, kind 4 -- parsed by the same 8-byte
        # decoder that reads NCG kind-1 entries.
        self.assertEqual(self._macho_dice_entries(obj), [(80, 16, 4)])
        self.assertEqual(dice_decode(TOOLCHAIN_JT32), (80, 16, 4))
        with self.assertRaises(ValueError):
            check_dice_kind(4)

    @staticmethod
    def _elf_sections(obj: Path) -> dict[str, int]:
        data = obj.read_bytes()
        if data[:4] != b"\x7fELF" or data[4] != 2 or data[5] != 1:
            raise unittest.SkipTest("not a 64-bit little-endian ELF object")
        (shoff,) = struct.unpack_from("<Q", data, 0x28)
        (shentsize, shnum, shstrndx) = struct.unpack("<HHH", data[0x3A:0x40])
        names = []
        flags = []
        for i in range(shnum):
            (name,) = struct.unpack_from("<I", data, shoff + i * shentsize)
            (_, _, fl, _, _, _) = struct.unpack_from("<IIQQQQ", data, shoff + i * shentsize)
            names.append(name)
            flags.append(fl)
        strsec = shoff + shstrndx * shentsize
        (stroff, strsize) = struct.unpack_from("<QQ", data, strsec + 24)
        strtab = data[stroff : stroff + strsize]

        def secname(o: int) -> str:
            return strtab[o : strtab.index(b"\0", o)].decode()

        return {secname(n): f for n, f in zip(names, flags)}

    def test_positive_toolchain_elf_rodata(self) -> None:
        src = self.tmp / "jtelf.s"
        src.write_text(ELF_ASM)
        obj = self.tmp / "jtelf.o"
        self._assemble(src, obj, ["--target=aarch64-linux-gnu"])
        sections = self._elf_sections(obj)
        # `.rodata` is allocated but neither writable nor executable;
        # `.text` is executable: tables live in `.rodata`, never code.
        self.assertIn(".rodata", sections)
        self.assertEqual(sections[".rodata"] & 0x1, 0)  # SHF_WRITE
        self.assertEqual(sections[".rodata"] & 0x4, 0)  # SHF_EXECINSTR
        self.assertNotEqual(sections[".text"] & 0x4, 0)
        self.assertIsNone(check_table_placement("elf64", False, False, False))

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_tb_bit(self) -> None:
        with self.assertRaises(ValueError):
            enc_tb(True, True, 0, 64, 8)
        with self.assertRaises(ValueError):
            enc_tb(False, False, 0, 32, 8)
        with self.assertRaises(ValueError):
            enc_tb(True, True, 2, 5, 8)
        with self.assertRaises(ValueError):
            enc_tb(True, False, 2, 40, 8)
        with self.assertRaises(ValueError):
            relax_tb(True, False, 2, 64, 8)

    def test_negative_branch_overflow(self) -> None:
        with self.assertRaises(ValueError):
            enc_cb(True, False, 0, 0x200000)
        with self.assertRaises(ValueError):
            enc_cb(False, True, 1, -0x200000)
        with self.assertRaises(ValueError):
            enc_tb(False, False, 2, 5, 0x10000)
        with self.assertRaises(ValueError):
            enc_tb(True, True, 3, 40, -0x10000)
        with self.assertRaises(ValueError):
            relax_cb(True, False, 0, 0x10000000)
        with self.assertRaises(ValueError):
            relax_tb(False, False, 2, 5, 0x10000000)

    def test_negative_arms(self) -> None:
        with self.assertRaises(ValueError):
            check_jump_arms([])
        with self.assertRaises(ValueError):
            check_jump_arms([(1, 0), (0, 0)])
        with self.assertRaises(ValueError):
            check_jump_arms([(0, 0), (2, 0)])
        with self.assertRaises(ValueError):
            check_jump_arms([(0, 0), (0, 0)])
        with self.assertRaises(ValueError):
            check_jump_arms([(k, 0) for k in range(4096)])
        with self.assertRaises(ValueError):
            encode_jump_offsets(0x100000041, GOOD_ARMS)
        with self.assertRaises(ValueError):
            encode_jump_offsets(GOOD_TABLE, [(0, GOOD_TABLE + 0x80000000)])
        with self.assertRaises(ValueError):
            emit_jump_seq(GOOD_REGS, GOOD_PLACE, GOOD_TABLE, GOOD_ARMS,
                          GOOD_PLACE + 0x200000)
        with self.assertRaises(ValueError):
            simulate_jump(GOOD_TABLE, [], 0, GOOD_DEFAULT)

    def test_negative_table_bytes(self) -> None:
        with self.assertRaises(ValueError):
            table_bytes_decode(b"")
        with self.assertRaises(ValueError):
            table_bytes_decode(b"\x00\x00\x00")
        with self.assertRaises(ValueError):
            table_bytes_decode(GOOD_TABLE_BYTES + b"\x00")

    def test_negative_dice(self) -> None:
        with self.assertRaises(ValueError):
            dice_decode(GOOD_DICE[:7])
        with self.assertRaises(ValueError):
            dice_decode(GOOD_DICE + b"\x00")
        with self.assertRaises(ValueError):
            check_dice_kind(4)
        with self.assertRaises(ValueError):
            dice_decode(GOOD_DICE[:6] + bytes([42, 0]))
        with self.assertRaises(ValueError):
            check_dice_kind(42)

    def test_negative_placement(self) -> None:
        with self.assertRaises(ValueError):
            check_table_placement("macho", True, False, False)
        with self.assertRaises(ValueError):
            check_table_placement("macho", True, True, False)
        with self.assertRaises(ValueError):
            check_table_placement("elf64", True, False, False)
        with self.assertRaises(ValueError):
            check_table_placement("elf64", True, True, False)

    def test_negative_switch_regs(self) -> None:
        with self.assertRaises(ValueError):
            enc_cmp_w_imm(0, 0)
        with self.assertRaises(ValueError):
            enc_cmp_w_imm(0, 4096)
        with self.assertRaises(ValueError):
            enc_cmp_w_imm(31, 4)
        with self.assertRaises(ValueError):
            enc_ldrsw_reg(31, 6, 7)
        with self.assertRaises(ValueError):
            enc_add_reg(8, 31, 10)
        with self.assertRaises(ValueError):
            enc_br(31)
        with self.assertRaises(ValueError):
            enc_bcond(15, 8)
        with self.assertRaises(ValueError):
            invert_cond(15)
        with self.assertRaises(ValueError):
            check_jump_regs(1, 1, 2)
        with self.assertRaises(ValueError):
            check_jump_regs(16, 0, 31)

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
