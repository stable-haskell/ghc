#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 39 Slot 10A (Class M): AArch64 direct-NCG ABI/NEON triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 5 dual ABI
split and NEON shuffle encoders (``native-hs/codegen/AArch64NcgAbiOps.hs``,
``native-hs/codegen/AArch64NcgSlice5Check.hs``):

* regression: exact binary instruction words (``TBL`` lengths 1-4,
  ``ZIP1``/``UZP1``, ``EXT`` indices 0/3/15, ``UMULL``/``SMULL`` across
  8H/4S/2D), the ``va_list`` field offsets, the Mach-O/ELF magic numbers
  and the Apple-ARM64 versus AAPCS64 profile names, plus a byte-for-byte
  differential check of the canonical blob emitted by the strict Haskell
  binary against this file's independent Python oracle. Every golden
  below was transcribed from the Apple/LLVM toolchain (``clang -arch
  arm64`` + ``otool``) output, not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (hi vector registers, ``EXT`` index limits, Darwin
  tight packing versus ELF64 8-byte slots, variadic-area layouts, the
  32-byte ``va_list`` save area, simulated shuffle execution, Mach-O and
  ELF64 header classification, the Apple/LLVM toolchain disassembly and
  the live ``clang``-linked executable whose output must equal the
  independent simulation oracle, plus ELF ``.rodata``-style header
  cross-checks when installed).
* negative (-): corrupt, out-of-range, misaligned and illegal inputs
  fail closed deterministically -- touching reserved ``x18`` under the
  Darwin profile, unaligned ELF64 8-byte stack slots versus packed
  Darwin offsets, invalid ``EXT`` indices (``>= 16`` in 128-bit ``Q``
  mode), out-of-range ``TBL`` lengths (``len > 3``), 64-bit ``D`` forms
  the slice never emits, bad vector registers, malformed simulator
  vectors, out-of-range widening lanes, wrong ``va_list`` sizes, and
  corrupt Mach-O versus ELF64 object headers (truncated, unknown magic,
  ELF32 class, big-endian data), plus truncated/trailing-byte blobs
  refused with a clean ``VERIFY-REJECT`` (never a crash or silent
  miscompilation).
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
CHECK_MAIN = CODEGEN / "AArch64NcgSlice5Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice5-pytest"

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

MAGIC = b"AARCH645"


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


def check_q128(w128: bool, what: str) -> int:
    if not w128:
        raise ValueError("%s: 64-bit D form is not emitted by the NCG" % what)
    return 1


def check_vec_reg(r: int, what: str) -> int:
    if not 0 <= r <= 31:
        raise ValueError("%s: vector register out of range" % what)
    return r


def check_tbl_len(extra: int) -> int:
    if not 0 <= extra <= 3:
        raise ValueError("TBL: length out of range (want 0..3)")
    return extra


def check_ext_index(idx: int) -> int:
    if not 0 <= idx <= 15:
        raise ValueError("EXT: index out of range (want 0..15 in Q mode)")
    return idx


def enc_tbl(w128: bool, vd: int, vn: int, vm: int, extra: int) -> int:
    q = check_q128(w128, "TBL")
    for r in (vd, vn, vm):
        check_vec_reg(r, "TBL")
    length = check_tbl_len(extra)
    return (q << 30) | (0x0E << 24) | (vm << 16) | (length << 13) | (vn << 5) | vd


def enc_zip1(w128: bool, vd: int, vn: int, vm: int) -> int:
    q = check_q128(w128, "ZIP1")
    for r in (vd, vn, vm):
        check_vec_reg(r, "ZIP1")
    return (q << 30) | (0x0E << 24) | (vm << 16) | (0x0E << 10) | (vn << 5) | vd


def enc_uzp1(w128: bool, vd: int, vn: int, vm: int) -> int:
    q = check_q128(w128, "UZP1")
    for r in (vd, vn, vm):
        check_vec_reg(r, "UZP1")
    return (q << 30) | (0x0E << 24) | (vm << 16) | (0x06 << 10) | (vn << 5) | vd


def enc_ext(w128: bool, vd: int, vn: int, vm: int, idx: int) -> int:
    q = check_q128(w128, "EXT")
    for r in (vd, vn, vm):
        check_vec_reg(r, "EXT")
    i = check_ext_index(idx)
    return (q << 30) | (0x2E << 24) | (vm << 16) | (i << 11) | (vn << 5) | vd


WIDEN_ESZ = {"b": 0, "h": 1, "s": 2}


def enc_mull(unsigned: bool, size: str, vd: int, vn: int, vm: int) -> int:
    if size not in WIDEN_ESZ:
        raise ValueError("MULL: unknown widening size")
    for r in (vd, vn, vm):
        check_vec_reg(r, "MULL")
    u = 1 if unsigned else 0
    return (
        (u << 29)
        | (0x0E << 24)
        | (WIDEN_ESZ[size] << 22)
        | (1 << 21)
        | (vm << 16)
        | (0x30 << 10)
        | (vn << 5)
        | vd
    )


PLAT_REG = 18


def check_x18_use(profile: str, r: int) -> int:
    if profile == "darwin" and r == PLAT_REG:
        raise ValueError("abi: x18 is the Darwin platform register")
    if profile not in ("darwin", "elf64"):
        raise ValueError("abi: unknown profile")
    return r


def check_arg_size(n: int) -> int:
    if n not in (1, 2, 4, 8):
        raise ValueError("abi: argument size is not 1, 2, 4 or 8 bytes")
    return n


def darwin_slot_bytes(n: int) -> int:
    return check_arg_size(n)


def elf_slot_bytes(n: int) -> int:
    check_arg_size(n)
    return 8


def stack_slot_bytes(profile: str, n: int) -> int:
    if profile == "darwin":
        return darwin_slot_bytes(n)
    if profile == "elf64":
        return elf_slot_bytes(n)
    raise ValueError("abi: unknown profile")


def check_stack_offset(profile: str, off: int, n: int) -> int:
    check_arg_size(n)
    if off < 0:
        raise ValueError("abi-offset: stack offset is negative")
    align = min(n, 8) if profile == "darwin" else 8
    if profile not in ("darwin", "elf64"):
        raise ValueError("abi: unknown profile")
    if off % align != 0:
        raise ValueError("abi-offset: violates the profile alignment rule")
    return off


def layout_variadic_area(profile: str, sizes: list[int]) -> list[tuple[int, int]]:
    out: list[tuple[int, int]] = []
    off = 0
    for n in sizes:
        slot = stack_slot_bytes(profile, n)
        check_stack_offset(profile, off, n)
        out.append((off, n))
        off += slot
    return out


def variadic_area_bytes(profile: str, sizes: list[int]) -> int:
    return sum(stack_slot_bytes(profile, n) for _, n in layout_variadic_area(profile, sizes))


VA_LIST_BYTES = 32
VA_FIELD_OFF = {"stack": 0, "gr_top": 8, "vr_top": 16, "gr_offs": 24, "vr_offs": 28}
VA_FIELD_SIZE = {"stack": 8, "gr_top": 8, "vr_top": 8, "gr_offs": 4, "vr_offs": 4}


def check_va_list_size(n: int) -> int:
    if n != VA_LIST_BYTES:
        raise ValueError("abi: va_list save area is not 32 bytes")
    return n


def check_vec16(xs: list[int], what: str) -> list[int]:
    if len(xs) != 16 or any(not 0 <= b <= 255 for b in xs):
        raise ValueError("%s: vector is not 16 bytes" % what)
    return xs


def sim_tbl(tables: list[list[int]], index: list[int]) -> list[int]:
    if not 1 <= len(tables) <= 4:
        raise ValueError("sim-TBL: want 1..4 table registers")
    tab = [check_vec16(t, "sim-TBL") for t in tables]
    idx = check_vec16(index, "sim-TBL")
    flat = [b for t in tab for b in t]
    bound = 16 * len(tab)
    return [flat[i] if i < bound else 0 for i in idx]


def sim_zip1(a: list[int], b: list[int]) -> list[int]:
    x, y = check_vec16(a, "sim-ZIP1"), check_vec16(b, "sim-ZIP1")
    out: list[int] = []
    for p, q in zip(x[:8], y[:8]):
        out += [p, q]
    return out


def sim_uzp1(a: list[int], b: list[int]) -> list[int]:
    x, y = check_vec16(a, "sim-UZP1"), check_vec16(b, "sim-UZP1")
    return x[::2] + y[::2]


def sim_ext(a: list[int], b: list[int], idx: int) -> list[int]:
    x, y = check_vec16(a, "sim-EXT"), check_vec16(b, "sim-EXT")
    check_ext_index(idx)
    return (x + y)[idx : idx + 16]


def sim_widen_mul(signed: bool, xs: list[int], ys: list[int]) -> list[int]:
    if len(xs) != len(ys):
        raise ValueError("sim-MULL: lane count mismatch")
    if not xs:
        raise ValueError("sim-MULL: empty lane list")
    lo, hi = (-128, 127) if signed else (0, 255)
    for v in xs + ys:
        if not lo <= v <= hi:
            raise ValueError("sim-MULL: lane out of 8-bit range")
    return [p * q for p, q in zip(xs, ys)]


MACHO_MAGIC64 = 0xFEEDFACF
ELF_MAGIC = b"\x7fELF"


def classify_header(buf: bytes) -> str:
    if len(buf) < 6:
        raise ValueError("header: truncated object header")
    (magic,) = struct.unpack_from("<I", buf, 0)
    if magic == MACHO_MAGIC64:
        return "macho"
    if bytes(buf[:4]) == ELF_MAGIC:
        if buf[4] != 2:
            raise ValueError("header: ELF is not 64-bit (class /= 2)")
        if buf[5] != 1:
            raise ValueError("header: ELF is not little-endian (data /= 1)")
        return "elf64"
    raise ValueError("header: unknown object magic")


VEC_A = list(range(16))
VEC_B = list(range(16, 32))

GOOD_WORDS = [
    enc_tbl(True, 0, 1, 2, 0),
    enc_tbl(True, 0, 1, 3, 1),
    enc_tbl(True, 0, 1, 4, 2),
    enc_tbl(True, 0, 1, 5, 3),
    enc_zip1(True, 0, 1, 2),
    enc_uzp1(True, 0, 1, 2),
    enc_ext(True, 0, 1, 2, 3),
    enc_ext(True, 0, 1, 2, 0),
    enc_ext(True, 0, 1, 2, 15),
    enc_mull(True, "b", 0, 1, 2),
    enc_mull(False, "b", 3, 4, 5),
    enc_mull(True, "h", 6, 7, 8),
    enc_mull(False, "h", 9, 10, 11),
    enc_mull(True, "s", 12, 13, 14),
    enc_mull(False, "s", 15, 16, 17),
]

# Reference instruction stream for the Apple toolchain cross-check.
REF_ASM = """    .text
    .globl sliceref5
    .p2align 2
sliceref5:
    tbl v0.16b, {v1.16b}, v2.16b
    tbl v0.16b, {v1.16b, v2.16b}, v3.16b
    tbl v0.16b, {v1.16b, v2.16b, v3.16b}, v4.16b
    tbl v0.16b, {v1.16b-v4.16b}, v5.16b
    zip1 v0.16b, v1.16b, v2.16b
    uzp1 v0.16b, v1.16b, v2.16b
    ext v0.16b, v1.16b, v2.16b, #3
    ext v0.16b, v1.16b, v2.16b, #0
    ext v0.16b, v1.16b, v2.16b, #15
    umull v0.8h, v1.8b, v2.8b
    smull v3.8h, v4.8b, v5.8b
    umull v6.4s, v7.4h, v8.4h
    smull v9.4s, v10.4h, v11.4h
    umull v12.2d, v13.2s, v14.2s
    smull v15.2d, v16.2s, v17.2s
    tbl v30.16b, {v31.16b, v0.16b, v1.16b, v2.16b}, v29.16b
    zip1 v31.16b, v30.16b, v29.16b
    ext v31.16b, v30.16b, v29.16b, #15
    umull v30.2d, v31.2s, v29.2s
    ret
"""
REF_WORDS = [
    0x4E020020, 0x4E032020, 0x4E044020, 0x4E056020,
    0x4E023820, 0x4E021820, 0x6E021820, 0x6E020020,
    0x6E027820, 0x2E22C020, 0x0E25C083, 0x2E68C0E6,
    0x0E6BC149, 0x2EAEC1AC, 0x0EB1C20F, 0x4E1D63FE,
    0x4E1D3BDF, 0x6E1D7BDF, 0x2EBDC3FE, 0xD65F03C0,
]
REF_MNEMONICS = [
    "tbl", "tbl", "tbl", "tbl", "zip1", "uzp1", "ext", "ext",
    "ext", "umull", "smull", "umull", "smull", "umull", "smull",
    "tbl", "zip1", "ext", "umull", "ret",
]

# Live link-and-run fixtures: three tiny AAPCS64 leaf functions plus a C
# driver; the executable's stdout must equal the simulation oracle.
LIVE_ASM = """    .text
    .globl _neon_zip16
    .p2align 2
_neon_zip16:
    ld1 {v0.16b}, [x0]
    ld1 {v1.16b}, [x1]
    zip1 v0.16b, v0.16b, v1.16b
    st1 {v0.16b}, [x2]
    ret
    .globl _neon_ext16
    .p2align 2
_neon_ext16:
    ld1 {v0.16b}, [x0]
    ld1 {v1.16b}, [x1]
    ext v0.16b, v0.16b, v1.16b, #5
    st1 {v0.16b}, [x2]
    ret
    .globl _neon_tbl16
    .p2align 2
_neon_tbl16:
    ld1 {v0.16b}, [x0]
    ld1 {v1.16b}, [x1]
    tbl v0.16b, {v0.16b}, v1.16b
    st1 {v0.16b}, [x2]
    ret
"""
LIVE_C = """#include <stdint.h>
#include <stdio.h>
void neon_zip16(const uint8_t*, const uint8_t*, uint8_t*);
void neon_ext16(const uint8_t*, const uint8_t*, uint8_t*);
void neon_tbl16(const uint8_t*, const uint8_t*, uint8_t*);
int main(void) {
  uint8_t a[16], b[16], o[16];
  uint8_t idx[16] = {0,1,15,16,255,5,6,7,8,9,10,11,12,13,14,2};
  for (int i = 0; i < 16; i++) { a[i] = (uint8_t)i; b[i] = (uint8_t)(16 + i); }
  neon_zip16(a, b, o);
  for (int i = 0; i < 16; i++) printf("%02x", o[i]);
  printf("\\n");
  neon_ext16(a, b, o);
  for (int i = 0; i < 16; i++) printf("%02x", o[i]);
  printf("\\n");
  neon_tbl16(a, idx, o);
  for (int i = 0; i < 16; i++) printf("%02x", o[i]);
  printf("\\n");
  return 0;
}
"""

LIVE_IDX = [0, 1, 15, 16, 255, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 2]


def hexline(xs: list[int]) -> str:
    return "".join("%02x" % b for b in xs)


class AArch64NcgSlice5Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice5-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice5-check"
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
        # The regression leg: the exact failing-first word goldens (the
        # widening group carries no Q bit -- bit 30 stays clear -- caught
        # during development) now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_tbl_goldens(self) -> None:
        self.assertEqual(enc_tbl(True, 0, 1, 2, 0), 0x4E020020)
        self.assertEqual(enc_tbl(True, 0, 1, 3, 1), 0x4E032020)
        self.assertEqual(enc_tbl(True, 0, 1, 4, 2), 0x4E044020)
        self.assertEqual(enc_tbl(True, 0, 1, 5, 3), 0x4E056020)

    def test_regression_shuffle_goldens(self) -> None:
        self.assertEqual(enc_zip1(True, 0, 1, 2), 0x4E023820)
        self.assertEqual(enc_uzp1(True, 0, 1, 2), 0x4E021820)
        self.assertEqual(enc_ext(True, 0, 1, 2, 3), 0x6E021820)
        self.assertEqual(enc_ext(True, 0, 1, 2, 0), 0x6E020020)
        self.assertEqual(enc_ext(True, 0, 1, 2, 15), 0x6E027820)

    def test_regression_mull_goldens(self) -> None:
        self.assertEqual(enc_mull(True, "b", 0, 1, 2), 0x2E22C020)
        self.assertEqual(enc_mull(False, "b", 3, 4, 5), 0x0E25C083)
        self.assertEqual(enc_mull(True, "h", 6, 7, 8), 0x2E68C0E6)
        self.assertEqual(enc_mull(False, "h", 9, 10, 11), 0x0E6BC149)
        self.assertEqual(enc_mull(True, "s", 12, 13, 14), 0x2EAEC1AC)
        self.assertEqual(enc_mull(False, "s", 15, 16, 17), 0x0EB1C20F)

    def test_regression_abi_goldens(self) -> None:
        self.assertEqual(MACHO_MAGIC64, 0xFEEDFACF)
        self.assertEqual(ELF_MAGIC, b"\x7fELF")
        self.assertEqual(VA_LIST_BYTES, 32)
        self.assertEqual(
            VA_FIELD_OFF,
            {"stack": 0, "gr_top": 8, "vr_top": 16, "gr_offs": 24, "vr_offs": 28},
        )
        self.assertEqual(
            VA_FIELD_SIZE,
            {"stack": 8, "gr_top": 8, "vr_top": 8, "gr_offs": 4, "vr_offs": 4},
        )
        self.assertEqual(PLAT_REG, 18)

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(self.blob_words(data), GOOD_WORDS)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_hi_registers(self) -> None:
        self.assertEqual(enc_tbl(True, 30, 31, 29, 3), 0x4E1D63FE)
        self.assertEqual(enc_zip1(True, 31, 30, 29), 0x4E1D3BDF)
        self.assertEqual(enc_uzp1(True, 31, 30, 29), 0x4E1D1BDF)
        self.assertEqual(enc_ext(True, 31, 30, 29, 15), 0x6E1D7BDF)
        self.assertEqual(enc_mull(True, "s", 30, 31, 29), 0x2EBDC3FE)

    def test_positive_range_limits(self) -> None:
        self.assertEqual(enc_ext(True, 0, 1, 2, 0), 0x6E020020)
        self.assertEqual(enc_ext(True, 0, 1, 2, 15), 0x6E027820)
        self.assertEqual(enc_tbl(True, 0, 1, 2, 0), 0x4E020020)
        self.assertEqual(enc_tbl(True, 0, 1, 5, 3), 0x4E056020)
        for w in (
            enc_mull(True, "b", 0, 1, 2),
            enc_mull(False, "b", 3, 4, 5),
            enc_mull(True, "h", 6, 7, 8),
            enc_mull(False, "h", 9, 10, 11),
            enc_mull(True, "s", 12, 13, 14),
            enc_mull(False, "s", 15, 16, 17),
        ):
            self.assertEqual(w & 0x40000000, 0)

    def test_positive_darwin_packing(self) -> None:
        self.assertEqual([darwin_slot_bytes(n) for n in (1, 2, 4, 8)], [1, 2, 4, 8])
        self.assertEqual(check_stack_offset("darwin", 4, 4), 4)
        self.assertEqual(check_stack_offset("darwin", 6, 2), 6)
        self.assertEqual(
            layout_variadic_area("darwin", [1, 1, 2, 4]),
            [(0, 1), (1, 1), (2, 2), (4, 4)],
        )
        self.assertEqual(variadic_area_bytes("darwin", [1, 1, 2, 4]), 8)

    def test_positive_elf_slots(self) -> None:
        self.assertEqual([elf_slot_bytes(n) for n in (1, 2, 4, 8)], [8, 8, 8, 8])
        self.assertEqual(check_stack_offset("elf64", 0, 1), 0)
        self.assertEqual(check_stack_offset("elf64", 8, 4), 8)
        self.assertEqual(
            layout_variadic_area("elf64", [1, 1, 2, 4]),
            [(0, 1), (8, 1), (16, 2), (24, 4)],
        )
        self.assertEqual(variadic_area_bytes("elf64", [1, 1, 2, 4]), 32)

    def test_positive_x18_and_va(self) -> None:
        self.assertEqual(check_x18_use("elf64", 18), 18)
        self.assertEqual(check_x18_use("darwin", 17), 17)
        self.assertEqual(check_x18_use("darwin", 19), 19)
        self.assertEqual(check_va_list_size(32), 32)

    def test_positive_simulated_shuffles(self) -> None:
        self.assertEqual(
            sim_zip1(VEC_A, VEC_B),
            [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23],
        )
        self.assertEqual(
            sim_uzp1(VEC_A, VEC_B),
            [0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 28, 30],
        )
        self.assertEqual(
            sim_ext(VEC_A, VEC_B, 3),
            [3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18],
        )
        self.assertEqual(
            sim_tbl([VEC_A], [0, 1, 15, 16, 255, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 2]),
            [0, 1, 15, 0, 0, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 2],
        )
        self.assertEqual(sim_widen_mul(False, [255, 2], [255, 3]), [65025, 6])
        self.assertEqual(sim_widen_mul(True, [-1, 2], [2, -3]), [-2, -6])

    def test_positive_headers(self) -> None:
        macho = bytes([0xCF, 0xFA, 0xED, 0xFE, 0x0C, 0x00])
        elf = bytes([0x7F, 0x45, 0x4C, 0x46, 0x02, 0x01])
        self.assertEqual(classify_header(macho), "macho")
        self.assertEqual(classify_header(elf), "elf64")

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
        src = self.tmp / "sliceref5.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref5.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        self.assertEqual(self._objdump_words(obj), REF_WORDS)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)

    def test_positive_toolchain_oracle_words(self) -> None:
        # The independent Python oracle re-derives the toolchain words
        # from field layouts: every TBL length, the shuffles, EXT
        # boundaries, all six widening multiplies, and hi registers.
        self.assertEqual(enc_tbl(True, 0, 1, 2, 0), 0x4E020020)
        self.assertEqual(enc_tbl(True, 0, 1, 5, 3), 0x4E056020)
        self.assertEqual(enc_zip1(True, 0, 1, 2), 0x4E023820)
        self.assertEqual(enc_uzp1(True, 0, 1, 2), 0x4E021820)
        self.assertEqual(enc_ext(True, 0, 1, 2, 3), 0x6E021820)
        self.assertEqual(enc_ext(True, 0, 1, 2, 15), 0x6E027820)
        self.assertEqual(enc_mull(True, "s", 12, 13, 14), 0x2EAEC1AC)
        self.assertEqual(enc_mull(True, "s", 30, 31, 29), 0x2EBDC3FE)
        self.assertEqual(enc_tbl(True, 30, 31, 29, 3), 0x4E1D63FE)
        self.assertEqual(enc_ext(True, 31, 30, 29, 15), 0x6E1D7BDF)

    def test_positive_toolchain_macho_header(self) -> None:
        src = self.tmp / "sliceref5.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref5.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        data = obj.read_bytes()
        self.assertEqual(data[:4], bytes([0xCF, 0xFA, 0xED, 0xFE]))
        self.assertEqual(classify_header(data), "macho")

    def test_positive_toolchain_elf_header(self) -> None:
        src = self.tmp / "sliceref5.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref5elf.o"
        self._assemble(src, obj, ["--target=aarch64-linux-gnu"])
        data = obj.read_bytes()
        self.assertEqual(data[:4], b"\x7fELF")
        self.assertEqual(classify_header(data), "elf64")

    def test_positive_toolchain_live_link(self) -> None:
        # Live clang link & run: the executable's stdout must equal the
        # independent simulation oracle for zip1/ext/tbl.
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        asm = self.tmp / "live5.s"
        asm.write_text(LIVE_ASM)
        drv = self.tmp / "live5.c"
        drv.write_text(LIVE_C)
        exe = self.tmp / "live5"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(asm), str(drv), "-o", str(exe)],
            capture_output=True,
            text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = proc.stdout.splitlines()
        self.assertEqual(len(lines), 3)
        self.assertEqual(lines[0], hexline(sim_zip1(VEC_A, VEC_B)))
        self.assertEqual(lines[1], hexline(sim_ext(VEC_A, VEC_B, 5)))
        self.assertEqual(lines[2], hexline(sim_tbl([VEC_A], LIVE_IDX)))
        self.assertEqual(lines[0], "00100111021203130414051506160717")
        self.assertEqual(lines[1], "05060708090a0b0c0d0e0f1011121314")
        self.assertEqual(lines[2], "00010f000005060708090a0b0c0d0e02")

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_x18_darwin(self) -> None:
        with self.assertRaises(ValueError):
            check_x18_use("darwin", 18)
        with self.assertRaises(ValueError):
            check_x18_use("o32", 18)

    def test_negative_stack_slots(self) -> None:
        with self.assertRaises(ValueError):
            check_stack_offset("elf64", 4, 4)
        with self.assertRaises(ValueError):
            check_stack_offset("elf64", 1, 1)
        with self.assertRaises(ValueError):
            check_stack_offset("elf64", 4, 1)
        with self.assertRaises(ValueError):
            check_stack_offset("darwin", -8, 8)
        with self.assertRaises(ValueError):
            darwin_slot_bytes(3)
        with self.assertRaises(ValueError):
            elf_slot_bytes(16)
        with self.assertRaises(ValueError):
            layout_variadic_area("darwin", [1, 2])

    def test_negative_ext_index(self) -> None:
        with self.assertRaises(ValueError):
            enc_ext(True, 0, 1, 2, 16)
        with self.assertRaises(ValueError):
            enc_ext(True, 0, 1, 2, -1)
        with self.assertRaises(ValueError):
            sim_ext(VEC_A, VEC_B, 16)

    def test_negative_tbl_len(self) -> None:
        with self.assertRaises(ValueError):
            enc_tbl(True, 0, 1, 2, 4)
        with self.assertRaises(ValueError):
            enc_tbl(True, 0, 1, 2, -1)
        with self.assertRaises(ValueError):
            sim_tbl([VEC_A] * 5, VEC_A)
        with self.assertRaises(ValueError):
            sim_tbl([], VEC_A)

    def test_negative_narrow_forms(self) -> None:
        with self.assertRaises(ValueError):
            enc_tbl(False, 0, 1, 2, 0)
        with self.assertRaises(ValueError):
            enc_zip1(False, 0, 1, 2)
        with self.assertRaises(ValueError):
            enc_uzp1(False, 0, 1, 2)
        with self.assertRaises(ValueError):
            enc_ext(False, 0, 1, 2, 3)

    def test_negative_regs_and_vecs(self) -> None:
        with self.assertRaises(ValueError):
            enc_zip1(True, 32, 1, 2)
        with self.assertRaises(ValueError):
            enc_mull(True, "b", 0, 1, 32)
        with self.assertRaises(ValueError):
            enc_mull(True, "x", 0, 1, 2)
        with self.assertRaises(ValueError):
            sim_zip1([0, 1], VEC_B)
        with self.assertRaises(ValueError):
            sim_uzp1(VEC_A, VEC_A + [0])
        with self.assertRaises(ValueError):
            sim_widen_mul(False, [256], [1])
        with self.assertRaises(ValueError):
            sim_widen_mul(True, [128], [1])
        with self.assertRaises(ValueError):
            sim_widen_mul(False, [1, 2], [1])
        with self.assertRaises(ValueError):
            sim_widen_mul(False, [], [])
        with self.assertRaises(ValueError):
            check_va_list_size(24)

    def test_negative_headers(self) -> None:
        with self.assertRaises(ValueError):
            classify_header(bytes([0xCF, 0xFA, 0xED]))
        with self.assertRaises(ValueError):
            classify_header(bytes([0x00, 0x01, 0x02, 0x03, 0x04, 0x05]))
        with self.assertRaises(ValueError):
            classify_header(bytes([0x7F, 0x45, 0x4C, 0x46, 0x01, 0x01]))
        with self.assertRaises(ValueError):
            classify_header(bytes([0x7F, 0x45, 0x4C, 0x46, 0x02, 0x02]))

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
