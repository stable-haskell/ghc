#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 42 Slot 10A (Class M): AArch64 direct-NCG Slice 7 triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 7 Darwin/ELF
thread-local storage, long-branch veneer islands and ``LC_FUNCTION_STARTS``
tables (``native-hs/codegen/AArch64NcgTlsVeneer.hs``,
``native-hs/codegen/AArch64NcgSlice7Check.hs``):

* regression: exact binary instruction words (the ``ADRP x16``/``ADD``/
  ``BR x16`` veneer islands in low and hi scratch registers, the ``BR x17``
  tail word), the Mach-O TLV relocation numbers (8/9/10), the
  ``S_THREAD_LOCAL_*`` section types, the ELF64 TLSDESC relocation numbers
  (562/563/564/569), the ``+-128MB`` branch limit, and a byte-for-byte
  differential check of the canonical blob emitted by the strict Haskell
  binary against this file's independent Python oracle. Every golden below
  was transcribed from the Apple/LLVM toolchain (``clang -arch arm64`` +
  ``otool``/``llvm-objdump``) output, not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (max/min direct ``BL`` displacements, the ``+-128MB`` edge needing
  a veneer, identity islands, empty/single-entry function-starts tables
  with zero padding exactly as the linker emits, full-width ULEB128,
  TLV descriptor and alignment acceptance, plus the Apple/LLVM toolchain
  disassembly, ELF64 ``.tdata``/``.tbss`` TLSDESC relocations, Mach-O
  ``__thread_vars`` section dumps, ``LC_FUNCTION_STARTS`` decoding against
  ``llvm-objdump --function-starts``, and the live ``clang``-linked
  executables whose outputs must equal the independent oracles), plus ELF
  TLSDESC legs when the ``aarch64-linux-gnu`` target assembles.
* negative (-): corrupt, out-of-range, misaligned and illegal inputs fail
  closed deterministically -- out-of-range ``BL`` (``>= 128MB``) without a
  veneer, unreachable veneer islands, illegal non-x16/x17 scratch clobber
  (including ``x30``/``x29``/``SP``), corrupted ``TLVPPAGE`` versus
  ``TLVPPAGEOFF12`` section mismatches, non-monotonic ``LC_FUNCTION_STARTS``
  deltas, truncated descriptors, ``__thread_data`` alignment below 8,
  zero-terminated overrun with trailing garbage -- plus truncated/trailing-
  byte blobs refused with a clean ``VERIFY-REJECT`` (never a crash or
  silent miscompilation).
"""

from __future__ import annotations

import os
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
CHECK_MAIN = CODEGEN / "AArch64NcgSlice7Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice7-pytest"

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

MAGIC = b"AARCH647"

BRANCH26_LIMIT = 134217728
PAGE_DELTA_MIN = -1048576
PAGE_DELTA_MAX = 1048575

MACHO_TLVP_PAGE21 = 8
MACHO_TLVP_PAGEOFF12 = 9
MACHO_ADDEND = 10

ELF_TLSDESC_ADR_PAGE21 = 562
ELF_TLSDESC_LD64_LO12 = 563
ELF_TLSDESC_ADD_LO12 = 564
ELF_TLSDESC_CALL = 569

ELF_ADR_PREL_PG_HI21 = 275
ELF_ADD_ABS_LO12_NC = 277

GOOD_WORDS = [
    0x90091A30, 0x9119E210, 0xD61F0200,
    0xD00055D1, 0x9137BE31, 0xD61F0220,
    0xD61F0220,
]

GOOD_ENTRIES = [0x1000, 0x1020, 0x2000]
GOOD_FS_BYTES = bytes([0x80, 0x20, 0x20, 0xE0, 0x1F, 0x00])

TLS_C = """\
__thread int tls_var = 42;
int get_tls(void) { return tls_var; }
"""

TLS_MAIN_C = """\
__thread int tls_var = 42;
int main(void) { return tls_var == 42 ? 0 : 1; }
"""

VENEER_ASM = """\
    .text
    .globl _veneer_probe
    .p2align 2
_veneer_probe:
    adrp x16, _veneer_target@PAGE
    add x16, x16, _veneer_target@PAGEOFF
    br x16
    .space 0x234000
    .p2align 2
_veneer_target:
    ret
"""

VENEER_ELF_ASM = """\
    .text
    .globl veneer_probe
    .p2align 2
    .type veneer_probe, %function
veneer_probe:
    adrp x16, veneer_target
    add x16, x16, :lo12:veneer_target
    br x16
    .space 0x234000
    .p2align 2
veneer_target:
    ret
    .size veneer_probe, .-veneer_probe
"""

LIVE_VENEER_ASM = """\
    .text
    .globl _main
    .p2align 2
_main:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
    bl _island
    ldp x29, x30, [sp], #16
    ret
_island:
    adrp x16, _addend@PAGE
    add x16, x16, _addend@PAGEOFF
    br x16
_addend:
    mov w0, #7
    ret
"""

FS_C = """\
int first_fn(void) { return 1; }
int second_fn(void) { return 2; }
int main(void) { return first_fn() + second_fn() - 3; }
"""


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


def enc_adrp(rd: int, place: int, target: int) -> int:
    if not 0 <= rd <= 30:
        raise ValueError("ADRP: Rd=31 (XZR/SP) is reserved")
    pd = (target >> 12) - (place >> 12)
    if not PAGE_DELTA_MIN <= pd <= PAGE_DELTA_MAX:
        raise ValueError("Page21: range overflow (+/-4 GB)")
    imm = pd & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def enc_add_imm(rd: int, rn: int, imm12: int) -> int:
    if imm12 > 4095 or imm12 < 0:
        raise ValueError("ADD: imm12 out of range")
    return 0x91000000 | ((imm12 & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rd & 0x1F)


def enc_ldr_u64(rt: int, rn: int, off: int) -> int:
    if rt == 31:
        raise ValueError("LDR: Rt=31 (XZR) is reserved")
    if off % 8 != 0:
        raise ValueError("LDR: offset not 8-aligned")
    scaled = off // 8
    if scaled > 4095:
        raise ValueError("LDR: offset out of range")
    return 0xF9400000 | ((scaled & 0xFFF) << 10) | ((rn & 0x1F) << 5) | rt


def enc_br(rn: int) -> int:
    if rn == 31:
        raise ValueError("BR: Rn=31 (XZR/SP) is reserved")
    return 0xD61F0000 | ((rn & 0x1F) << 5)


def check_veneer_scratch(rd: int) -> None:
    if rd not in (16, 17):
        raise ValueError("veneer: scratch must be x16/x17 (IP0/IP1)")


def emit_veneer(scratch: int, island: int, target: int) -> list[int]:
    check_veneer_scratch(scratch)
    adrp = enc_adrp(scratch, island, target)
    add = enc_add_imm(scratch, scratch, target & 0xFFF)
    return [adrp, add, enc_br(scratch)]


def needs_veneer(place: int, target: int) -> bool:
    d = target - place
    return d < -BRANCH26_LIMIT or d >= BRANCH26_LIMIT


def plan_branch(place: int, target: int, island: int | None) -> str | int:
    if not needs_veneer(place, target):
        return "direct"
    if island is None:
        raise ValueError("veneer: BL out of range (+-128MB) with no island")
    pd_site = (island >> 12) - (place >> 12)
    if not PAGE_DELTA_MIN <= pd_site <= PAGE_DELTA_MAX:
        raise ValueError("veneer: island out of ADRP range of call site")
    pd_target = (target >> 12) - (island >> 12)
    if not PAGE_DELTA_MIN <= pd_target <= PAGE_DELTA_MAX:
        raise ValueError("veneer: target out of ADRP range of island")
    return island


def check_tlv_desc(bootstrap: str, spare: int, init: int) -> None:
    if bootstrap != "_tlv_bootstrap":
        raise ValueError("TLV: descriptor must reference _tlv_bootstrap")
    if spare != 0:
        raise ValueError("TLV: descriptor spare word must be zero")
    if init == 0:
        raise ValueError("TLV: descriptor init pointer must be nonzero")


def parse_tlv_desc(data: bytes) -> tuple[int, int, int]:
    if len(data) < 24:
        raise ValueError("TLV: truncated descriptor")
    boot, spare, init = struct.unpack_from("<QQQ", data, 0)
    check_tlv_desc("_tlv_bootstrap", spare, init)
    return boot, spare, init


def check_thread_data_align(align_bytes: int) -> None:
    if align_bytes < 8:
        raise ValueError("TLS: __thread_data alignment must be at least 8")


_TLV_SECTIONS = {
    "__thread_data": 0x11,
    "__thread_bss": 0x12,
    "__thread_vars": 0x13,
}


def check_tlv_section_type(sec: str, want: int) -> None:
    if _TLV_SECTIONS.get(sec) != want:
        raise ValueError("TLS: section/type mismatch")


def check_tlvp_pair(
    place: int, slot: int, rd: int, adrp: int, ldr: int,
    rel_page: int, rel_off: int,
) -> None:
    if adrp != enc_adrp(rd, place, slot):
        raise ValueError("TLV: ADRP word mismatch")
    if ldr != enc_ldr_u64(rd, rd, slot & 0xFFF):
        raise ValueError("TLV: LDR word mismatch")
    if rel_page != MACHO_TLVP_PAGE21:
        raise ValueError("TLV: ADRP site needs ARM64_RELOC_TLVP_LOAD_PAGE21")
    if rel_off != MACHO_TLVP_PAGEOFF12:
        raise ValueError("TLV: LDR site needs ARM64_RELOC_TLVP_LOAD_PAGEOFF12")


def check_tlsdesc_seq(r_adrp: int, r_ldr: int, r_add: int, r_call: int) -> None:
    if r_adrp != ELF_TLSDESC_ADR_PAGE21:
        raise ValueError("TLSDESC: ADRP site needs R_AARCH64_TLSDESC_ADR_PAGE21")
    if r_ldr != ELF_TLSDESC_LD64_LO12:
        raise ValueError("TLSDESC: LDR site needs R_AARCH64_TLSDESC_LD64_LO12")
    if r_add != ELF_TLSDESC_ADD_LO12:
        raise ValueError("TLSDESC: ADD site needs R_AARCH64_TLSDESC_ADD_LO12")
    if r_call != ELF_TLSDESC_CALL:
        raise ValueError("TLSDESC: BLR site needs R_AARCH64_TLSDESC_CALL")


def enc_uleb(v: int) -> bytes:
    if v < 0 or v > 0xFFFFFFFFFFFFFFFF:
        raise ValueError("uleb128: value out of 64-bit range")
    out = bytearray()
    while True:
        byte = v & 0x7F
        v >>= 7
        if v:
            out.append(byte | 0x80)
        else:
            out.append(byte)
            break
    return bytes(out)


def dec_uleb(data: bytes, pos: int = 0) -> tuple[int, int]:
    shift = 0
    value = 0
    while True:
        if pos >= len(data):
            raise ValueError("uleb128: truncated continuation")
        if shift >= 70:
            raise ValueError("uleb128: overflow past 64 bits")
        byte = data[pos]
        pos += 1
        value |= (byte & 0x7F) << shift
        shift += 7
        if not byte & 0x80:
            return value, pos


def encode_function_starts(addrs: list[int]) -> bytes:
    for prev, cur in zip(addrs, addrs[1:]):
        if cur <= prev:
            raise ValueError("function-starts: entries must be strictly increasing")
    out = bytearray()
    prev = 0
    for addr in addrs:
        out += enc_uleb(addr - prev)
        prev = addr
    out.append(0)
    return bytes(out)


def decode_function_starts(data: bytes) -> list[int]:
    deltas: list[int] = []
    pos = 0
    terminated = False
    while pos < len(data):
        value, pos = dec_uleb(data, pos)
        if value == 0:
            terminated = True
            break
        deltas.append(value)
    if not terminated:
        raise ValueError("function-starts: missing zero terminator (overrun)")
    if any(b != 0 for b in data[pos:]):
        raise ValueError("function-starts: nonzero trailing bytes")
    addrs: list[int] = []
    acc = 0
    for delta in deltas:
        acc += delta
        addrs.append(acc)
    return addrs


class AArch64NcgSlice7Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice7-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice7-check"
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
        # The regression leg: the exact failing-first veneer goldens (the
        # x17 page arithmetic and the consumed-terminator decode) now pass
        # in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_veneer_goldens(self) -> None:
        self.assertEqual(
            emit_veneer(16, 0x1000, 0x12345678),
            [0x90091A30, 0x9119E210, 0xD61F0200],
        )
        self.assertEqual(
            emit_veneer(17, 0x2000, 0x00ABCDEF),
            [0xD00055D1, 0x9137BE31, 0xD61F0220],
        )
        self.assertEqual(enc_br(17), 0xD61F0220)

    def test_regression_reloc_and_section_numbers(self) -> None:
        self.assertEqual(
            (MACHO_TLVP_PAGE21, MACHO_TLVP_PAGEOFF12, MACHO_ADDEND), (8, 9, 10)
        )
        self.assertEqual(
            (
                _TLV_SECTIONS["__thread_data"],
                _TLV_SECTIONS["__thread_bss"],
                _TLV_SECTIONS["__thread_vars"],
            ),
            (0x11, 0x12, 0x13),
        )
        self.assertEqual(
            (
                ELF_TLSDESC_ADR_PAGE21,
                ELF_TLSDESC_LD64_LO12,
                ELF_TLSDESC_ADD_LO12,
                ELF_TLSDESC_CALL,
            ),
            (562, 563, 564, 569),
        )
        self.assertEqual(BRANCH26_LIMIT, 134217728)

    def test_regression_function_starts_goldens(self) -> None:
        self.assertEqual(encode_function_starts(GOOD_ENTRIES), GOOD_FS_BYTES)
        self.assertEqual(decode_function_starts(GOOD_FS_BYTES), GOOD_ENTRIES)
        self.assertEqual(
            encode_function_starts([0x410]), bytes([0x90, 0x08, 0x00])
        )

    def test_regression_tlvp_pair_golden(self) -> None:
        check_tlvp_pair(0x1000, 0x2000, 0, 0xB0000000, 0xF9400000, 8, 9)
        check_tlv_desc("_tlv_bootstrap", 0, 0x24)
        check_thread_data_align(8)
        check_tlv_section_type("__thread_vars", 0x13)
        check_tlsdesc_seq(562, 563, 564, 569)

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(self.blob_words(data), GOOD_WORDS)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_branch_boundaries(self) -> None:
        self.assertEqual(plan_branch(0, 134217727, None), "direct")
        self.assertEqual(plan_branch(134217728, 0, None), "direct")
        self.assertTrue(needs_veneer(0, 134217728))
        self.assertTrue(needs_veneer(0, 134217728 + 4))
        self.assertFalse(needs_veneer(134217728, 0))
        self.assertEqual(plan_branch(0, 128 * 1024 * 1024, 0x1000), 0x1000)
        self.assertEqual(
            plan_branch(0, 134217728 + 4, 0x10000), 0x10000
        )

    def test_positive_identity_island(self) -> None:
        self.assertEqual(
            emit_veneer(17, 0x4000, 0x4000),
            [0x90000011, 0x91000231, 0xD61F0220],
        )

    def test_positive_function_starts_shapes(self) -> None:
        self.assertEqual(encode_function_starts([]), b"\x00")
        one = encode_function_starts([0x410])
        self.assertEqual(decode_function_starts(one + b"\x00" * 5), [0x410])
        self.assertEqual(enc_uleb(0), b"\x00")
        big = enc_uleb(0xFFFFFFFFFFFFFFFF)
        self.assertEqual(
            big,
            bytes([0xFF] * 9 + [0x01]),
        )
        value, pos = dec_uleb(big)
        self.assertEqual((value, pos), (0xFFFFFFFFFFFFFFFF, 10))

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

    def _llvm_objdump(self) -> str:
        found = self._tool(["llvm-objdump"])
        if found is not None:
            return found
        fallback = Path(
            "/Applications/Xcode.app/Contents/Developer/Toolchains/"
            "XcodeDefault.xctoolchain/usr/bin/llvm-objdump"
        )
        if fallback.exists():
            return str(fallback)
        raise unittest.SkipTest("no llvm-objdump available")

    def _assemble(
        self, src: Path, obj: Path, target: list[str], extra: list[str]
    ) -> None:
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, *target, *extra, "-c", str(src), "-o", str(obj)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot assemble: %s" % proc.stderr)
        self.assertTrue(obj.exists())

    @staticmethod
    def _macho_section_bytes(obj: Path, seg: str, sec: str) -> bytes:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-s", seg, sec, str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -s failed")
        out = bytearray()
        for line in proc.stdout.splitlines()[1:]:
            parts = line.split()
            if len(parts) < 2 or not re.fullmatch(r"[0-9a-fA-F]+", parts[0]):
                continue
            for tok in parts[1:]:
                if re.fullmatch(r"[0-9a-fA-F]{2}", tok):
                    out.append(int(tok, 16))
                elif re.fullmatch(r"[0-9a-fA-F]+", tok) and len(tok) % 8 == 0:
                    # otool prints each 4-byte word as 8 hex digits of the
                    # word value; bytes on disk are little-endian.
                    for i in range(0, len(tok), 8):
                        out += struct.pack("<I", int(tok[i : i + 8], 16))
                else:
                    break
        return bytes(out)

    @staticmethod
    def _nm_offsets(exe: Path, *syms: str, base: int) -> tuple[int, ...]:
        proc = subprocess.run(
            ["nm", str(exe)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("nm failed")
        found: dict[str, int] = {}
        for line in proc.stdout.splitlines():
            m = re.fullmatch(r"([0-9a-fA-F]+)\s+\S+\s+(\S+)", line.strip())
            if m and m.group(2) in syms:
                found[m.group(2)] = int(m.group(1), 16) - base
        if any(s not in found for s in syms):
            raise unittest.SkipTest("symbols missing in linked image")
        return tuple(found[s] for s in syms)

    @staticmethod
    def _macho_section_addr(obj: Path, sec: str) -> int:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-lv", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -lv failed")
        lines = proc.stdout.splitlines()
        for i, line in enumerate(lines):
            if line.strip() == "sectname " + sec and i + 1 < len(lines):
                for look in lines[i + 1 : i + 6]:
                    m = re.search(r"addr (0x[0-9a-fA-F]+)", look)
                    if m:
                        return int(m.group(1), 16)
        raise AssertionError("section %s not found in otool -lv" % sec)

    @staticmethod
    def _elf_sections(obj: Path) -> dict[str, bytes]:
        raw = obj.read_bytes()
        if raw[:4] != b"\x7fELF":
            raise AssertionError("not an ELF object")
        (
            _e_type, _e_machine, _e_version, _e_entry, _e_phoff,
            e_shoff, _e_flags, _e_ehsize, _e_phentsize, _e_phnum,
            _e_shentsize, e_shnum, e_shstrndx,
        ) = struct.unpack_from("<HHIQQQIHHHHHH", raw, 16)
        sh = [
            struct.unpack_from("<IIQQQQIIQQ", raw, e_shoff + 64 * i)
            for i in range(e_shnum)
        ]
        sstr = sh[e_shstrndx]
        strtab = raw[sstr[4] : sstr[4] + sstr[5]]

        def name(off: int) -> str:
            end = strtab.index(b"\x00", off)
            return strtab[off:end].decode()

        return {name(s[0]): raw[s[4] : s[4] + s[5]] for s in sh}

    @staticmethod
    def _elf_rela_text(obj: Path) -> list[tuple[int, int, int, int]]:
        raw = obj.read_bytes()
        if raw[:4] != b"\x7fELF":
            raise AssertionError("not an ELF object")
        (
            _e_type, _e_machine, _e_version, _e_entry, _e_phoff,
            e_shoff, _e_flags, _e_ehsize, _e_phentsize, _e_phnum,
            _e_shentsize, e_shnum, e_shstrndx,
        ) = struct.unpack_from("<HHIQQQIHHHHHH", raw, 16)
        sh = [
            struct.unpack_from("<IIQQQQIIQQ", raw, e_shoff + 64 * i)
            for i in range(e_shnum)
        ]
        sstr = sh[e_shstrndx]
        strtab = raw[sstr[4] : sstr[4] + sstr[5]]

        def name(off: int) -> str:
            end = strtab.index(b"\x00", off)
            return strtab[off:end].decode()

        names = [name(s[0]) for s in sh]
        rela = sh[names.index(".rela.text")]
        (_rn, _rt, _rf, _ra, off, size, _link, _info, _al, entsz) = rela
        out = []
        for i in range(size // entsz):
            r_off, r_info, r_add = struct.unpack_from(
                "<QQq", raw, off + i * entsz
            )
            out.append((r_off, r_info & 0xFFFFFFFF, r_info >> 32, r_add))
        return out

    def test_positive_toolchain_macho_tls(self) -> None:
        # Darwin TLS lowering: section types, TLVP relocations and the
        # _tlv_bootstrap reference exactly as clang emits them.
        src = self.tmp / "tls7.c"
        src.write_text(TLS_C)
        obj = self.tmp / "tls7.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-lv", str(obj)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("__thread_data", proc.stdout)
        self.assertIn("S_THREAD_LOCAL_REGULAR", proc.stdout)
        self.assertIn("__thread_vars", proc.stdout)
        self.assertIn("S_THREAD_LOCAL_VARIABLES", proc.stdout)
        proc = subprocess.run(
            ["nm", "-m", str(obj)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("__tlv_bootstrap", proc.stdout)
        self.assertIn("undefined", proc.stdout)
        proc = subprocess.run(
            [otool, "-r", str(obj)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        relocs: dict[int, int] = {}
        for line in proc.stdout.splitlines():
            m = re.fullmatch(r"([0-9a-fA-F]+)\s+\d+\s+\d+\s+\d+\s+(\d+)\s+.*", line.strip())
            if m:
                relocs[int(m.group(1), 16)] = int(m.group(2))
        # The ADRP at 0x08 carries TLVP_LOAD_PAGE21 (8), the LDR at 0x0c
        # carries TLVP_LOAD_PAGEOFF12 (9): the exact numbers the NCG pins.
        self.assertEqual(relocs.get(0x08), MACHO_TLVP_PAGE21)
        self.assertEqual(relocs.get(0x0C), MACHO_TLVP_PAGEOFF12)
        words = self._macho_section_bytes(obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(words), 16)
        (adrp_w, ldr_w) = struct.unpack_from("<II", words, 8)
        self.assertEqual(adrp_w, enc_adrp(0, 8, 0))
        self.assertEqual(ldr_w, enc_ldr_u64(0, 0, 0))

    def test_positive_toolchain_veneer_asm(self) -> None:
        # The Apple assembler agrees with the oracle on a real veneer.
        # In the relocatable object the ADRP/ADD words carry the zero
        # addend (the page delta lives in the PAGE21/PAGEOFF12
        # relocations); the oracle reproduces that exact shape with a
        # zero page delta, while otool -r pins the relocation numbers.
        src = self.tmp / "veneer7.s"
        src.write_text(VENEER_ASM)
        obj = self.tmp / "veneer7.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        base = self._macho_section_addr(obj, "__text")
        words = self._macho_section_bytes(obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(words), 12)
        got = list(struct.unpack_from("<III", words, 0))
        self.assertEqual(
            got,
            [
                enc_adrp(16, base, base),
                enc_add_imm(16, 16, 0),
                enc_br(16),
            ],
        )
        # End-to-end: link the island and check the resolved words the
        # static linker produces against the oracle for the linked layout.
        clang = self._tool(["clang"])
        if clang is not None:
            exe = self.tmp / "veneer7-link"
            proc = subprocess.run(
                [
                    clang, "-arch", "arm64", "-Wl,-e,_veneer_probe",
                    str(obj), "-o", str(exe),
                ],
                capture_output=True,
                text=True,
                timeout=180,
            )
            if proc.returncode == 0:
                base2 = self._macho_section_addr(exe, "__text")
                linked = self._macho_section_bytes(exe, "__TEXT", "__text")
                probe_off, target_off = self._nm_offsets(
                    exe, "_veneer_probe", "_veneer_target", base=base2
                )
                got2 = list(struct.unpack_from("<III", linked, probe_off))
                self.assertEqual(
                    got2,
                    emit_veneer(
                        16, base2 + probe_off, base2 + target_off
                    ),
                )
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-r", str(obj)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        relocs: dict[int, int] = {}
        for line in proc.stdout.splitlines():
            m = re.fullmatch(
                r"([0-9a-fA-F]+)\s+\d+\s+\d+\s+\d+\s+(\d+)\s+.*",
                line.strip(),
            )
            if m:
                relocs[int(m.group(1), 16)] = int(m.group(2))
        self.assertEqual(relocs.get(0x00), 3)
        self.assertEqual(relocs.get(0x04), 4)
        self.assertNotIn(2, relocs.values())
        llvm_objdump = self._llvm_objdump()
        proc = subprocess.run(
            [llvm_objdump, "-d", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("adrp\tx16", proc.stdout)
        self.assertIn("br\tx16", proc.stdout)

    def test_positive_toolchain_elf_tlsdesc(self) -> None:
        # ELF64 global-dynamic TLS: the TLSDESC ADRP/LDR/ADD/CALL
        # relocation quadruple exactly as clang emits it.
        src = self.tmp / "tls7-elf.c"
        src.write_text(TLS_C)
        obj = self.tmp / "tls7-elf.o"
        self._assemble(
            src, obj, ["--target=aarch64-linux-gnu"],
            ["-fpic", "-ftls-model=global-dynamic"],
        )
        rela = self._elf_rela_text(obj)
        self.assertEqual(
            [(off, typ) for off, typ, _sym, _add in rela],
            [
                (0x08, ELF_TLSDESC_ADR_PAGE21),
                (0x0C, ELF_TLSDESC_LD64_LO12),
                (0x10, ELF_TLSDESC_ADD_LO12),
                (0x14, ELF_TLSDESC_CALL),
            ],
        )
        llvm_objdump = self._llvm_objdump()
        proc = subprocess.run(
            [llvm_objdump, "-d", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for mnemonic in ("adrp", "ldr\tx1", "blr\tx1", "mrs\tx8, TPIDR_EL0"):
            self.assertIn(mnemonic, proc.stdout)

    def test_positive_toolchain_elf_veneer_asm(self) -> None:
        src = self.tmp / "veneer7-elf.s"
        src.write_text(VENEER_ELF_ASM)
        obj = self.tmp / "veneer7-elf.o"
        self._assemble(src, obj, ["--target=aarch64-linux-gnu"], [])
        sections = self._elf_sections(obj)
        text = sections.get(".text", b"")
        self.assertGreaterEqual(len(text), 12)
        got = list(struct.unpack_from("<III", text, 0))
        # Relocatable words carry the zero addend; the page delta lives
        # in the ADR_PREL_PG_HI21 / ADD_ABS_LO12_NC relocations.
        self.assertEqual(
            got,
            [enc_adrp(16, 0, 0), enc_add_imm(16, 16, 0), enc_br(16)],
        )
        rela = self._elf_rela_text(obj)
        self.assertEqual(
            [(off, typ) for off, typ, _sym, _add in rela],
            [(0, ELF_ADR_PREL_PG_HI21), (4, ELF_ADD_ABS_LO12_NC)],
        )

    def test_positive_toolchain_function_starts(self) -> None:
        # LC_FUNCTION_STARTS bytes decode (via the oracle) to exactly the
        # entry addresses llvm-objdump reports, modulo the __TEXT vmaddr.
        src = self.tmp / "fs7.c"
        src.write_text(FS_C)
        exe = self.tmp / "fs7"
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True,
            text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-l", str(exe)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        m = re.search(
            r"LC_FUNCTION_STARTS\n\s+cmdsize \d+\n\s+dataoff (\d+)\n\s+datasize (\d+)",
            proc.stdout,
        )
        self.assertIsNotNone(m, proc.stdout)
        assert m is not None
        raw = exe.read_bytes()[int(m.group(1)) : int(m.group(1)) + int(m.group(2))]
        addrs = decode_function_starts(raw)
        self.assertGreaterEqual(len(addrs), 2)
        encoded = encode_function_starts(addrs)
        self.assertEqual(raw[: len(encoded)], encoded)
        m2 = re.search(
            r"segname __TEXT\n.*?vmaddr (0x[0-9a-fA-F]+)",
            proc.stdout,
            re.DOTALL,
        )
        self.assertIsNotNone(m2, proc.stdout)
        assert m2 is not None
        text_vmaddr = int(m2.group(1), 16)
        llvm_objdump = self._llvm_objdump()
        proc = subprocess.run(
            [llvm_objdump, "--macho", "--function-starts", str(exe)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        llvm_addrs = [
            int(line.strip(), 16)
            for line in proc.stdout.splitlines()
            if re.fullmatch(r"[0-9a-fA-F]+", line.strip())
        ]
        self.assertEqual([a + text_vmaddr for a in addrs], llvm_addrs)

    def test_positive_toolchain_live_tls(self) -> None:
        # Live macOS arm64 link-and-run: the thread-local reads back 42.
        if sys.platform != "darwin" or os.uname().machine != "arm64":
            self.skipTest("needs macOS arm64 execution")
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        src = self.tmp / "livetls7.c"
        src.write_text(TLS_MAIN_C)
        exe = self.tmp / "livetls7"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True,
            text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_positive_toolchain_live_veneer(self) -> None:
        # Live macOS arm64 link-and-run: the ADRP/ADD/BR island reaches
        # the addend and the process exits 7.
        if sys.platform != "darwin" or os.uname().machine != "arm64":
            self.skipTest("needs macOS arm64 execution")
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        src = self.tmp / "liveveneer7.s"
        src.write_text(LIVE_VENEER_ASM)
        exe = self.tmp / "liveveneer7"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True,
            text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 7, proc.stderr)

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_far_branch_no_island(self) -> None:
        with self.assertRaises(ValueError):
            plan_branch(0, 128 * 1024 * 1024, None)
        with self.assertRaises(ValueError):
            plan_branch(128 * 1024 * 1024 + 4, 0, None)

    def test_negative_unreachable_island(self) -> None:
        with self.assertRaises(ValueError):
            plan_branch(0, 8 * 1024 * 1024 * 1024, 0x1000)
        with self.assertRaises(ValueError):
            plan_branch(
                8 * 1024 * 1024 * 1024,
                8 * 1024 * 1024 * 1024 + 256 * 1024 * 1024,
                0x1000,
            )

    def test_negative_scratch_clobber(self) -> None:
        for bad in (0, 8, 29, 30, 31):
            with self.assertRaises(ValueError):
                emit_veneer(bad, 0x1000, 0x12345678)
        with self.assertRaises(ValueError):
            check_veneer_scratch(8)
        with self.assertRaises(ValueError):
            enc_br(31)

    def test_negative_tlv_descriptor(self) -> None:
        with self.assertRaises(ValueError):
            check_tlv_desc("_tlv_foo", 0, 0x24)
        with self.assertRaises(ValueError):
            check_tlv_desc("_tlv_bootstrap", 8, 0x24)
        with self.assertRaises(ValueError):
            check_tlv_desc("_tlv_bootstrap", 0, 0)
        with self.assertRaises(ValueError):
            parse_tlv_desc(b"\x00" * 16)
        with self.assertRaises(ValueError):
            parse_tlv_desc(b"\x00" * 24)
        spill = struct.pack("<QQQ", 0x100, 8, 0x24)
        with self.assertRaises(ValueError):
            parse_tlv_desc(spill)
        self.assertEqual(
            parse_tlv_desc(struct.pack("<QQQ", 0x100, 0, 0x24)),
            (0x100, 0, 0x24),
        )

    def test_negative_thread_alignment(self) -> None:
        for bad in (0, 1, 4, 7):
            with self.assertRaises(ValueError):
                check_thread_data_align(bad)
        check_thread_data_align(8)
        check_thread_data_align(16)

    def test_negative_section_mismatch(self) -> None:
        with self.assertRaises(ValueError):
            check_tlv_section_type("__thread_vars", 0x11)
        with self.assertRaises(ValueError):
            check_tlv_section_type("__data", 0x13)
        with self.assertRaises(ValueError):
            check_tlv_section_type("__thread_bss", 0x13)

    def test_negative_tlvp_reloc_mix(self) -> None:
        # A plain PAGE21/PAGEOFF12 pair at a TLS site is a corrupted mix.
        with self.assertRaises(ValueError):
            check_tlvp_pair(0x1000, 0x2000, 0, 0xB0000000, 0xF9400000, 3, 4)
        with self.assertRaises(ValueError):
            check_tlvp_pair(0x1000, 0x2000, 0, 0xB0000000, 0xF9400000, 8, 4)
        with self.assertRaises(ValueError):
            check_tlvp_pair(0x1000, 0x2000, 0, 0xB0000080, 0xF9400000, 8, 9)

    def test_negative_tlsdesc_numbers(self) -> None:
        with self.assertRaises(ValueError):
            check_tlsdesc_seq(561, 563, 564, 569)
        with self.assertRaises(ValueError):
            check_tlsdesc_seq(562, 562, 564, 569)
        with self.assertRaises(ValueError):
            check_tlsdesc_seq(562, 563, 563, 569)
        with self.assertRaises(ValueError):
            check_tlsdesc_seq(562, 563, 564, 568)

    def test_negative_function_starts(self) -> None:
        with self.assertRaises(ValueError):
            encode_function_starts([0x1000, 0x1000])
        with self.assertRaises(ValueError):
            encode_function_starts([0x2000, 0x1000])
        with self.assertRaises(ValueError):
            decode_function_starts(bytes([0x80, 0x20, 0x20]))
        with self.assertRaises(ValueError):
            decode_function_starts(
                bytes([0x80, 0x20, 0x20, 0xE0, 0x1F, 0x00, 0x01])
            )
        with self.assertRaises(ValueError):
            decode_function_starts(bytes([0x80]))
        with self.assertRaises(ValueError):
            dec_uleb(bytes([0x80, 0x80]))
        with self.assertRaises(ValueError):
            dec_uleb(b"")
        with self.assertRaises(ValueError):
            dec_uleb(bytes([0x80] * 11))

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
