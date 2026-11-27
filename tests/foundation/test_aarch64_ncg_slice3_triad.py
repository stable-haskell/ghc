#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 36 Slot 10A (Class M): AArch64 direct-NCG LSE atomics/PIC triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 3 atomics,
barrier and GOT/TLVP model (``native-hs/codegen/AArch64NcgAtomics.hs``,
``native-hs/codegen/AArch64NcgSlice3Check.hs``):

* regression: exact binary word encodings (``CASAL``, ``LDADDAL``,
  ``SWPAL``, ``LDCLRAL``, ``LDAXR``/``STLXR``, ``DMB ISH``/
  ``DMB ISHST``, ``ISB``, ``BR x16``), the canonical three-word GOT
  stub, the canonical relocation entry bytes, the Mach-O
  (``5``/``6``/``8``/``9``) and ELF64 (``311``/``312``) relocation
  numbers, plus a byte-for-byte differential check of the canonical blob
  emitted by the strict Haskell binary against this file's independent
  Python oracle. Every golden below is transcribed from the Apple/LLVM
  toolchain (``clang -arch arm64`` + ``objdump``/``otool``/``otool -r``
  and a parsed ELF ``.rela.text``) output, not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (register 30 data/base limits, zero and 8-aligned EA offsets,
  all 12 architected ``DMB`` ``CRm`` options, GOT and TLVP
  ``ADRP``+``LDR`` pairs, stub emission/verification round-trips,
  relocation entry round-trips, and the Apple/LLVM toolchain
  disassembly, Mach-O relocation-type and ELF relocation-type
  cross-checks when installed).
* negative (-): corrupt, out-of-range, misaligned and illegal inputs fail
  closed deterministically -- register 31 (``XZR``/``SP``) as an LSE
  data or base register, misaligned 64-bit atomic EA offsets, reserved
  ``DMB`` ``CRm`` values, out-of-range 21-bit ``ADRP`` page deltas,
  unaligned 12-bit ``LDR`` companions, mismatched pairs, unknown
  relocation types, truncated/trailing-byte entries and blobs, short
  stubs and non-``BR`` tails refused with a clean ``VERIFY-REJECT``
  (never a crash or silent miscompilation).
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
CHECK_MAIN = CODEGEN / "AArch64NcgSlice3Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice3-pytest"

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

MAGIC = b"AARCH643"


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


def _data_reg(r: int, what: str) -> None:
    if not 0 <= r <= 30:
        raise ValueError("atomics: %s=31 (XZR/SP) is reserved" % what)


def _base_reg(r: int) -> None:
    if not 0 <= r <= 30:
        raise ValueError("atomics: Rn=31 (SP) is reserved as an atomic base")


def check_ea(off: int) -> int:
    if off % 8 != 0:
        raise ValueError("atomics: EA offset is not 8-aligned")
    return off


def casal_word(rs: int, rt: int, rn: int) -> int:
    _data_reg(rs, "Rs")
    _data_reg(rt, "Rt")
    _base_reg(rn)
    return 0xC8E0FC00 | (rs << 16) | (rn << 5) | rt


LSE_OPC = {"ADD": 0x0, "CLR": 0x1, "SWP": 0x8}


def lse_word(op: str, rs: int, rt: int, rn: int) -> int:
    if op not in LSE_OPC:
        raise ValueError("LSE: unknown op %s" % op)
    _data_reg(rs, "Rs")
    _data_reg(rt, "Rt")
    _base_reg(rn)
    return 0xF8E00000 | (LSE_OPC[op] << 12) | (rs << 16) | (rn << 5) | rt


def ldaxr_word(rt: int, rn: int) -> int:
    _data_reg(rt, "Rt")
    _base_reg(rn)
    return 0xC85FFC00 | (rn << 5) | rt


def stlxr_word(ws: int, rt: int, rn: int) -> int:
    _data_reg(ws, "Rs")
    _data_reg(rt, "Rt")
    _base_reg(rn)
    return 0xC803FC00 | (ws << 16) | (rn << 5) | rt


VALID_CRM = frozenset({1, 2, 3, 5, 6, 7, 9, 10, 11, 13, 14, 15})

DMB_ISH, DMB_ISHST, ISB = 0xD5033BBF, 0xD5033ABF, 0xD5033FDF


def dmb_word(crm: int) -> int:
    if crm not in VALID_CRM:
        raise ValueError("barrier: reserved DMB CRm option")
    return 0xD50330BF | (crm << 8)


def br_word(rn: int) -> int:
    if rn == 31:
        raise ValueError("BR: Rn=31 (XZR/SP) is reserved")
    if not 0 <= rn <= 30:
        raise ValueError("BR: register out of range")
    return 0xD61F0000 | (rn << 5)


def adrp_word(rd: int, place: int, target: int) -> int:
    if not 0 <= rd <= 30:
        raise ValueError("ADRP: Rd=31 (XZR/SP) is reserved")
    pd = (target >> 12) - (place >> 12)
    if pd < -(1 << 20) or pd > (1 << 20) - 1:
        raise ValueError("Page21: range overflow (+/-4 GB)")
    imm = pd & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def ldr_word(rt: int, rn: int, off: int) -> int:
    if rt == 31:
        raise ValueError("LDR: Rt=31 (XZR) is reserved")
    if off % 8 != 0:
        raise ValueError("LDR: offset not 8-aligned")
    scaled = off // 8
    if scaled > 4095:
        raise ValueError("LDR: offset out of range (max 32760)")
    return 0xF9400000 | (scaled << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


STUB_REG = 16


def stub_words(place: int, target: int) -> list[int]:
    lo = target & 0xFFF
    if lo % 8 != 0:
        raise ValueError("PageOff12: low12 not 8-aligned for LDR")
    return [adrp_word(STUB_REG, place, target), ldr_word(STUB_REG, STUB_REG, lo), br_word(STUB_REG)]


MACHO_GOT = (5, 6)
MACHO_TLV = (8, 9)
ELF_GOT = (311, 312)

KNOWN_RELOC_TYPES = frozenset(
    {2, 3, 4, 5, 6, 8, 9, 274, 275, 277, 282, 283, 285, 311, 312}
)


def check_reloc_type(t: int) -> int:
    if t not in KNOWN_RELOC_TYPES:
        raise ValueError("reloc: unknown relocation type")
    return t


def entry_encode(off: int, typ: int, sym: int) -> bytes:
    check_reloc_type(typ)
    return struct.pack("<QII", off, typ, sym)


def entry_decode(buf: bytes) -> tuple[int, int, int]:
    if len(buf) != 16:
        raise ValueError("reloc: truncated relocation entry (want 16 bytes)")
    off, typ, sym = struct.unpack_from("<QII", buf, 0)
    check_reloc_type(typ)
    return off, typ, sym


GOOD_PLACE, GOOD_GOT, GOOD_TLV = 0x100000000, 0x100002040, 0x100003008
GOOD_WORDS = [
    casal_word(0, 1, 2),
    lse_word("ADD", 4, 5, 6),
    lse_word("SWP", 7, 8, 9),
    lse_word("CLR", 10, 11, 12),
    ldaxr_word(13, 14),
    stlxr_word(15, 16, 17),
    DMB_ISH,
    DMB_ISHST,
    ISB,
] + stub_words(GOOD_PLACE, GOOD_GOT)
GOOD_ENTRY = entry_encode(0, 5, 2)

# Reference instruction stream for the Apple toolchain cross-check.
REF_ASM = """    .arch armv8.2-a+lse
    .text
    .globl _sliceref
_sliceref:
    casal x0, x1, [x2]
    ldaddal x4, x5, [x6]
    swpal x7, x8, [x9]
    ldclral x10, x11, [x12]
    ldaxr x13, [x14]
    stlxr w15, x16, [x17]
    dmb ish
    dmb ishst
    isb
    adrp x16, _extsym@GOTPAGE
    ldr x16, [x16, _extsym@GOTPAGEOFF]
    br x16
    adrp x0, _tlssym@TLVPPAGE
    ldr x0, [x0, _tlssym@TLVPPAGEOFF]
    ret
"""
REF_WORDS = [
    0xC8E0FC41, 0xF8E400C5, 0xF8E78128, 0xF8EA118B, 0xC85FFDCD, 0xC80FFE30,
    0xD5033BBF, 0xD5033ABF, 0xD5033FDF,
    0x90000010, 0xF9400210, 0xD61F0200,
    0x90000000, 0xF9400000,
    0xD65F03C0,
]
REF_MNEMONICS = [
    "casal", "ldaddal", "swpal", "ldclral", "ldaxr", "stlxr",
    "dmb", "dmb", "isb", "adrp", "ldr", "br", "adrp", "ldr", "ret",
]

# Minimal GOT+TLV object for the Mach-O relocation-type cross-check.
RELOC_ASM = """    .text
    .globl _relocref
_relocref:
    adrp x16, _extsym@GOTPAGE
    ldr x16, [x16, _extsym@GOTPAGEOFF]
    br x16
    adrp x0, _tlssym@TLVPPAGE
    ldr x0, [x0, _tlssym@TLVPPAGEOFF]
    ret
"""

# Minimal GOT object for the ELF relocation-type cross-check.
ELF_ASM = """    .text
    .globl gotref
gotref:
    adrp x16, :got:_extsym
    ldr x16, [x16, #:got_lo12:_extsym]
    br x16
    ret
"""


class AArch64NcgSlice3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice3-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice3-check"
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
        # (mis-derived hi-register CASAL/LDADDAL words caught during
        # development) now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_lse_goldens(self) -> None:
        self.assertEqual(casal_word(0, 1, 2), 0xC8E0FC41)
        self.assertEqual(lse_word("ADD", 4, 5, 6), 0xF8E400C5)
        self.assertEqual(lse_word("SWP", 7, 8, 9), 0xF8E78128)
        self.assertEqual(lse_word("CLR", 10, 11, 12), 0xF8EA118B)

    def test_regression_llsc_barrier_goldens(self) -> None:
        self.assertEqual(ldaxr_word(13, 14), 0xC85FFDCD)
        self.assertEqual(stlxr_word(15, 16, 17), 0xC80FFE30)
        self.assertEqual((DMB_ISH, DMB_ISHST, ISB), (0xD5033BBF, 0xD5033ABF, 0xD5033FDF))
        self.assertEqual(dmb_word(11), DMB_ISH)
        self.assertEqual(dmb_word(10), DMB_ISHST)
        self.assertEqual(br_word(16), 0xD61F0200)

    def test_regression_stub_goldens(self) -> None:
        self.assertEqual(
            stub_words(GOOD_PLACE, GOOD_GOT),
            [0xD0000010, 0xF9402210, 0xD61F0200],
        )
        self.assertEqual(adrp_word(0, GOOD_PLACE, GOOD_TLV), 0xF0000000)
        self.assertEqual(ldr_word(0, 0, 8), 0xF9400400)

    def test_regression_reloc_numbers(self) -> None:
        self.assertEqual(MACHO_GOT, (5, 6))
        self.assertEqual(MACHO_TLV, (8, 9))
        self.assertEqual(ELF_GOT, (311, 312))
        self.assertEqual(GOOD_ENTRY, bytes.fromhex("00000000000000000500000002000000"))

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(self.blob_words(data), GOOD_WORDS)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_hi_registers(self) -> None:
        self.assertEqual(casal_word(30, 29, 28), 0xC8FEFF9D)
        self.assertEqual(lse_word("ADD", 30, 29, 28), 0xF8FE039D)
        self.assertEqual(ldaxr_word(30, 29), 0xC85FFFBE)
        self.assertEqual(stlxr_word(30, 29, 28), 0xC81FFF9D)

    def test_positive_ea_alignment(self) -> None:
        self.assertEqual(check_ea(0), 0)
        self.assertEqual(check_ea(16), 16)
        self.assertEqual(check_ea(32760), 32760)

    def test_positive_dmb_options(self) -> None:
        self.assertEqual(dmb_word(15), 0xD5033FBF)
        self.assertEqual(dmb_word(3), 0xD50333BF)
        self.assertEqual(dmb_word(9), 0xD50339BF)
        for crm in sorted(VALID_CRM):
            self.assertIsInstance(dmb_word(crm), int)

    def test_positive_pic_pairs(self) -> None:
        self.assertEqual(
            stub_words(0x100000000, 0x100002040),
            [0xD0000010, 0xF9402210, 0xD61F0200],
        )
        self.assertEqual(len(stub_words(GOOD_PLACE, GOOD_TLV)), 3)

    def test_positive_entry_roundtrip(self) -> None:
        self.assertEqual(entry_decode(GOOD_ENTRY), (0, 5, 2))
        self.assertEqual(entry_decode(entry_encode(12, 8, 3)), (12, 8, 3))
        self.assertEqual(entry_decode(entry_encode(4, 312, 7)), (4, 312, 7))

    def test_positive_blob_roundtrip(self) -> None:
        good = self.dump_good("roundtrip.bin")
        proc = self.verify(good)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("words=12", proc.stdout)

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
            if name == "hint":
                rest = line.split("\t")[-1].strip()
                name = {"#25": "paciasp"}.get(rest, name)
            mnemonics.append(name)
        return words, mnemonics

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "sliceref.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        self.assertEqual(self._objdump_words(obj), REF_WORDS)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)

    @staticmethod
    def _macho_reloc_types(obj: Path) -> list[int]:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-r", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -r failed")
        types = []
        for line in proc.stdout.splitlines():
            m = re.match(
                r"^[0-9a-f]+\s+\d+\s+\d+\s+1\s+(\d+)\s+\d+\s+\d+\s*$", line.strip()
            )
            if m:
                types.append(int(m.group(1)))
        return types

    def test_positive_toolchain_macho_relocs(self) -> None:
        src = self.tmp / "relocref.s"
        src.write_text(RELOC_ASM)
        obj = self.tmp / "relocref.o"
        self._assemble(src, obj, ["-arch", "arm64"])
        # GOT ADRP/LDR plus TLVP ADRP/LDR: exactly types 5/6/8/9.
        self.assertEqual(sorted(self._macho_reloc_types(obj)), [5, 6, 8, 9])

    @staticmethod
    def _elf_rela_types(obj: Path) -> list[int]:
        data = obj.read_bytes()
        if data[:4] != b"\x7fELF" or data[4] != 2 or data[5] != 1:
            raise unittest.SkipTest("not a 64-bit little-endian ELF object")
        (shoff,) = struct.unpack_from("<Q", data, 0x28)
        (shentsize, shnum, shstrndx) = struct.unpack("<HHH", data[0x3A:0x40])
        names = []
        for i in range(shnum):
            (name,) = struct.unpack_from("<I", data, shoff + i * shentsize)
            names.append(name)
        strsec = shoff + shstrndx * shentsize
        (stroff, strsize) = struct.unpack_from("<QQ", data, strsec + 24)
        strtab = data[stroff : stroff + strsize]

        def secname(o: int) -> str:
            return strtab[o : strtab.index(b"\0", o)].decode()

        types = []
        for i in range(shnum):
            if secname(names[i]) != ".rela.text":
                continue
            (_, stype, _, _, roff, size, _, _, _, entsize) = struct.unpack_from(
                "<IIQQQQIIQQ", data, shoff + i * shentsize
            )
            assert stype == 4
            for e in range(0, size, entsize):
                (_, rinfo, _) = struct.unpack_from("<QQq", data, roff + e)
                types.append(rinfo & 0xFFFFFFFF)
        return types

    def test_positive_toolchain_elf_relocs(self) -> None:
        src = self.tmp / "gotelf.s"
        src.write_text(ELF_ASM)
        obj = self.tmp / "gotelf.o"
        self._assemble(src, obj, ["--target=aarch64-linux-gnu"])
        # GOT ADRP/LDR: exactly R_AARCH64_ADR_GOT_PAGE / LD64_GOT_LO12_NC.
        self.assertEqual(self._elf_rela_types(obj), [311, 312])

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_data_regs(self) -> None:
        with self.assertRaises(ValueError):
            casal_word(31, 1, 2)
        with self.assertRaises(ValueError):
            casal_word(0, 31, 2)
        with self.assertRaises(ValueError):
            casal_word(0, 1, 31)
        with self.assertRaises(ValueError):
            lse_word("ADD", 31, 5, 6)
        with self.assertRaises(ValueError):
            lse_word("SWP", 7, 31, 9)
        with self.assertRaises(ValueError):
            ldaxr_word(31, 14)
        with self.assertRaises(ValueError):
            stlxr_word(31, 16, 17)
        with self.assertRaises(ValueError):
            stlxr_word(15, 16, 31)
        with self.assertRaises(ValueError):
            lse_word("BAD", 1, 2, 3)

    def test_negative_ea_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            check_ea(4)
        with self.assertRaises(ValueError):
            check_ea(12)
        with self.assertRaises(ValueError):
            check_ea(0x1003)

    def test_negative_dmb_reserved(self) -> None:
        for bad in (0, 4, 8, 12, 16, 255):
            with self.assertRaises(ValueError):
                dmb_word(bad)
        with self.assertRaises(ValueError):
            br_word(31)

    def test_negative_pic_ranges(self) -> None:
        with self.assertRaises(ValueError):
            adrp_word(16, 0, 0x100000000)
        with self.assertRaises(ValueError):
            adrp_word(16, 0x100001000, 0)
        with self.assertRaises(ValueError):
            ldr_word(16, 16, 4)
        with self.assertRaises(ValueError):
            stub_words(GOOD_PLACE, 0x100002044)

    def test_negative_entry_refusals(self) -> None:
        with self.assertRaises(ValueError):
            entry_decode(GOOD_ENTRY[:15])
        with self.assertRaises(ValueError):
            entry_decode(GOOD_ENTRY + b"\x00")
        with self.assertRaises(ValueError):
            entry_decode(entry_encode(0, 5, 2)[:8] + bytes([42, 0, 0, 0]) + bytes(4))
        with self.assertRaises(ValueError):
            check_reloc_type(42)
        with self.assertRaises(ValueError):
            check_reloc_type(0xFFFFFFFF)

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
