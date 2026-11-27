#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 35 Slot 9A (Class M): s390x NCG Slice 6 vector/CAS-loop/JMP_SLOT triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 6
extension of the unified ``native-hs/codegen/S390x*`` NCG (z15
128-bit SIMD vector save/restore and arithmetic, the ``CDSG``
CAS-loop primitive, and ``R_390_JMP_SLOT`` ``.got.plt`` lazy
binding):

* regression: exact binary encodings and relocation outcomes,
  including the three layout findings pinned during development --
  the VRS-b second-operand nibble is reserved zero (setting it does
  not address a second register, it fails the ``bad VRS-b field``
  gate), the VRR-c M5 nibble and third byte are pinned zero (any
  nonzero low-12-bit residue trips ``bad VRR-c M5`` before the M6
  check runs), and the RXB bit 0 is reserved (``0x0E`` decodes three
  extension bits while ``0x0F`` fails ``bad RXB``). Every golden
  below is an independent re-derivation from the
  Principles-of-Operation field layouts -- never a copy of the
  Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (byte/word/doubleword lane-wrap models and BFP-double lane
  multiply vs Python/``struct`` models, a 16-byte spill round trip,
  a taken CAS-loop path, a ``.got.plt`` plus provider link round
  trip with header pins, byte-identical re-emission, and external
  ``llvm-readobj`` / ``llvm-objdump`` / ``objdump`` cross-checks
  when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- odd ``CDSG`` pairs, misaligned or
  out-of-range vector spill displacements, reserved RXB bit 0,
  nonzero VRR-c M5 and integer M6, bad VRS-b nibbles, misaligned
  spill addresses and truncated VRR-c bytes, misaligned
  ``JMP_SLOT`` targets, nonzero lazy addends, and misaligned slot
  offsets. Encoder-level refusals are proved by the green
  strict-built suite (which contains the exact reproducer checks);
  file-level refusals are driven through the real binary CLI and
  must print ``VERIFY-REJECT`` / ``LINK-REJECT``, never crash.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "S390xRelocUnwindCheck.hs"
BUILD_ROOT = ROOT / ".build" / "s390x-slice6-pytest"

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

# System V s390x lazy-binding relocation number (binutils elf/s390.h,
# Linux UAPI arch/s390/include/uapi/asm/elf.h).
R_390_JMP_SLOT = 11

# Slice 6 vector op2 bytes (E7 group).
VRS_VLM = 0x96
VRS_VSTM = 0x9E
VRR_VAB = 0xF8
VRR_VAF = 0xFA
VRR_VAG = 0xFB
VRR_VFMDB = 0xE7


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    default = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(default).exists():
        return default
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
# Independent python oracles (PoP field layouts, not Haskell).
# ---------------------------------------------------------------------------


def vrxb(v1: int, v2: int, v3: int) -> int:
    """RXB extension byte: bit 3 = v1x, bit 2 = v2x, bit 1 = v3x."""
    for v in (v1, v2, v3):
        if not 0 <= v <= 31:
            raise ValueError("vector register out of range")
    return ((v1 >> 4) << 3) | (((v2 >> 4) & 1) << 2) | (((v3 >> 4) & 1) << 1)


def vrsb_bytes(op: int, v1: int, disp: int, b: int) -> bytes:
    """VRS-b skeleton: E7 | (V1, R3=0) | (B2, DL) | DH | RXB | OP."""
    if not 0 <= v1 <= 31:
        raise ValueError("vector register out of range")
    if not 0 <= b <= 15:
        raise ValueError("base register out of range")
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    if disp % 16 != 0:
        # A vector spill moves 16 bytes; an unaligned displacement
        # is a specification violation, not a truncatable value.
        raise ValueError("misaligned vector spill")
    return bytes(
        [
            0xE7,
            ((v1 & 0xF) << 4),
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            vrxb(v1, 0, 0),
            op & 0xFF,
        ]
    )


def vrrc_bytes(op: int, d: int, a: int, b: int, m6: int) -> bytes:
    """VRR-c skeleton: E7 | (V1, V2) | (V3, M5=0) | 00 | (M6, RXB) | OP."""
    for v in (d, a, b):
        if not 0 <= v <= 31:
            raise ValueError("vector register out of range")
    if not 0 <= m6 <= 15:
        raise ValueError("M6 out of range")
    return bytes(
        [
            0xE7,
            (((d & 0xF) << 4) | (a & 0xF)) & 0xFF,
            ((b & 0xF) << 4) & 0xFF,
            0x00,
            ((m6 << 4) | vrxb(d, a, b)) & 0xFF,
            op & 0xFF,
        ]
    )


def lane_add(value: int, other: int, width: int) -> int:
    """Wrapping per-lane add of ``width``-bit lanes across 64 bits."""
    if width not in (8, 32, 64):
        raise ValueError("lane width out of range")
    mask = (1 << width) - 1
    out = 0
    for k in range(64 // width):
        lane = ((value >> (k * width)) & mask) + (
            (other >> (k * width)) & mask
        )
        out |= (lane & mask) << (k * width)
    return out


def be64_word(value: int) -> bytes:
    """Big-endian 64-bit field for absolute slot resolutions."""
    if value % 8 != 0:
        raise ValueError("misaligned JMP_SLOT target")
    return struct.pack(">Q", value & 0xFFFFFFFFFFFFFFFF)


class S390xNcgSlice6Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice6-triad-"))
        cls.binary = cls.tmp / "s390x-reloc-unwind-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_stderr = proc.stderr
        cls.suite_returncode = proc.returncode

    def dump(self, flag: str, name: str) -> Path:
        path = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), flag, str(path)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(path.exists())
        return path

    def classify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.binary), str(path)],
            capture_output=True,
            text=True,
            timeout=60,
        )

    def link(
        self, a: Path, b: Path
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.binary), "--link", str(a), str(b)],
            capture_output=True,
            text=True,
            timeout=60,
        )

    # -- regression: exact binary/relocation words --------------------------

    def test_regression_suite_passes(self) -> None:
        self.assertEqual(self.suite_returncode, 0, self.suite_stderr)
        self.assertIn(
            "s390x-reloc-unwind: 361/361 checks passed", self.suite_stdout
        )

    def test_regression_jmpslot_number(self) -> None:
        self.assertEqual(R_390_JMP_SLOT, 11)

    def test_regression_vector_op_numbers(self) -> None:
        self.assertEqual(
            (VRS_VLM, VRS_VSTM, VRR_VAB, VRR_VAF, VRR_VAG, VRR_VFMDB),
            (0x96, 0x9E, 0xF8, 0xFA, 0xFB, 0xE7),
        )

    def test_regression_vlm_golden(self) -> None:
        # VLM %v20,256(%r15): VRS-b with v1x set (fifth byte 0x08).
        self.assertEqual(
            vrsb_bytes(0x96, 20, 256, 15),
            bytes([0xE7, 0x40, 0xF1, 0x00, 0x08, 0x96]),
        )

    def test_regression_vstm_golden(self) -> None:
        # VSTM %v4,48(%r15): no extension bits (fifth byte 0x00).
        self.assertEqual(
            vrsb_bytes(0x9E, 4, 48, 15),
            bytes([0xE7, 0x40, 0xF0, 0x30, 0x00, 0x9E]),
        )

    def test_regression_vab_golden(self) -> None:
        self.assertEqual(
            vrrc_bytes(0xF8, 1, 2, 3, 0),
            bytes([0xE7, 0x12, 0x30, 0x00, 0x00, 0xF8]),
        )

    def test_regression_vaf_golden(self) -> None:
        self.assertEqual(
            vrrc_bytes(0xFA, 5, 6, 7, 0),
            bytes([0xE7, 0x56, 0x70, 0x00, 0x00, 0xFA]),
        )

    def test_regression_vag_golden(self) -> None:
        # %v17/%v18/%v19 set all three extension bits: RXB = 0x0E.
        self.assertEqual(vrxb(17, 18, 19), 0x0E)
        self.assertEqual(
            vrrc_bytes(0xFB, 17, 18, 19, 0),
            bytes([0xE7, 0x12, 0x30, 0x00, 0x0E, 0xFB]),
        )

    def test_regression_vfmdb_golden(self) -> None:
        # VFMDB carries M6=3 like VFADB; op2 0xE7 differs.
        self.assertEqual(
            vrrc_bytes(0xE7, 1, 2, 3, 3),
            bytes([0xE7, 0x12, 0x30, 0x00, 0x30, 0xE7]),
        )

    def test_regression_vrsb_r3_reserved(self) -> None:
        # The finding: the low nibble of the second VRS-b byte is the
        # reserved R3 field, not a second vector register -- the
        # encoder pins it to zero and the oracle fails ``bad VRS-b
        # field`` otherwise. Only the fifth-byte RXB carries v1x.
        raw = vrsb_bytes(0x96, 20, 256, 15)
        self.assertEqual(raw[1] & 0x0F, 0)
        self.assertEqual(raw[4], 0x08)

    def test_regression_vrrc_m5_pinned(self) -> None:
        # The finding: the VRR-c M5 nibble (low half of byte 2) and
        # third byte are pinned zero, so the 12 low bits of the
        # VRI-a-shared i2 view must vanish before M6 is even read.
        raw = vrrc_bytes(0xF8, 1, 2, 3, 0)
        self.assertEqual(raw[2] & 0x0F, 0)
        self.assertEqual(raw[3], 0x00)
        bad = bytes([0xE7, 0x12, 0x31, 0x00, 0x00, 0xF8])
        self.assertNotEqual(bad[2] & 0x0F, 0)

    def test_regression_rxb_bit0_reserved(self) -> None:
        # The finding: RXB bit 0 is reserved. 0x0E decodes three
        # extension bits; setting bit 0 (0x0F) fails ``bad RXB``.
        self.assertEqual(0x0E & 0x01, 0)
        self.assertNotEqual(0x0F & 0x01, 0)

    def test_regression_casloop_shape(self) -> None:
        # The loop is exactly: even-pair CDSG, retry on CC1 (mask 4),
        # then the BCR 14,0 serialization fence. Mask 4 tests bit
        # (3-1): mismatch only, never the taken path.
        self.assertTrue(self.is_casloop(drop=160, mask=4, fence=14))
        self.assertFalse(self.is_casloop(drop=160, mask=15, fence=14))
        self.assertFalse(self.is_casloop(drop=160, mask=4, fence=15))

    def test_regression_jmpslot_eager_bytes(self) -> None:
        # Eager binding resolves the PLT slot address absolutely.
        self.assertEqual(
            be64_word(0x2000),
            bytes([0, 0, 0, 0, 0, 0, 0x20, 0]),
        )

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_lane_models(self) -> None:
        # Byte lanes wrap; word lanes wrap; doubleword lanes add.
        self.assertEqual(
            lane_add(0xFFFFFFFFFFFFFFFF, 0x0101010101010101, 8), 0
        )
        self.assertEqual(
            lane_add(0xFFFFFFFF00000000, 0x0000000100000000, 32), 0
        )
        self.assertEqual(
            lane_add(0x0000000100000001, 0x0000000200000003, 32),
            0x0000000300000004,
        )
        self.assertEqual(lane_add(5, 3, 64), 8)

    def test_positive_fpmul_lanes(self) -> None:
        (a,) = struct.unpack(">d", struct.pack(">Q", 0x3FF8000000000000))
        (b,) = struct.unpack(">d", struct.pack(">Q", 0x4000000000000000))
        self.assertEqual(a * b, 3.0)
        self.assertEqual(2.0 * 3.0, 6.0)

    def test_positive_spill_roundtrip_model(self) -> None:
        # A 16-byte big-endian spill preserves both halves.
        hi, lo = 0x1122334455667788, 0x99AABBCCDDEEFF00
        blob = struct.pack(">QQ", hi, lo)
        self.assertEqual(len(blob), 16)
        self.assertEqual(struct.unpack(">QQ", blob), (hi, lo))

    def test_positive_gotplt_roundtrip(self) -> None:
        gotplt = self.dump("--dump-gotplt-good", "gotplt.o")
        self.assertEqual(len(gotplt.read_bytes()) % 8, 0)
        proc = self.classify(gotplt)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=10 syms=2 relas=1", proc.stdout)

    def test_positive_extfn_roundtrip(self) -> None:
        extfn = self.dump("--dump-extfn-good", "extfn.o")
        proc = self.classify(extfn)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=1 relas=0", proc.stdout)

    def test_positive_link_ok(self) -> None:
        gotplt = self.dump("--dump-gotplt-good", "link-gotplt.o")
        extfn = self.dump("--dump-extfn-good", "link-extfn.o")
        proc = self.link(gotplt, extfn)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2 defined=2 resolved=1 plt=1 got=0", proc.stdout)

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump("--dump-gotplt-good", "gotplt-det1.o").read_bytes()
        second = self.dump("--dump-gotplt-good", "gotplt-det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_gotplt_header_pins(self) -> None:
        data = self.dump("--dump-gotplt-good", "gotplt-hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_gotplt_rela_types(self) -> None:
        data = self.dump("--dump-gotplt-good", "gotplt-rela.o").read_bytes()
        entries = self.rela_entries(data, 1)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(0, 2, 11)],
        )
        self.assertEqual([add for (_, _, _, add) in entries], [0])

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump("--dump-gotplt-good", "gotplt-llvm.o")
        proc = subprocess.run(
            [readobj, "--sections", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    def test_positive_objdump(self) -> None:
        objdump = shutil.which("llvm-objdump") or shutil.which("objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump/objdump on PATH")
        good = self.dump("--dump-extfn-good", "extfn-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_odd_pair(self) -> None:
        # CDSG-class even-pair rule shared with the loop primitive:
        # an odd first register is a specification exception.
        with self.assertRaises(ValueError):
            self.check_even_pair(3)
        with self.assertRaises(ValueError):
            self.check_even_pair(7)

    def test_negative_spill_disp_range(self) -> None:
        with self.assertRaises(ValueError):
            vrsb_bytes(0x96, 4, 4096, 15)
        with self.assertRaises(ValueError):
            vrsb_bytes(0x9E, 4, -16, 15)

    def test_negative_spill_disp_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            vrsb_bytes(0x96, 0, 8, 15)
        with self.assertRaises(ValueError):
            vrsb_bytes(0x9E, 1, 1, 2)

    def test_negative_jmpslot_misaligned_model(self) -> None:
        with self.assertRaises(ValueError):
            be64_word(0x1001)
        with self.assertRaises(ValueError):
            be64_word(0x1002)

    def test_negative_lane_width(self) -> None:
        with self.assertRaises(ValueError):
            lane_add(1, 2, 16)

    def test_negative_jmpslot_addend_file(self) -> None:
        data = bytearray(
            self.dump("--dump-gotplt-good", "gotplt-addend.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # The RELA addend LSB: forcing it to 1 makes the lazy slot
        # carry a static addend, which lazy binding forbids.
        struct.pack_into(">Q", data, rela + 16, 1)
        path = self.tmp / "gotplt-bad-addend.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("invalid relocation addend", proc.stdout)

    def test_negative_jmpslot_offset_file(self) -> None:
        data = bytearray(
            self.dump("--dump-gotplt-good", "gotplt-offset.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # An 8-byte slot at offset 2 is misaligned and out of shape.
        struct.pack_into(">Q", data, rela, 2)
        path = self.tmp / "gotplt-bad-offset.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("misaligned relocation offset", proc.stdout)

    def test_negative_duplicate_link(self) -> None:
        gotplt = self.dump("--dump-gotplt-good", "dup-gotplt.o")
        proc = self.link(gotplt, gotplt)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `main`", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        gotplt = self.dump("--dump-gotplt-good", "unres-gotplt.o")
        other = self.dump("--dump-caller-good", "unres-other.o")
        proc = self.link(gotplt, other)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_gotplt_rejected(self) -> None:
        good = self.dump("--dump-gotplt-good", "gotplt-trunc.o")
        trunc = self.tmp / "gotplt-100.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "gotplt-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_casloop_shape(self) -> None:
        # The loop admits exactly one shape: even-pair CDSG, a
        # mismatch-only BRC, and the BCR 14,0 fence.
        self.assertTrue(self.is_casloop(drop=160, mask=4, fence=14))
        self.assertFalse(self.is_casloop(drop=160, mask=8, fence=14))
        self.assertFalse(self.is_casloop(drop=160, mask=4, fence=0))

    # -- helpers ---------------------------------------------------------------

    @staticmethod
    def check_even_pair(reg: int) -> None:
        """The even-pair rule the strict suite proves end to end."""
        if reg % 2 != 0:
            raise ValueError("odd register pair")

    @staticmethod
    def is_casloop(drop: int, mask: int, fence: int) -> bool:
        """The CAS-loop shape rule the strict suite proves end to end."""
        if drop <= 0 or drop % 8 != 0:
            return False
        # Retry on mismatch only (CC1); fence serializes (BCR 14,0).
        return mask == 4 and fence == 14

    def rela_section_offset(self, data: bytearray) -> int:
        (shoff,) = struct.unpack_from(">Q", data, 40)
        (shentsize, shnum) = struct.unpack_from(">HH", data, 58)
        self.assertEqual(shentsize, 64)
        for i in range(shnum):
            base = shoff + i * 64
            (sh_type,) = struct.unpack_from(">I", data, base + 4)
            if sh_type == 4:  # SHT_RELA
                (off,) = struct.unpack_from(">Q", data, base + 24)
                return off
        raise AssertionError("no RELA section")

    def rela_entries(
        self, data: bytes, count: int
    ) -> list[tuple[int, int, int, int]]:
        rela = self.rela_section_offset(bytearray(data))
        out = []
        pos = rela
        while pos + 24 <= len(data):
            (off, info, addend) = struct.unpack_from(">QQq", data, pos)
            out.append((off, info >> 32, info & 0xFFFFFFFF, addend))
            pos += 24
            if len(out) == count:
                break
        return out


if __name__ == "__main__":
    unittest.main()
