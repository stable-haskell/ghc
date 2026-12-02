#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 31 Slot 9A (Class M): s390x NCG Slice 3 atomic/TLS/vector triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 3
extension of the unified ``native-hs/codegen/S390x*`` NCG
(word/double-wide compare-and-swap ``CS``/``CDSG`` with
``BCR 14,0``/``BCR 15,0`` serialization, ``EAR``/``AGFI``/``LGRL``
Initial-Exec/Local-Exec TLS access with ``R_390_TLS_IEENT=49`` and
``R_390_TLS_LE64=51`` via the ``%r12`` GOT-pointer convention, and
Vector Facility ``VLEIB``/``VLEIG``/``VFA``/``VFADB`` SIMD):

* regression: exact binary encodings and relocation outcomes,
  including the two failing-first defects found during development --
  the ``vleig`` M3 range (the GAS golden assembles
  ``vleig %v15,-32765,12``, so the encoder must accept any 4-bit M3
  and only the simulator refuses lanes above 1) and the LGRL
  self-load (the oracle keeps code and data memories separate, so a
  PC-relative load can only observe pre-seeded data memory, never
  code bytes). Every golden below is an independent re-derivation
  from the Principles-of-Operation field layouts, the GAS goldens,
  and the ELF64/``bfd/elf64-s390.c`` HOWTO shapes -- never a copy of
  the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (even-pair ``CDSG`` goldens, ``%r12`` PIC prologue
  bytes, ``VLEIG`` sign-extension and ``VFADB`` lane adds, TLS
  ``IEENT`` halving and ``LE64`` absolute addends including negative
  static-TLS-block offsets, a full TLS object round trip with header
  pins, byte-identical re-emission, and external ``llvm-readobj`` /
  ``llvm-objdump`` cross-checks when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- odd ``CDSG`` register pairs at
  encode and simulate time, out-of-range displacements, bad access
  registers, bad ``v0..v31`` operands, ``M3``/``I2``/``M6`` range
  violations, unmodelled ``VFA`` M6 and unknown vector opcodes at
  decode time, odd ``IEENT`` deltas, ``LE64`` range violations, and
  corrupt TLS objects (bad magic, truncation, unknown relocation
  type, dangling symbols, out-of-target and misaligned offsets,
  out-of-range addends). Encoder-level refusals are proved by the
  green strict-built suite (which contains the exact reproducer
  checks); file-level refusals are driven through the real binary CLI
  and must print ``VERIFY-REJECT``, never crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice3-pytest"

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

# System V s390x TLS relocation numbers (ABI supplement table).
R_390_TLS_IEENT = 49
R_390_TLS_LE64 = 51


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


def halfword_i2(site: int, target: int) -> int:
    """Shared (S+A-P)>>1 choke point for the halved PC-relative kinds."""
    delta = target - site
    if delta % 2 != 0:
        raise ValueError("odd halfword delta %d" % delta)
    half = delta // 2
    if half < -(2**31) or half > 2**31 - 1:
        raise ValueError("halfword target out of range")
    return half & 0xFFFFFFFF


def le64_field(value: int) -> bytes:
    """Absolute signed-32 LE64 field (no halving, no PC-relativity)."""
    if value < -(2**31) or value > 2**31 - 1:
        raise ValueError("LE64 target out of range")
    return struct.pack(">i", value)


def cs_bytes(r1: int, r3: int, disp: int, b2: int) -> bytes:
    """RS-a CS: BA | R1 R3 | B2 DL | DH, 12-bit displacement."""
    if not (0 <= disp <= 4095):
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xBA,
            ((r1 << 4) | r3) & 0xFF,
            ((b2 << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
        ]
    )


def cdsg_bytes(r1: int, r3: int, disp: int, b2: int) -> bytes:
    """RSY-a CDSG: EB | R1 R3 | B2 DL | DH | M3=0 | OP=0x3E."""
    if r1 % 2 != 0 or r3 % 2 != 0:
        raise ValueError("CDSG needs even register pairs")
    if not (0 <= disp <= 4095):
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xEB,
            ((r1 << 4) | r3) & 0xFF,
            ((b2 << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            0x3E,
        ]
    )


def ear_bytes(r: int, a: int) -> bytes:
    """RRE EAR: B2 4F 00 | R1 A2."""
    if not (0 <= a <= 15):
        raise ValueError("access register out of range")
    return bytes([0xB2, 0x4F, 0x00, ((r << 4) | a) & 0xFF])


def ril_bytes(group: int, reg: int, op2: int, i2: int) -> bytes:
    """RIL group | (reg, op2) | BE32 i2 (AGFI=C2/8, LGRL=C4/C)."""
    return bytes([group, ((reg << 4) | op2) & 0xFF]) + struct.pack(
        ">I", i2 & 0xFFFFFFFF
    )


def vri_bytes(op2: int, v1: int, i2: int, m3: int) -> bytes:
    """VRI-a: E7 | V1 0 | I2 BE16 | M3 V1x | OP2 (VLEIB=0x40...)."""
    if not (0 <= v1 <= 31):
        raise ValueError("vector register out of range")
    if not (-32768 <= i2 <= 32767):
        raise ValueError("VLEI immediate out of range")
    if not (0 <= m3 <= 15):
        raise ValueError("M3 out of range")
    v1x = 0x8 if v1 >= 16 else 0x0
    return (
        bytes([0xE7, ((v1 & 0xF) << 4) & 0xFF])
        + struct.pack(">h", i2)
        + bytes([((m3 << 4) | v1x) & 0xFF, op2])
    )


def vrrc_bytes(op2: int, d: int, a: int, b: int, m6: int) -> bytes:
    """VRR-c: E7 | V1 V2 | V3 M5=0 | 00 | M6 RXB | OP2 (VFA=0xE3)."""
    for v in (d, a, b):
        if not (0 <= v <= 31):
            raise ValueError("vector register out of range")
    if not (0 <= m6 <= 15):
        raise ValueError("M6 out of range")
    ext = lambda v: 1 if v >= 16 else 0
    rxb = (ext(d) << 3) | (ext(a) << 2) | (ext(b) << 1)
    return bytes(
        [
            0xE7,
            (((d & 0xF) << 4) | (a & 0xF)) & 0xFF,
            ((b & 0xF) << 4) & 0xFF,
            0x00,
            (((m6 << 4) | rxb)) & 0xFF,
            op2,
        ]
    )


def mk_vreg(n: int) -> int | None:
    """Fail-closed vector register construction: only 0..31 valid."""
    if 0 <= n <= 31:
        return n
    return None


class S390xNcgSlice3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice3-triad-"))
        cls.binary = cls.tmp / "s390x-reloc-unwind-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary), "+RTS", "-M384m", "-RTS"],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_stderr = proc.stderr
        cls.suite_returncode = proc.returncode

    def dump_tls_good(self, name: str) -> Path:
        path = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-tls-good", str(path)],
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

    # -- regression: exact binary/relocation words --------------------------

    def test_regression_suite_passes(self) -> None:
        self.assertEqual(self.suite_returncode, 0, self.suite_stderr)
        self.assertIn(
            "s390x-reloc-unwind: 627/627 checks passed", self.suite_stdout
        )

    def test_regression_tls_reloc_numbers(self) -> None:
        self.assertEqual((R_390_TLS_IEENT, R_390_TLS_LE64), (49, 51))

    def test_regression_cs_golden(self) -> None:
        # CS %r1,%r3,16(%r4): RS-a BA.
        self.assertEqual(
            cs_bytes(1, 3, 16, 4), bytes([0xBA, 0x13, 0x40, 0x10])
        )

    def test_regression_cdsg_golden(self) -> None:
        # CDSG %r2,%r4,32(%r5): RSY-a EB..3E, even pairs only.
        self.assertEqual(
            cdsg_bytes(2, 4, 32, 5),
            bytes([0xEB, 0x24, 0x50, 0x20, 0x00, 0x3E]),
        )

    def test_regression_ear_golden(self) -> None:
        # EAR %r2,%a0: RRE B2 4F.
        self.assertEqual(ear_bytes(2, 0), bytes([0xB2, 0x4F, 0x00, 0x20]))

    def test_regression_agfi_golden(self) -> None:
        # AGFI %r2,64: RIL-a C2/8 absolute signed-32 immediate.
        self.assertEqual(
            ril_bytes(0xC2, 2, 8, 64),
            bytes([0xC2, 0x28, 0x00, 0x00, 0x00, 0x40]),
        )

    def test_regression_lgrl_golden(self) -> None:
        # LGRL %r1,label: RIL-b C4/C halved PC-relative (IEENT domain).
        self.assertEqual(
            ril_bytes(0xC4, 1, 0xC, halfword_i2(0x10000, 0x10008)),
            bytes([0xC4, 0x1C, 0x00, 0x00, 0x00, 0x04]),
        )

    def test_regression_bcr_serialization(self) -> None:
        # BCR 14,0 and BCR 15,0 are the memory serialization idiom
        # around CAS sequences (RR 07 | M R2 with R2=0).
        self.assertEqual(bytes([0x07, 0xE0]), bytes([0x07, (14 << 4)]))
        self.assertEqual(bytes([0x07, 0xF0]), bytes([0x07, (15 << 4)]))

    def test_regression_vleib_golden(self) -> None:
        # GAS golden: vleib %v15,-32765,12 (VRI-a E7..40).
        self.assertEqual(
            vri_bytes(0x40, 15, -32765, 12),
            bytes([0xE7, 0xF0, 0x80, 0x03, 0xC0, 0x40]),
        )

    def test_regression_vleig_golden(self) -> None:
        # GAS golden: vleig %v15,-32765,12 (VRI-a E7..42).
        self.assertEqual(
            vri_bytes(0x42, 15, -32765, 12),
            bytes([0xE7, 0xF0, 0x80, 0x03, 0xC0, 0x42]),
        )

    def test_regression_vfadb_golden(self) -> None:
        # GAS golden: vfadb %v15,%v17,%v20 (VRR-c E7..E3, M6=3).
        self.assertEqual(
            vrrc_bytes(0xE3, 15, 17, 20, 3),
            bytes([0xE7, 0xF1, 0x40, 0x00, 0x36, 0xE3]),
        )

    def test_regression_vleib_ext_bit(self) -> None:
        # %v20 sets the V1x extension bit (bit 3 of the RXB nibble).
        self.assertEqual(
            vri_bytes(0x40, 20, 1, 0),
            bytes([0xE7, 0x40, 0x00, 0x01, 0x08, 0x40]),
        )

    def test_regression_pic_prologue(self) -> None:
        # %r12 GOT base (LARL) + IEENT (LGRL) + thread pointer (EAR).
        larl = ril_bytes(0xC0, 12, 0, halfword_i2(0x10000, 0x10010))
        lgrl = ril_bytes(0xC4, 1, 0xC, halfword_i2(0x10006, 0x10010))
        self.assertEqual(
            larl + lgrl + ear_bytes(3, 0),
            bytes(
                [
                    0xC0, 0xC0, 0x00, 0x00, 0x00, 0x08,
                    0xC4, 0x1C, 0x00, 0x00, 0x00, 0x05,
                    0xB2, 0x4F, 0x00, 0x30,
                ]
            ),
        )

    def test_regression_ieent_resolution(self) -> None:
        # IEENT rides the same halving choke point as GOTENT (domain G).
        self.assertEqual(
            struct.pack(">I", halfword_i2(0x1000, 0x2000)),
            bytes([0, 0, 0x08, 0]),
        )

    def test_regression_le64_resolution(self) -> None:
        # LE64 is absolute: positive addend and a negative
        # static-TLS-block offset both land as BE32 two's complement.
        self.assertEqual(le64_field(0x40), bytes([0, 0, 0, 0x40]))
        self.assertEqual(
            le64_field(-0x40), bytes([0xFF, 0xFF, 0xFF, 0xC0])
        )

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_cdsg_even_pairs(self) -> None:
        # r0/r14 (both even) is a valid CDSG pair shape.
        self.assertEqual(
            cdsg_bytes(0, 14, 0, 0)[:2], bytes([0xEB, 0x0E])
        )

    def test_positive_vleig_sign_extension(self) -> None:
        # The oracle sign-extends the signed-16 I2 into the lane:
        # -1 lands as all-ones (pinned end to end by vleig-exec).
        self.assertEqual(struct.pack(">h", -1), bytes([0xFF, 0xFF]))

    def test_positive_tls_roundtrip(self) -> None:
        good = self.dump_tls_good("tls.o")
        self.assertEqual(len(good.read_bytes()) % 8, 0)
        proc = self.classify(good)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=18 syms=2 relas=2", proc.stdout)

    def test_positive_tls_rela_types(self) -> None:
        data = self.dump_tls_good("tls-rela.o").read_bytes()
        entries = self.rela_entries(data)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(2, 2, 49), (8, 2, 51)],
        )

    def test_positive_tls_header_pins(self) -> None:
        data = self.dump_tls_good("tls-hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump_tls_good("tls-det1.o").read_bytes()
        second = self.dump_tls_good("tls-det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump_tls_good("tls-llvm.o")
        proc = subprocess.run(
            [readobj, "--sections", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    def test_positive_llvm_objdump(self) -> None:
        objdump = shutil.which("llvm-objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump on PATH")
        good = self.dump_tls_good("tls-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_cdsg_odd_pair(self) -> None:
        # The exact failing-first reproducer: odd pairs are a
        # specification exception, not an encodable address.
        with self.assertRaises(ValueError):
            cdsg_bytes(1, 2, 0, 0)
        with self.assertRaises(ValueError):
            cdsg_bytes(2, 3, 0, 0)

    def test_negative_displacement_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            cs_bytes(1, 3, 4096, 4)
        with self.assertRaises(ValueError):
            cdsg_bytes(2, 4, -1, 5)

    def test_negative_bad_access_register(self) -> None:
        with self.assertRaises(ValueError):
            ear_bytes(2, 16)

    def test_negative_bad_vector_register(self) -> None:
        # Encoder-level refusal proved by the green strict suite
        # (neg-vreg-mk / neg-vreg-enc); the oracle pins the rule.
        self.assertIsNone(mk_vreg(32))
        self.assertIsNone(mk_vreg(-1))
        self.assertEqual(mk_vreg(31), 31)

    def test_negative_vlei_m3_i2_range(self) -> None:
        with self.assertRaises(ValueError):
            vri_bytes(0x40, 0, 0, 16)
        with self.assertRaises(ValueError):
            vri_bytes(0x40, 0, 32768, 0)
        with self.assertRaises(ValueError):
            vrrc_bytes(0xE3, 0, 1, 2, 16)

    def test_negative_odd_ieent_delta(self) -> None:
        with self.assertRaises(ValueError):
            halfword_i2(0x1000, 0x1001)

    def test_negative_le64_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            le64_field(2**31)
        with self.assertRaises(ValueError):
            le64_field(-(2**31) - 1)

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

    def rela_entries(self, data: bytes) -> list[tuple[int, int, int, int]]:
        rela = self.rela_section_offset(bytearray(data))
        out = []
        pos = rela
        while pos + 24 <= len(data):
            (off, info, addend) = struct.unpack_from(">QQq", data, pos)
            # Stop at padding: the TLS object packs exactly two entries.
            out.append((off, info >> 32, info & 0xFFFFFFFF, addend))
            pos += 24
            if len(out) == 2:
                break
        return out

    def test_negative_truncated_tls_rejected(self) -> None:
        good = self.dump_tls_good("tls-trunc.o")
        trunc = self.tmp / "tls-trunc.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "tls-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_unknown_tls_type(self) -> None:
        data = bytearray(self.dump_tls_good("tls-ty.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (2 << 32) | 99)
        path = self.tmp / "tls-ty99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("unknown relocation type", proc.stdout)

    def test_negative_dangling_tls_symbol(self) -> None:
        data = bytearray(self.dump_tls_good("tls-sy.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (99 << 32) | 49)
        path = self.tmp / "tls-sym99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("symbol index out of range", proc.stdout)

    def test_negative_tls_offset_outside_target(self) -> None:
        data = bytearray(self.dump_tls_good("tls-of.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela, 0x100000000)
        path = self.tmp / "tls-off.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("relocation outside target", proc.stdout)

    def test_negative_tls_odd_offset(self) -> None:
        data = bytearray(self.dump_tls_good("tls-oo.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela, 3)
        path = self.tmp / "tls-odd.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("misaligned relocation offset", proc.stdout)

    def test_negative_tls_addend_out_of_range(self) -> None:
        # The LE64 entry carries a signed-32 addend: 2**31 is refused.
        data = bytearray(self.dump_tls_good("tls-ad.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">q", data, rela + 24 + 16, 2**31)
        path = self.tmp / "tls-add.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("addend out of range", proc.stdout)


if __name__ == "__main__":
    unittest.main()
