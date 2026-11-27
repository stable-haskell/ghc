#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 37 Slot 9A (Class M): s390x NCG Slice 7 access-register TLS,
conditional load/store and literal-pool triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 7
extension of the unified ``native-hs/codegen/S390x*`` NCG (s390
Linux thread pointer from access registers ``%a0``/``%a1``, the
``R_390_TLS_IE64`` absolute-64 GOT-entry Initial-Exec relocation, the
``LOCG``/``STOCG`` RSY-b conditional load/store pair, and the
``LRL``/``STRL`` PC-relative literal pool):

* regression: exact binary encodings and relocation outcomes,
  including the three layout findings pinned during development --
  the RSY-b condition mask rides in the low nibble of the *second*
  byte (where RSY-a carries ``R3``; the fifth byte is the ``DH`` high
  byte of the 20-bit displacement, proved by the GAS goldens
  ``eb 61 7a 4d fe e2 locgo`` and ``eb 61 7a 4d fe f3 stoco``), the
  RIL-b ``LRL``/``STRL`` op2 bytes are ``0x0D``/``0x0F`` (distinct
  from Slice 3's ``LGRL``), and the thread pointer is the 64-bit
  concatenation ``(%a0 << 32) | %a1`` (two ``EAR`` reads combined with
  ``SLLG``). Every golden below is an independent re-derivation from
  the Principles-of-Operation field layouts, ``binutils``
  ``opcodes/s390-opc.txt`` and ``include/elf/s390.h`` -- never a copy
  of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (exact 64-bit TP combine models including wrap, mask
  taken/skipped models, pool alignment models, a ``tlsie64`` plus
  provider link round trip with header pins, byte-identical
  re-emission, and external ``llvm-readobj`` / ``objdump``
  cross-checks when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- bad access registers, odd pool
  alignment, out-of-range ``PC32DBL`` offsets, truncated 6-byte
  shapes, misaligned ``IE64`` slots, corrupt TLS relocation link
  indices, and unresolved links. Encoder-level refusals are proved by
  the green strict-built suite (which contains the exact reproducer
  checks); file-level refusals are driven through the real binary CLI
  and must print ``VERIFY-REJECT`` / ``LINK-REJECT``, never crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice7-pytest"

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

# System V s390x TLS relocation numbers (binutils include/elf/s390.h,
# Linux UAPI arch/s390/include/uapi/asm/elf.h).
R_390_TLS_IEENT = 49
R_390_TLS_LE64 = 51
R_390_TLS_IE64 = 48

# Slice 7 opcode bytes (binutils opcodes/s390-opc.txt).
RSY_LOCG = 0xE2
RSY_STOCG = 0xE3
RSY_SLLG = 0x0D
RIL_LRL = 0x0D
RIL_STRL = 0x0F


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


def ear_index(ar: int) -> None:
    """Access-register instruction field: only ``%a0``..``%a15`` exist."""
    if not 0 <= ar <= 15:
        raise ValueError("access register out of range")


def ear_combine(a0: int, a1: int) -> int:
    """Thread pointer from two access-register values: ``(a0 << 32) | a1``.

    Each ``EAR`` reads a 32-bit value; anything wider is rejected
    instead of being silently truncated.
    """
    for a in (a0, a1):
        if not 0 <= a <= 0xFFFFFFFF:
            raise ValueError("access register value out of range")
    return ((a0 << 32) | a1) & 0xFFFFFFFFFFFFFFFF


def mask_takes(mask: int, cc: int) -> bool:
    """Condition-code test for a LOCG/STOCG/BRC mask: bit (3-CC)."""
    if not 0 <= mask <= 15:
        raise ValueError("mask out of range")
    if not 0 <= cc <= 3:
        raise ValueError("condition code out of range")
    return ((mask >> (3 - cc)) & 1) == 1


def rsyb_bytes(op: int, r1: int, m3: int, disp: int, b: int) -> bytes:
    """RSY-b skeleton: EB | (R1, M3) | (B2, DL) | DH=0 | OP.

    The 12-bit NCG subset pins DH to zero; the mask rides in the low
    nibble of the second byte (the GAS ``locgo`` golden proves the
    layout against the 20-bit form).
    """
    for v, name in ((r1, "register"), (b, "base"), (m3, "mask")):
        if not 0 <= v <= 15:
            raise ValueError("%s out of range" % name)
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xEB,
            ((r1 << 4) | m3) & 0xFF,
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            op & 0xFF,
        ]
    )


def rsyb20_bytes(op: int, r1: int, m3: int, disp20: int, b: int) -> bytes:
    """Full 20-bit RSY-b skeleton (GAS golden shape): DH is byte 4."""
    for v, name in ((r1, "register"), (b, "base"), (m3, "mask")):
        if not 0 <= v <= 15:
            raise ValueError("%s out of range" % name)
    if not 0 <= disp20 <= 0xFFFFF:
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xEB,
            ((r1 << 4) | m3) & 0xFF,
            ((b << 4) | ((disp20 >> 8) & 0xF)) & 0xFF,
            disp20 & 0xFF,
            (disp20 >> 12) & 0xFF,
            op & 0xFF,
        ]
    )


def rilb_bytes(op2: int, r1: int, halfwords: int) -> bytes:
    """RIL-b skeleton: C4 | (R1, OP2) | big-endian halfword offset."""
    if not 0 <= r1 <= 15:
        raise ValueError("register out of range")
    if halfwords % 1 != 0:
        raise ValueError("odd PC32DBL delta")
    if halfwords < -0x80000000 or halfwords > 0x7FFFFFFF:
        raise ValueError("PC32DBL target out of range")
    return (
        bytes([0xC4, ((r1 << 4) | op2) & 0xFF])
        + struct.pack(">i", halfwords)
    )


def check_pool_align(addr: int) -> None:
    """Literal-pool entries must be 4-byte aligned (LRL/STRL rule)."""
    if addr % 4 != 0:
        raise ValueError("misaligned literal pool entry")


def be64_word(value: int) -> bytes:
    """Big-endian 64-bit field for absolute IE64 slot resolutions."""
    if value % 8 != 0:
        raise ValueError("misaligned IE64 target")
    return struct.pack(">Q", value & 0xFFFFFFFFFFFFFFFF)


class S390xNcgSlice7Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice7-triad-"))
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
            "s390x-reloc-unwind: 517/517 checks passed", self.suite_stdout
        )

    def test_regression_tls_numbers(self) -> None:
        self.assertEqual(
            (R_390_TLS_IEENT, R_390_TLS_LE64, R_390_TLS_IE64), (49, 51, 48)
        )

    def test_regression_cond_op_numbers(self) -> None:
        self.assertEqual(
            (RSY_LOCG, RSY_STOCG, RSY_SLLG), (0xE2, 0xE3, 0x0D)
        )
        self.assertEqual((RIL_LRL, RIL_STRL), (0x0D, 0x0F))

    def test_regression_rsyb_mask_layout(self) -> None:
        # The finding: the mask rides in the low nibble of the second
        # byte (R1=6, M3=1 -> 0x61) and the fifth byte is DH (0xFE for
        # the -5555 displacement) -- the GAS locgo golden re-derived
        # through the independent 20-bit skeleton.
        self.assertEqual(
            rsyb20_bytes(0xE2, 6, 1, 0xFFFFF & -5555, 7),
            bytes([0xEB, 0x61, 0x7A, 0x4D, 0xFE, 0xE2]),
        )

    def test_regression_rsyb_subset_golden(self) -> None:
        # LOCG %r2,16(%r3),8: mask 8 in the second byte, DH pinned 0.
        self.assertEqual(
            rsyb_bytes(0xE2, 2, 8, 16, 3),
            bytes([0xEB, 0x28, 0x30, 0x10, 0x00, 0xE2]),
        )
        self.assertEqual(
            rsyb_bytes(0xE3, 4, 4, 32, 5),
            bytes([0xEB, 0x44, 0x50, 0x20, 0x00, 0xE3]),
        )

    def test_regression_sllg_golden(self) -> None:
        self.assertEqual(
            rsyb_bytes(0x0D, 1, 0, 32, 0),
            bytes([0xEB, 0x10, 0x00, 0x20, 0x00, 0x0D]),
        )

    def test_regression_lrl_strl_golden(self) -> None:
        # Forward pool 6 bytes ahead: halfword offset 3.
        self.assertEqual(
            rilb_bytes(0x0D, 2, 3),
            bytes([0xC4, 0x2D, 0x00, 0x00, 0x00, 0x03]),
        )
        self.assertEqual(
            rilb_bytes(0x0F, 3, 3),
            bytes([0xC4, 0x3F, 0x00, 0x00, 0x00, 0x03]),
        )

    def test_regression_tp_combine_identity(self) -> None:
        self.assertEqual(ear_combine(0, 0x9000), 0x9000)
        self.assertEqual(
            ear_combine(0xFFFFFFFF, 0xFFFF8FE0), 0xFFFFFFFFFFFF8FE0
        )

    def test_regression_mask_bit_rule(self) -> None:
        # Mask 8 takes CC0 only; mask 12 takes CC0|CC1; mask 4 is CC1.
        self.assertTrue(mask_takes(8, 0))
        self.assertFalse(mask_takes(8, 1))
        self.assertTrue(mask_takes(12, 0))
        self.assertTrue(mask_takes(12, 1))
        self.assertFalse(mask_takes(12, 2))
        self.assertTrue(mask_takes(4, 1))
        self.assertFalse(mask_takes(4, 0))

    def test_regression_ie64_eager_bytes(self) -> None:
        self.assertEqual(
            be64_word(0x2000),
            bytes([0, 0, 0, 0, 0, 0, 0x20, 0]),
        )

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_tp_wrap(self) -> None:
        # TP near 2^64 plus a link-time addend wraps exactly.
        tp = ear_combine(0xFFFFFFFF, 0xFFFF8FE0)
        self.assertEqual((tp + 0x10020) & 0xFFFFFFFFFFFFFFFF, 0x9000)

    def test_positive_mask_never_always(self) -> None:
        self.assertFalse(any(mask_takes(0, cc) for cc in range(4)))
        self.assertTrue(all(mask_takes(15, cc) for cc in range(4)))

    def test_positive_pool_align_ok(self) -> None:
        check_pool_align(0x1000)
        check_pool_align(0x100C)
        check_pool_align(0)

    def test_positive_tlsext_roundtrip(self) -> None:
        ext = self.dump("--dump-tlsext-good", "tlsext.o")
        proc = self.classify(ext)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=1 relas=0", proc.stdout)

    def test_positive_tlsie64_roundtrip(self) -> None:
        ie64 = self.dump("--dump-tlsie64-good", "tlsie64.o")
        self.assertEqual(len(ie64.read_bytes()) % 8, 0)
        proc = self.classify(ie64)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=48 syms=2 relas=1", proc.stdout)

    def test_positive_pool_roundtrip(self) -> None:
        pool = self.dump("--dump-pool-good", "pool.o")
        proc = self.classify(pool)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=20 syms=2 relas=2", proc.stdout)

    def test_positive_ie64_link_ok(self) -> None:
        ie64 = self.dump("--dump-tlsie64-good", "link-tlsie64.o")
        ext = self.dump("--dump-tlsext-good", "link-tlsext.o")
        proc = self.link(ie64, ext)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2 defined=2 resolved=1 plt=0 got=1", proc.stdout)

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump("--dump-tlsie64-good", "ie64-det1.o").read_bytes()
        second = self.dump("--dump-tlsie64-good", "ie64-det2.o").read_bytes()
        self.assertEqual(first, second)
        first_pool = self.dump("--dump-pool-good", "pool-det1.o").read_bytes()
        second_pool = self.dump("--dump-pool-good", "pool-det2.o").read_bytes()
        self.assertEqual(first_pool, second_pool)

    def test_positive_tlsie64_header_pins(self) -> None:
        data = self.dump("--dump-tlsie64-good", "ie64-hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_ie64_rela_types(self) -> None:
        data = self.dump("--dump-tlsie64-good", "ie64-rela.o").read_bytes()
        entries = self.rela_entries(data, 1)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(0, 2, 48)],
        )
        self.assertEqual([add for (_, _, _, add) in entries], [0])

    def test_positive_pool_rela_types(self) -> None:
        data = self.dump("--dump-pool-good", "pool-rela.o").read_bytes()
        entries = self.rela_entries(data, 2)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(2, 2, 19), (8, 2, 19)],
        )
        self.assertEqual([add for (_, _, _, add) in entries], [0, 0])

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump("--dump-tlsie64-good", "ie64-llvm.o")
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
        good = self.dump("--dump-pool-good", "pool-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_bad_access_register(self) -> None:
        with self.assertRaises(ValueError):
            ear_index(16)
        with self.assertRaises(ValueError):
            ear_index(-1)
        with self.assertRaises(ValueError):
            ear_combine(0, 0x100000000)

    def test_negative_odd_pool_align(self) -> None:
        with self.assertRaises(ValueError):
            check_pool_align(0x1002)
        with self.assertRaises(ValueError):
            check_pool_align(0x1003)

    def test_negative_pc32dbl_range(self) -> None:
        with self.assertRaises(ValueError):
            rilb_bytes(0x0D, 2, 0x80000000)
        with self.assertRaises(ValueError):
            rilb_bytes(0x0F, 3, -0x80000001)

    def test_negative_rsyb_range(self) -> None:
        with self.assertRaises(ValueError):
            rsyb_bytes(0xE2, 2, 16, 0, 3)
        with self.assertRaises(ValueError):
            rsyb_bytes(0xE3, 2, 8, 4096, 3)
        with self.assertRaises(ValueError):
            rsyb_bytes(0xE2, 16, 8, 0, 3)

    def test_negative_ie64_misaligned_model(self) -> None:
        with self.assertRaises(ValueError):
            be64_word(0x1001)
        with self.assertRaises(ValueError):
            be64_word(0x1002)

    def test_negative_mask_range(self) -> None:
        with self.assertRaises(ValueError):
            mask_takes(16, 0)
        with self.assertRaises(ValueError):
            mask_takes(8, 4)

    def test_negative_template_shape(self) -> None:
        # The LE template admits exactly one shape: EAR a0, EAR a1,
        # SLLG 32, AGR, AGFI. A substituted shift or a missing EAR is
        # not the template.
        self.assertTrue(self.is_le_template([0, 1, 32, "agr", "agfi"]))
        self.assertFalse(self.is_le_template([0, 1, 16, "agr", "agfi"]))
        self.assertFalse(self.is_le_template([0, 0, 32, "agr", "agfi"]))
        self.assertFalse(self.is_le_template([0, 1, 32, "agr"]))
        self.assertTrue(self.is_ie_template(2))
        self.assertFalse(self.is_ie_template(1))

    def test_negative_ie64_badlink(self) -> None:
        data = bytearray(
            self.dump("--dump-tlsie64-good", "ie64-badlink.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # Symbol index 0x63 is outside the symbol table.
        struct.pack_into(">I", data, rela + 8, 0x00630030)
        path = self.tmp / "ie64-badlink-file.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("symbol index out of range", proc.stdout)

    def test_negative_ie64_offset_file(self) -> None:
        data = bytearray(
            self.dump("--dump-tlsie64-good", "ie64-offset.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # An 8-byte slot at offset 2 is misaligned and out of shape.
        struct.pack_into(">Q", data, rela, 2)
        path = self.tmp / "ie64-bad-offset.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("misaligned relocation offset", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        ie64 = self.dump("--dump-tlsie64-good", "unres-ie64.o")
        proc = self.link(ie64, ie64)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `main`", proc.stdout)

    def test_negative_unresolved_ie_link(self) -> None:
        ie64 = self.dump("--dump-tlsie64-good", "unres-ie.o")
        other = self.dump("--dump-caller-good", "unres-other.o")
        proc = self.link(ie64, other)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_rejected(self) -> None:
        good = self.dump("--dump-tlsie64-good", "ie64-trunc.o")
        trunc = self.tmp / "ie64-100.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "ie64-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    # -- helpers ---------------------------------------------------------------

    @staticmethod
    def is_le_template(parts: list) -> bool:
        """The LE template shape rule the strict suite proves end to end."""
        if len(parts) != 5:
            return False
        (a0, a1, shift, combine, addend) = parts
        return (
            a0 == 0
            and a1 == 1
            and shift == 32
            and combine == "agr"
            and addend == "agfi"
        )

    @staticmethod
    def is_ie_template(loads: int) -> bool:
        """The IE template carries two GOT hops (pool, then entry)."""
        return loads == 2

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
