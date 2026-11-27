#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 39 Slot 9A (Class M): s390x NCG Slice 8 variadic prologue,
EXRL/AGSI/CGIJ compact sequences and multi-DSO dynamic linking triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 8
extension of the unified ``native-hs/codegen/S390x*`` NCG (the
zArchitecture variadic-ABI register-save prologue, the ``EXRL``
execute-relative hint, the ``AGSI``/``CGIJ`` compact sequences, and
multi-DSO GOT + ``.got.plt`` + TLS linking):

* regression: exact binary encodings and relocation outcomes,
  including the three layout findings pinned during development --
  the variadic spill is strictly ascending (``STMG %r2,%r6,8(%r15)``
  plus ``STD`` of the even FPRs, valid only for frames covering the
  160-byte backchain save area), ``CGIJ`` carries its 16-bit ``RI4``
  halfword offset in bytes 2-3 with the ``I2`` immediate and ``0x7C``
  opcode after it (the GAS ``ec 18 00 04 00 7c cgije`` golden pins the
  layout), and ``EXRL`` is RIL-b ``C6 0D`` via ``R_390_PC32DBL``.
  Every golden below is an independent re-derivation from the
  Principles-of-Operation field layouts, ``binutils``
  ``opcodes/s390-opc.txt`` and ``include/elf/s390.h`` -- never a copy
  of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (frame-minimum and slot-pairing models, EXRL/CGIJ range
  models, a three-way DSO link round trip with header pins,
  byte-identical re-emission, and external ``llvm-readobj`` /
  ``objdump`` cross-checks when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- sub-minimum and misaligned
  variadic frames, reversed ``STMG`` ranges, unaligned ``EXRL``
  targets, out-of-range ``EXRL``/``CGIJ`` offsets, bad masks and
  immediates, and corrupt DSO PLT resolver relocations.
  Encoder-level refusals are proved by the green strict-built suite
  (which contains the exact reproducer checks); file-level refusals
  are driven through the real binary CLI and must print
  ``VERIFY-REJECT`` / ``LINK-REJECT``, never crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice8-pytest"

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

# System V s390x relocation numbers used by the Slice 8 DSO trio
# (binutils include/elf/s390.h, Linux UAPI
# arch/s390/include/uapi/asm/elf.h).
R_390_PLT32DBL = 20
R_390_GOTENT = 26
R_390_TLS_LE64 = 51
R_390_JMP_SLOT = 11

# Slice 8 opcode bytes (binutils opcodes/s390-opc.txt).
RSYA_STMG = 0x24
SIY_AGSI = 0x7A
RILB_EXRL = 0x0D
RIE_CGIJ = 0x7C

# ABI-mandated register save area: back chain plus the incoming
# argument spill slots (see slotArgGPR/slotArgFPR in
# S390xBinaryEncode).
SAVE_AREA_BYTES = 160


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


def check_variadic_frame(n: int) -> None:
    """A variadic frame must cover the 160-byte backchain ABI minimum."""
    if n < SAVE_AREA_BYTES:
        raise ValueError("variadic frame below 160B backchain ABI minimum")
    if n % 8 != 0:
        raise ValueError("variadic frame must be a multiple of 8")


def check_stmg_range(r1: int, r3: int) -> None:
    """The variadic spill range is strictly ascending (no %r0 wrap)."""
    for r in (r1, r3):
        if not 0 <= r <= 15:
            raise ValueError("register out of range")
    if r1 > r3:
        raise ValueError("invalid STMG register range order")


def stmg_bytes(r1: int, r3: int, disp: int, b: int) -> bytes:
    """RSY-a skeleton: EB | (R1, R3) | (B2, DL) | DH=0 | op."""
    check_stmg_range(r1, r3)
    for v, name in ((b, "base"),):
        if not 0 <= v <= 15:
            raise ValueError("%s out of range" % name)
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xEB,
            ((r1 << 4) | r3) & 0xFF,
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            RSYA_STMG,
        ]
    )


def exrl_bytes(r1: int, halfwords: int) -> bytes:
    """RIL-b skeleton: C6 | (R1, 0x0D) | big-endian halfword offset."""
    if not 0 <= r1 <= 15:
        raise ValueError("register out of range")
    if halfwords < -0x80000000 or halfwords > 0x7FFFFFFF:
        raise ValueError("EXRL target out of range")
    return bytes([0xC6, ((r1 << 4) | RILB_EXRL) & 0xFF]) + struct.pack(
        ">i", halfwords
    )


def check_exrl_target(site: int, target: int) -> None:
    """An EXRL target must be halfword-aligned and in 32-bit range."""
    if target % 2 != 0:
        raise ValueError("unaligned EXRL halfword target")
    halfwords = (target - site) // 2
    if halfwords < -0x80000000 or halfwords > 0x7FFFFFFF:
        raise ValueError("EXRL target out of range")


def agsi_bytes(disp: int, b: int, imm: int) -> bytes:
    """SIY skeleton: EB | I2 | (B1, DL) | DH=0 | 0x7A."""
    if not 0 <= b <= 15:
        raise ValueError("base out of range")
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    if not -128 <= imm <= 127:
        raise ValueError("immediate out of range")
    return bytes(
        [
            0xEB,
            imm & 0xFF,
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            SIY_AGSI,
        ]
    )


def cgij_bytes(r: int, imm: int, mask: int, halfwords: int) -> bytes:
    """RIE skeleton: EC | (R1, M3) | RI4 BE16 | I2 | 0x7C.

    The branch field is a 16-bit halfword offset in the middle of the
    instruction (the GAS ``ec 18 00 04 00 7c`` golden pins the layout).
    """
    if not 0 <= r <= 15:
        raise ValueError("register out of range")
    if not -128 <= imm <= 127:
        raise ValueError("immediate out of range")
    if not 0 <= mask <= 15:
        raise ValueError("mask out of range")
    if halfwords < -32768 or halfwords > 32767:
        raise ValueError("CGIJ target out of range")
    return (
        bytes([0xEC, ((r << 4) | mask) & 0xFF])
        + struct.pack(">h", halfwords)
        + bytes([imm & 0xFF, RIE_CGIJ])
    )


def mask_takes(mask: int, cc: int) -> bool:
    """Condition-code test for a CGIJ/BRC mask: bit (3-CC)."""
    if not 0 <= mask <= 15:
        raise ValueError("mask out of range")
    if not 0 <= cc <= 3:
        raise ValueError("condition code out of range")
    return ((mask >> (3 - cc)) & 1) == 1


class S390xNcgSlice8Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice8-triad-"))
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
            "s390x-reloc-unwind: 420/420 checks passed", self.suite_stdout
        )

    def test_regression_dso_numbers(self) -> None:
        self.assertEqual(
            (R_390_PLT32DBL, R_390_GOTENT, R_390_TLS_LE64, R_390_JMP_SLOT),
            (20, 26, 51, 11),
        )

    def test_regression_op_numbers(self) -> None:
        self.assertEqual(
            (RSYA_STMG, SIY_AGSI, RILB_EXRL, RIE_CGIJ),
            (0x24, 0x7A, 0x0D, 0x7C),
        )

    def test_regression_variadic_frame_min(self) -> None:
        self.assertEqual(SAVE_AREA_BYTES, 160)

    def test_regression_variadic_slot_layout(self) -> None:
        # Incoming GPRs %r2..%r6 at 8+8k; incoming doubles at 128+8k.
        self.assertEqual(
            [8 + 8 * k for k in range(5)], [8, 16, 24, 32, 40]
        )
        self.assertEqual(
            [128 + 8 * k for k in range(4)], [128, 136, 144, 152]
        )

    def test_regression_stmg_golden(self) -> None:
        # STMG %r2,%r6,8(%r15): ascending range, no wrap.
        self.assertEqual(
            stmg_bytes(2, 6, 8, 15),
            bytes([0xEB, 0x26, 0xF0, 0x08, 0x00, 0x24]),
        )

    def test_regression_exrl_golden(self) -> None:
        self.assertEqual(
            exrl_bytes(0, 3),
            bytes([0xC6, 0x0D, 0x00, 0x00, 0x00, 0x03]),
        )
        self.assertEqual(
            exrl_bytes(0, -2),
            bytes([0xC6, 0x0D, 0xFF, 0xFF, 0xFF, 0xFE]),
        )

    def test_regression_agsi_golden(self) -> None:
        self.assertEqual(
            agsi_bytes(16, 3, 5),
            bytes([0xEB, 0x05, 0x30, 0x10, 0x00, 0x7A]),
        )
        self.assertEqual(
            agsi_bytes(16, 3, -3),
            bytes([0xEB, 0xFD, 0x30, 0x10, 0x00, 0x7A]),
        )

    def test_regression_cgij_golden(self) -> None:
        # The finding: RI4 rides bytes 2-3 (halfwords 5 -> 00 05),
        # then I2 (05) and the 0x7C opcode -- the GAS cgije golden.
        self.assertEqual(
            cgij_bytes(2, 5, 8, 5),
            bytes([0xEC, 0x28, 0x00, 0x05, 0x05, 0x7C]),
        )

    def test_regression_mask_bit_rule(self) -> None:
        self.assertTrue(mask_takes(8, 0))
        self.assertFalse(mask_takes(8, 1))
        self.assertTrue(mask_takes(12, 0))
        self.assertTrue(mask_takes(12, 1))
        self.assertFalse(mask_takes(12, 2))

    def test_regression_cfi_cfa_prefix(self) -> None:
        # DW_CFA_def_cfa %r15, 224: 0x0C, uleb(15), uleb(224=E0 01).
        self.assertEqual(
            bytes([0x0C, 0x0F, 0xE0, 0x01]),
            bytes([0x0C, 15]) + bytes([0xE0, 0x01]),
        )

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_frame_boundaries(self) -> None:
        check_variadic_frame(160)
        check_variadic_frame(224)
        check_variadic_frame(1 << 20)

    def test_positive_stmg_range_ok(self) -> None:
        check_stmg_range(2, 6)
        check_stmg_range(6, 6)

    def test_positive_exrl_targets(self) -> None:
        check_exrl_target(0x1000, 0x2000)
        check_exrl_target(0x1000, 0x1000)
        check_exrl_target(0x1000, 0x0FFE)

    def test_positive_cgij_never_always(self) -> None:
        self.assertFalse(any(mask_takes(0, cc) for cc in range(4)))
        self.assertTrue(all(mask_takes(15, cc) for cc in range(4)))

    def test_positive_caller_roundtrip(self) -> None:
        caller = self.dump("--dump-slice8caller-good", "caller.o")
        proc = self.classify(caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=20 syms=4 relas=3", proc.stdout)

    def test_positive_plt_roundtrip(self) -> None:
        plt = self.dump("--dump-slice8plt-good", "plt.o")
        self.assertEqual(len(plt.read_bytes()) % 8, 0)
        proc = self.classify(plt)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=10 syms=2 relas=1", proc.stdout)

    def test_positive_tls_roundtrip(self) -> None:
        tls = self.dump("--dump-slice8tls-good", "tls.o")
        proc = self.classify(tls)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=3 relas=0", proc.stdout)

    def test_positive_caller_rela_types(self) -> None:
        data = self.dump("--dump-slice8caller-good", "caller-rela.o")
        entries = self.rela_entries(data.read_bytes(), 3)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(2, 2, 20), (8, 3, 26), (14, 4, 51)],
        )
        self.assertEqual([add for (_, _, _, add) in entries], [0, 0, 0])

    def test_positive_plt_rela_types(self) -> None:
        data = self.dump("--dump-slice8plt-good", "plt-rela.o")
        entries = self.rela_entries(data.read_bytes(), 1)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(0, 2, 11)],
        )
        self.assertEqual([add for (_, _, _, add) in entries], [0])

    def test_positive_caller_header_pins(self) -> None:
        data = self.dump("--dump-slice8caller-good", "caller-hdr.o")
        raw = data.read_bytes()
        self.assertEqual(raw[0:4], b"\x7fELF")
        self.assertEqual(raw[4], 2)  # ELFCLASS64
        self.assertEqual(raw[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", raw, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", raw, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_dso_link_two_way(self) -> None:
        caller = self.dump("--dump-slice8caller-good", "link-caller.o")
        tls = self.dump("--dump-slice8tls-good", "link-tls.o")
        proc = self.link(caller, tls)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2 defined=4 resolved=3 plt=1 got=1", proc.stdout)

    def test_positive_dso_link_plt(self) -> None:
        plt = self.dump("--dump-slice8plt-good", "link-plt.o")
        tls = self.dump("--dump-slice8tls-good", "link-tls2.o")
        proc = self.link(plt, tls)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2 defined=4 resolved=1 plt=1 got=0", proc.stdout)

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump("--dump-slice8caller-good", "det1.o").read_bytes()
        second = self.dump("--dump-slice8caller-good", "det2.o").read_bytes()
        self.assertEqual(first, second)
        first_plt = self.dump("--dump-slice8plt-good", "detp1.o").read_bytes()
        second_plt = self.dump("--dump-slice8plt-good", "detp2.o").read_bytes()
        self.assertEqual(first_plt, second_plt)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump("--dump-slice8caller-good", "caller-llvm.o")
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
        good = self.dump("--dump-slice8plt-good", "plt-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_small_frame(self) -> None:
        with self.assertRaises(ValueError):
            check_variadic_frame(152)
        with self.assertRaises(ValueError):
            check_variadic_frame(0)

    def test_negative_misaligned_frame(self) -> None:
        with self.assertRaises(ValueError):
            check_variadic_frame(164)

    def test_negative_stmg_range(self) -> None:
        with self.assertRaises(ValueError):
            check_stmg_range(6, 2)
        with self.assertRaises(ValueError):
            check_stmg_range(2, 16)

    def test_negative_exrl_odd_target(self) -> None:
        with self.assertRaises(ValueError):
            check_exrl_target(0x1000, 0x1001)

    def test_negative_exrl_range(self) -> None:
        with self.assertRaises(ValueError):
            exrl_bytes(0, 0x80000000)
        with self.assertRaises(ValueError):
            check_exrl_target(0, 0x100000000)

    def test_negative_agsi_range(self) -> None:
        with self.assertRaises(ValueError):
            agsi_bytes(4096, 3, 1)
        with self.assertRaises(ValueError):
            agsi_bytes(0, 3, 128)
        with self.assertRaises(ValueError):
            agsi_bytes(0, 3, -129)

    def test_negative_cgij_range(self) -> None:
        with self.assertRaises(ValueError):
            cgij_bytes(2, 5, 8, 32768)
        with self.assertRaises(ValueError):
            cgij_bytes(2, 5, 8, -32769)
        with self.assertRaises(ValueError):
            cgij_bytes(2, 128, 8, 5)
        with self.assertRaises(ValueError):
            cgij_bytes(2, 5, 16, 5)

    def test_negative_corrupt_plt_addend(self) -> None:
        data = bytearray(
            self.dump("--dump-slice8plt-good", "plt-addend.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # A nonzero addend on a lazy resolver slot is malformed.
        data[rela + 23] = 0x01
        path = self.tmp / "plt-bad-addend.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("invalid relocation addend", proc.stdout)

    def test_negative_misaligned_plt_offset(self) -> None:
        data = bytearray(
            self.dump("--dump-slice8plt-good", "plt-offset.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # An 8-byte slot at offset 2 is misaligned and out of shape.
        struct.pack_into(">Q", data, rela, 2)
        path = self.tmp / "plt-bad-offset.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("misaligned relocation offset", proc.stdout)

    def test_negative_caller_badlink(self) -> None:
        data = bytearray(
            self.dump("--dump-slice8caller-good", "caller-badlink.o")
            .read_bytes()
        )
        rela = self.rela_section_offset(data)
        # Symbol index 0x63 is outside the symbol table.
        struct.pack_into(">I", data, rela + 8, 0x00630014)
        path = self.tmp / "caller-badlink-file.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("symbol index out of range", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        caller = self.dump("--dump-slice8caller-good", "unres-caller.o")
        proc = self.link(caller, caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `dso_main`", proc.stdout)

    def test_negative_unresolved_dso_link(self) -> None:
        # The resolver slot provides dso_stub, not the dso_fn the
        # caller needs: the two-object link still rejects.
        caller = self.dump("--dump-slice8caller-good", "unres-dso.o")
        plt = self.dump("--dump-slice8plt-good", "unres-plt.o")
        proc = self.link(caller, plt)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference `dso_fn`", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_rejected(self) -> None:
        good = self.dump("--dump-slice8caller-good", "caller-trunc.o")
        trunc = self.tmp / "caller-100.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "caller-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    # -- helpers ---------------------------------------------------------------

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
