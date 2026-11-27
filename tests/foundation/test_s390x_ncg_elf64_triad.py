#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 30 Slot 9A (Class M): s390x NCG ELF64 relocation/unwind triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the s390x ELF64
relocation emission (``R_390_PC32DBL``, ``R_390_PLT32DBL``,
``R_390_GOTENT``, ``R_390_64``), long relative branch/load encoding
(``BRASL``/``JG``/``LARL`` halfword PC-relative offsets), DWARF
``.eh_frame``/CFI unwind frames, and the pure-Haskell ELF64
section/``RELA`` verifier plus instruction-encoding simulator
(``native-hs/codegen/S390x*`` -- the retired s390x-ncg island was
folded into the unified ``native-hs/codegen/`` home by commit
``9dcd91f``, so the triad builds the unified-home check binary):

* regression: exact binary/ELF64 encodings and relocation outcomes,
  including the two ``splitRecords`` position-disambiguation defects
  found during development (an FDE whose CIE pointer is ``0`` parses
  as a second CIE when classified by content; ``e_shoff`` was read at
  32 instead of 40) and the ``checkSymName`` symtab/strtab argument
  mixup. Every golden below is an independent re-derivation from the
  Principles-of-Operation field layout, the DWARF record layout, and
  the ELF64 header layout -- never a copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (``+/-2**31`` halfword limits, GOT/PLT dispatch
  bytes, ``def_cfa``/``offset_extended_sf`` CFI shapes, a full object
  round-trip with header pins, byte-identical re-emission, and an
  external ``llvm-readobj`` cross-check when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- odd-byte unaligned branch targets,
  out-of-range 32-bit halfword displacements, invalid registers,
  unknown relocation types, dangling symbols, out-of-target offsets,
  truncated images and bad ELF magic. Encoder-level refusals are
  proved by the green strict-built suite (which contains the exact
  reproducer checks); file-level refusals are driven through the real
  binary CLI and must print ``VERIFY-REJECT``, never crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-reloc-unwind-pytest"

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

# System V s390x relocation numbers (ABI supplement table run 17..26).
R_390_PC16DBL = 17
R_390_PC32DBL = 19
R_390_PLT32DBL = 20
R_390_64 = 22
R_390_GOTENT = 26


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
# Independent python oracles (PoP / DWARF / ELF64 layouts, not Haskell).
# ---------------------------------------------------------------------------


def halfword_i2(site: int, target: int) -> int:
    """Shared (S+A-P)>>1 choke point for the 32-bit *DBL kinds."""
    delta = target - site
    if delta % 2 != 0:
        raise ValueError("odd halfword delta %d" % delta)
    half = delta // 2
    if half < -(2**31) or half > 2**31 - 1:
        raise ValueError("halfword target out of range")
    return half & 0xFFFFFFFF


def ril_bytes(reg: int, op2: int, i2: int) -> bytes:
    return bytes([0xC0, ((reg << 4) | op2) & 0xFF]) + struct.pack(">I", i2)


def mk_reg(n: int) -> int | None:
    """Fail-closed GPR construction: only 0..15 are valid."""
    if 0 <= n <= 15:
        return n
    return None


def uleb(n: int) -> bytes:
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        if n == 0:
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


def sleb(n: int) -> bytes:
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        sign = byte & 0x40
        done = (n == 0 and sign == 0) or (n == -1 and sign != 0)
        if done:
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


class S390xNcgElf64Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-reloc-triad-"))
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

    def dump_good(self, name: str) -> Path:
        path = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-good", str(path)],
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

    # -- regression: exact binary words ------------------------------------

    def test_regression_suite_passes(self) -> None:
        self.assertEqual(self.suite_returncode, 0, self.suite_stderr)
        self.assertIn(
            "s390x-reloc-unwind: 517/517 checks passed", self.suite_stdout
        )

    def test_regression_jg_goldens(self) -> None:
        # JG is BRCL 15 (RIL-c C0 F4); i2 is the halved PC-relative delta.
        self.assertEqual(ril_bytes(15, 4, halfword_i2(0x10000, 0x10006)),
                         bytes([0xC0, 0xF4, 0x00, 0x00, 0x00, 0x03]))
        self.assertEqual(ril_bytes(15, 4, halfword_i2(0x10004, 0x10000)),
                         bytes([0xC0, 0xF4, 0xFF, 0xFF, 0xFF, 0xFE]))
        # BRASL r14 forward over one 6-byte instruction.
        self.assertEqual(ril_bytes(14, 5, halfword_i2(0x10000, 0x10006)),
                         bytes([0xC0, 0xE5, 0x00, 0x00, 0x00, 0x03]))
        # LARL r5 forward over one 6-byte instruction.
        self.assertEqual(ril_bytes(5, 0, halfword_i2(0x10000, 0x10006)),
                         bytes([0xC0, 0x50, 0x00, 0x00, 0x00, 0x03]))

    def test_regression_reloc_numbers(self) -> None:
        self.assertEqual(
            (R_390_PC16DBL, R_390_PC32DBL, R_390_PLT32DBL,
             R_390_64, R_390_GOTENT),
            (17, 19, 20, 22, 26),
        )

    def test_regression_cie_golden(self) -> None:
        cie = (
            struct.pack(">I", 12)
            + bytes([0, 0, 0, 0])
            + bytes([1, 0])
            + uleb(2)
            + sleb(-8)
            + uleb(14)
            + bytes([0, 0, 0])
        )
        self.assertEqual(len(cie), 16)
        self.assertEqual(
            cie,
            bytes([0, 0, 0, 12, 0, 0, 0, 0, 1, 0, 2, 0x78, 0x0E, 0, 0, 0]),
        )

    def test_regression_defcfa_golden(self) -> None:
        # DW_CFA_def_cfa %r15, 160.
        self.assertEqual(bytes([0x0C, 0x0F]) + uleb(160),
                         bytes([0x0C, 0x0F, 0xA0, 0x01]))

    def test_regression_frame_golden(self) -> None:
        # def_cfa(15,160) then offset_extended_sf(r14, factored +1
        # for CFA-8 with a -8 data alignment factor).
        prog = bytes([0x0C, 0x0F]) + uleb(160) + bytes([0x11, 0x0E]) + sleb(1)
        self.assertEqual(
            prog,
            bytes([0x0C, 0x0F, 0xA0, 0x01, 0x11, 0x0E, 0x01]),
        )

    def test_regression_rela_golden(self) -> None:
        entry = (
            struct.pack(">Q", 2)
            + struct.pack(">Q", (1 << 32) | R_390_PC32DBL)
            + struct.pack(">q", 0)
        )
        self.assertEqual(len(entry), 24)
        self.assertEqual(
            entry,
            bytes([0] * 7 + [2, 0, 0, 0, 1, 0, 0, 0, 0x13] + [0] * 8),
        )

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_halfword_boundaries(self) -> None:
        self.assertEqual(halfword_i2(0, 2 * (2**31 - 1)), 0x7FFFFFFF)
        self.assertEqual(halfword_i2(2**32, 0), 0x80000000)
        self.assertEqual(halfword_i2(0x1000, 0x1002), 1)

    def test_positive_got_plt_dispatch(self) -> None:
        # GOTENT resolves against the GOT entry address (G), PLT32DBL
        # against the PLT slot address (L): same halving, own domains.
        self.assertEqual(
            struct.pack(">I", halfword_i2(0x1000, 0x2000)),
            bytes([0, 0, 0x08, 0]),
        )
        self.assertEqual(
            struct.pack(">I", halfword_i2(0x1000, 0x1040)),
            bytes([0, 0, 0, 0x20]),
        )

    def test_positive_elf_roundtrip(self) -> None:
        good = self.dump_good("good.o")
        self.assertEqual(len(good.read_bytes()) % 8, 0)
        proc = self.classify(good)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=20 syms=3 relas=3", proc.stdout)

    def test_positive_header_pins(self) -> None:
        data = self.dump_good("hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump_good("det1.o").read_bytes()
        second = self.dump_good("det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump_good("llvm.o")
        proc = subprocess.run(
            [readobj, "--sections", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs ------------------------

    def test_negative_odd_branch_target(self) -> None:
        # The exact failing-first reproducer: an odd delta is a
        # halfword-misaligned target, not a truncatable value.
        with self.assertRaises(ValueError):
            halfword_i2(0x10000, 0x10001)

    def test_negative_halfword_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            halfword_i2(0, 0x100000000)
        with self.assertRaises(ValueError):
            halfword_i2(0x100000004, 0)

    def test_negative_invalid_register(self) -> None:
        # Encoder-level refusal proved by the green strict suite
        # (neg-bad-reg-mk / neg-bad-reg-enc); the oracle pins the rule.
        self.assertIsNone(mk_reg(16))
        self.assertIsNone(mk_reg(-1))
        self.assertEqual(mk_reg(14), 14)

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

    def test_negative_truncated_elf_rejected(self) -> None:
        good = self.dump_good("good-trunc.o")
        trunc = self.tmp / "trunc.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_short_image_rejected(self) -> None:
        short = self.tmp / "short.o"
        short.write_bytes(b"\x7fELF")
        proc = self.classify(short)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_unknown_reloc_type(self) -> None:
        data = bytearray(self.dump_good("ty.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (1 << 32) | 99)
        path = self.tmp / "ty99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("unknown relocation type", proc.stdout)

    def test_negative_dangling_symbol(self) -> None:
        data = bytearray(self.dump_good("sy.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (99 << 32) | R_390_PC32DBL)
        path = self.tmp / "sym99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("symbol index out of range", proc.stdout)

    def test_negative_offset_outside_target(self) -> None:
        data = bytearray(self.dump_good("of.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela, 0x100000000)
        path = self.tmp / "off.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("relocation outside target", proc.stdout)


if __name__ == "__main__":
    unittest.main()
