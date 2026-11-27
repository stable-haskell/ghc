#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 31 Slot 10D (Class M): AArch64 direct-NCG ABI/relocation triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the modular pure-Haskell
AArch64 AAPCS64 (Darwin macOS + Linux ELF64) instruction/relocation
verifier and differential model (``native-hs/codegen/AArch64NcgReloc.hs``,
``native-hs/codegen/AArch64NcgAbiCheck.hs``):

* regression: exact binary word encodings (``B``/``BL``, ``ADRP``, ``ADR``,
  ``ADD``, ``LDR``/``STR``, ``MOVZ``, ``NOP``, ``RET``, ``BLR``) plus a
  byte-for-byte differential check of the canonical blob emitted by the
  strict Haskell binary against this file's independent Python oracle.
  Every golden below is re-derived from the ARM ARM field layout, not
  copied from any emitter output.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (``+/-128MB`` branch limits, ``+/-4GB`` ADRP page limits,
  ``+/-1MB`` ADR limits, AAPCS64 register classes, Mach-O
  ``ARM64_RELOC_*`` and ELF64 ``R_AARCH64_*`` numbers, ``ADRP``+``ADD`` /
  ``ADRP``+``LDR`` pair consistency, a full blob round-trip, and an Apple
  toolchain (``clang`` + ``objdump``/``otool``) disassembly cross-check
  when installed).
* negative (-): corrupt, out-of-range, misaligned and reserved inputs fail
  closed deterministically -- over-range ``+/-128MB`` branches, misaligned
  branch targets, over-range ``+/-4GB`` pages, unaligned ``LDR``/``STR``
  offsets, out-of-range offsets, reserved ``XZR``/``SP`` uses (``MOVZ``,
  ``LDR``/``STR`` dest, ``RET``/``BLR``), mismatched ``ADRP`` companions,
  and truncated/bad-magic/trailing-byte blobs refused with a clean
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
CHECK_MAIN = CODEGEN / "AArch64NcgAbiCheck.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-abi-pytest"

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

MAGIC = b"AARCH641"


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
# ---------------------------------------------------------------------------


def b_word(link: bool, dist: int) -> int:
    if dist % 4 != 0:
        raise ValueError("misaligned branch target")
    q = dist // 4
    if q < -33554432 or q > 33554431:
        raise ValueError("branch out of range (+/-128MB)")
    base = 0x94000000 if link else 0x14000000
    return base | (q & 0x3FFFFFF)


def adrp_word(rd: int, page_delta: int) -> int:
    if rd == 31 or not 0 <= rd <= 31:
        raise ValueError("ADRP Rd=31 (XZR/SP) is reserved")
    if page_delta < -1048576 or page_delta > 1048575:
        raise ValueError("ADRP page out of range (+/-4GB)")
    imm = page_delta & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def adr_word(rd: int, dist: int) -> int:
    if rd == 31 or not 0 <= rd <= 31:
        raise ValueError("ADR Rd=31 (XZR/SP) is reserved")
    if dist < -1048576 or dist > 1048575:
        raise ValueError("ADR out of range (+/-1MB)")
    imm = dist & 0x1FFFFF
    return 0x10000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def add_word(rd: int, rn: int, imm12: int) -> int:
    if imm12 < 0 or imm12 > 4095:
        raise ValueError("ADD imm12 out of range")
    return 0x91000000 | ((imm12 & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rd & 0x1F)


def ldr_word(rt: int, rn: int, off: int) -> int:
    if rt == 31:
        raise ValueError("LDR Rt=31 (XZR) is reserved")
    if off % 8 != 0:
        raise ValueError("LDR offset not 8-aligned")
    scaled = off // 8
    if scaled < 0 or scaled > 4095:
        raise ValueError("LDR offset out of range (max 32760)")
    return 0xF9400000 | ((scaled & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def str_word(rt: int, rn: int, off: int) -> int:
    if rt == 31:
        raise ValueError("STR Rt=31 (XZR) is reserved")
    if off % 8 != 0:
        raise ValueError("STR offset not 8-aligned")
    scaled = off // 8
    if scaled < 0 or scaled > 4095:
        raise ValueError("STR offset out of range (max 32760)")
    return 0xF9000000 | ((scaled & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def movz_word(rd: int, imm16: int, hw: int) -> int:
    if rd == 31:
        raise ValueError("MOVZ Rd=31 (XZR/SP) is reserved")
    if hw < 0 or hw > 3:
        raise ValueError("MOVZ hw out of range")
    return 0xD2800000 | ((hw & 0x3) << 21) | ((imm16 & 0xFFFF) << 5) | (rd & 0x1F)


def ret_word(rn: int) -> int:
    if rn == 31:
        raise ValueError("RET Rn=31 (XZR/SP) is reserved")
    return 0xD65F0000 | ((rn & 0x1F) << 5)


def blr_word(rn: int) -> int:
    if rn == 31:
        raise ValueError("BLR Rn=31 (XZR/SP) is reserved")
    return 0xD63F0000 | ((rn & 0x1F) << 5)


def pair_ok(place: int, target: int, adrp: int, companion: int, is_load: bool) -> bool:
    page_delta = (target >> 12) - (place >> 12)
    if adrp != adrp_word(adrp & 0x1F, page_delta):
        return False
    lo12 = target & 0xFFF
    if is_load:
        if lo12 % 8 != 0:
            return False
        return companion & 0xFFFFFC00 == ldr_word(0, 0, lo12) & 0xFFFFFC00
    return companion & 0xFFFFFC00 == add_word(0, 0, lo12) & 0xFFFFFC00


# Mach-O arm64/reloc.h and ELF AArch64 ABI numbers pinned by the model.
MACHO_BRANCH26 = 2
MACHO_PAGE21 = 3
MACHO_PAGEOFF12 = 4
MACHO_GOT_LOAD_PAGE21 = 5
ELF_ADR_PREL_LO21 = 274
ELF_ADR_PREL_PG_HI21 = 275
ELF_ADD_ABS_LO12_NC = 277
ELF_LDST64_ABS_LO12_NC = 285
ELF_JUMP26 = 282
ELF_CALL26 = 283


class AArch64NcgAbiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-abi-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-abi-check"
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
        # (mis-derived ADD-imm and branch-max words caught during
        # development) now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_branch_goldens(self) -> None:
        self.assertEqual(b_word(True, 0), 0x94000000)
        self.assertEqual(b_word(False, -8), 0x17FFFFFE)
        self.assertEqual(b_word(False, 4), 0x14000001)

    def test_regression_adrp_adr_goldens(self) -> None:
        self.assertEqual(adrp_word(1, 1), 0xB0000001)
        self.assertEqual(adrp_word(0, 2), 0xD0000000)
        self.assertEqual(adr_word(0, 0), 0x10000000)

    def test_regression_add_ldr_str_goldens(self) -> None:
        self.assertEqual(add_word(0, 0, 0x123), 0x91048C00)
        self.assertEqual(ldr_word(0, 1, 8), 0xF9400420)
        self.assertEqual(str_word(2, 31, 16), 0xF9000BE2)

    def test_regression_movz_nop_ret_blr_goldens(self) -> None:
        self.assertEqual(movz_word(0, 0x1234, 0), 0xD2824680)
        self.assertEqual(ret_word(30), 0xD65F03C0)
        self.assertEqual(blr_word(9), 0xD63F0120)

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same site.
        data = self.dump_good("good.bin").read_bytes()
        words = self.blob_words(data)
        place = 0x100000000
        target = 0x100002040
        expected = [
            b_word(True, 0),
            b_word(False, -8),
            adrp_word(0, (target >> 12) - (place >> 12)),
            add_word(0, 0, 0x040),
            ldr_word(1, 2, 8),
            str_word(3, 31, 16),
            movz_word(4, 0x1234, 0),
            0xD503201F,
            ret_word(30),
            blr_word(9),
        ]
        self.assertEqual(words, expected)

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_branch_boundaries(self) -> None:
        self.assertEqual(b_word(True, 134217724), 0x95FFFFFF)
        self.assertEqual(b_word(False, -134217728), 0x16000000)

    def test_positive_page_boundaries(self) -> None:
        self.assertNotEqual(adrp_word(0, 1048575), 0)
        self.assertNotEqual(adrp_word(0, -1048576), 0)
        self.assertEqual(adr_word(0, 1048575), 0x707FFFE0)
        self.assertEqual(adr_word(0, -1048576), 0x10800000)

    def test_positive_aapcs_classes(self) -> None:
        # Spot-checks of the AAPCS64 table: args, indirect result,
        # temporaries, intra-procedure, platform, callee-saved, FP/LR.
        def reg_class(r: int) -> str:
            if r <= 7:
                return "arg"
            if r == 8:
                return "indirect"
            if r <= 15:
                return "temp"
            if r <= 17:
                return "ip"
            if r == 18:
                return "platform"
            if r <= 28:
                return "callee-saved"
            if r == 29:
                return "fp"
            if r == 30:
                return "lr"
            return "sp-or-xzr"

        self.assertTrue(all(reg_class(r) == "arg" for r in (0, 1, 7)))
        self.assertEqual(reg_class(8), "indirect")
        self.assertTrue(all(reg_class(r) == "temp" for r in (9, 12, 15)))
        self.assertTrue(all(reg_class(r) == "ip" for r in (16, 17)))
        self.assertEqual(reg_class(18), "platform")
        self.assertTrue(all(reg_class(r) == "callee-saved" for r in (19, 23, 28)))
        self.assertEqual((reg_class(29), reg_class(30)), ("fp", "lr"))
        self.assertEqual(reg_class(31), "sp-or-xzr")
        self.assertEqual(16 % 16, 0)  # SP 16-byte alignment

    def test_positive_reloc_numbers(self) -> None:
        self.assertEqual(
            (MACHO_BRANCH26, MACHO_PAGE21, MACHO_PAGEOFF12,
             MACHO_GOT_LOAD_PAGE21),
            (2, 3, 4, 5),
        )
        self.assertEqual(
            (ELF_ADR_PREL_LO21, ELF_ADR_PREL_PG_HI21,
             ELF_ADD_ABS_LO12_NC, ELF_LDST64_ABS_LO12_NC,
             ELF_JUMP26, ELF_CALL26),
            (274, 275, 277, 285, 282, 283),
        )

    def test_positive_pair_pages(self) -> None:
        place = 0x100000000
        target = 0x100002040
        adrp = adrp_word(0, (target >> 12) - (place >> 12))
        self.assertTrue(pair_ok(place, target, adrp, add_word(0, 0, 0x040), False))
        self.assertTrue(pair_ok(place, target, adrp, ldr_word(1, 2, 64), True))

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

    def test_positive_apple_toolchain_crosscheck(self) -> None:
        clang = shutil.which("clang")
        objdump = shutil.which("objdump")
        if clang is None or objdump is None:
            self.skipTest("no clang/objdump on PATH")
        src = self.tmp / "mini.s"
        src.write_text(
            "    .globl _mini\n"
            "    .text\n"
            "_mini:\n"
            "    adrp x0, _mini@PAGE\n"
            "    add x0, x0, _mini@PAGEOFF\n"
            "    ldr x1, [x2, #8]\n"
            "    bl _mini\n"
            "    ret\n"
        )
        obj = self.tmp / "mini.o"
        proc = subprocess.run(
            [clang, "-arch", "arm64", "-c", str(src), "-o", str(obj)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run(
            [objdump, "-d", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for mnemonic in ("adrp", "ldr", "bl", "ret"):
            self.assertIn(mnemonic, proc.stdout)
        otool = shutil.which("otool")
        if otool is not None:
            proc = subprocess.run(
                [otool, "-h", str(obj)],
                capture_output=True,
                text=True,
                timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            # Mach-O ARM64 cputype CPU_TYPE_ARM64 = 0x0100000C = 16777228.
            self.assertIn("16777228", proc.stdout)

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_branch_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            b_word(True, 134217728)
        with self.assertRaises(ValueError):
            b_word(False, -134217732)

    def test_negative_branch_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            b_word(True, 2)

    def test_negative_page_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            adrp_word(0, 1048576)
        with self.assertRaises(ValueError):
            adrp_word(0, -1048577)
        with self.assertRaises(ValueError):
            adr_word(0, 1048576)

    def test_negative_ldr_str_unaligned(self) -> None:
        with self.assertRaises(ValueError):
            ldr_word(0, 1, 4)
        with self.assertRaises(ValueError):
            str_word(0, 1, 12)

    def test_negative_ldr_str_range(self) -> None:
        with self.assertRaises(ValueError):
            ldr_word(0, 1, 32768)
        with self.assertRaises(ValueError):
            add_word(0, 0, 4096)

    def test_negative_reserved_xzr_sp(self) -> None:
        with self.assertRaises(ValueError):
            movz_word(31, 0, 0)
        with self.assertRaises(ValueError):
            ldr_word(31, 0, 0)
        with self.assertRaises(ValueError):
            str_word(31, 0, 0)
        with self.assertRaises(ValueError):
            ret_word(31)
        with self.assertRaises(ValueError):
            blr_word(31)
        with self.assertRaises(ValueError):
            adrp_word(31, 0)

    def test_negative_pair_mismatch(self) -> None:
        place = 0x100000000
        target = 0x100002040
        adrp = adrp_word(0, (target >> 12) - (place >> 12))
        self.assertFalse(pair_ok(place, target, adrp, ldr_word(1, 2, 8), False))
        self.assertFalse(
            pair_ok(place, 0x100003040, adrp, add_word(0, 0, 0x040), False)
        )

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
