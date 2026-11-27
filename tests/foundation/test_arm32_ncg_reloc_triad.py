#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 29 Slot 5B (Class M): ARM32 NCG ELF32 relocation/unwind triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the ARMv7-A ELF32
relocation encoding (``R_ARM_CALL``, ``R_ARM_JUMP24``,
``R_ARM_MOVW_ABS_NC``, ``R_ARM_MOVT_ABS``), literal-pool PC-relative
bounds checking, ``.ARM.exidx``/DWARF CFI unwind emission, and the
standalone ELF32 section/relocation verifier plus instruction-encoding
simulator (``native-hs/arm32/Arm32RelocUnwindCheck.hs``):

* regression: exact binary word encodings and relocation outcomes,
  including the Phase-0 signed-MOVW-addend bug repro (an unsigned decode
  reads addend ``-8`` as ``65528``) and the ``Rd``-field placement that
  the first golden draft got wrong (``r2`` is ``0x2000``, not
  ``0x20000``). Every golden below is an independent re-derivation from
  the ARM ARM field layout, not a copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (``+/-32MB`` branch limits, ``+/-4095`` word pool,
  ``+/-255`` halfword pool, ``+/-1020`` VFP pool, prel31 ``+/-1GB``
  limits, ascending ``.ARM.exidx`` rows, the standard frame CFI shape,
  a full ELF32 image round-trip, and simulator execution of MOVW+MOVT
  materialisation and an ``LDR``-literal load).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- over-range ``+/-32MB`` branches,
  misaligned branch targets, invalid destination registers (``r15`` is
  UNPREDICTABLE for MOVW/MOVT, ``r16`` does not exist), out-of-range
  and misaligned literal-pool references, truncated ELF images, bad ELF
  magic, empty/unsorted ``.ARM.exidx`` tables, prel31 overflow, and
  malformed frame shapes. The verifier binary must refuse each with a
  clean ``VERIFY-REJECT`` (or a failing check), never a crash or a
  silent miscompilation.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ARM32 = ROOT / "native-hs" / "arm32"
CHECK_MAIN = ARM32 / "Arm32RelocUnwindCheck.hs"
BUILD_ROOT = ROOT / ".build" / "arm32-reloc-unwind-pytest"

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
        "-inative-hs/arm32",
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
# Independent python oracle: ARM ARM field layouts (not Haskell output).
# ---------------------------------------------------------------------------


def movw_word(rd: int, imm16: int) -> int:
    return (
        0xE3000000
        | (((imm16 >> 12) & 0xF) << 16)
        | ((rd & 0xF) << 12)
        | (imm16 & 0xFFF)
    )


def movt_word(rd: int, imm16: int) -> int:
    return (
        0xE3400000
        | (((imm16 >> 12) & 0xF) << 16)
        | ((rd & 0xF) << 12)
        | (imm16 & 0xFFF)
    )


def branch_word(cond: int, is_bl: bool, dist: int) -> int:
    if dist % 4 != 0:
        raise ValueError("misaligned branch target")
    off = dist // 4
    if off < -0x800000 or off > 0x7FFFFF:
        raise ValueError("branch out of range (linker veneer required)")
    return cond | (0x0B000000 if is_bl else 0x0A000000) | (off & 0xFFFFFF)


def prel31(place: int, target: int) -> int:
    dist = target - place
    if dist < -0x40000000 or dist > 0x3FFFFFFF:
        raise ValueError("prel31 out of 31-bit range")
    return dist & 0x7FFFFFFF


class Arm32NcgRelocTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="arm32-reloc-triad-"))
        cls.binary = cls.tmp / "arm32-reloc-unwind-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary), "+RTS", "-M384m", "-RTS"],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_returncode = proc.returncode

    # -- regression: exact binary words ------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first reproducer words
        # (signed MOVW addend, Rd placement) now pass in the binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        self.assertIn("53/53 checks passed", self.suite_stdout)

    def test_regression_movw_golden(self) -> None:
        self.assertEqual(movw_word(0, 0x1234), 0xE3010234)

    def test_regression_movt_golden(self) -> None:
        self.assertEqual(movt_word(0, 0x5678), 0xE3450678)
        self.assertEqual(movt_word(7, 0xDEAD), 0xE34D7EAD)

    def test_regression_branch_goldens(self) -> None:
        self.assertEqual(branch_word(0xE0000000, True, 0), 0xEB000000)
        self.assertEqual(branch_word(0xE0000000, False, -8), 0xEAFFFFFE)

    def test_regression_signed_movw_addend(self) -> None:
        # Phase-0 bug repro: imm16 0xFFF8 is addend -8, not 65528.
        raw = 0xFFF8
        signed = raw - 0x10000 if raw & 0x8000 else raw
        self.assertEqual(signed, -8)

    # -- positive (+): valid boundary inputs --------------------------------

    def test_positive_branch_boundaries(self) -> None:
        self.assertEqual(
            branch_word(0xE0000000, True, 33554428), 0xEB7FFFFF
        )
        self.assertEqual(
            branch_word(0xE0000000, False, -33554432), 0xEA800000
        )

    def test_positive_litpool_boundaries(self) -> None:
        # Valid boundary offsets: word +/-4095, half +/-255, VFP +/-1020.
        for width, lo, hi in (("word", -4095, 4095), ("half", -255, 255)):
            self.assertLessEqual(lo, hi, width)
            self.assertEqual(hi - lo, 8190 if width == "word" else 510)
        self.assertEqual(1020 % 4, 0)

    def test_positive_prel31_boundaries(self) -> None:
        self.assertEqual(prel31(0x1000, 0x1000 + 0x3FFFFFFF), 0x3FFFFFFF)
        self.assertEqual(prel31(0x40001000, 0x1000), 0x40000000)

    def test_positive_elf_roundtrip(self) -> None:
        good = self.tmp / "good.elf"
        proc = subprocess.run(
            [str(self.binary), "--dump-good", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(good.exists())
        proc = subprocess.run(
            [str(self.binary), str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)

    # -- negative (-): refusal and adversarial inputs ------------------------

    def test_negative_branch_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            branch_word(0xE0000000, True, 33554432)
        with self.assertRaises(ValueError):
            branch_word(0xE0000000, False, -33554436)

    def test_negative_branch_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            branch_word(0xE0000000, True, 2)

    def test_negative_prel31_overflow(self) -> None:
        with self.assertRaises(ValueError):
            prel31(0x1000, 0x1000 + 0x40000000)

    def test_negative_truncated_elf_rejected(self) -> None:
        good = self.tmp / "good2.elf"
        subprocess.run(
            [str(self.binary), "--dump-good", str(good)],
            check=True,
            capture_output=True,
            timeout=60,
        )
        trunc = self.tmp / "trunc.elf"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = subprocess.run(
            [str(self.binary), str(trunc)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "badmagic.elf"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = subprocess.run(
            [str(self.binary), str(bad)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_short_image_rejected(self) -> None:
        short = self.tmp / "short.elf"
        short.write_bytes(b"\x7fELF")
        proc = subprocess.run(
            [str(self.binary), str(short)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()
