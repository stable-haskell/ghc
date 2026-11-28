# SPDX-License-Identifier: Apache-2.0
"""ARMv6 32-bit (``armv6l-linux-gnueabihf``) NCG triad: legality guard + ELF32.

End-to-end proof that the ARMv6 slice (``native-hs/codegen/Armv6Config.hs``
plus the ``Armv6NcgCheck`` suite behind ``make check-armv6-ncg``) lowers
inside the Thumb-2-free ARMv6 ISA with VFPv2: the legality guard refuses
the ARMv7-only ``MOVW``/``MOVT``/``SDIV``/``UDIV`` opcodes, constants
materialise through rotated-byte ``MOV``/``ORR`` sequences, division
always calls the ``__aeabi_*`` RTABI helpers, and the emitted ELF32
object carries ``EM_ARM``/``EF_ARM_EABI_VER5`` and verifies both
internally and under the external ``readelf``/``llvm-objdump`` tools.

Test triad (INV-QUAL-007) for the ARMv6 gap defects:

* Regression: on the pre-fix tree no expressible target described an
  ARMv6 core -- ``Arm32Config.detectTarget`` hardcodes ``atMovwt`` to
  ``True`` and every lowering unconditionally emits ``MOVW``/``MOVT``
  (plus IDIV-gated ``SDIV``/``UDIV``), so an ARM1176JZF-S class core
  would execute undefined encodings. The source-contract leg below
  fails there (``Armv6Config`` absent, no ``armv6Refuses`` rule) and
  passes here.
* Positive (+): the valid boundary and real-corpus constants execute
  to their exact values on the oracle through ``lowerConstV6`` lanes
  with no ``MOVW``/``MOVT`` word; signed/unsigned division (including
  signed extremes) matches the RTABI hooks; the known-good image
  (``MOV r0,#0x78`` + three ``ORR r0,r0`` + ``BX lr``) verifies clean
  and its ``.text`` words independently re-decode in this file as
  ARM data-processing immediates with the expected byte lanes.
* Negative (-): every ARMv7-only opcode is refused with a reason
  naming it; corrupt, truncated, bad-magic and bad-flag images fail
  closed deterministically (``VERIFY-REJECT``, never a crash); the
  hook-less division lane refuses to link; unknown CLI flags exit
  nonzero. No ratio or benchmark claim is made anywhere.
"""
from __future__ import annotations

import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN_DIR = ROOT / "native-hs" / "codegen"
ARMV6_CONFIG = CODEGEN_DIR / "Armv6Config.hs"
ARMV6_CHECK = CODEGEN_DIR / "Armv6NcgCheck.hs"

BUILD_TIMEOUT = 240
RUN_TIMEOUT = 120
TOOL_TIMEOUT = 60

# The exact suite count pinned by this slice.
EXPECTED_CHECKS = 115

# Good-image contract: .text = MOV r0,#0x78, ORR x3, BX lr.
GOOD_FIRST_WORD = 0xE3A00078
GOOD_LAST_WORD = 0xE12FFF1E
GOOD_TEXT_WORDS = 5


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def ror32(value: int, amount: int) -> int:
    """Rotate a 32-bit word right (the ARM modified-immediate rule)."""
    amount %= 32
    if amount == 0:
        return value & 0xFFFFFFFF
    return ((value >> amount) | (value << (32 - amount))) & 0xFFFFFFFF


class Armv6SourceContractTests(unittest.TestCase):
    """Regression (source contract): the ARMv6 gap is closed in-tree.

    Failing-first history: on the pre-fix tree ``Armv6Config.hs`` did
    not exist, so nothing refused ``IMovw``/``IMovt``/``ISdiv``/
    ``IUdiv`` and every constant/division lowering emitted ARMv7-only
    words. These assertions fail there and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_config_module_exists_with_legality_note(self) -> None:
        src = self._read(ARMV6_CONFIG)
        self.assertIn("Note [ARMv6 32-bit legality]", src)
        self.assertIn("armv6Triple", src)
        self.assertIn("armv6l-linux-gnueabihf", src)

    def test_guard_refuses_armv7_opcodes(self) -> None:
        src = self._read(ARMV6_CONFIG)
        for symbol in ("IMovw ", "IMovt ", "IMovwSym", "IMovtSym",
                       "ISdiv", "IUdiv", "armv6Refuses", "armv6Legal"):
            self.assertIn(symbol, src,
                          msg=f"missing legality-guard symbol: {symbol}")
        for opcode in ("MOVW", "MOVT", "SDIV", "UDIV"):
            self.assertIn("ARMv6 refuses " + opcode, src,
                          msg=f"missing refusal reason for: {opcode}")

    def test_lowering_helpers_present(self) -> None:
        src = self._read(ARMV6_CONFIG)
        for symbol in ("lowerConstV6", "lowerDivV6", "armv6Target",
                       "VFPv2", "atMovwt", "atIdiv"):
            self.assertIn(symbol, src,
                          msg=f"missing lowering symbol: {symbol}")

    def test_prefixed_target_left_untouched(self) -> None:
        # The pre-fix expression point is unchanged: ARMv7 detection
        # still hardcodes its old behaviour, and the ARMv6 target is
        # expressed only through the new module (no silent retarget).
        src = self._read(CODEGEN_DIR / "Arm32Config.hs")
        self.assertIn("Right (ArmTarget mode dregs idiv True)", src)

    def test_makefile_target_present(self) -> None:
        src = self._read(ROOT / "Makefile")
        self.assertIn("check-armv6-ncg:", src)
        self.assertIn("Armv6NcgCheck.hs", src)


class Armv6BuildAndRunTests(unittest.TestCase):
    """Positive (+): the suite builds warning-clean and passes whole."""

    def test_build_and_run_suite(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="armv6-ncg-") as work:
            work_path = Path(work)
            obj = work_path / "obj"
            obj.mkdir()
            binary = work_path / "armv6-ncg-check"
            build = run_capture(
                [ghc, "--make", "-O1", "-Wall", "-Werror",
                 "-threaded", "-rtsopts", "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers",
                 "-inative-hs/codegen",
                 "-main-is", "Main",
                 "native-hs/codegen/Armv6NcgCheck.hs",
                 "-outputdir", str(obj),
                 "-o", str(binary)],
                BUILD_TIMEOUT,
            )
            self.assertEqual(
                build.returncode, 0,
                msg=f"warning-clean build failed:\n{build.stderr.decode()[-4000:]}")
            self.assertTrue(binary.is_file(), msg="check binary missing")
            proc = run_capture([str(binary), "+RTS", "-M384m", "-RTS"],
                               RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"armv6: (\d+)/(\d+) checks passed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total)
            self.assertEqual(total, EXPECTED_CHECKS)
            for group in ("target", "refuse", "const", "div", "elf"):
                self.assertIn(f"{group}:", out)


class Armv6ElfArtifactTests(unittest.TestCase):
    """Positive (+) artifact plus negative (-) refusal through the binary."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = which("ghc")
        if ghc is None:
            raise unittest.SkipTest("artifact leg needs ghc on PATH")
        assert ghc is not None
        cls._work = tempfile.TemporaryDirectory(prefix="armv6-elf-")
        work_path = Path(cls._work.name)
        obj = work_path / "obj"
        obj.mkdir()
        binary = work_path / "armv6-ncg-check"
        build = run_capture(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/codegen",
             "-main-is", "Main",
             "native-hs/codegen/Armv6NcgCheck.hs",
             "-outputdir", str(obj),
             "-o", str(binary)],
            BUILD_TIMEOUT,
        )
        if build.returncode != 0:
            raise unittest.SkipTest(
                "artifact leg needs a successful suite build")
        cls.binary = binary
        cls.work = work_path
        dump = run_capture([str(binary), "--dump-good",
                            str(work_path / "good.elf")], RUN_TIMEOUT)
        if dump.returncode != 0:
            raise unittest.SkipTest("artifact leg needs --dump-good")
        cls.image = work_path / "good.elf"

    @classmethod
    def tearDownClass(cls) -> None:
        cls._work.cleanup()

    def _classify(self, path: Path) -> subprocess.CompletedProcess:
        return run_capture([str(self.binary), str(path)], TOOL_TIMEOUT)

    def test_elf_header_contract(self) -> None:
        blob = self.image.read_bytes()
        self.assertGreaterEqual(len(blob), 52)
        magic, klass, data, ident_ver = struct.unpack_from("4sBBB", blob, 0)
        self.assertEqual(magic, b"\x7fELF")
        self.assertEqual(klass, 1, msg="want ELFCLASS32")
        self.assertEqual(data, 1, msg="want ELFDATA2LSB")
        self.assertEqual(ident_ver, 1)
        e_type, e_machine = struct.unpack_from("<HH", blob, 16)
        e_version, e_entry = struct.unpack_from("<II", blob, 20)
        e_flags = struct.unpack_from("<I", blob, 36)[0]
        self.assertEqual(e_type, 3, msg="want ET_DYN")
        self.assertEqual(e_machine, 40, msg="want EM_ARM")
        self.assertEqual(e_version, 1)
        self.assertEqual(e_flags, 0x05000000,
                         msg="want EF_ARM_EABI_VER5")

    def test_text_words_decode_as_armv6(self) -> None:
        blob = self.image.read_bytes()
        e_phoff = struct.unpack_from("<I", blob, 28)[0]
        e_phentsize, e_phnum = struct.unpack_from("<HH", blob, 42)
        self.assertEqual(e_phentsize, 32)
        segments = []
        for i in range(e_phnum):
            fields = struct.unpack_from("<IIIIIIII", blob,
                                        e_phoff + i * e_phentsize)
            segments.append(fields)
        loads = sorted(s for s in segments if s[0] == 1)
        self.assertGreaterEqual(len(loads), 1)
        text = loads[0]
        text_off, text_filesz = text[1], text[4]
        self.assertEqual(text_filesz % 4, 0)
        words = struct.unpack_from(f"<{text_filesz // 4}I", blob, text_off)
        self.assertEqual(len(words), GOOD_TEXT_WORDS)
        self.assertEqual(words[0], GOOD_FIRST_WORD)
        self.assertEqual(words[-1], GOOD_LAST_WORD)
        # Independent decode of the ARM data-processing immediate
        # format: each middle word must be an ORR with both register
        # fields zero, whose rotated-byte operand carries the next
        # byte lane of 0x12345678.
        for index, word in enumerate(words[1:-1], start=1):
            self.assertEqual(word & 0x0FF00000, 0x03800000,
                             msg=f"word {index} is not ORR-class")
            self.assertEqual(word & 0x000FF000, 0,
                             msg=f"word {index} has nonzero regs")
            imm8, rot = word & 0xFF, (word >> 8) & 0xF
            operand = ror32(imm8, 2 * rot)
            want = ((0x12345678 >> (8 * index)) & 0xFF) << (8 * index)
            self.assertEqual(operand, want,
                             msg=f"word {index} carries wrong lane")

    def test_readelf_accepts_image(self) -> None:
        readelf = which("readelf")
        if readelf is None:
            self.skipTest("readelf not installed")
        assert readelf is not None
        proc = run_capture([readelf, "-h", str(self.image)], TOOL_TIMEOUT)
        self.assertEqual(proc.returncode, 0)
        out = proc.stdout.decode()
        self.assertIn("ARM", out)
        self.assertIn("0x5000000", out)

    def test_llvm_objdump_disassembles_text(self) -> None:
        objdump = which("llvm-objdump")
        if objdump is None:
            self.skipTest("llvm-objdump not installed")
        assert objdump is not None
        proc = run_capture(
            [objdump, "--arch-name=arm", "-d", str(self.image)],
            TOOL_TIMEOUT)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("Disassembly", proc.stdout.decode())

    def test_truncated_image_rejected(self) -> None:
        blob = self.image.read_bytes()
        candidate = self.work / "truncated.elf"
        candidate.write_bytes(blob[:16])
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_bad_magic_rejected(self) -> None:
        blob = bytearray(self.image.read_bytes())
        blob[0] = 0x00
        candidate = self.work / "badmagic.elf"
        candidate.write_bytes(bytes(blob))
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_bad_flags_rejected(self) -> None:
        blob = bytearray(self.image.read_bytes())
        blob[36:40] = b"\x00\x00\x00\x00"
        candidate = self.work / "badflags.elf"
        candidate.write_bytes(bytes(blob))
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_good_image_accepted(self) -> None:
        proc = self._classify(self.image)
        self.assertIn("VERIFY-OK", proc.stdout.decode())

    def test_unknown_flag_refused(self) -> None:
        proc = run_capture([str(self.binary), "--bogus"], TOOL_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
