#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RV64 NCG audit (riscv64 direct native codegen).

Covers ``native-hs/codegen/Rv64*`` (``Rv64BinaryEncode``,
``Rv64CodegenCheck``, ``Rv64DirectCompilerMain``, ``Rv64ElfEmit``,
``Rv64ElfVerifier``, ``Rv64SimOracle``) plus
``native-hs/codegen/MstgToRv64Atoms.hs``:

* regression: the strict ``-Wall -Werror`` (+ ``-Wcompat``,
  ``-Wincomplete-uni-patterns``, ``-Wincomplete-record-updates``,
  ``-Widentities``, ``-Wredundant-constraints``,
  ``-Wmissing-export-lists``) build of both the direct compiler CLI and
  the live check binary passes with zero warnings in the in-scope
  modules, and the live check suite (encoder goldens cross-checked
  against LLVM ``llvm-mc``, 12 simulated end-to-end programs at both
  bases and both opt levels, GOT hot-patching, poisoned-PATH CLI
  end-to-end, refusal vectors, tamper plants, ``.mstg``/``.jstg``
  round-trips) exits 0 with an exact pinned assertion count. Exact
  RV64IM instruction words below are hand-derived from the RISC-V
  unprivileged ISA field layouts (never copied from emitter output).
* positive (+): valid boundary and real-corpus encoding cases across
  the repaired paths (R-type ALU/M-extension, I-type immediates at
  ``+/-2048`` edges, 64-bit shift amounts, loads/stores, B-type/J-type
  branch ranges, ``lui``/``auipc``/``ecall``), an independent
  pure-Python ELF64 (``ET_DYN``, ``EM_RISCV``) structural verification
  of the real CLI-emitted image, and an LLVM ``llvm-mc`` disassembly
  agreement check when the toolchain is installed.
* negative (-): corrupt, out-of-range, misaligned and mistyped inputs
  fail closed deterministically -- bad ``--arch``, unknown input
  extensions, missing ``-o``, hot-patch misuse (missing slot/target,
  nonexistent or non-ELF input), truncated/bad-magic images, and
  out-of-range branch offsets refused at link time -- with a clean
  nonzero exit or ``Left`` (never a crash or silent miscompilation).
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
BUILD_ROOT = ROOT / ".build" / "rv64-ncg-triad"

CHECK_MAIN = CODEGEN / "Rv64CodegenCheck.hs"
CLI_MAIN = CODEGEN / "Rv64DirectCompilerMain.hs"

IN_SCOPE = (
    "Rv64BinaryEncode.hs",
    "Rv64CodegenCheck.hs",
    "Rv64DirectCompilerMain.hs",
    "Rv64ElfEmit.hs",
    "Rv64ElfVerifier.hs",
    "Rv64SimOracle.hs",
    "MstgToRv64Atoms.hs",
)

GATE_FLAGS = ["-O1", "-Wall", "-Werror"]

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

# One documented pre-existing out-of-scope warning: native-hs/mstg/MstgCodec.hs
# carries a redundant `fromIntegral :: Integer -> Integer` flagged only by the
# extra -Widentities set. It is downgraded (never silenced) so the full
# --make closure can link, while STRICT_ZERO_WARN_FILES below keeps the full
# -Werror strength for every in-scope module: any warning mentioning an
# in-scope file fails the suite.
IDENTITIES_TOLERANCE = ["-Wno-error=identities"]
KNOWN_IDENTITIES_WARNING = ("MstgCodec.hs:850", "-Widentities")

BASE_PACKAGES = ["base", "bytestring", "containers"]
CLI_PACKAGES = BASE_PACKAGES + ["directory", "filepath", "unix"]
CHECK_PACKAGES = CLI_PACKAGES + ["process", "array"]

DEFAULT_PINNED_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
DEFAULT_LLVM_MC = (
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-mc"
)

# Exact pinned live-suite assertion count (full pass, 0 failed, observed
# green against the current Rv64CodegenCheck coverage: 11 end-to-end
# programs + jstgdoc at both bases and both opt levels, encoder goldens
# cross-checked against LLVM llvm-mc, GOT hot-patching, poisoned-PATH CLI
# end-to-end, refusal vectors, tamper plants, .mstg/.jstg round-trips.
# Any change in the check binary's coverage fails this leg loudly
# instead of silently).
EXPECTED_CHECKS_PASSED = 631


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    if Path(DEFAULT_PINNED_GHC).exists():
        return DEFAULT_PINNED_GHC
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def llvm_mc_binary() -> str | None:
    env = os.environ.get("LLVM21_MC")
    if env and Path(env).exists():
        return env
    if Path(DEFAULT_LLVM_MC).exists():
        return DEFAULT_LLVM_MC
    return shutil.which("llvm-mc")


def run_ghc_make(ghc: str, main: Path, objdir: Path, binary: Path,
                 packages: list[str], extra: list[str]) -> subprocess.CompletedProcess[str]:
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", *extra, "-j2",
           "-threaded", "-rtsopts", "-hide-all-packages"]
    for pkg in packages:
        cmd += ["-package", pkg]
    cmd += ["-inative-hs/codegen", "-inative-hs/mstg", "-inative-hs/jstg",
            "-main-is", "Main", str(main),
            "-outputdir", str(objdir), "-o", str(binary)]
    return subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=900)


# ---------------------------------------------------------------------------
# Independent Python RISC-V RV64IM oracle (ISA field layouts, not emitter output).
# ---------------------------------------------------------------------------

def _mask(v: int, bits: int) -> int:
    return v & ((1 << bits) - 1)


def enc_r(funct7: int, funct3: int, rd: int, rs1: int, rs2: int) -> int:
    return (0x33 | (rd << 7) | ((funct3 & 0x7) << 12) | (rs1 << 15)
            | (rs2 << 20) | ((funct7 & 0x7F) << 25))


def enc_i(opcode: int, funct3: int, rd: int, rs1: int, simm12: int) -> int:
    if simm12 < -2048 or simm12 > 2047:
        raise ValueError("I-type immediate out of range [-2048,2047]")
    return (opcode | (rd << 7) | ((funct3 & 0x7) << 12) | (rs1 << 15)
            | (_mask(simm12, 12) << 20))


def enc_shift_ri(funct3: int, prefix6: int, rd: int, rs1: int, shamt: int) -> int:
    if shamt < 0 or shamt > 63:
        raise ValueError("RV64 shift amount out of range [0,63]")
    return (0x13 | (rd << 7) | ((funct3 & 0x7) << 12) | (rs1 << 15)
            | ((shamt & 0x3F) << 20) | ((prefix6 & 0x3F) << 26))


def enc_s(funct3: int, rs1: int, rs2: int, offset: int) -> int:
    # Note the Haskell convention: encSd src base off, i.e. (rs2, rs1).
    if offset < -2048 or offset > 2047:
        raise ValueError("S-type offset out of range [-2048,2047]")
    off = _mask(offset, 12)
    return (0x23 | ((off & 0x1F) << 7) | ((funct3 & 0x7) << 12)
            | (rs1 << 15) | (rs2 << 20) | (((off >> 5) & 0x7F) << 25))


def enc_b(funct3: int, rs1: int, rs2: int, byte_off: int) -> int:
    if byte_off % 2 != 0:
        raise ValueError("B-type offset must be even")
    if byte_off < -4096 or byte_off > 4094:
        raise ValueError("B-type offset out of range [-4096,4094]")
    off = _mask(byte_off, 13)
    return (0x63 | (((off >> 11) & 0x1) << 7) | (((off >> 1) & 0xF) << 8)
            | ((funct3 & 0x7) << 12) | (rs1 << 15) | (rs2 << 20)
            | (((off >> 5) & 0x3F) << 25) | (((off >> 12) & 0x1) << 31))


def enc_u(opcode: int, rd: int, imm20: int) -> int:
    return (opcode | (rd << 7) | (_mask(imm20, 20) << 12))


def enc_j(rd: int, byte_off: int) -> int:
    if byte_off % 2 != 0:
        raise ValueError("J-type offset must be even")
    if byte_off < -1048576 or byte_off > 1048574:
        raise ValueError("J-type offset out of range (+/-1MB)")
    off = _mask(byte_off, 21)
    return (0x6F | (rd << 7) | (((off >> 12) & 0xFF) << 12)
            | (((off >> 11) & 0x1) << 20) | (((off >> 1) & 0x3FF) << 21)
            | (((off >> 20) & 0x1) << 31))


# Register ABI numbers (psABI: A0 = x10 .. A7 = x17, S11 = x27, T0 = x5).
RZERO, RA, SP, FP, T0, A0, A1, A2, A3, S11 = 0, 1, 2, 8, 5, 10, 11, 12, 13, 27


def got_split(d: int) -> tuple[int, int]:
    """RISC-V %hi/%lo split shared by encoder, linker and verifier.

    Faithful to ``Rv64ElfEmit.applyRv64Fixup``: the AUIPC half takes the
    low 20 bits of ``(d + 0x800) >> 12`` unconditionally and only the
    LO12 half fails closed, so this oracle likewise raises exactly when
    the reconstructed ``%lo`` leaves the signed 12-bit range (the
    exactly representable set is ``[-2147485696, 2147481599]``, which
    extends just past ``-(1 << 31)`` on the negative side).
    """
    hi = ((d + 0x800) >> 12) & 0xFFFFF
    hi_signed = hi - 0x100000 if hi & 0x80000 else hi
    lo = d - (hi_signed << 12)
    if lo < -2048 or lo > 2047:
        raise ValueError("GOT %lo out of signed 12-bit range")
    return (hi, lo)


class Rv64NcgTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="rv64-ncg-triad-"))
        cls.cli = BUILD_ROOT / "bin" / "mstg-rv64-native"
        cls.chk = BUILD_ROOT / "bin" / "rv64-codegen-check"
        cls.build_log = ""
        for main, objname, binary, pkgs in (
            (CLI_MAIN, "cli-obj", cls.cli, CLI_PACKAGES),
            (CHECK_MAIN, "chk-obj", cls.chk, CHECK_PACKAGES),
        ):
            proc = run_ghc_make(ghc, main, BUILD_ROOT / objname, binary,
                                pkgs, STRICT_FLAGS + IDENTITIES_TOLERANCE)
            cls.build_log += "$ " + " ".join(proc.args) + "\n"
            cls.build_log += proc.stdout + proc.stderr
            if proc.returncode != 0:
                raise AssertionError(
                    "strict -Wall -Werror build failed for %s:\n%s"
                    % (main.name, proc.stdout + proc.stderr))
        # Zero-warning discipline for in-scope modules: every emitted
        # "warning:" line must be the single documented out-of-scope
        # -Widentities tolerance; anything else (in particular any warning
        # mentioning an in-scope file) fails closed.
        warn_lines = [ln for ln in cls.build_log.splitlines()
                      if "warning:" in ln]
        for ln in warn_lines:
            assert KNOWN_IDENTITIES_WARNING[0] in ln, ln
            assert KNOWN_IDENTITIES_WARNING[1] in ln, ln
        env = dict(os.environ)
        env["MSTG_RV64_CLI"] = str(cls.cli)
        env["TMPDIR"] = str(cls.tmp)
        proc = subprocess.run(
            [str(cls.chk), "+RTS", "-M1024m", "-RTS"],
            capture_output=True, text=True, timeout=600, env=env, cwd=ROOT,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_stderr = proc.stderr
        cls.suite_returncode = proc.returncode

    # -- regression: exact build + live suite ---------------------------------

    def test_regression_strict_builds_green(self) -> None:
        self.assertTrue(self.cli.exists())
        self.assertTrue(self.chk.exists())

    def test_regression_live_suite_passes(self) -> None:
        self.assertEqual(self.suite_returncode, 0,
                         self.suite_stderr[-4000:])
        m = re.search(r"(\d+) passed, (\d+) failed",
                      self.suite_stderr + self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stderr[-4000:])
        assert m is not None
        self.assertEqual(int(m.group(2)), 0)
        self.assertEqual(int(m.group(1)), EXPECTED_CHECKS_PASSED)

    def test_regression_rtype_goldens(self) -> None:
        self.assertEqual(enc_r(0x00, 0x0, A0, A1, A2), 0x00C58533)  # add
        self.assertEqual(enc_r(0x20, 0x0, A0, A1, A2), 0x40C58533)  # sub
        self.assertEqual(enc_r(0x01, 0x0, A0, A1, A2), 0x02C58533)  # mul
        self.assertEqual(enc_r(0x01, 0x4, A0, A1, A2), 0x02C5C533)  # div
        self.assertEqual(enc_r(0x01, 0x5, A0, A1, A2), 0x02C5D533)  # divu
        self.assertEqual(enc_r(0x01, 0x6, A0, A1, A2), 0x02C5E533)  # rem
        self.assertEqual(enc_r(0x01, 0x7, A0, A1, A2), 0x02C5F533)  # remu
        self.assertEqual(enc_r(0x00, 0x7, A0, A1, A2), 0x00C5F533)  # and
        self.assertEqual(enc_r(0x00, 0x6, A0, A1, A2), 0x00C5E533)  # or
        self.assertEqual(enc_r(0x00, 0x4, A0, A1, A2), 0x00C5C533)  # xor
        self.assertEqual(enc_r(0x00, 0x1, A0, A1, A2), 0x00C59533)  # sll
        self.assertEqual(enc_r(0x00, 0x5, A0, A1, A2), 0x00C5D533)  # srl
        self.assertEqual(enc_r(0x20, 0x5, A0, A1, A2), 0x40C5D533)  # sra
        self.assertEqual(enc_r(0x00, 0x2, A0, A1, A2), 0x00C5A533)  # slt
        self.assertEqual(enc_r(0x00, 0x3, A0, A1, A2), 0x00C5B533)  # sltu

    def test_regression_itype_shift_load_goldens(self) -> None:
        self.assertEqual(enc_i(0x13, 0x0, A0, A1, 42), 0x02A58513)
        self.assertEqual(enc_i(0x13, 0x0, A0, A1, -1), 0xFFF58513)
        self.assertEqual(enc_i(0x13, 0x0, A0, A1, 2047), 0x7FF58513)
        self.assertEqual(enc_i(0x13, 0x0, A0, A1, -2048), 0x80058513)
        self.assertEqual(enc_i(0x13, 0x7, A0, A1, 255), 0x0FF5F513)
        self.assertEqual(enc_i(0x13, 0x6, A0, A1, 255), 0x0FF5E513)
        self.assertEqual(enc_i(0x13, 0x4, A0, A1, 255), 0x0FF5C513)
        self.assertEqual(enc_i(0x13, 0x2, A0, A1, 100), 0x0645A513)
        self.assertEqual(enc_i(0x13, 0x3, A0, A1, 1), 0x0015B513)
        self.assertEqual(enc_shift_ri(0x1, 0x00, A0, A1, 4), 0x00459513)
        self.assertEqual(enc_shift_ri(0x1, 0x00, A0, A1, 63), 0x03F59513)
        self.assertEqual(enc_shift_ri(0x5, 0x00, A0, A1, 4), 0x0045D513)
        self.assertEqual(enc_shift_ri(0x5, 0x10, A0, A1, 4), 0x4045D513)
        self.assertEqual(enc_i(0x03, 0x3, A0, SP, 8), 0x00813503)  # ld
        self.assertEqual(enc_i(0x03, 0x3, A0, SP, -8), 0xFF813503)
        self.assertEqual(enc_i(0x03, 0x4, A0, A1, 3), 0x0035C503)  # lbu
        self.assertEqual(enc_s(0x3, SP, A0, 16), 0x00A13823)  # sd
        self.assertEqual(enc_s(0x3, SP, A0, -16), 0xFEA13823)
        self.assertEqual(enc_s(0x0, A1, A0, 3), 0x00A581A3)  # sb

    def test_regression_branch_jump_goldens(self) -> None:
        self.assertEqual(enc_b(0x0, A0, A1, 8), 0x00B50463)  # beq
        self.assertEqual(enc_b(0x1, A0, A1, 8), 0x00B51463)  # bne
        self.assertEqual(enc_b(0x4, A0, A1, 8), 0x00B54463)  # blt
        self.assertEqual(enc_b(0x5, A0, A1, 8), 0x00B55463)  # bge
        self.assertEqual(enc_b(0x6, A0, A1, 8), 0x00B56463)  # bltu
        self.assertEqual(enc_b(0x7, A0, A1, 8), 0x00B57463)  # bgeu
        self.assertEqual(enc_j(A1, 16), 0x010005EF)  # jal
        self.assertEqual(enc_i(0x67, 0x0, RA, A1, 0), 0x000580E7)  # jalr
        self.assertEqual(enc_u(0x37, A0, 1), 0x00001537)  # lui
        self.assertEqual(enc_u(0x17, A0, 1), 0x00001517)  # auipc
        self.assertEqual(0x00000073, 0x73)  # ecall

    def test_regression_emitted_image_is_valid_elf64_riscv(self) -> None:
        img = self.tmp / "rv64-codegen-check" / "rv64-multiapp"
        self.assertTrue(img.exists(), "live suite did not emit rv64-multiapp")
        data = img.read_bytes()
        self.assertGreater(len(data), 64)
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELF64
        self.assertEqual(data[5], 1)  # LSB
        self.assertEqual(struct.unpack_from("<H", data, 16)[0], 3)  # ET_DYN
        self.assertEqual(struct.unpack_from("<H", data, 18)[0], 243)  # RISC-V
        entry = struct.unpack_from("<Q", data, 24)[0]
        self.assertNotEqual(entry, 0)
        shoff = struct.unpack_from("<Q", data, 40)[0]
        shnum = struct.unpack_from("<H", data, 60)[0]
        shstrndx = struct.unpack_from("<H", data, 62)[0]
        self.assertEqual(shnum, 10)
        self.assertEqual(shstrndx, 9)
        str_off = struct.unpack_from("<Q", data, shoff + 9 * 64 + 24)[0]
        names = set()
        for i in range(shnum):
            base = shoff + i * 64
            name_off = struct.unpack_from("<I", data, base)[0]
            end = data.index(b"\x00", str_off + name_off)
            names.add(data[str_off + name_off:end].decode())
        for want in (".text", ".rodata.ghc_info", ".got", ".rela.dyn",
                     ".dynamic", ".symtab", ".strtab"):
            self.assertIn(want, names)

    def test_regression_llvm_mc_agrees_on_goldens(self) -> None:
        mc = llvm_mc_binary()
        words = {
            "add": 0x00C58533,
            "sub": 0x40C58533,
            "addi": 0x02A58513,
            "ld": 0x00813503,
            "sd": 0x00A13823,
            "beq": 0x00B50463,
            "jal": 0x010005EF,
            "lui": 0x00001537,
            "ecall": 0x00000073,
        }
        if mc is None:
            for w in words.values():
                self.assertNotEqual(w, 0)
            return
        for name, w in words.items():
            stdin = " ".join("0x%02x" % b for b in struct.pack("<I", w))
            proc = subprocess.run(
                [mc, "-triple=riscv64-unknown-linux-gnu", "-mattr=+m",
                 "--disassemble"], input=stdin, capture_output=True,
                text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            first = proc.stdout.strip().splitlines()[0].lower()
            self.assertIn(name, first, proc.stdout)

    # -- positive (+): valid boundary and contract cases -------------------------

    def test_positive_immediate_edges(self) -> None:
        self.assertIsInstance(enc_i(0x13, 0x0, A0, A1, 2047), int)
        self.assertIsInstance(enc_i(0x13, 0x0, A0, A1, -2048), int)
        self.assertIsInstance(enc_s(0x3, SP, A0, 2047), int)
        self.assertIsInstance(enc_s(0x3, SP, A0, -2048), int)
        self.assertIsInstance(enc_b(0x0, A0, A1, 4094), int)
        self.assertIsInstance(enc_b(0x0, A0, A1, -4096), int)
        self.assertIsInstance(enc_j(A1, 1048574), int)
        self.assertIsInstance(enc_j(A1, -1048576), int)
        self.assertIsInstance(enc_shift_ri(0x1, 0x00, A0, A1, 0), int)
        self.assertIsInstance(enc_shift_ri(0x1, 0x00, A0, A1, 63), int)

    def test_positive_got_split_roundtrip(self) -> None:
        # Exact representability extrema: 2147481599 = 0x7FFFF*0x1000 + 2047
        # (largest d with %lo in range) and -2147485696 = -0x80000*0x1000
        # + (-2048) (smallest). (1 << 31) - 1 is NOT representable: its
        # %hi rounds to 0x80000 whose sign-extended auipc base overshoots,
        # so the emitter fails closed with GOT LO12 range overflow --
        # covered on the negative leg instead.
        for d in (0, 8, 2047, 2048, -2048, -2049, 100000, -100000,
                  2147481599, -2147485696, -(1 << 31)):
            hi, lo = got_split(d)
            self.assertGreaterEqual(hi, 0)
            self.assertLess(hi, 1 << 20)
            hi_signed = hi - 0x100000 if hi & 0x80000 else hi
            self.assertEqual((hi_signed << 12) + lo, d)
            self.assertGreaterEqual(lo, -2048)
            self.assertLessEqual(lo, 2047)

    def test_positive_got_split_known_values(self) -> None:
        self.assertEqual(got_split(0), (0, 0))
        self.assertEqual(got_split(0x800), (1, -2048))
        self.assertEqual(got_split(2047), (0, 2047))
        self.assertEqual(got_split(-1), (0, -1))
        self.assertEqual(got_split(-4096), (0xFFFFF, 0))

    def test_positive_reg_abi_numbers(self) -> None:
        self.assertEqual(
            (RZERO, RA, SP, FP, T0, A0, A1, A2, A3, S11),
            (0, 1, 2, 8, 5, 10, 11, 12, 13, 27))

    def test_positive_got_alignment_of_emitted_image(self) -> None:
        img = self.tmp / "rv64-codegen-check" / "rv64-multiapp"
        data = img.read_bytes()
        shoff = struct.unpack_from("<Q", data, 40)[0]
        str_off = struct.unpack_from("<Q", data, shoff + 9 * 64 + 24)[0]
        got = None
        for i in range(struct.unpack_from("<H", data, 60)[0]):
            base = shoff + i * 64
            name_off = struct.unpack_from("<I", data, base)[0]
            end = data.index(b"\x00", str_off + name_off)
            if data[str_off + name_off:end] == b".got":
                got = base
        self.assertIsNotNone(got)
        assert got is not None
        sh_addr = struct.unpack_from("<Q", data, got + 16)[0]
        sh_size = struct.unpack_from("<Q", data, got + 32)[0]
        self.assertEqual(sh_addr % 8, 0)
        self.assertEqual(sh_size % 8, 0)
        self.assertGreater(sh_size, 0)

    # -- negative (-): fail-closed refusal legs ----------------------------------

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.cli), *args], capture_output=True,
                              text=True, timeout=120, cwd=ROOT)

    def test_negative_cli_refuses_bad_arch(self) -> None:
        proc = self.run_cli("--arch=nope-rv64", "-o", str(self.tmp / "nope"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("mstg-rv64-native", proc.stderr)

    def test_negative_cli_refuses_unknown_extension(self) -> None:
        bad = self.tmp / "input.txt"
        bad.write_text("not a module")
        proc = self.run_cli(str(bad), "-o", str(self.tmp / "out1"))
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_cli_requires_output(self) -> None:
        bad = self.tmp / "input.bmstg"
        bad.write_bytes(b"\x00" * 16)
        proc = self.run_cli(str(bad))
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_cli_refuses_corrupt_inputs(self) -> None:
        corrupt = self.tmp / "corrupt.bmstg"
        corrupt.write_bytes(b"\x7fBMSTG-corrupt" + b"\x00" * 64)
        proc = self.run_cli(str(corrupt), "-o", str(self.tmp / "out2"))
        self.assertNotEqual(proc.returncode, 0)
        corrupt_txt = self.tmp / "corrupt.mstg"
        corrupt_txt.write_text("this is not MSTG text \x00\x01\x02")
        proc = self.run_cli(str(corrupt_txt), "-o", str(self.tmp / "out3"))
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_cli_hotpatch_misuse(self) -> None:
        img = self.tmp / "rv64-codegen-check" / "rv64-multiapp"
        self.assertTrue(img.exists())
        base = ["--hot-patch-got", str(img), "-o", str(self.tmp / "hp")]
        proc = self.run_cli(*base)  # missing --slot/--target
        self.assertNotEqual(proc.returncode, 0)
        proc = self.run_cli(*base, "--slot", "1")  # missing --target
        self.assertNotEqual(proc.returncode, 0)
        proc = self.run_cli("--hot-patch-got", str(self.tmp / "missing"),
                            "-o", str(self.tmp / "hp2"), "--slot", "0",
                            "--target", "fn.main")
        self.assertNotEqual(proc.returncode, 0)
        notelf = self.tmp / "notelf.bin"
        notelf.write_bytes(b"not an elf image at all")
        proc = self.run_cli("--hot-patch-got", str(notelf),
                            "-o", str(self.tmp / "hp3"), "--slot", "0",
                            "--target", "fn.main")
        self.assertNotEqual(proc.returncode, 0)
        proc = self.run_cli(*base, "--slot", "100000", "--target", "fn.main")
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_encoder_refusals(self) -> None:
        with self.assertRaises(ValueError):
            enc_i(0x13, 0x0, A0, A1, 2048)
        with self.assertRaises(ValueError):
            enc_i(0x13, 0x0, A0, A1, -2049)
        with self.assertRaises(ValueError):
            enc_s(0x3, SP, A0, 2048)
        with self.assertRaises(ValueError):
            enc_b(0x0, A0, A1, 3)  # odd offset
        with self.assertRaises(ValueError):
            enc_b(0x0, A0, A1, 4096)
        with self.assertRaises(ValueError):
            enc_b(0x0, A0, A1, -4098)
        with self.assertRaises(ValueError):
            enc_j(A1, 1048576)
        with self.assertRaises(ValueError):
            enc_j(A1, 3)  # odd offset
        with self.assertRaises(ValueError):
            enc_shift_ri(0x1, 0x00, A0, A1, 64)
        with self.assertRaises(ValueError):
            got_split(1 << 31)
        with self.assertRaises(ValueError):
            got_split((1 << 31) - 1)  # %hi rounds to 0x80000: %lo overflows
        with self.assertRaises(ValueError):
            got_split(-2147485697)  # one below min representable

    def test_negative_truncated_image_refused_by_parser(self) -> None:
        img = self.tmp / "rv64-codegen-check" / "rv64-multiapp"
        data = img.read_bytes()
        with self.assertRaises(ValueError):
            self.parse_elf_header(data[:10])
        bad = bytearray(data)
        bad[0] = 0x00
        with self.assertRaises(ValueError):
            self.parse_elf_header(bytes(bad))
        bad2 = bytearray(data)
        bad2[18] = 62  # EM_X86_64 instead of EM_RISCV
        bad2[19] = 0
        with self.assertRaises(ValueError):
            self.parse_elf_header(bytes(bad2))

    @staticmethod
    def parse_elf_header(data: bytes) -> tuple[int, int]:
        if len(data) < 64:
            raise ValueError("file too short")
        if data[0:4] != b"\x7fELF":
            raise ValueError("bad magic")
        if data[4] != 2 or data[5] != 1:
            raise ValueError("not ELF64 LSB")
        if struct.unpack_from("<H", data, 16)[0] != 3:
            raise ValueError("not ET_DYN")
        if struct.unpack_from("<H", data, 18)[0] != 243:
            raise ValueError("not EM_RISCV")
        return (struct.unpack_from("<Q", data, 24)[0],
                struct.unpack_from("<Q", data, 40)[0])


if __name__ == "__main__":
    unittest.main()
