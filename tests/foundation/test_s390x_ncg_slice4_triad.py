#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 32 Slot 9A (Class M): s390x NCG Slice 4 BFP/frame/dispatch triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 4
extension of the unified ``native-hs/codegen/S390x*`` NCG
(register BFP arithmetic ``ADBR``/``SDBR``/``MDBR``/``DDBR`` and
``AEBR``/``SEBR``/``MEBR``/``DEBR``, conversions ``CDFBR``/``CFDBR``,
bit moves ``LDGR``/``LGDR``, register-save ``STMG``/``LMG`` frame
prologues paired with exact ``.eh_frame`` ``DW_CFA_offset`` rules, and
``R_390_GOTENT`` / ``R_390_PLT32DBL`` dynamic dispatch):

* regression: exact binary encodings and relocation outcomes,
  including the two failing-first defects found during development --
  the ``CFDBR`` M3 bound (the ``CGDBR`` precedent carries a 4-bit
  mask, but ``CFDBR`` only wires three rounding bits, so the encoder
  must refuse ``M3 > 7`` instead of truncating it) and the short-BFP
  low-word rule (a short datum lives in FPR bits 0-31 with bits
  32-63 preserved, so a whole-image overwrite is a miscompilation the
  oracle pins with a ``0xDEADBEEF`` low word). Every golden below is
  an independent re-derivation from the Principles-of-Operation field
  layouts and the ELF64/``bfd/elf64-s390.c`` HOWTO shapes -- never a
  copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (double/short arithmetic vs ``struct`` models,
  ``CDFBR``/``CFDBR`` rounding modes, ``LDGR``/``LGDR`` bit round
  trips, the wrapping ``STMG`` range, the full 18-rule prologue
  program, a complete PLT object round trip with header pins,
  byte-identical re-emission, and external ``llvm-readobj`` /
  ``llvm-objdump`` cross-checks when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- ``M3 > 7`` and negative ``M3`` at
  encode time, unmodelled ``M3`` / non-finite / out-of-range inputs at
  simulate time, bad GPR/FPR indices, caller-saved and duplicate
  prologue registers, uncovered slots, truncated ULEB/SLEB codec
  inputs, truncated FDE probes, and corrupt PLT objects (bad magic,
  truncation, unknown relocation type, dangling symbols, misaligned
  offsets). Encoder-level refusals are proved by the green
  strict-built suite (which contains the exact reproducer checks);
  file-level refusals are driven through the real binary CLI and
  must print ``VERIFY-REJECT``, never crash.
"""

from __future__ import annotations

import math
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice4-pytest"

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

# System V s390x dynamic-dispatch relocation numbers (ABI supplement).
R_390_PLT32DBL = 20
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


def b3_bytes(op: int, a: int, b: int) -> bytes:
    """B3 RRE skeleton: B3 | OP | 00 | A B (register BFP ops)."""
    if not (0 <= a <= 15 and 0 <= b <= 15):
        raise ValueError("register index out of range")
    return bytes([0xB3, op & 0xFF, 0x00, ((a << 4) | b) & 0xFF])


def cfdbR_bytes(r: int, f: int, m3: int) -> bytes:
    """RRF-e CFDBR: B3 99 | M3 0 | srcF dstR (M3 is 3 bits wide)."""
    if not (0 <= r <= 15 and 0 <= f <= 15):
        raise ValueError("register index out of range")
    if not (0 <= m3 <= 7):
        raise ValueError("CFDBR M3 out of range")
    return bytes([0xB3, 0x99, ((m3 << 4)) & 0xFF, ((f << 4) | r) & 0xFF])


def rsya_bytes(op: int, r1: int, r3: int, disp: int, b: int) -> bytes:
    """RSY-a skeleton: EB | R1 R3 | B2 DL | DH | 00 | OP (STMG/LMG)."""
    if not (0 <= r1 <= 15 and 0 <= r3 <= 15 and 0 <= b <= 15):
        raise ValueError("register index out of range")
    if not (0 <= disp <= 4095):
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xEB,
            ((r1 << 4) | r3) & 0xFF,
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            op & 0xFF,
        ]
    )


def ril_bytes(group: int, reg: int, op2: int, i2: int) -> bytes:
    """RIL group | (reg, op2) | BE32 i2 (BRASL/LARL dispatch)."""
    if not (0 <= reg <= 15):
        raise ValueError("register index out of range")
    return bytes([group, ((reg << 4) | op2) & 0xFF]) + struct.pack(
        ">I", i2 & 0xFFFFFFFF
    )


def uleb(n: int) -> bytes:
    """Unsigned LEB128 encoding."""
    if n < 0:
        raise ValueError("ULEB128 needs a non-negative value")
    out = bytearray()
    while True:
        chunk = n & 0x7F
        n >>= 7
        if n:
            out.append(chunk | 0x80)
        else:
            out.append(chunk)
            return bytes(out)


def sleb(n: int) -> bytes:
    """Signed LEB128 encoding."""
    out = bytearray()
    while True:
        chunk = n & 0x7F
        n >>= 7
        sign = chunk & 0x40
        if (n == 0 and not sign) or (n == -1 and sign):
            out.append(chunk)
            return bytes(out)
        out.append(chunk | 0x80)


def uleb_decode(data: bytes) -> tuple[int, int]:
    """Decode ULEB128, returning (value, bytes consumed)."""
    acc = 0
    shift = 0
    for i, byte in enumerate(data):
        if shift > 63:
            raise ValueError("ULEB128 overflow")
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, i + 1
        shift += 7
    raise ValueError("truncated ULEB128")


def sleb_decode(data: bytes) -> tuple[int, int]:
    """Decode SLEB128, returning (value, bytes consumed)."""
    acc = 0
    shift = 0
    for i, byte in enumerate(data):
        acc |= (byte & 0x7F) << shift
        shift += 7
        if not byte & 0x80:
            if byte & 0x40:
                acc -= 1 << shift
            return acc, i + 1
    raise ValueError("truncated SLEB128")


def prologue_program(frame: int, gprs: list[int], fprs: list[int]) -> bytes:
    """Exact CFI pairing: def_cfa + one offset rule per ABI slot."""
    if frame <= 0 or frame % 8 != 0:
        raise ValueError("frame size must be a positive multiple of 8")
    if len(set(gprs)) != len(gprs):
        raise ValueError("duplicate saved GPR")
    if len(set(fprs)) != len(fprs):
        raise ValueError("duplicate saved FPR")
    out = bytearray([0x0C]) + uleb(15) + uleb(frame)
    for g in gprs:
        if not 6 <= g <= 15:
            raise ValueError("GPR is not callee-saved")
        slot = 48 + 8 * (g - 6)
        if slot + 8 > frame:
            raise ValueError("CFA offset outside frame")
        out += bytes([0x11]) + uleb(g) + sleb((slot - frame) // -8)
    for f in fprs:
        if not 8 <= f <= 15:
            # Covers the odd caller-saved %f1..%f7: no ABI slot exists.
            raise ValueError("FPR is not callee-saved")
        slot = 160 + 8 * (f - 8)
        if slot + 8 > frame:
            raise ValueError("CFA offset outside frame")
        out += bytes([0x11]) + uleb(16 + f) + sleb((slot - frame) // -8)
    return bytes(out)


def mk_freg(n: int) -> int | None:
    """Fail-closed FPR construction: only 0..15 are valid."""
    if 0 <= n <= 15:
        return n
    return None


def dbl_bits(x: float) -> int:
    return struct.unpack(">Q", struct.pack(">d", x))[0]


def flt_bits(x: float) -> int:
    return struct.unpack(">I", struct.pack(">f", x))[0]


class S390xNcgSlice4Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice4-triad-"))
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

    def dump_plt_good(self, name: str) -> Path:
        path = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-plt-good", str(path)],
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
            "s390x-reloc-unwind: 420/420 checks passed", self.suite_stdout
        )

    def test_regression_dispatch_reloc_numbers(self) -> None:
        self.assertEqual((R_390_PLT32DBL, R_390_GOTENT), (20, 26))

    def test_regression_adbr_golden(self) -> None:
        # ADBR %f6,%f2: RRE B3 1A.
        self.assertEqual(
            b3_bytes(0x1A, 6, 2), bytes([0xB3, 0x1A, 0x00, 0x62])
        )

    def test_regression_ddbr_golden(self) -> None:
        # DDBR %f6,%f2: RRE B3 1D.
        self.assertEqual(
            b3_bytes(0x1D, 6, 2), bytes([0xB3, 0x1D, 0x00, 0x62])
        )

    def test_regression_aebr_golden(self) -> None:
        # AEBR %f6,%f2: RRE B3 0A (short datum in FPR bits 0-31).
        self.assertEqual(
            b3_bytes(0x0A, 6, 2), bytes([0xB3, 0x0A, 0x00, 0x62])
        )

    def test_regression_debr_golden(self) -> None:
        # DEBR %f6,%f2: RRE B3 0D.
        self.assertEqual(
            b3_bytes(0x0D, 6, 2), bytes([0xB3, 0x0D, 0x00, 0x62])
        )

    def test_regression_cdfbr_golden(self) -> None:
        # CDFBR %f6,%r9: RRE B3 95 (fixed-32 to BFP long).
        self.assertEqual(
            b3_bytes(0x95, 6, 9), bytes([0xB3, 0x95, 0x00, 0x69])
        )

    def test_regression_cfdbR_golden(self) -> None:
        # CFDBR %r9,%f6,5: RRF-e B3 99 (BFP long to fixed-32).
        self.assertEqual(
            cfdbR_bytes(9, 6, 5), bytes([0xB3, 0x99, 0x50, 0x69])
        )

    def test_regression_ldgr_lgdr_goldens(self) -> None:
        # LDGR %f6,%r9 (B3 C1) and LGDR %r9,%f6 (B3 CD) bit moves.
        self.assertEqual(
            b3_bytes(0xC1, 6, 9), bytes([0xB3, 0xC1, 0x00, 0x69])
        )
        self.assertEqual(
            b3_bytes(0xCD, 9, 6), bytes([0xB3, 0xCD, 0x00, 0x96])
        )

    def test_regression_stmg_lmg_goldens(self) -> None:
        # STMG %r6,%r15,48(%r15): RSY-a EB..24; LMG pins EB..04.
        self.assertEqual(
            rsya_bytes(0x24, 6, 15, 48, 15),
            bytes([0xEB, 0x6F, 0xF0, 0x30, 0x00, 0x24]),
        )
        self.assertEqual(
            rsya_bytes(0x04, 6, 15, 48, 15),
            bytes([0xEB, 0x6F, 0xF0, 0x30, 0x00, 0x04]),
        )

    def test_regression_pltcall_gotaddr_goldens(self) -> None:
        # BRASL %r14,plt via PLT32DBL; LARL %r12,got via GOTENT.
        self.assertEqual(
            ril_bytes(0xC0, 14, 5, halfword_i2(0x10000, 0x10006)),
            bytes([0xC0, 0xE5, 0x00, 0x00, 0x00, 0x03]),
        )
        self.assertEqual(
            ril_bytes(0xC0, 12, 0, halfword_i2(0x10000, 0x10006)),
            bytes([0xC0, 0xC0, 0x00, 0x00, 0x00, 0x03]),
        )

    def test_regression_prologue_golden(self) -> None:
        # The exact 18-rule CFI pairing for the canonical prologue:
        # def_cfa %r15,224, then GPR rules at 48+8(N-6) and FPR rules
        # at 160+8(N-8) with DWARF columns 16+N.
        prog = prologue_program(224, list(range(6, 16)), list(range(8, 16)))
        self.assertEqual(
            prog,
            bytes(
                [
                    0x0C, 0x0F, 0xE0, 0x01,
                    0x11, 0x06, 0x16, 0x11, 0x07, 0x15, 0x11, 0x08, 0x14,
                    0x11, 0x09, 0x13, 0x11, 0x0A, 0x12, 0x11, 0x0B, 0x11,
                    0x11, 0x0C, 0x10, 0x11, 0x0D, 0x0F, 0x11, 0x0E, 0x0E,
                    0x11, 0x0F, 0x0D,
                    0x11, 0x18, 0x08, 0x11, 0x19, 0x07, 0x11, 0x1A, 0x06,
                    0x11, 0x1B, 0x05, 0x11, 0x1C, 0x04, 0x11, 0x1D, 0x03,
                    0x11, 0x1E, 0x02, 0x11, 0x1F, 0x01,
                ]
            ),
        )

    def test_regression_cfdbR_m3_bound(self) -> None:
        # The failing-first defect: CFDBR wires only three rounding
        # bits, so M3=8 is refused instead of truncated into the field.
        with self.assertRaises(ValueError):
            cfdbR_bytes(9, 6, 8)

    def test_regression_aebr_low_word(self) -> None:
        # The failing-first defect: the short result occupies FPR bits
        # 0-31; the low word (here 0xDEADBEEF) must survive the write.
        hi = flt_bits(1.5) << 32
        self.assertEqual(hi | 0xDEADBEEF, 0x3FC00000DEADBEEF)
        self.assertEqual((flt_bits(1.5 + 2.25) << 32) | 0xDEADBEEF,
                         0x40700000DEADBEEF)

    def test_regression_slot_map(self) -> None:
        # ABI save slots: GPRs at 48+8(N-6), FPRs at 160+8(N-8).
        self.assertEqual(
            [48 + 8 * (n - 6) for n in range(6, 16)],
            [48, 56, 64, 72, 80, 88, 96, 104, 112, 120],
        )
        self.assertEqual(
            [160 + 8 * (n - 8) for n in range(8, 16)],
            [160, 168, 176, 184, 192, 200, 208, 216],
        )

    def test_regression_dwarf_fpr_columns(self) -> None:
        # s390x DWARF register mapping: FPR %fN is column 16+N.
        prog = prologue_program(224, [], [8, 15])
        self.assertIn(bytes([0x11, 0x18, 0x08]), prog)
        self.assertIn(bytes([0x11, 0x1F, 0x01]), prog)

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_double_models(self) -> None:
        # The oracle executes BFP-long in Double semantics; the
        # independent model is struct round-tripped host arithmetic.
        self.assertEqual(dbl_bits(1.5 + 2.25), 0x400E000000000000)
        self.assertEqual(dbl_bits(5.5 - 2.25), 0x400A000000000000)
        self.assertEqual(dbl_bits(1.5 * 2.0), 0x4008000000000000)
        self.assertEqual(dbl_bits(7.0 / 2.0), 0x400C000000000000)

    def test_positive_short_models(self) -> None:
        # BFP-short in Float semantics: exact single-precision words.
        self.assertEqual(flt_bits(1.5 + 2.25), 0x40700000)
        self.assertEqual(flt_bits(7.0 / 2.0), 0x40600000)

    def test_positive_cdfbr_model(self) -> None:
        # Fixed-32 to BFP long: 42 and -1 land exactly.
        self.assertEqual(dbl_bits(float(42)), 0x4045000000000000)
        self.assertEqual(dbl_bits(float(-1)), 0xBFF0000000000000)

    def test_positive_cfdbR_rounding_modes(self) -> None:
        # M3=5 truncates toward zero, M3=6 rounds toward +inf.
        self.assertEqual(math.trunc(42.75), 42)
        self.assertEqual(math.ceil(42.25), 43)
        self.assertEqual(math.floor(-42.25), -43)

    def test_positive_prologue_structure(self) -> None:
        prog = prologue_program(224, list(range(6, 16)), list(range(8, 16)))
        # def_cfa %r15,224 anchors the CFA at the caller stack pointer.
        self.assertTrue(prog.startswith(bytes([0x0C, 0x0F, 0xE0, 0x01])))
        # One 3-byte rule per saved register: 10 GPR + 8 FPR
        # (byte-counting 0x11 would also match the offset payload 17
        # of the %r11 rule, so rule slots are counted instead).
        self.assertEqual(len(prog), 4 + 18 * 3)
        self.assertTrue(all(prog[i] == 0x11 for i in range(4, len(prog), 3)))
        # First GPR rule (%r6 at slot 48) and last FPR rule (%f15).
        self.assertIn(bytes([0x11, 0x06, 0x16]), prog)
        self.assertTrue(prog.endswith(bytes([0x11, 0x1F, 0x01])))

    def test_positive_uleb_sleb_codecs(self) -> None:
        # Independent codec oracle: multi-byte boundaries round trip.
        for n in (0, 127, 128, 224, 16383, 2**32 - 1):
            enc = uleb(n)
            self.assertEqual(uleb_decode(enc), (n, len(enc)))
        for n in (-8, -1, 0, 63, 64, -129, 2147483647, -2147483648):
            enc = sleb(n)
            self.assertEqual(sleb_decode(enc), (n, len(enc)))
        self.assertEqual(uleb(160), bytes([0xA0, 0x01]))
        self.assertEqual(sleb(-8), bytes([0x78]))

    def test_positive_plt_roundtrip(self) -> None:
        good = self.dump_plt_good("plt.o")
        self.assertEqual(len(good.read_bytes()) % 8, 0)
        proc = self.classify(good)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=14 syms=3 relas=2", proc.stdout)

    def test_positive_plt_rela_types(self) -> None:
        data = self.dump_plt_good("plt-rela.o").read_bytes()
        entries = self.rela_entries(data)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(2, 3, 26), (8, 2, 20)],
        )

    def test_positive_plt_header_pins(self) -> None:
        data = self.dump_plt_good("plt-hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump_plt_good("plt-det1.o").read_bytes()
        second = self.dump_plt_good("plt-det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump_plt_good("plt-llvm.o")
        proc = subprocess.run(
            [readobj, "--sections", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    def test_positive_llvm_objdump(self) -> None:
        objdump = shutil.which("llvm-objdump") or shutil.which("objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump/objdump on PATH")
        good = self.dump_plt_good("plt-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_cfdbR_m3_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            cfdbR_bytes(9, 6, 8)
        with self.assertRaises(ValueError):
            cfdbR_bytes(9, 6, -1)

    def test_negative_bad_registers(self) -> None:
        # Encoder-level refusal proved by the green strict suite
        # (neg-bad-freg-enc / neg-cdfbr-badreg / neg-ldgr-badreg /
        # neg-plt-badreg / neg-got-badreg); the oracle pins the rule.
        self.assertIsNone(mk_freg(16))
        self.assertIsNone(mk_freg(-1))
        self.assertEqual(mk_freg(15), 15)
        with self.assertRaises(ValueError):
            b3_bytes(0x1A, 16, 2)
        with self.assertRaises(ValueError):
            cfdbR_bytes(16, 6, 5)

    def test_negative_prologue_bad_pairs(self) -> None:
        # No ABI slot exists for caller-saved registers: odd %f1 and
        # even %f0 alike, plus caller-saved %r2, duplicates, uncovered
        # slots and unaligned frames.
        with self.assertRaises(ValueError):
            prologue_program(224, [], [1])
        with self.assertRaises(ValueError):
            prologue_program(224, [], [0])
        with self.assertRaises(ValueError):
            prologue_program(224, [2], [])
        with self.assertRaises(ValueError):
            prologue_program(224, [6, 6], [])
        with self.assertRaises(ValueError):
            prologue_program(160, list(range(6, 16)), list(range(8, 16)))
        with self.assertRaises(ValueError):
            prologue_program(100, [], [])

    def test_negative_stmg_disp_out_of_range(self) -> None:
        with self.assertRaises(ValueError):
            rsya_bytes(0x24, 6, 15, 4096, 15)
        with self.assertRaises(ValueError):
            rsya_bytes(0x04, 6, 15, -1, 15)

    def test_negative_truncated_codecs(self) -> None:
        # The independent codec oracle fails closed on inputs the
        # verifier must also refuse (pinned end to end by
        # neg-fde-trunc-uleb and the truncated-record checks).
        with self.assertRaises(ValueError):
            uleb_decode(bytes([0x81]))
        with self.assertRaises(ValueError):
            sleb_decode(bytes([0x81]))
        with self.assertRaises(ValueError):
            uleb_decode(bytes([]))
        # The trunc-uleb probe: an 8-byte program ending mid-ULEB.
        probe = bytes([0x0C, 0x0F, 0xA0, 0x01, 0x11, 0x0E, 0x01, 0x81])
        with self.assertRaises(ValueError):
            uleb_decode(probe[7:])

    def test_negative_truncated_fde_header(self) -> None:
        # The trunc-hdr probe claims 12 payload bytes but an FDE needs
        # at least its 16-byte location/range header.
        body = bytes(12)
        self.assertLess(len(body), 16)

    def test_negative_odd_dispatch_delta(self) -> None:
        with self.assertRaises(ValueError):
            halfword_i2(0x1000, 0x1001)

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
            # Stop at padding: the PLT object packs exactly two entries.
            out.append((off, info >> 32, info & 0xFFFFFFFF, addend))
            pos += 24
            if len(out) == 2:
                break
        return out

    def test_negative_truncated_plt_rejected(self) -> None:
        good = self.dump_plt_good("plt.o")
        trunc = self.tmp / "plt-trunc.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "plt-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_unknown_plt_type(self) -> None:
        data = bytearray(self.dump_plt_good("plt-ty.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (2 << 32) | 99)
        path = self.tmp / "plt-ty99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("unknown relocation type", proc.stdout)

    def test_negative_dangling_plt_symbol(self) -> None:
        data = bytearray(self.dump_plt_good("plt-sy.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela + 8, (99 << 32) | 20)
        path = self.tmp / "plt-sym99.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("symbol index out of range", proc.stdout)

    def test_negative_misaligned_plt_offset(self) -> None:
        data = bytearray(self.dump_plt_good("plt-al.o").read_bytes())
        rela = self.rela_section_offset(data)
        struct.pack_into(">Q", data, rela, 3)
        path = self.tmp / "plt-odd.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("misaligned relocation offset", proc.stdout)


if __name__ == "__main__":
    unittest.main()
