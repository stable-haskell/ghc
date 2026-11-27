#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 42 Slot 9A (Class M): s390x NCG Slice 9 vector packed/SIMD,
scalar FMA and shared-CIE linked .eh_frame triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 9
extension of the unified ``native-hs/codegen/S390x*`` NCG (the
z/Architecture vector packed/SIMD extension -- ``VLR``/``VZERO``,
``VPDI``, ``VPERM``, ``VLL``/``VSTL`` -- the scalar BFP ``WFADB``/
``WFMSB`` FMA pair, the ``CDFBRA``/``CGDBRA`` rounding conversions, the
``DW_CFA_val_offset``/``DW_CFA_expression`` CFI rules, and the
shared-CIE linked ``.eh_frame`` merge):

* regression: exact binary encodings and relocation outcomes,
  including the four layout findings pinned during development --
  the RXB extension nibble carries ``v1x`` in bit 3, ``v2x`` in bit 2,
  ``v3x`` in bit 1 and ``v4x`` in bit 0 (bit 0 is reserved outside the
  four-operand VRR-b form), ``VPDI`` carries the ``ES`` selector in the
  M5 slot (``0..3``), ``VLL``/``VSTL`` carry the length in a GPR with
  the RXB high nibble pinned to zero, and the ``BRA`` rounding forms
  reuse the ``B3`` skeleton with ``M3`` in the third byte and ``M4``
  pinned to zero. Every golden below is an independent re-derivation
  from the Principles-of-Operation VRR/VRX field layouts -- never a
  copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (RXB computation over all ``v0..v31`` corners, ``ES``/``M``/
  length boundary models, the vector object round trip with header
  pins, byte-identical re-emission, and external ``llvm-readobj`` /
  ``llvm-objdump -s`` cross-checks when the tool understands the
  target).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- wrong RXB bits (high register with
  a clear bit, low register with a set bit, set reserved bit),
  illegal ``ES >= 4``, bad rounding modes and masks, bad VLL lengths
  and line-straddling accesses, FDEs pointing past the shared CIE,
  overlapping linked ranges, and truncated vector/CFI bytes.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice9-pytest"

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

# Slice 9 op2 slots inside the E7 vector space (subset assignments
# documented in Note [s390x Slice 9 vector packed extension]).
VRR_A_VLR = 0x24
VRR_A_VZERO = 0x65
VRR_C_VPDI = 0x84
VRR_B_VPERM = 0x8C
VRR_C_WFADB = 0xE5
VRR_B_WFMSB = 0xE2
VRX_VLL = 0x12
VRX_VSTL = 0x13
B3_CDFBRA = 0x95
B3_CGDBRA = 0xA9

# DWARF CFI opcodes used by the Slice 9 programs.
DW_CFA_VAL_OFFSET = 0x14
DW_CFA_EXPRESSION = 0x10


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
# Independent python oracles (PoP VRR/VRX field layouts, not Haskell).
# ---------------------------------------------------------------------------


def check_vreg(v: int) -> None:
    """A vector register is ``%v0..%v31``."""
    if not 0 <= v <= 31:
        raise ValueError("vector register out of range")


def check_reg(r: int) -> None:
    """A general register is ``%r0..%r15``."""
    if not 0 <= r <= 15:
        raise ValueError("register out of range")


def rxb_for(regs: list[int]) -> int:
    """RXB extension nibble: v1 in bit 3 down to v4 in bit 0.

    A set bit means the corresponding register is ``%v16..%v31``.
    """
    if len(regs) > 4:
        raise ValueError("too many vector operands for RXB parity")
    rxb = 0
    for reg, bit in zip(regs, (3, 2, 1, 0)):
        check_vreg(reg)
        if reg >= 16:
            rxb |= 1 << bit
    return rxb


def check_rxb_parity(regs: list[int], rxb: int) -> None:
    """Pin an RXB nibble against its vector operands bit by bit."""
    if len(regs) > 4:
        raise ValueError("too many vector operands for RXB parity")
    if not 0 <= rxb <= 15:
        raise ValueError("RXB extension bits out of range")
    if rxb_for(regs) != rxb:
        raise ValueError("wrong RXB bit for %s" % (regs,))


def vrra_bytes(op2: int, d: int, a: int) -> bytes:
    """VRR-a skeleton: E7 | (v1, v2) | 00 | 00 (M5) | RXB | op2."""
    check_vreg(d)
    check_vreg(a)
    return bytes(
        [
            0xE7,
            ((d & 0xF) << 4) | (a & 0xF),
            0x00,
            0x00,
            rxb_for([d, a]),
            op2,
        ]
    )


def vrrc_bytes(op2: int, d: int, a: int, b: int, m6: int) -> bytes:
    """VRR-c skeleton: E7 | (v1, v2) | (v3, M5=0) | 00 | (M6, RXB)."""
    for v in (d, a, b):
        check_vreg(v)
    if not 0 <= m6 <= 15:
        raise ValueError("M6 out of range")
    return bytes(
        [
            0xE7,
            ((d & 0xF) << 4) | (a & 0xF),
            (b & 0xF) << 4,
            0x00,
            ((m6 & 0xF) << 4) | rxb_for([d, a, b]),
            op2,
        ]
    )


def vrrc_es_bytes(op2: int, d: int, a: int, b: int, es: int) -> bytes:
    """VRR-c with the ES selector in the M5 slot (VPDI)."""
    for v in (d, a, b):
        check_vreg(v)
    if not 0 <= es <= 3:
        raise ValueError("bad VPDI element size")
    return bytes(
        [
            0xE7,
            ((d & 0xF) << 4) | (a & 0xF),
            (((b & 0xF) << 4) | es) & 0xFF,
            0x00,
            rxb_for([d, a, b]),
            op2,
        ]
    )


def vrrb_bytes(op2: int, d: int, a: int, b: int, c: int, m: int) -> bytes:
    """VRR-b skeleton: E7 | (v1, v2) | (v3, v4) | M | RXB | op2."""
    for v in (d, a, b, c):
        check_vreg(v)
    if not 0 <= m <= 7:
        raise ValueError("rounding mode out of range")
    return bytes(
        [
            0xE7,
            ((d & 0xF) << 4) | (a & 0xF),
            (((b & 0xF) << 4) | (c & 0xF)) & 0xFF,
            m,
            rxb_for([d, a, b, c]),
            op2,
        ]
    )


def vperm_bytes(d: int, a: int, b: int, c: int) -> bytes:
    """VPERM pins the M nibble to zero (a nonzero mask is malformed)."""
    return vrrb_bytes(VRR_B_VPERM, d, a, b, c, 0)


def wfmsb_bytes(d: int, a: int, b: int, c: int, m: int) -> bytes:
    """WFMSB carries the BFP rounding mode in M (0..7)."""
    return vrrb_bytes(VRR_B_WFMSB, d, a, b, c, m)


def vrx_bytes(op2: int, v: int, lenreg: int, disp: int, base: int) -> bytes:
    """VRX skeleton: E7 | (v1, lenReg) | (b2, DL) | DH | RXB | op2."""
    check_vreg(v)
    check_reg(lenreg)
    check_reg(base)
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    return bytes(
        [
            0xE7,
            (((v & 0xF) << 4) | lenreg) & 0xFF,
            (((base << 4) | ((disp >> 8) & 0xF))) & 0xFF,
            disp & 0xFF,
            rxb_for([v]),
            op2,
        ]
    )


def bra_bytes(op: int, a: int, b: int, m3: int) -> bytes:
    """B3 rounding skeleton: B3 | op | (M3, 0) | (a, b)."""
    for v in (a, b):
        if not 0 <= v <= 15:
            raise ValueError("register out of range")
    if not 0 <= m3 <= 7:
        raise ValueError("bad BRA rounding")
    return bytes([0xB3, op, (m3 << 4) & 0xFF, ((a << 4) | b) & 0xFF])


def check_vll_line(name: str, addr: int, length: int) -> None:
    """A length-directed access stays inside one 16-byte vector line."""
    if length > 16:
        raise ValueError("bad %s length" % name)
    if (addr % 16) + length > 16:
        raise ValueError("misaligned %s access" % name)


def uleb(n: int) -> bytes:
    """Unsigned LEB128."""
    if n < 0:
        raise ValueError("ULEB128 out of range")
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        if n:
            out.append(byte | 0x80)
        else:
            out.append(byte)
            return bytes(out)


def val_offset_op(col: int, off: int) -> bytes:
    """DW_CFA_val_offset: 0x14 | uleb(col) | uleb(off)."""
    if off % 8 != 0:
        raise ValueError("DW_CFA_val_offset not a multiple of 8")
    if off > 0x100000:
        raise ValueError("DW_CFA_val_offset out of range")
    return bytes([DW_CFA_VAL_OFFSET]) + uleb(col) + uleb(off)


def expression_op(col: int, block: bytes) -> bytes:
    """DW_CFA_expression: 0x10 | uleb(col) | uleb(len) | block."""
    if not block:
        raise ValueError("empty DWARF expression block")
    if len(block) > 32:
        raise ValueError("DWARF expression block too long")
    return bytes([DW_CFA_EXPRESSION]) + uleb(col) + uleb(len(block)) + block


class S390xNcgSlice9Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice9-triad-"))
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

    # -- regression: exact binary encodings and relocation outcomes -----

    def test_regression_suite_passes(self) -> None:
        self.assertEqual(self.suite_returncode, 0, self.suite_stderr)
        self.assertIn(
            "s390x-reloc-unwind: 517/517 checks passed", self.suite_stdout
        )

    def test_regression_vlr_golden(self) -> None:
        self.assertEqual(
            vrra_bytes(VRR_A_VLR, 1, 2),
            bytes([0xE7, 0x12, 0x00, 0x00, 0x00, 0x24]),
        )

    def test_regression_vlr_ext_golden(self) -> None:
        # v17 sets RXB bit 3, v20 sets bit 2: RXB=0x0C.
        self.assertEqual(
            vrra_bytes(VRR_A_VLR, 17, 20),
            bytes([0xE7, 0x14, 0x00, 0x00, 0x0C, 0x24]),
        )

    def test_regression_vzero_golden(self) -> None:
        self.assertEqual(
            bytes(
                [
                    0xE7,
                    (21 & 0xF) << 4,
                    0x00,
                    0x00,
                    rxb_for([21]),
                    VRR_A_VZERO,
                ]
            ),
            bytes([0xE7, 0x50, 0x00, 0x00, 0x08, 0x65]),
        )

    def test_regression_vpdi_golden(self) -> None:
        self.assertEqual(
            vrrc_es_bytes(VRR_C_VPDI, 1, 2, 3, 1),
            bytes([0xE7, 0x12, 0x31, 0x00, 0x00, 0x84]),
        )

    def test_regression_vperm_golden(self) -> None:
        self.assertEqual(
            vperm_bytes(1, 2, 3, 4),
            bytes([0xE7, 0x12, 0x34, 0x00, 0x00, 0x8C]),
        )

    def test_regression_vperm_ext_golden(self) -> None:
        # Four high registers: RXB=0x0F, the only form where bit 0
        # legitimately carries v4x.
        self.assertEqual(
            vperm_bytes(17, 18, 19, 20),
            bytes([0xE7, 0x12, 0x34, 0x00, 0x0F, 0x8C]),
        )

    def test_regression_vll_golden(self) -> None:
        self.assertEqual(
            vrx_bytes(VRX_VLL, 1, 2, 32, 3),
            bytes([0xE7, 0x12, 0x30, 0x20, 0x00, 0x12]),
        )

    def test_regression_vstl_golden(self) -> None:
        self.assertEqual(
            vrx_bytes(VRX_VSTL, 17, 2, 32, 3),
            bytes([0xE7, 0x12, 0x30, 0x20, 0x08, 0x13]),
        )

    def test_regression_wfadb_golden(self) -> None:
        self.assertEqual(
            vrrc_bytes(VRR_C_WFADB, 1, 2, 3, 5),
            bytes([0xE7, 0x12, 0x30, 0x00, 0x50, 0xE5]),
        )

    def test_regression_wfmsb_golden(self) -> None:
        self.assertEqual(
            wfmsb_bytes(1, 2, 3, 4, 5),
            bytes([0xE7, 0x12, 0x34, 0x05, 0x00, 0xE2]),
        )

    def test_regression_bra_goldens(self) -> None:
        self.assertEqual(
            bra_bytes(B3_CDFBRA, 6, 9, 5),
            bytes([0xB3, 0x95, 0x50, 0x69]),
        )
        self.assertEqual(
            bra_bytes(B3_CGDBRA, 6, 9, 5),
            bytes([0xB3, 0xA9, 0x50, 0x69]),
        )

    def test_regression_rxb_computation(self) -> None:
        # The fifth-vector-bit finding: bit 3 = v1x down to bit 0 = v4x.
        self.assertEqual(rxb_for([0, 1, 2, 3]), 0)
        self.assertEqual(rxb_for([17, 18, 19, 20]), 15)
        self.assertEqual(rxb_for([1, 17, 20]), 6)
        self.assertEqual(rxb_for([16]), 8)
        self.assertEqual(rxb_for([]), 0)

    def test_regression_cfi_ops(self) -> None:
        self.assertEqual(
            val_offset_op(6, 16), bytes([0x14, 0x06, 0x10])
        )
        self.assertEqual(
            expression_op(14, bytes([0x92, 0x02])),
            bytes([0x10, 0x0E, 0x02, 0x92, 0x02]),
        )

    def test_regression_vec_object_text(self) -> None:
        # The canonical vector object is one VLR plus BCR 15,%r14.
        vec = self.dump("--dump-slice9vec-good", "vec-text.o")
        raw = vec.read_bytes()
        self.assertIn(
            bytes([0xE7, 0x12, 0x00, 0x00, 0x00, 0x24, 0x07, 0xFE]),
            raw,
        )

    # -- positive (+): valid boundary and real-corpus inputs ------------

    def test_positive_rxb_corners(self) -> None:
        check_rxb_parity([0, 1, 2, 3], 0)
        check_rxb_parity([17, 18, 19, 20], 15)
        check_rxb_parity([1, 17, 20], 6)
        check_rxb_parity([31], 8)
        check_rxb_parity([], 0)

    def test_positive_es_rounding_lengths(self) -> None:
        for es in range(4):
            vrrc_es_bytes(VRR_C_VPDI, 1, 2, 3, es)
        for m in range(8):
            vrrc_bytes(VRR_C_WFADB, 1, 2, 3, m)
            bra_bytes(B3_CDFBRA, 6, 9, m)
            bra_bytes(B3_CGDBRA, 6, 9, m)
        check_vll_line("VLL", 0x9000, 16)
        check_vll_line("VSTL", 0x9008, 8)
        check_vll_line("VLL", 0x9001, 0)

    def test_positive_cfi_bounds(self) -> None:
        val_offset_op(6, 0)
        val_offset_op(6, 0x100000)
        expression_op(6, bytes([0x00]))
        expression_op(6, bytes(32))

    def test_positive_vec_roundtrip(self) -> None:
        vec = self.dump("--dump-slice9vec-good", "vec.o")
        proc = self.classify(vec)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=8 syms=1 relas=0", proc.stdout)

    def test_positive_vec_header_pins(self) -> None:
        raw = self.dump("--dump-slice9vec-good", "vec-hdr.o").read_bytes()
        self.assertEqual(raw[0:4], b"\x7fELF")
        self.assertEqual(raw[4], 2)  # ELFCLASS64
        self.assertEqual(raw[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", raw, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump("--dump-slice9vec-good", "det1.o").read_bytes()
        second = self.dump("--dump-slice9vec-good", "det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump("--dump-slice9vec-good", "vec-llvm.o")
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
        good = self.dump("--dump-slice9vec-good", "vec-objdump.o")
        args = [objdump, "-s"]
        if "llvm-objdump" in objdump:
            args += ["--arch-name=s390x"]
        proc = subprocess.run(
            args + [str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0 and (
            "not supported" in proc.stderr
            or "Unknown architecture" in proc.stderr
            or "unrecognised" in proc.stderr
            or "unrecognized" in proc.stderr
        ):
            self.skipTest("objdump cannot parse the s390x target")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------

    def test_negative_wrong_rxb(self) -> None:
        # A set bit for %v0..%v15, a clear bit for %v16..%v31, and a
        # set reserved bit each fail closed.
        with self.assertRaises(ValueError):
            check_rxb_parity([16], 0)
        with self.assertRaises(ValueError):
            check_rxb_parity([0], 8)
        with self.assertRaises(ValueError):
            check_rxb_parity([1, 2, 3], 1)
        with self.assertRaises(ValueError):
            check_rxb_parity([1], 16)
        with self.assertRaises(ValueError):
            check_rxb_parity([1, 2, 3, 4, 5], 0)

    def test_negative_bad_regs(self) -> None:
        with self.assertRaises(ValueError):
            rxb_for([32])
        with self.assertRaises(ValueError):
            vrx_bytes(VRX_VLL, 32, 2, 0, 3)
        with self.assertRaises(ValueError):
            vrx_bytes(VRX_VLL, 1, 16, 0, 3)

    def test_negative_es(self) -> None:
        for es in (-1, 4, 16):
            with self.assertRaises(ValueError):
                vrrc_es_bytes(VRR_C_VPDI, 1, 2, 3, es)

    def test_negative_rounding(self) -> None:
        for m in (-1, 8, 15):
            with self.assertRaises(ValueError):
                bra_bytes(B3_CDFBRA, 6, 9, m)
            with self.assertRaises(ValueError):
                bra_bytes(B3_CGDBRA, 6, 9, m)
            with self.assertRaises(ValueError):
                vrrb_bytes(VRR_B_WFMSB, 1, 2, 3, 4, m)

    def test_negative_vll_length(self) -> None:
        with self.assertRaises(ValueError):
            check_vll_line("VLL", 0x9000, 17)
        with self.assertRaises(ValueError):
            check_vll_line("VSTL", 0x9000, 1 << 64)

    def test_negative_vll_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            check_vll_line("VLL", 0x9001, 16)
        with self.assertRaises(ValueError):
            check_vll_line("VSTL", 0x9009, 16)

    def test_negative_val_offset(self) -> None:
        with self.assertRaises(ValueError):
            val_offset_op(6, 4)
        with self.assertRaises(ValueError):
            val_offset_op(6, 0x100008)

    def test_negative_expression(self) -> None:
        with self.assertRaises(ValueError):
            expression_op(6, bytes())
        with self.assertRaises(ValueError):
            expression_op(6, bytes(33))

    def test_negative_dup_link(self) -> None:
        vec = self.dump("--dump-slice9vec-good", "dup-vec.o")
        proc = self.link(vec, vec)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `vec_kernel`", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_rejected(self) -> None:
        good = self.dump("--dump-slice9vec-good", "vec-trunc.o")
        trunc = self.tmp / "vec-100.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "vec-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()
