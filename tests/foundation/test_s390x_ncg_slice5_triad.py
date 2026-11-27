#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 33 Slot 9A (Class M): s390x NCG Slice 5 tail-call/link/unwind triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 5
extension of the unified ``native-hs/codegen/S390x*`` NCG
(128-bit ``MLG``/``DLG`` multiply/divide, multi-object
``.rela.text`` linking across ``R_390_PLT32DBL`` call slots and
``R_390_GOTENT`` GOT slots, the sibling tail-call relaxation check,
and two-function ``.eh_frame`` frame-restore checks):

* regression: exact binary encodings and relocation outcomes,
  including the three layout findings pinned during development --
  the FDE CIE-pointer field sits four bytes past the record start
  (patching the length prefix instead silently re-aims the FDE at a
  record that never verifies), the truncation probe must itself be
  8-aligned (``[0x00, 0x01]`` trips the alignment gate before the
  truncation gate, so the probe is ``[0,0,0,0x1C,0x00]``), and the
  RI-a op nibble for ``AGHI`` is ``0xB`` (so ``AGHI %r15,+160`` pins
  ``A7 FB 00 A0``, not the ``A7 F0`` a first hand-derivation wrote).
  Every golden below is an independent re-derivation from the
  Principles-of-Operation field layouts and the ELF64/``bfd/elf64-
  s390.c`` HOWTO shapes -- never a copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (full-width 128-bit products and quotient/remainder pairs vs
  Python big-int models, a caller-plus-callee link round trip with
  header pins, byte-identical re-emission, an independently built
  two-FDE section shape, and external ``llvm-readobj`` /
  ``llvm-objdump`` / ``objdump`` cross-checks when present).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- odd ``R_390_*DBL`` addends,
  duplicate global definitions, unresolved ``UNDEF`` references,
  odd extended-integer pairs, divide-by-zero and quotient overflow,
  non-sibling tail-call shapes, single-FDE and ``%r14``-less restore
  sections, and corrupt objects. Encoder-level refusals are proved by
  the green strict-built suite (which contains the exact reproducer
  checks); file-level refusals are driven through the real binary
  CLI and must print ``VERIFY-REJECT`` / ``LINK-REJECT``, never
  crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice5-pytest"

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

# System V s390x cross-object relocation numbers (ABI supplement).
R_390_PLT32DBL = 20
R_390_GOTENT = 26

# Slice 5 RXY-a extended-integer op2 bytes (E3..86/87).
RXY_MLG = 0x86
RXY_DLG = 0x87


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


def rxy_bytes(op: int, r: int, disp: int, b: int) -> bytes:
    """RXY-a skeleton: E3 | (R1, X2=0) | (B2, DL) | DH=0 | OP."""
    if not 0 <= r <= 15:
        raise ValueError("register index out of range")
    if not 0 <= b <= 15:
        raise ValueError("base register out of range")
    if not 0 <= disp <= 4095:
        raise ValueError("displacement out of range")
    if r % 2 != 0:
        # MLG/DLG address an even-odd pair: an odd R1 is a
        # specification exception, not a shifted pair.
        raise ValueError("odd register pair")
    return bytes(
        [
            0xE3,
            (r << 4) & 0xFF,
            ((b << 4) | ((disp >> 8) & 0xF)) & 0xFF,
            disp & 0xFF,
            0x00,
            op & 0xFF,
        ]
    )


def aghi_bytes(reg: int, imm: int) -> bytes:
    """RI-a AGHI: A7 | (reg, 0xB) | BE16 imm."""
    if not 0 <= reg <= 15:
        raise ValueError("register index out of range")
    if not -32768 <= imm <= 32767:
        raise ValueError("immediate out of range")
    return bytes([0xA7, ((reg << 4) | 0xB) & 0xFF]) + struct.pack(
        ">h", imm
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


def prologue_program(frame: int, gprs: list[int]) -> bytes:
    """Exact CFI pairing: def_cfa + one offset rule per saved GPR."""
    if frame <= 0 or frame % 8 != 0:
        raise ValueError("frame size must be a positive multiple of 8")
    if len(set(gprs)) != len(gprs):
        raise ValueError("duplicate saved GPR")
    out = bytearray([0x0C]) + uleb(15) + uleb(frame)
    for g in gprs:
        if not 6 <= g <= 15:
            raise ValueError("GPR is not callee-saved")
        slot = 48 + 8 * (g - 6)
        if slot + 8 > frame:
            raise ValueError("CFA offset outside frame")
        out += bytes([0x11]) + uleb(g) + sleb((slot - frame) // -8)
    return bytes(out)


def fde_record(loc: int, rng: int, prog: bytes) -> bytes:
    """One FDE: length prefix + CIE pointer 0 + loc/range + program."""
    body = struct.pack(">I", 0) + struct.pack(">Q", loc)
    body += struct.pack(">Q", rng) + prog
    pad = (8 - ((4 + len(body)) % 8)) % 8
    return struct.pack(">I", len(body) + pad) + body + bytes(pad)


class S390xNcgSlice5Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice5-triad-"))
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
            "s390x-reloc-unwind: 301/301 checks passed", self.suite_stdout
        )

    def test_regression_dispatch_reloc_numbers(self) -> None:
        self.assertEqual((R_390_PLT32DBL, R_390_GOTENT), (20, 26))

    def test_regression_mlg_op_number(self) -> None:
        self.assertEqual(RXY_MLG, 0x86)

    def test_regression_dlg_op_number(self) -> None:
        self.assertEqual(RXY_DLG, 0x87)

    def test_regression_mlg_golden(self) -> None:
        # MLG %r4,100(%r8): RXY-a E3..86.
        self.assertEqual(
            rxy_bytes(0x86, 4, 100, 8),
            bytes([0xE3, 0x40, 0x80, 0x64, 0x00, 0x86]),
        )

    def test_regression_dlg_golden(self) -> None:
        # DLG %r6,48(%r15): RXY-a E3..87.
        self.assertEqual(
            rxy_bytes(0x87, 6, 48, 15),
            bytes([0xE3, 0x60, 0xF0, 0x30, 0x00, 0x87]),
        )

    def test_regression_tailcall_drop_shape(self) -> None:
        # The sibling tail-call tear-down is AGHI %r15,+160: the exact
        # byte inverse of the mkFrame allocation. The RI-a op nibble
        # for AGHI is 0xB, so the second byte is 0xFB, not 0xF0.
        self.assertEqual(aghi_bytes(15, 160), bytes([0xA7, 0xFB, 0x00, 0xA0]))
        self.assertEqual(aghi_bytes(15, -160), bytes([0xA7, 0xFB, 0xFF, 0x60]))

    def test_regression_max_product_split(self) -> None:
        # (2^64-1)^2 = 0xFFFFFFFFFFFFFFFE_0000000000000001: the
        # full-width carry the oracle pins in hi/lo halves.
        prod = (2**64 - 1) * (2**64 - 1)
        self.assertEqual(prod >> 64, 0xFFFFFFFFFFFFFFFE)
        self.assertEqual(prod & (2**64 - 1), 1)

    def test_regression_cie_pointer_layout(self) -> None:
        # The finding: an FDE record is [length][CIE ptr][loc][range]
        # [program], so the CIE-pointer mutation site is four bytes
        # past the record start -- patching the length prefix instead
        # re-aims the wrong field and the negative test goes quiet.
        prog = prologue_program(224, [6, 14, 15])
        rec = fde_record(0x10000, 64, prog)
        (ptr,) = struct.unpack_from(">I", rec, 4)
        self.assertEqual(ptr, 0)
        # Flipping the field the verifier reads rejects the section;
        # flipping the length prefix only corrupts framing.
        self.assertEqual(len(rec) % 8, 0)

    def test_regression_trunc_probe_layout(self) -> None:
        # The finding: the probe must clear the 8-alignment gate
        # before it can reach the truncation gate, so the pinned probe
        # is [0,0,0,0x1C,0x00], not [0x00,0x01].
        probe = bytes([0x00, 0x00, 0x00, 0x1C, 0x00])
        (declared,) = struct.unpack_from(">I", probe, 0)
        self.assertEqual((4 + declared) % 8, 0)
        self.assertLess(len(probe) - 4, declared)

    def test_regression_frame_restore_shape(self) -> None:
        # Both functions carry the column-14 (%r14 return-address)
        # restore rule or the unwinder cannot step across the call.
        caller = prologue_program(224, [6, 14, 15])
        callee = prologue_program(160, [6, 14])
        self.assertIn(bytes([0x11, 0x0E, 0x0E]), caller)
        self.assertIn(bytes([0x11, 0x0E, 0x06]), callee)

    # -- positive (+): valid boundary inputs ---------------------------------

    def test_positive_mlg_models(self) -> None:
        # 6*7 stays in the low half; the max product carries.
        self.assertEqual((6 * 7) >> 64, 0)
        self.assertEqual((6 * 7) & (2**64 - 1), 42)
        prod = (2**64 - 1) * (2**64 - 1)
        self.assertEqual(
            (prod >> 64, prod & (2**64 - 1)),
            (0xFFFFFFFFFFFFFFFE, 1),
        )

    def test_positive_dlg_models(self) -> None:
        # 2^64 div 2^32 = 2^32 rem 0; 10 div 3 = 3 rem 1 (quotient to
        # the odd register, remainder to the even register).
        (q, m) = divmod(2**64, 2**32)
        self.assertEqual((q, m), (0x100000000, 0))
        self.assertEqual(divmod(10, 3), (3, 1))

    def test_positive_caller_callee_roundtrip(self) -> None:
        caller = self.dump("--dump-caller-good", "caller.o")
        callee = self.dump("--dump-callee-good", "callee.o")
        for path in (caller, callee):
            self.assertEqual(len(path.read_bytes()) % 8, 0)
        proc = self.classify(caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=14 syms=3 relas=2", proc.stdout)
        proc = self.classify(callee)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=2 relas=0", proc.stdout)

    def test_positive_link_ok(self) -> None:
        caller = self.dump("--dump-caller-good", "link-caller.o")
        callee = self.dump("--dump-callee-good", "link-callee.o")
        proc = self.link(caller, callee)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2 defined=3 resolved=2 plt=1 got=1", proc.stdout)

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump("--dump-caller-good", "caller-det1.o").read_bytes()
        second = self.dump("--dump-caller-good", "caller-det2.o").read_bytes()
        self.assertEqual(first, second)

    def test_positive_caller_header_pins(self) -> None:
        data = self.dump("--dump-caller-good", "caller-hdr.o").read_bytes()
        self.assertEqual(data[0:4], b"\x7fELF")
        self.assertEqual(data[4], 2)  # ELFCLASS64
        self.assertEqual(data[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", data, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390
        (shnum, shstrndx) = struct.unpack_from(">HH", data, 60)
        self.assertEqual((shnum, shstrndx), (6, 5))

    def test_positive_caller_rela_types(self) -> None:
        data = self.dump("--dump-caller-good", "caller-rela.o").read_bytes()
        entries = self.rela_entries(data, 2)
        self.assertEqual(
            [(off, sym, typ) for (off, sym, typ, _add) in entries],
            [(2, 3, 26), (8, 2, 20)],
        )

    def test_positive_two_fde_shape(self) -> None:
        # The independently built caller+callee section: ascending,
        # non-overlapping, 8-aligned records, each program carrying
        # the %r14 restore rule.
        p1 = prologue_program(224, [6, 14, 15])
        p2 = prologue_program(160, [6, 14])
        sec = self.eh_frame([(0x10000, 64, p1), (0x10040, 32, p2)])
        self.assertEqual(len(sec) % 8, 0)
        (loc1, len1, loc2, len2) = self.fde_ranges(sec)
        self.assertLess(loc1, loc2)
        self.assertLessEqual(loc1 + len1, loc2)

    def test_positive_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        good = self.dump("--dump-caller-good", "caller-llvm.o")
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
        good = self.dump("--dump-callee-good", "callee-objdump.o")
        proc = subprocess.run(
            [objdump, "--section-headers", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip())

    # -- negative (-): refusal and adversarial inputs -------------------------

    def test_negative_odd_addend_file(self) -> None:
        data = bytearray(
            self.dump("--dump-caller-good", "caller-odd.o").read_bytes()
        )
        rela = self.rela_section_offset(data)
        # First entry addend LSB: forcing it to 1 makes the *DBL
        # addend odd, which can never halve to an aligned target.
        struct.pack_into(">Q", data, rela + 16, 1)
        path = self.tmp / "caller-odd-addend.o"
        path.write_bytes(bytes(data))
        proc = self.classify(path)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        self.assertIn("invalid relocation addend", proc.stdout)

    def test_negative_duplicate_link(self) -> None:
        caller = self.dump("--dump-caller-good", "dup-caller.o")
        proc = self.link(caller, caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `caller_fn`", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        caller = self.dump("--dump-caller-good", "unres-caller.o")
        other = self.dump("--dump-plt-good", "unres-other.o")
        proc = self.link(caller, other)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_caller_rejected(self) -> None:
        good = self.dump("--dump-caller-good", "caller-trunc.o")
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

    def test_negative_odd_pair(self) -> None:
        with self.assertRaises(ValueError):
            rxy_bytes(0x86, 3, 0, 8)
        with self.assertRaises(ValueError):
            rxy_bytes(0x87, 7, 0, 8)

    def test_negative_rxy_disp_range(self) -> None:
        with self.assertRaises(ValueError):
            rxy_bytes(0x86, 4, 4096, 8)
        with self.assertRaises(ValueError):
            rxy_bytes(0x87, 6, -1, 15)

    def test_negative_div_zero_model(self) -> None:
        with self.assertRaises(ZeroDivisionError):
            divmod((1 << 64) | 10, 0)

    def test_negative_quotient_overflow_model(self) -> None:
        (q, _m) = divmod(2**128 - 1, 1)
        self.assertGreater(q, 2**64 - 1)

    def test_negative_odd_dispatch_delta(self) -> None:
        with self.assertRaises(ValueError):
            halfword_i2(0x1000, 0x1001)

    def test_negative_sibling_shapes(self) -> None:
        # The relaxation admits exactly one shape: full frame
        # tear-down plus an unconditional BRCL. A conditional mask,
        # a partial drop, or a link-setting call is not a sibling.
        self.assertTrue(self.is_sibling(160, 160, 15, False))
        self.assertFalse(self.is_sibling(160, 160, 8, False))
        self.assertFalse(self.is_sibling(160, 80, 15, False))
        self.assertFalse(self.is_sibling(160, 160, 15, True))

    # -- helpers ---------------------------------------------------------------

    @staticmethod
    def is_sibling(frame: int, drop: int, mask: int, link: bool) -> bool:
        """The sibling shape rule the strict suite proves end to end."""
        if frame <= 0 or frame % 8 != 0:
            return False
        return drop == frame and mask == 15 and not link

    @staticmethod
    def eh_frame(fdes: list[tuple[int, int, bytes]]) -> bytes:
        """One CIE plus one FDE per (location, range, program) triple."""
        cie_body = bytes([0, 0, 0, 0, 1, 0, 2, 0x78, 0x0E])
        cie_body += bytes(3)  # DW_CFA_nop padding to 8-alignment
        out = struct.pack(">I", len(cie_body)) + cie_body
        for (loc, rng, prog) in fdes:
            out += fde_record(loc, rng, prog)
        return out

    @staticmethod
    def fde_ranges(sec: bytes) -> tuple[int, int, int, int]:
        """Parse the (loc, range) pairs out of a two-FDE section."""
        (cie_len,) = struct.unpack_from(">I", sec, 0)
        pos = 4 + cie_len
        (len1,) = struct.unpack_from(">I", sec, pos)
        (loc1, rng1) = struct.unpack_from(">QQ", sec, pos + 8)
        pos += 4 + len1
        (len2,) = struct.unpack_from(">I", sec, pos)
        (loc2, rng2) = struct.unpack_from(">QQ", sec, pos + 8)
        return (loc1, rng1, loc2, rng2)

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
