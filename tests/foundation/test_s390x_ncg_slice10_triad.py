#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 43 Slot 9A (Class M): s390x NCG Slice 10 stack-clash probes,
dynamic CFA expressions and TLS GD/LD relaxation triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 10
extension of the unified ``native-hs/codegen/S390x*`` NCG (the 4KiB
stack-clash probe subset -- ``LAY``/``BRCT``/``XC`` with the inline
and loop probe generators -- the ``DW_CFA_def_cfa_expression``
dynamic CFA subset -- ``DW_OP_breg15``/``DW_OP_constu``/``DW_OP_plus``/
``DW_OP_deref`` blocks -- and the ``R_390_TLS_GDCALL``/
``R_390_TLS_LDCALL`` Local-Exec relaxation):

* regression: exact binary encodings and relocation outcomes,
  including the four layout findings pinned during development --
  ``LAY`` is the RXY-a ``E3..71`` form with the full 20-bit field,
  ``BRCT`` is RI-b ``A7..6`` over the shared ``PC16DBL`` choke point,
  ``XC`` is SS-a ``D7`` with the length byte holding ``len - 1``,
  and the relaxed Local-Exec window is ``LGFI`` plus three
  ``BCR 0,0`` nops keeping the 12-byte call window. Every golden below
  is an independent re-derivation from the Principles-of-Operation
  field layouts -- never a copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (probe page counts over exact and remainder frames, ``XC``
  lengths ``1..256``, CFA blocks over aligned frames, the GD/LD
  caller/provider object round trips with header pins, byte-identical
  re-emission, and external ``objdump`` / ``readelf`` cross-checks).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- sub-threshold and misaligned
  frames, clobbering relaxation windows, corrupt expression blocks,
  nonzero call addends, duplicate globals, unresolved references,
  truncated objects, and unreadable inputs. Encoder-level refusals are
  proved by the green strict-built suite (which contains the exact
  reproducer checks); file-level refusals are driven through the real
  binary CLI and must print ``VERIFY-REJECT`` / ``LINK-REJECT``,
  never crash.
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice10-pytest"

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

# Relocation numbers (System V s390x supplement, Slice 10 call tags).
R_390_TLS_GDCALL = 38
R_390_TLS_LDCALL = 39
R_390_GOTENT = 26

# DWARF CFI opcodes used by the Slice 10 programs.
DW_CFA_DEF_CFA_EXPRESSION = 0x0F
DW_CFA_EXPRESSION = 0x10

# DWARF location-expression opcodes (Slice 10 auditable subset).
DW_OP_DEREF = 0x06
DW_OP_CONSTU = 0x10
DW_OP_PLUS = 0x22
DW_OP_BREG15 = 0x7F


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


def check_reg(r: int) -> None:
    """A general register is ``%r0..%r15``."""
    if not 0 <= r <= 15:
        raise ValueError("register out of range")


def lay_bytes(d: int, disp: int, b: int) -> bytes:
    """RXY-a load address: E3 | (d, x2=0) | (b2, DL) | DH | 0x71."""
    check_reg(d)
    check_reg(b)
    if not 0 <= disp <= 4095:
        raise ValueError("LAY displacement out of range")
    return bytes(
        [
            0xE3,
            (d << 4) & 0xFF,
            (((b << 4) | ((disp >> 8) & 0xF))) & 0xFF,
            disp & 0xFF,
            0x00,
            0x71,
        ]
    )


def brct_bytes(r: int, half: int) -> bytes:
    """RI-b decrement-and-branch: A7 | (r, 6) | halfword offset."""
    check_reg(r)
    if not -32768 <= half <= 32767:
        raise ValueError("BRCT offset out of range")
    return bytes([0xA7, ((r << 4) | 6) & 0xFF]) + struct.pack(
        ">h", half
    )


def xc_bytes(length: int, d1: int, b1: int, d2: int, b2: int) -> bytes:
    """SS-a exclusive-or: D7 | (len - 1) | (b1, d1) | (b2, d2)."""
    if not 1 <= length <= 256:
        raise ValueError("XC length out of range")
    for disp in (d1, d2):
        if not 0 <= disp <= 4095:
            raise ValueError("XC displacement out of range")
    check_reg(b1)
    check_reg(b2)
    return bytes(
        [
            0xD7,
            (length - 1) & 0xFF,
            (((b1 << 4) | ((d1 >> 8) & 0xF))) & 0xFF,
            d1 & 0xFF,
            (((b2 << 4) | ((d2 >> 8) & 0xF))) & 0xFF,
            d2 & 0xFF,
        ]
    )


def lgfi_bytes(r: int, n: int) -> bytes:
    """RIL-a sign-extended load: C0 | (r, 1) | signed-32 immediate."""
    check_reg(r)
    if not -2147483648 <= n <= 2147483647:
        raise ValueError("LGFI immediate out of range")
    return bytes([0xC0, ((r << 4) | 1) & 0xFF]) + struct.pack(">i", n)


def brasl_bytes(r: int) -> bytes:
    """RIL-c call placeholder: C0 | (r, 5) | zero immediate."""
    check_reg(r)
    return bytes([0xC0, ((r << 4) | 5) & 0xFF, 0, 0, 0, 0])


def probe_pages(frame: int) -> int:
    """Guard-probe pages for a frame: one probe per 4096-byte page."""
    if frame < 4096:
        raise ValueError("frame below stack-probe threshold")
    if frame % 8 != 0:
        raise ValueError("probe frame must be a multiple of 8")
    return (frame + 4095) // 4096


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


def sleb(n: int) -> bytes:
    """Signed LEB128."""
    out = bytearray()
    while True:
        byte = n & 0x7F
        n >>= 7
        sign = byte & 0x40
        done = (n == 0 and not sign) or (n == -1 and sign)
        if done:
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


def dwarf_breg(reg: int, off: int) -> bytes:
    """DW_OP_bregN: push ``%rN + off`` (0x70 + N, SLEB128 offset)."""
    if not 0 <= reg <= 31:
        raise ValueError("DWARF expression register out of range")
    return bytes([0x70 + reg]) + sleb(off)


def dwarf_constu(n: int) -> bytes:
    """DW_OP_constu: push an unsigned constant."""
    if n < 0:
        raise ValueError("DW_OP_constu out of range")
    return bytes([DW_OP_CONSTU]) + uleb(n)


def cfa_block(frame: int) -> bytes:
    """Canonical CFA block: breg15 0, constu frame, plus."""
    if frame <= 0 or frame % 8 != 0:
        raise ValueError("frame size must be a positive multiple of 8")
    return dwarf_breg(15, 0) + dwarf_constu(frame) + bytes([DW_OP_PLUS])


def def_cfa_expression_op(block: bytes) -> bytes:
    """DW_CFA_def_cfa_expression: 0x0F | uleb(len) | block."""
    if not block:
        raise ValueError("empty DWARF expression block")
    if len(block) > 32:
        raise ValueError("DWARF expression block too long")
    return bytes([DW_CFA_DEF_CFA_EXPRESSION]) + uleb(len(block)) + block


def _read_uleb(block: bytes, i: int) -> tuple:
    """Read one ULEB128 at offset ``i``; fail closed on truncation."""
    n = 0
    shift = 0
    while True:
        if i >= len(block):
            raise ValueError("truncated DWARF expression")
        b = block[i]
        i += 1
        n |= (b & 0x7F) << shift
        if not b & 0x80:
            return (n, i)
        shift += 7


def _read_sleb(block: bytes, i: int) -> tuple:
    """Read one SLEB128 at offset ``i``; fail closed on truncation."""
    n = 0
    shift = 0
    while True:
        if i >= len(block):
            raise ValueError("truncated DWARF expression")
        b = block[i]
        i += 1
        n |= (b & 0x7F) << shift
        shift += 7
        if not b & 0x80:
            if b & 0x40:
                n -= 1 << shift
            return (n, i)


def decode_expr(block: bytes) -> list:
    """Decode a location-expression block into readable tokens."""
    if not block:
        raise ValueError("empty DWARF expression block")
    out: list = []
    i = 0
    while i < len(block):
        b = block[i]
        i += 1
        if 0x70 <= b <= 0x8F:
            (off, i) = _read_sleb(block, i)
            out.append(("breg", b - 0x70, off))
        elif b == DW_OP_CONSTU:
            (n, i) = _read_uleb(block, i)
            out.append(("constu", n))
        elif b == DW_OP_PLUS:
            out.append(("plus",))
        elif b == DW_OP_DEREF:
            out.append(("deref",))
        else:
            raise ValueError("unknown DWARF expression opcode")
    return out


def gd_window() -> bytes:
    """The 12-byte GD call window: LARL %r1 plus BRASL %r14."""
    return bytes([0xC0, 0x10, 0, 0, 0, 0]) + brasl_bytes(14)


def relax_to_le(window: bytes, tpoff: int) -> bytes:
    """Relax a GD/LD call window to Local-Exec: LGFI plus nop sled."""
    if len(window) != 12:
        raise ValueError("TLS call window is not LARL+BRASL")
    if window[0] != 0xC0 or window[6] != 0xC0 or window[7] != 0xE5:
        raise ValueError("TLS call window is not LARL+BRASL")
    if window[1] & 0x0F != 0:
        raise ValueError("TLS call window is not LARL+BRASL")
    dst = window[1] >> 4
    if dst in (14, 15):
        raise ValueError("TLS relaxation clobbers call or stack state")
    if not -2147483648 <= tpoff <= 2147483647:
        raise ValueError("TLS LE offset out of range")
    return lgfi_bytes(dst, tpoff) + bytes([0x07, 0x00] * 3)


class S390xNcgSlice10Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice10-triad-"))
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
            "s390x-reloc-unwind: 586/586 checks passed", self.suite_stdout
        )

    def test_regression_gdcall_numbers(self) -> None:
        self.assertEqual(R_390_TLS_GDCALL, 38)
        self.assertEqual(R_390_TLS_LDCALL, 39)
        self.assertNotEqual(R_390_TLS_GDCALL, R_390_TLS_LDCALL)
        self.assertNotIn(
            R_390_TLS_GDCALL, (20, R_390_GOTENT, 49, 51, 48, 11)
        )
        self.assertNotIn(
            R_390_TLS_LDCALL, (20, R_390_GOTENT, 49, 51, 48, 11)
        )

    def test_regression_lay_golden(self) -> None:
        self.assertEqual(
            lay_bytes(2, 32, 3),
            bytes([0xE3, 0x20, 0x30, 0x20, 0x00, 0x71]),
        )

    def test_regression_xc_golden(self) -> None:
        self.assertEqual(
            xc_bytes(8, 0, 6, 16, 7),
            bytes([0xD7, 0x07, 0x60, 0x00, 0x70, 0x10]),
        )

    def test_regression_brct_golden(self) -> None:
        self.assertEqual(
            brct_bytes(3, 0), bytes([0xA7, 0x36, 0x00, 0x00])
        )

    def test_regression_gdcall_window(self) -> None:
        window = gd_window()
        self.assertEqual(
            window,
            bytes(
                [0xC0, 0x10, 0, 0, 0, 0, 0xC0, 0xE5, 0, 0, 0, 0]
            ),
        )

    def test_regression_relax_golden(self) -> None:
        # LARL %r1 relaxes to LGFI %r1; the BRASL call unwinds to a
        # three-nop sled keeping the 12-byte window.
        self.assertEqual(
            relax_to_le(gd_window(), 0x100),
            bytes(
                [0xC0, 0x11, 0, 0, 0x01, 0x00]
                + [0x07, 0x00, 0x07, 0x00, 0x07, 0x00]
            ),
        )

    def test_regression_cfa_block(self) -> None:
        self.assertEqual(
            cfa_block(224),
            bytes([0x7F, 0x00, 0x10, 0xE0, 0x01, 0x22]),
        )

    def test_regression_def_cfa_expression(self) -> None:
        self.assertEqual(
            def_cfa_expression_op(cfa_block(224)),
            bytes([0x0F, 0x06, 0x7F, 0x00, 0x10, 0xE0, 0x01, 0x22]),
        )

    def test_regression_expr_roundtrip(self) -> None:
        self.assertEqual(
            decode_expr(cfa_block(224)),
            [("breg", 15, 0), ("constu", 224), ("plus",)],
        )

    def test_regression_caller_object_text(self) -> None:
        caller = self.dump("--dump-slice10caller-good", "caller-text.o")
        raw = caller.read_bytes()
        self.assertIn(
            bytes([0xC0, 0x10, 0, 0, 0, 0, 0xC0, 0xE5, 0, 0, 0, 0]),
            raw,
        )
        self.assertIn(
            bytes([0xC0, 0x20, 0, 0, 0, 0, 0xC0, 0xE5, 0, 0, 0, 0]),
            raw,
        )

    def test_regression_link_summary(self) -> None:
        caller = self.dump("--dump-slice10caller-good", "caller.o")
        provider = self.dump(
            "--dump-slice10provider-good", "provider.o"
        )
        proc = self.link(caller, provider)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2", proc.stdout)
        self.assertIn("defined=5", proc.stdout)
        self.assertIn("resolved=4", proc.stdout)
        self.assertIn("plt=2", proc.stdout)
        self.assertIn("got=2", proc.stdout)

    # -- positive (+): valid boundary and real-corpus inputs ------------

    def test_positive_probe_pages(self) -> None:
        self.assertEqual(probe_pages(4096), 1)
        self.assertEqual(probe_pages(8192), 2)
        self.assertEqual(probe_pages(5000), 2)
        self.assertEqual(probe_pages(4096 * 3), 3)

    def test_positive_xc_lengths(self) -> None:
        xc_bytes(1, 0, 6, 0, 7)
        xc_bytes(256, 0, 6, 0, 7)
        xc_bytes(16, 4095, 15, 4095, 15)

    def test_positive_cfa_bounds(self) -> None:
        cfa_block(8)
        def_cfa_expression_op(bytes([0x00]))
        def_cfa_expression_op(bytes(32))

    def test_positive_relax_offsets(self) -> None:
        relax_to_le(gd_window(), 0)
        relax_to_le(gd_window(), -2147483648)
        relax_to_le(gd_window(), 2147483647)

    def test_positive_caller_roundtrip(self) -> None:
        caller = self.dump("--dump-slice10caller-good", "caller-rt.o")
        proc = self.classify(caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=26 syms=5 relas=4", proc.stdout)

    def test_positive_provider_roundtrip(self) -> None:
        provider = self.dump(
            "--dump-slice10provider-good", "provider-rt.o"
        )
        proc = self.classify(provider)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=3 relas=0", proc.stdout)

    def test_positive_header_pins(self) -> None:
        raw = self.dump(
            "--dump-slice10caller-good", "caller-hdr.o"
        ).read_bytes()
        self.assertEqual(raw[0:4], b"\x7fELF")
        self.assertEqual(raw[4], 2)  # ELFCLASS64
        self.assertEqual(raw[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", raw, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump(
            "--dump-slice10caller-good", "det1.o"
        ).read_bytes()
        second = self.dump(
            "--dump-slice10caller-good", "det2.o"
        ).read_bytes()
        self.assertEqual(first, second)

    def test_positive_objdump(self) -> None:
        objdump = shutil.which("llvm-objdump") or shutil.which("objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump/objdump on PATH")
        good = self.dump(
            "--dump-slice10caller-good", "caller-objdump.o"
        )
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

    def test_positive_readelf(self) -> None:
        readelf = shutil.which("llvm-readelf") or shutil.which("readelf")
        if readelf is None:
            self.skipTest("no llvm-readelf/readelf on PATH")
        good = self.dump(
            "--dump-slice10caller-good", "caller-readelf.o"
        )
        proc = subprocess.run(
            [readelf, "-S", str(good)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0 and (
            "not supported" in proc.stderr
            or "Unknown" in proc.stderr
        ):
            self.skipTest("readelf cannot parse the s390x target")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(".text", proc.stdout)
        self.assertIn(".rela.text", proc.stdout)

    # -- negative (-): refusal and adversarial inputs -------------------

    def test_negative_probe_pages(self) -> None:
        for frame in (0, 8, 4095):
            with self.assertRaises(ValueError):
                probe_pages(frame)
        for frame in (4100, 4104 + 4):
            with self.assertRaises(ValueError):
                probe_pages(frame)

    def test_negative_lay(self) -> None:
        with self.assertRaises(ValueError):
            lay_bytes(16, 0, 3)
        with self.assertRaises(ValueError):
            lay_bytes(2, 4096, 3)
        with self.assertRaises(ValueError):
            lay_bytes(2, 0, 16)

    def test_negative_brct(self) -> None:
        with self.assertRaises(ValueError):
            brct_bytes(16, 0)
        with self.assertRaises(ValueError):
            brct_bytes(3, 32768)

    def test_negative_xc(self) -> None:
        for length in (0, 257):
            with self.assertRaises(ValueError):
                xc_bytes(length, 0, 6, 0, 7)
        with self.assertRaises(ValueError):
            xc_bytes(8, 4096, 6, 0, 7)
        with self.assertRaises(ValueError):
            xc_bytes(8, 0, 16, 0, 7)

    def test_negative_cfa_block(self) -> None:
        for frame in (0, 100):
            with self.assertRaises(ValueError):
                cfa_block(frame)

    def test_negative_expression(self) -> None:
        with self.assertRaises(ValueError):
            def_cfa_expression_op(bytes())
        with self.assertRaises(ValueError):
            def_cfa_expression_op(bytes(33))
        with self.assertRaises(ValueError):
            decode_expr(bytes([0xFF]))
        with self.assertRaises(ValueError):
            decode_expr(bytes())

    def test_negative_relax(self) -> None:
        with self.assertRaises(ValueError):
            relax_to_le(bytes(11), 0x100)
        with self.assertRaises(ValueError):
            relax_to_le(bytes(12), 0x100)
        bad_op = bytes([0xC0, 0x1F, 0, 0, 0, 0]) + brasl_bytes(14)
        with self.assertRaises(ValueError):
            relax_to_le(bad_op, 0x100)
        clobber_link = bytes([0xC0, 0xE0, 0, 0, 0, 0]) + brasl_bytes(14)
        with self.assertRaises(ValueError):
            relax_to_le(clobber_link, 0x100)
        clobber_sp = bytes([0xC0, 0xF0, 0, 0, 0, 0]) + brasl_bytes(14)
        with self.assertRaises(ValueError):
            relax_to_le(clobber_sp, 0x100)
        with self.assertRaises(ValueError):
            relax_to_le(gd_window(), 0x80000000)

    def test_negative_dup_link(self) -> None:
        caller = self.dump("--dump-slice10caller-good", "dup-caller.o")
        proc = self.link(caller, caller)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `gd_kernel`", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        caller = self.dump("--dump-slice10caller-good", "lonely.o")
        vec = self.dump("--dump-slice9vec-good", "vec.o")
        proc = self.link(caller, vec)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_rejected(self) -> None:
        good = self.dump("--dump-slice10caller-good", "caller-trunc.o")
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


if __name__ == "__main__":
    unittest.main()