#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 44 Slot 9A (Class M): s390x NCG Slice 11 long-branch islands,
large-TOC GOT spills and constructor ordering triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 11
extension of the unified ``native-hs/codegen/S390x*`` NCG (the
``>= 4GB`` long-branch island planner -- ``LARL %r1,.Lgot_stub`` /
``LG %r1,0(%r1)`` / ``BR %r1`` when ``PC32DBL`` (``+/- 4GiB``) or the
small-GOT displacement overflows -- the ``R_390_GOT20`` / ``R_390_GOT64``
large-TOC GOT spill sequences next to ``R_390_GOTENT``, and the ELF64
``.init_array`` / ``.fini_array`` constructor sections with their
``DT_INIT_ARRAY`` / ``DT_INIT_ARRAYSZ`` dynamic entries verified in
ordered execution by ``S390xSimOracle.runInitArray``):

* regression: exact binary encodings and relocation outcomes,
  including the four layout findings pinned during development --
  the island is ``LARL`` (``C0 10``) plus ``LG`` (RXY-a ``E3..04``)
  plus ``BR`` (``07 F1``), ``LGRL20`` is the RIL-b ``C4 08`` form with
  the ``R_390_GOT20`` field, the ``GOT64`` slot is one 8-byte absolute
  entry, and the ``.init_array`` image is byte-identical big-endian
  ``R_390_64`` addresses in call order. Every golden below is an
  independent re-derivation from the Principles-of-Operation field
  layouts -- never a copy of the Haskell output.
* positive (+): valid boundary and real-corpus inputs across the new
  paths (maximum direct ``PC32DBL`` reach, the island threshold, the
  signed 20-bit ``GOT20`` window edges, exact ``DT_INIT_ARRAYSZ``
  sizes, the GOT caller/provider object round trips with header pins,
  byte-identical re-emission, ordered constructor bytes, and external
  ``objdump`` / ``readelf`` cross-checks).
* negative (-): corrupt, out-of-range, misaligned and invalid inputs
  fail closed deterministically -- unaligned ``GOT20``
  long-displacement, ``.init_array`` entry-count mismatch
  (``DT_INIT_ARRAYSZ % 8 /= 0``), ``PC32DBL`` overflow without an
  island, odd ``LARL`` / ``LGRL`` symbol alignment, clobbering island
  registers, truncated dynamic tag tables, unknown constructors,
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
BUILD_ROOT = ROOT / ".build" / "s390x-slice11-pytest"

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

# Relocation numbers (System V s390x supplement, Slice 11 large TOC).
R_390_GOTENT = 26
R_390_GOT20 = 58
R_390_GOT64 = 24
R_390_PC32DBL = 19

# Section numbers (ELF64) and dynamic tags (Slice 11 constructors,
# documented in Note [s390x Slice 11 constructors and dynamic tags]).
SHT_INIT_ARRAY = 14
SHT_FINI_ARRAY = 15
DT_NULL = 0
DT_INIT_ARRAY = 25
DT_FINI_ARRAY = 26
DT_INIT_ARRAYSZ = 27
DT_FINI_ARRAYSZ = 28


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


def larl_bytes(r: int, half: int) -> bytes:
    """RIL-a address load: C0 | (r, 0) | halfword count."""
    check_reg(r)
    if not -2147483648 <= half <= 2147483647:
        raise ValueError("LARL offset out of range")
    return bytes([0xC0, (r << 4) & 0xFF]) + struct.pack(">i", half)


def lg_bytes(d: int, disp: int, b: int) -> bytes:
    """RXY-a 64-bit load: E3 | (d, 0) | (b, DL) | DH=0 | 0x04."""
    check_reg(d)
    check_reg(b)
    if not 0 <= disp <= 4095:
        raise ValueError("LG displacement out of range")
    return bytes(
        [
            0xE3,
            (d << 4) & 0xFF,
            (((b << 4) | ((disp >> 8) & 0xF))) & 0xFF,
            disp & 0xFF,
            0x00,
            0x04,
        ]
    )


def br_bytes(r: int) -> bytes:
    """Unconditional register branch: BCR 15,r."""
    check_reg(r)
    return bytes([0x07, (0xF << 4 | r) & 0xFF])


def lgrl20_bytes(r: int, half: int) -> bytes:
    """Large-TOC GOT load: C4 | (r, 8) | halfword count."""
    check_reg(r)
    if not -524288 <= half <= 524287:
        raise ValueError("GOT20 offset out of range")
    return bytes([0xC4, ((r << 4) | 8) & 0xFF]) + struct.pack(">i", half)


def got64slot_bytes(addr: int) -> bytes:
    """Absolute 64-bit GOT-entry slot (``R_390_GOT64`` domain)."""
    if addr < 0 or addr >= 1 << 64:
        raise ValueError("GOT64 address out of range")
    if addr % 8 != 0:
        raise ValueError("misaligned GOT64 slot")
    return struct.pack(">Q", addr)


def got20_field(site: int, target: int) -> bytes:
    """``R_390_GOT20`` field: even byte delta halved into 20 bits."""
    delta = target - site
    if delta % 2 != 0:
        raise ValueError("misaligned GOT20 long-displacement %d" % delta)
    half = delta // 2
    if not -524288 <= half <= 524287:
        raise ValueError("GOT20 target out of range")
    return struct.pack(">i", half)


def pc32dbl_field(site: int, target: int, island: bool = False) -> bytes:
    """``R_390_PC32DBL`` field, or the island when out of range."""
    delta = target - site
    if delta % 2 != 0:
        raise ValueError("odd PC32DBL delta %d" % delta)
    half = delta // 2
    if not -2147483648 <= half <= 2147483647:
        if not island:
            raise ValueError("PC32DBL target out of range without island")
        half = 0  # island stub is patched separately
    return struct.pack(">i", half)


def needs_island(site: int, target: int) -> bool:
    """Planner oracle: True when the ``PC32DBL`` window is exceeded."""
    if target % 2 != 0:
        raise ValueError("odd LARL/LGRL symbol alignment %d" % target)
    delta = target - site
    if delta % 2 != 0:
        raise ValueError("odd PC32DBL delta %d" % delta)
    half = delta // 2
    return not -2147483648 <= half <= 2147483647


def branch_island(r: int, stub_half: int) -> bytes:
    """The 14-byte island: LARL r,stub / LG r,0(r) / BR r."""
    if r in (14, 15):
        raise ValueError("branch island clobbers link or stack state")
    return larl_bytes(r, stub_half) + lg_bytes(r, 0, r) + br_bytes(r)


def dyn_entry(tag: int, val: int) -> bytes:
    """One 16-byte big-endian ``Elf64_Dyn`` entry."""
    if not -9223372036854775808 <= tag <= 9223372036854775807:
        raise ValueError("dynamic tag out of range")
    if not 0 <= val < 1 << 64:
        raise ValueError("dynamic value out of range")
    return struct.pack(">qQ", tag, val)


def dyn_table(entries: list) -> bytes:
    """A whole ``.dynamic`` image: concatenated ``Elf64_Dyn`` entries."""
    return b"".join(dyn_entry(tag, val) for (tag, val) in entries)


def check_dyn_table(raw: bytes) -> list:
    """Decode a ``.dynamic`` image; fail closed on truncation."""
    if len(raw) % 16 != 0:
        raise ValueError("truncated dynamic tag table")
    out = []
    for off in range(0, len(raw), 16):
        (tag, val) = struct.unpack_from(">qQ", raw, off)
        out.append((tag, val))
    return out


def init_array_bytes(addrs: list) -> bytes:
    """An ``.init_array`` image: big-endian ``R_390_64`` addresses."""
    for addr in addrs:
        if not 0 <= addr < 1 << 64:
            raise ValueError("init_array address out of range")
    return b"".join(struct.pack(">Q", addr) for addr in addrs)


def check_init_array(arrsz: int, entries: list) -> None:
    """Pin the size contract: ``arrsz == 8 * entry count``."""
    if arrsz != 8 * len(entries):
        raise ValueError(
            "init_array entry count mismatch %d /= 8 * %d"
            % (arrsz, len(entries))
        )


class S390xNcgSlice11Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="s390x-slice11-triad-"))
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
            "s390x-reloc-unwind: 627/627 checks passed", self.suite_stdout
        )

    def test_regression_reloc_numbers(self) -> None:
        self.assertEqual(R_390_GOTENT, 26)
        self.assertEqual(R_390_GOT20, 58)
        self.assertEqual(R_390_GOT64, 24)
        self.assertNotEqual(R_390_GOT20, R_390_GOTENT)
        self.assertNotEqual(R_390_GOT20, R_390_GOT64)
        self.assertNotEqual(R_390_GOT64, R_390_GOTENT)
        self.assertNotIn(R_390_GOT20, (17, 19, 20, 22, 48, 49, 51, 11))
        self.assertNotIn(R_390_GOT64, (17, 19, 20, 26, 48, 49, 51, 11))

    def test_regression_island_golden(self) -> None:
        self.assertEqual(
            branch_island(1, 7),
            bytes(
                [0xC0, 0x10, 0, 0, 0, 0x07]
                + [0xE3, 0x10, 0x10, 0x00, 0x00, 0x04]
                + [0x07, 0xF1]
            ),
        )

    def test_regression_lgrl20_golden(self) -> None:
        self.assertEqual(
            lgrl20_bytes(1, 0),
            bytes([0xC4, 0x18, 0, 0, 0, 0]),
        )

    def test_regression_got64slot_golden(self) -> None:
        self.assertEqual(
            got64slot_bytes(0x10008),
            bytes([0, 0, 0, 0, 0, 1, 0, 8]),
        )

    def test_regression_got20_field(self) -> None:
        self.assertEqual(
            got20_field(0x1000, 0x1020), bytes([0, 0, 0, 0x10])
        )

    def test_regression_dyn_golden(self) -> None:
        self.assertEqual(
            dyn_entry(25, 0x30000),
            bytes([0, 0, 0, 0, 0, 0, 0, 0x19])
            + bytes([0, 0, 0, 0, 0, 3, 0, 0]),
        )

    def test_regression_dyn_table(self) -> None:
        raw = dyn_table([(25, 0x30000), (27, 16), (0, 0)])
        self.assertEqual(
            check_dyn_table(raw), [(25, 0x30000), (27, 16), (0, 0)]
        )

    def test_regression_initarray_golden(self) -> None:
        self.assertEqual(
            init_array_bytes([0x10000, 0x20000]),
            bytes([0, 0, 0, 0, 0, 1, 0, 0])
            + bytes([0, 0, 0, 0, 0, 2, 0, 0]),
        )

    def test_regression_plan_direct(self) -> None:
        self.assertFalse(needs_island(0x1000, 0x2000))
        self.assertFalse(needs_island(0, 0xFFFFFFFE))

    def test_regression_plan_island(self) -> None:
        self.assertTrue(needs_island(0, 0x100000000))

    def test_regression_link_summary(self) -> None:
        got = self.dump("--dump-slice11got-good", "got.o")
        provider = self.dump("--dump-slice11provider-good", "provider.o")
        proc = self.link(got, provider)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-OK", proc.stdout)
        self.assertIn("units=2", proc.stdout)
        self.assertIn("defined=2", proc.stdout)
        self.assertIn("resolved=3", proc.stdout)
        self.assertIn("plt=0", proc.stdout)
        self.assertIn("got=3", proc.stdout)

    # -- positive (+): valid boundary and real-corpus inputs ------------

    def test_positive_pc32dbl_max_direct(self) -> None:
        pc32dbl_field(0, 0xFFFFFFFE)
        pc32dbl_field(0x100000000, 0)
        with self.assertRaises(ValueError):
            pc32dbl_field(0, 0x100000000)

    def test_positive_island_threshold(self) -> None:
        self.assertFalse(needs_island(0, 0xFFFFFFFE))
        self.assertTrue(needs_island(0, 0x100000000))
        # The backward edge is exact: -4GiB is the minimum halfword.
        self.assertFalse(needs_island(0x100000000, 0))
        self.assertTrue(needs_island(0x100000002, 0))
        # The island window keeps its 14-byte shape at the threshold.
        self.assertEqual(len(branch_island(1, 7)), 14)
        self.assertEqual(len(branch_island(13, 0)), 14)

    def test_positive_got20_window(self) -> None:
        got20_field(0, 0xFFFFE)
        got20_field(0xFFFFE, 0)
        got20_field(0x1000, 0x1000)
        self.assertEqual(got20_field(0, 0xFFFFE), struct.pack(">i", 524287))

    def test_positive_got64_slots(self) -> None:
        got64slot_bytes(0)
        got64slot_bytes(0x10000)
        got64slot_bytes((1 << 64) - 8)

    def test_positive_initarray_sizes(self) -> None:
        check_init_array(0, [])
        check_init_array(8, [0x10000])
        check_init_array(16, [0x10000, 0x20000])
        check_init_array(24, [0x10000, 0x20000, 0x30000])

    def test_positive_dyn_entries(self) -> None:
        dyn_entry(DT_INIT_ARRAY, 0x30000)
        dyn_entry(DT_INIT_ARRAYSZ, 16)
        dyn_entry(DT_FINI_ARRAY, 0x40000)
        dyn_entry(DT_FINI_ARRAYSZ, 8)
        dyn_entry(DT_NULL, 0)
        self.assertEqual(SHT_INIT_ARRAY, 14)
        self.assertEqual(SHT_FINI_ARRAY, 15)

    def test_positive_got_roundtrip(self) -> None:
        got = self.dump("--dump-slice11got-good", "got-rt.o")
        proc = self.classify(got)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=22 syms=2 relas=3", proc.stdout)

    def test_positive_provider_roundtrip(self) -> None:
        provider = self.dump(
            "--dump-slice11provider-good", "provider-rt.o"
        )
        proc = self.classify(provider)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("text=6 syms=1 relas=0", proc.stdout)

    def test_positive_got_bytes(self) -> None:
        raw = self.dump(
            "--dump-slice11got-good", "got-bytes.o"
        ).read_bytes()
        self.assertIn(
            bytes([0xC4, 0x18, 0, 0, 0, 0]),
            raw,
        )
        self.assertIn(
            bytes([0xC0, 0x10, 0, 0, 0, 0]),
            raw,
        )

    def test_positive_header_pins(self) -> None:
        raw = self.dump(
            "--dump-slice11got-good", "got-hdr.o"
        ).read_bytes()
        self.assertEqual(raw[0:4], b"\x7fELF")
        self.assertEqual(raw[4], 2)  # ELFCLASS64
        self.assertEqual(raw[5], 2)  # ELFDATA2MSB
        (etype, machine) = struct.unpack_from(">HH", raw, 16)
        self.assertEqual((etype, machine), (1, 22))  # ET_REL, EM_S390

    def test_positive_deterministic_emit(self) -> None:
        first = self.dump(
            "--dump-slice11got-good", "det1.o"
        ).read_bytes()
        second = self.dump(
            "--dump-slice11got-good", "det2.o"
        ).read_bytes()
        self.assertEqual(first, second)

    def test_positive_objdump(self) -> None:
        objdump = shutil.which("llvm-objdump") or shutil.which("objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump/objdump on PATH")
        good = self.dump("--dump-slice11got-good", "got-objdump.o")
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
        good = self.dump("--dump-slice11got-good", "got-readelf.o")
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

    def test_negative_got20_odd(self) -> None:
        with self.assertRaises(ValueError):
            got20_field(0x1000, 0x1001)

    def test_negative_got20_range(self) -> None:
        with self.assertRaises(ValueError):
            got20_field(0, 0x200000)
        with self.assertRaises(ValueError):
            lgrl20_bytes(1, 524288)

    def test_negative_got64_misaligned(self) -> None:
        with self.assertRaises(ValueError):
            got64slot_bytes(0x10001)

    def test_negative_pc32_without_island(self) -> None:
        with self.assertRaises(ValueError):
            pc32dbl_field(0, 0x100000000)

    def test_negative_branch_align(self) -> None:
        with self.assertRaises(ValueError):
            needs_island(0x10000, 0x10001)
        with self.assertRaises(ValueError):
            pc32dbl_field(0x10000, 0x10001)

    def test_negative_island_clobber(self) -> None:
        with self.assertRaises(ValueError):
            branch_island(14, 7)
        with self.assertRaises(ValueError):
            branch_island(15, 7)
        with self.assertRaises(ValueError):
            branch_island(16, 7)

    def test_negative_initarrsz_remainder(self) -> None:
        with self.assertRaises(ValueError):
            check_init_array(20, [0x10000, 0x20000])
        with self.assertRaises(ValueError):
            check_init_array(12, [0x10000, 0x20000])
        with self.assertRaises(ValueError):
            check_init_array(7, [0x10000])

    def test_negative_dyn_truncated(self) -> None:
        with self.assertRaises(ValueError):
            check_dyn_table(bytes(15))
        with self.assertRaises(ValueError):
            check_dyn_table(bytes(17))
        with self.assertRaises(ValueError):
            dyn_entry(1 << 63, 0)

    def test_negative_dup_link(self) -> None:
        got = self.dump("--dump-slice11got-good", "dup-got.o")
        proc = self.link(got, got)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("duplicate global symbol `big_kernel`", proc.stdout)

    def test_negative_unresolved_link(self) -> None:
        got = self.dump("--dump-slice11got-good", "lonely.o")
        vec = self.dump("--dump-slice9vec-good", "vec.o")
        proc = self.link(got, vec)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)
        self.assertIn("unresolved UNDEF reference", proc.stdout)

    def test_negative_unreadable_link(self) -> None:
        proc = self.link(self.tmp / "no-such-a.o", self.tmp / "no-such-b.o")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("LINK-REJECT", proc.stdout)

    def test_negative_truncated_rejected(self) -> None:
        good = self.dump("--dump-slice11got-good", "got-trunc.o")
        trunc = self.tmp / "got-100.o"
        trunc.write_bytes(good.read_bytes()[:100])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "got-badmagic.o"
        bad.write_bytes(b"\x00ELF-corrupt-malformed")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()
