# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 34 Slot 8B (Class M): image-writer Mach-O
``LC_FUNCTION_STARTS`` / ``__unwind_info`` and ELF64 ``.note.gnu.build-id``.

The lane adds ``ImageWriterUnwindBuildId`` (now unified under
``native-hs/codegen/``) plus the ``ImageWriterUnwindBuildIdCheck`` gate:
deterministic Mach-O 64
``LC_FUNCTION_STARTS`` compressed ULEB128 delta tables, deterministic
single-regular-page ``__TEXT,__unwind_info`` compact-unwind bodies, and
deterministic ELF64 ``SHT_NOTE`` ``.note.gnu.build-id`` payloads
(SHA-256 32-byte ``NT_GNU_BUILD_ID`` over the canonical ``code <>
rodata`` sections) with ``PT_NOTE`` alignment discipline and ``W^X``
proof reused from the Slot 8D auditors.

Regression: the exact ULEB128 golden bytes for ``[0x1000]``
(``80 20 00``), the empty-table single terminator, the exact 12-byte
note header plus ``GNU`` name, the ``__unwind_info`` version-1
single-regular-page shape, and two gate runs over identical inputs
staying byte-identical are all pinned.

Positive (+): valid boundary inputs verify through an independent
Python oracle (stdlib ``struct``/``hashlib`` only, no ``MstgCasHasher``
reuse): multi-function delta tables including a 256-function corpus,
single-page unwind bodies with sorted offsets and nonzero encodings,
notes whose digests match the canonical section order, aligned
``PT_NOTE`` placements, real Mach-O/ELF64 emitter images verifying
through the Slot 8D auditors, and clean third-party reader runs.

Negative (-): corrupt, truncated, and malicious inputs are rejected
fail-closed (never silently accepted): unsorted/overlapping function
addresses, truncated ULEBs, missing terminators, trailing bytes,
accumulator-overflowing (negative-wrap) deltas, unsorted/duplicate
unwind offsets, zero compact encodings, truncated unwind
headers/pages/entries, corrupted ``n_namesz``/``n_descsz``/``n_type``/
name/digest note fields, misaligned note placements, and swapped
canonical section order. Third-party oracles run when installed per
INV-QUAL-002 and skip otherwise: ``otool -l`` must render the Mach-O
load commands, ``llvm-readobj --file-headers`` must accept both
images, and ``llvm-objdump --section-headers`` must accept the ELF
image.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
IWDIR = ROOT / "native-hs" / "codegen"
UNWIND_HS = IWDIR / "ImageWriterUnwindBuildId.hs"
CHECK_HS = IWDIR / "ImageWriterUnwindBuildIdCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

FUNC_ADDRS = [0x1000, 0x1040, 0x2000, 0x10000]
UNWIND_CORPUS = [(0x100, 0x02000000), (0x140, 0x01000000), (0x300, 0x02000001)]
RET42 = bytes([0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6])
RODATA8 = bytes([0xDE, 0xAD, 0xBE, 0xEF, 0x00, 0x11, 0x22, 0x33])


class AuditError(Exception):
    """Fail-closed rejection of a corrupt table or note."""


# ------------------------------------------------------------ ULEB128 oracle


def encode_uleb(value: int) -> bytes:
    """Minimal unsigned LEB128 encoding (independent oracle)."""
    if value < 0:
        raise AuditError("uleb cannot encode a negative delta")
    out = bytearray()
    while True:
        low = value & 0x7F
        value >>= 7
        if value:
            out.append(low | 0x80)
        else:
            out.append(low)
            return bytes(out)


def decode_uleb(bs: bytes, off: int) -> tuple[int, int]:
    """Decode one ULEB128; raises AuditError fail-closed on truncation."""
    acc = 0
    shift = 0
    while True:
        if off >= len(bs):
            raise AuditError("truncated ULEB128 delta")
        if shift >= 64:
            raise AuditError("ULEB128 delta overflows Word64")
        byte = bs[off]
        off += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, off
        shift += 7


def encode_function_starts(addrs: list[int]) -> bytes:
    """Independent oracle for the LC_FUNCTION_STARTS delta stream."""
    prev = 0
    for addr in addrs:
        if addr <= prev:
            raise AuditError("unsorted or overlapping function addresses")
        prev = addr
    out = bytearray()
    prev = 0
    for addr in addrs:
        out += encode_uleb(addr - prev)
        prev = addr
    out.append(0)
    return bytes(out)


def decode_function_starts(bs: bytes) -> list[int]:
    """Independent LC_FUNCTION_STARTS decoder; raises AuditError."""
    if not bs:
        raise AuditError("empty LC_FUNCTION_STARTS stream")
    addrs: list[int] = []
    prev = 0
    off = 0
    count = 0
    mask = (1 << 64) - 1
    while True:
        if count > 1000000:
            raise AuditError("implausible LC_FUNCTION_STARTS entry count")
        delta, off = decode_uleb(bs, off)
        if delta == 0:
            if off != len(bs):
                raise AuditError("trailing bytes after terminator")
            return addrs
        if delta > mask - prev:
            raise AuditError("delta overflows address (negative wrap)")
        prev = (prev + delta) & mask
        addrs.append(prev)
        count += 1


# ------------------------------------------------------------ unwind oracle


def emit_unwind_info(entries: list[tuple[int, int]]) -> bytes:
    """Independent oracle for the single-regular-page __unwind_info body."""
    prev = 0
    seen = False
    for off, enc in entries:
        if seen and off <= prev:
            raise AuditError("unsorted or overlapping unwind offsets")
        if enc == 0:
            raise AuditError("zero compact-unwind encoding")
        prev, seen = off, True
    header = struct.pack("<7I", 1, 28, 0, 28, 0, 28, 1 if entries else 0)
    if not entries:
        return header
    index = struct.pack("<3I", entries[0][0], 40, 0)
    page = struct.pack("<3I", 2, 0, len(entries))
    body = b"".join(struct.pack("<2I", off, enc) for off, enc in entries)
    return header + index + page + body


def audit_unwind_info(bs: bytes) -> list[tuple[int, int]]:
    """Independent __unwind_info audit; returns entries or raises."""
    if len(bs) < 28:
        raise AuditError("truncated compact-unwind header")
    (version, _cs, ccount, _ps, pcount, isect, icount) = struct.unpack_from("<7I", bs, 0)
    if version != 1:
        raise AuditError("bad unwind header version: %d" % version)
    if ccount != 0 or pcount != 0:
        raise AuditError("unwind profile outside the single-page lane contract")
    if isect != 28:
        raise AuditError("bad unwind index section offset")
    if icount == 0:
        if len(bs) != 28:
            raise AuditError("trailing bytes after empty unwind header")
        return []
    if icount != 1:
        raise AuditError("unsupported unwind index count: %d" % icount)
    if isect + 12 > len(bs):
        raise AuditError("truncated compact-unwind index")
    first_off, page_off, _lsda = struct.unpack_from("<3I", bs, isect)
    if page_off != 40:
        raise AuditError("bad unwind page offset")
    if page_off + 12 > len(bs):
        raise AuditError("truncated compact-unwind page header")
    kind, entry_page_off, n = struct.unpack_from("<3I", bs, page_off)
    if kind != 2:
        raise AuditError("unsupported unwind page kind: %d" % kind)
    if entry_page_off != 0:
        raise AuditError("bad unwind entry page offset")
    if not 1 <= n <= 65536:
        raise AuditError("implausible unwind entry count: %d" % n)
    base = page_off + 12
    if base + n * 8 > len(bs):
        raise AuditError("truncated compact-unwind entries")
    if base + n * 8 != len(bs):
        raise AuditError("trailing bytes after compact-unwind entries")
    entries = [struct.unpack_from("<2I", bs, base + i * 8) for i in range(n)]
    for (o1, _), (o2, _) in zip(entries, entries[1:]):
        if o1 >= o2:
            raise AuditError("unsorted or overlapping unwind offsets")
    for _, enc in entries:
        if enc == 0:
            raise AuditError("zero compact-unwind encoding")
    if entries[0][0] != first_off:
        raise AuditError("unwind index first offset mismatch")
    return [(o, e) for o, e in entries]


# ------------------------------------------------------------ build-ID oracle


def emit_buildid_note(code: bytes, rodata: bytes) -> bytes:
    """Independent .note.gnu.build-id oracle (hashlib, no hasher reuse)."""
    digest = hashlib.sha256(code + rodata).digest()
    return struct.pack("<3I", 4, 32, 3) + b"GNU\0" + digest


def audit_buildid_note(note: bytes, code: bytes, rodata: bytes) -> bytes:
    """Independent build-ID audit; returns the digest or raises."""
    if len(note) < 48:
        raise AuditError("truncated .note.gnu.build-id")
    if len(note) != 48:
        raise AuditError("trailing bytes after .note.gnu.build-id")
    namesz, descsz, ntype = struct.unpack_from("<3I", note, 0)
    if namesz != 4:
        raise AuditError("bad n_namesz: %d" % namesz)
    if descsz != 32:
        raise AuditError("bad n_descsz: %d" % descsz)
    if ntype != 3:
        raise AuditError("bad n_type (want NT_GNU_BUILD_ID): %d" % ntype)
    if note[12:16] != b"GNU\0":
        raise AuditError("bad note name (want GNU)")
    want = hashlib.sha256(code + rodata).digest()
    if note[16:48] != want:
        raise AuditError("build-ID digest mismatch")
    return want


def audit_note_placement(off: int) -> None:
    """PT_NOTE file offsets must be 4-byte aligned."""
    if off < 0:
        raise AuditError("negative PT_NOTE offset")
    if off % 4 != 0:
        raise AuditError("misaligned PT_NOTE offset (want 4-byte alignment)")


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-unwind-buildid-check"
    cmd = [GHC, "--make", "-O1"] + STRICT_FLAGS + [
        "-threaded", "-rtsopts", "-hide-all-packages",
        "-package", "base", "-package", "bytestring", "-package", "containers",
        "-package", "directory", "-package", "process",
        "-inative-hs/codegen", "-inative-hs/jstg",
        "-main-is", "Main", str(CHECK_HS),
        "-outputdir", str(obj), "-o", str(exe),
        *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
    ]
    proc = subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=600)
    assert proc.returncode == 0, "gate build failed:\n%s\n%s" % (proc.stdout, proc.stderr)
    return exe


def _mut(bs: bytes, off: int, val: int) -> bytes:
    out = bytearray(bs)
    out[off] = val
    return bytes(out)


class DeliverablesExist(unittest.TestCase):
    def test_haskell_modules_present(self) -> None:
        for path in (UNWIND_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-unwind", makefile)

    def test_strict_headers(self) -> None:
        for path in (UNWIND_HS, CHECK_HS):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
            self.assertIn("module ", text)
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
            self.assertIn(flag, makefile)


# One shared gate build: every oracle class reuses the same emitted bytes.
_gate_samples = None


def gate_samples():
    global _gate_samples
    if _gate_samples is None:
        if GHC is None:
            raise unittest.SkipTest("no ghc on PATH: gate run deferred")
        tmp = Path(tempfile.mkdtemp(prefix="img8b-"))
        exe = _build_gate(tmp)
        out = tmp / "emit"
        out.mkdir()
        proc = subprocess.run([str(exe), str(out)], stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=300)
        assert proc.returncode == 0, "gate failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        assert "0 failed" in proc.stdout, proc.stdout
        match = re.search(r"(\d+) passed", proc.stdout)
        assert match is not None and int(match.group(1)) >= 60, proc.stdout
        _gate_samples = {
            "func": (out / "function-starts.bin").read_bytes(),
            "unwind": (out / "unwind-info.bin").read_bytes(),
            "note": (out / "buildid-note.bin").read_bytes(),
            "code": (out / "buildid-code.bin").read_bytes(),
            "rodata": (out / "buildid-rodata.bin").read_bytes(),
            "macho": (out / "sample-macho.bin").read_bytes(),
            "elf": (out / "sample-elfexec.bin").read_bytes(),
        }
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        self.assertTrue(len(samples["func"]) > 1)
        self.assertEqual(len(samples["note"]), 48)
        self.assertTrue(len(samples["macho"]) > 4096)
        self.assertTrue(len(samples["elf"]) > 64)


class FunctionStartsPositive(unittest.TestCase):
    """Positive (+) leg: valid tables verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["func"]

    def test_regression_golden_single(self) -> None:
        # Regression pin: exact golden bytes for the [0x1000] table.
        self.assertEqual(encode_function_starts([0x1000]), bytes([0x80, 0x20, 0x00]))

    def test_regression_empty_table(self) -> None:
        self.assertEqual(encode_function_starts([]), b"\x00")
        self.assertEqual(decode_function_starts(b"\x00"), [])

    def test_multi_table_roundtrip(self) -> None:
        self.assertEqual(decode_function_starts(self.bs), FUNC_ADDRS)
        self.assertEqual(decode_function_starts(encode_function_starts(FUNC_ADDRS)), FUNC_ADDRS)

    def test_valid_boundary_corpus(self) -> None:
        # Valid 256-function boundary corpus round-trips exactly.
        corpus = [0x1000 + i * 0x10 for i in range(256)]
        self.assertEqual(decode_function_starts(encode_function_starts(corpus)), corpus)

    def test_emitted_bytes_match_oracle(self) -> None:
        # The gate-emitted blob equals the independent oracle encoding.
        self.assertEqual(self.bs, encode_function_starts(FUNC_ADDRS))


class UnwindPositive(unittest.TestCase):
    """Positive (+) leg: valid unwind bodies verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["unwind"]

    def test_regression_single_page_shape(self) -> None:
        # Regression pin: version-1 single-regular-page shape and size.
        self.assertEqual(self.bs[0], 1)
        self.assertEqual(len(self.bs), 28 + 12 + 12 + 3 * 8)
        self.assertEqual(struct.unpack_from("<I", self.bs, 40)[0], 2)

    def test_emitted_body_matches_oracle(self) -> None:
        self.assertEqual(self.bs, emit_unwind_info(UNWIND_CORPUS))

    def test_valid_entries_roundtrip(self) -> None:
        self.assertEqual(audit_unwind_info(self.bs), UNWIND_CORPUS)

    def test_valid_boundary_empty_profile(self) -> None:
        self.assertEqual(audit_unwind_info(emit_unwind_info([])), [])


class BuildIdPositive(unittest.TestCase):
    """Positive (+) leg: valid build-ID notes verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.note = samples["note"]
        cls.code = samples["code"]
        cls.rodata = samples["rodata"]

    def test_regression_note_header(self) -> None:
        # Regression pin: exact 12-byte header plus GNU name.
        self.assertEqual(len(self.note), 48)
        self.assertEqual(struct.unpack_from("<3I", self.note, 0), (4, 32, 3))
        self.assertEqual(self.note[12:16], b"GNU\0")

    def test_emitted_note_matches_oracle(self) -> None:
        self.assertEqual(self.note, emit_buildid_note(RET42, RODATA8))
        self.assertEqual(self.code, RET42)
        self.assertEqual(self.rodata, RODATA8)

    def test_valid_digest_matches_canonical_order(self) -> None:
        digest = audit_buildid_note(self.note, self.code, self.rodata)
        self.assertEqual(digest, hashlib.sha256(RET42 + RODATA8).digest())

    def test_valid_aligned_placements(self) -> None:
        for off in (0, 4, 48, 4096):
            audit_note_placement(off)


class FunctionStartsNegative(unittest.TestCase):
    """Negative (-) leg: corrupt tables are refused fail-closed."""

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            decode_function_starts(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt function-starts table silently accepted")

    def test_reject_unsorted_emit(self) -> None:
        with self.assertRaises(AuditError):
            encode_function_starts([0x2000, 0x1000])

    def test_reject_overlapping_emit(self) -> None:
        with self.assertRaises(AuditError):
            encode_function_starts([0x1000, 0x1000])

    def test_reject_truncated_stream(self) -> None:
        good = encode_function_starts(FUNC_ADDRS)
        self.assertRejects(good[:-1], "truncated")

    def test_reject_mid_uleb_cut(self) -> None:
        self.assertRejects(bytes([0x80]), "truncated")

    def test_reject_missing_terminator(self) -> None:
        self.assertRejects(bytes([0x80, 0x20]), "truncated")

    def test_reject_empty_input(self) -> None:
        self.assertRejects(b"", "empty")

    def test_reject_trailing_bytes(self) -> None:
        good = encode_function_starts([0x1000])
        self.assertRejects(good + b"\x01", "trailing")

    def test_reject_negative_wrap_delta(self) -> None:
        # ULEB(2^64-1) then ULEB(1): the unsigned encoding of a
        # negative delta, wrapping the accumulator backwards.
        wrap = bytes([0xFF] * 9 + [0x01, 0x01, 0x00])
        self.assertRejects(wrap, "negative")


class UnwindBuildIdNegative(unittest.TestCase):
    """Negative (-) leg: corrupt unwind/build-ID inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.uw = samples["unwind"]
        cls.note = samples["note"]

    def assertRejectsUw(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_unwind_info(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt unwind body silently accepted")

    def assertRejectsNote(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_buildid_note(bs, RET42, RODATA8)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt build-ID note silently accepted")

    def test_reject_unsorted_unwind_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_unwind_info([(0x200, 0x02000000), (0x100, 0x02000000)])

    def test_reject_overlapping_unwind_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_unwind_info([(0x100, 0x02000000), (0x100, 0x01000000)])

    def test_reject_zero_encoding_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_unwind_info([(0x100, 0)])

    def test_reject_truncated_unwind_header(self) -> None:
        self.assertRejectsUw(self.uw[:10], "truncated")

    def test_reject_truncated_unwind_page(self) -> None:
        self.assertRejectsUw(self.uw[:40], "truncated")

    def test_reject_truncated_unwind_entries(self) -> None:
        self.assertRejectsUw(self.uw[:-4], "truncated")

    def test_reject_bad_unwind_version(self) -> None:
        self.assertRejectsUw(_mut(self.uw, 0, 0x02), "version")

    def test_reject_trailing_unwind_bytes(self) -> None:
        self.assertRejectsUw(self.uw + b"\x00", "trailing")

    def test_reject_corrupt_namesz(self) -> None:
        self.assertRejectsNote(_mut(self.note, 0, 0x08), "n_namesz")

    def test_reject_corrupt_descsz(self) -> None:
        self.assertRejectsNote(_mut(self.note, 4, 0x14), "n_descsz")

    def test_reject_corrupt_type(self) -> None:
        self.assertRejectsNote(_mut(self.note, 8, 0x01), "n_type")

    def test_reject_corrupt_name(self) -> None:
        self.assertRejectsNote(_mut(self.note, 12, 0x58), "name")

    def test_reject_corrupt_digest(self) -> None:
        self.assertRejectsNote(_mut(self.note, 20, self.note[20] ^ 0xFF), "digest")

    def test_reject_truncated_note(self) -> None:
        self.assertRejectsNote(self.note[:40], "truncated")

    def test_reject_trailing_note_bytes(self) -> None:
        self.assertRejectsNote(self.note + b"\x00", "trailing")

    def test_reject_swapped_section_order(self) -> None:
        with self.assertRaises(AuditError):
            audit_buildid_note(self.note, RODATA8, RET42)

    def test_reject_misaligned_placement(self) -> None:
        with self.assertRaises(AuditError):
            audit_note_placement(3)

    def test_reject_negative_placement(self) -> None:
        with self.assertRaises(AuditError):
            audit_note_placement(-4)


class ExternalOracles(unittest.TestCase):
    """INV-QUAL-002: third-party readers when installed, else skipped."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="img8b-ext-"))
        cls.macho_path = cls.tmp / "sample-macho.bin"
        cls.elf_path = cls.tmp / "sample-elfexec.bin"
        cls.macho_path.write_bytes(samples["macho"])
        cls.elf_path.write_bytes(samples["elf"])

    def _run(self, tool: str, args: list[str]) -> str:
        exe = shutil.which(tool)
        if exe is None:
            raise unittest.SkipTest("%s not installed: oracle deferred" % tool)
        proc = subprocess.run([exe] + args, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.strip(), tool + " produced no output")
        return proc.stdout

    def test_otool_renders_macho(self) -> None:
        out = self._run("otool", ["-l", str(self.macho_path)])
        self.assertIn("LC_SEGMENT_64", out)

    def test_llvm_readobj_accepts_macho(self) -> None:
        self._run("llvm-readobj", ["--file-headers", str(self.macho_path)])

    def test_llvm_readobj_accepts_elf(self) -> None:
        self._run("llvm-readobj", ["--file-headers", str(self.elf_path)])

    def test_llvm_objdump_accepts_elf(self) -> None:
        self._run("llvm-objdump", ["--section-headers", str(self.elf_path)])


if __name__ == "__main__":
    unittest.main()
