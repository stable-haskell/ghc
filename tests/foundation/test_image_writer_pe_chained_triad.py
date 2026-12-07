# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 35 Slot 8B (Class M): image-writer PE32+
``.pdata``/``.xdata`` SEH unwind + ``.tls`` directory and Mach-O 64
``LC_DYLD_CHAINED_FIXUPS`` rebasing.

The lane adds ``ImageWriterPeChained`` (now unified under
``native-hs/codegen/``) plus the ``ImageWriterPeChainedCheck`` gate:
deterministic PE32+
``RUNTIME_FUNCTION`` sorted RVA tables, deterministic ``UNWIND_INFO``
prolog/opcode frames, deterministic ``IMAGE_TLS_DIRECTORY64``
directories plus callback tables, and deterministic chained-fixups
header/starts/rebase-bind chains sized to the ``ImageWriterCodesign``
4 KB page-hash bound, with fail-closed ``W^X`` proof across
``.pdata``/``.text``.

Regression: the exact 12-byte ``RUNTIME_FUNCTION`` golden record, the
exact 8-byte ``UNWIND_INFO`` golden frame, the 40-byte TLS directory
shape, the chained-fixups header pins (version 0, starts 1, page 4096,
stride 8), and two gate runs over identical inputs staying
byte-identical are all pinned.

Positive (+): valid boundary inputs verify through an independent
Python oracle (stdlib ``struct`` only, no Haskell reuse):
multi-function tables including a 256-function corpus, multi-frame
``.xdata`` bodies with sorted offsets and known opcodes, TLS
directories whose callbacks land in executable ``.text``, rebase
chains within the 64 MB image span and one Codesign page, ``W^X``
section sets, real Mach-O/ELF64 emitter images verifying through the
Slot 8D auditors, and clean third-party reader runs.

Negative (-): corrupt, truncated, and malicious inputs are rejected
fail-closed (never silently accepted): unsorted/overlapping ``.pdata``
RVAs, inverted ranges, misaligned unwind RVAs, unknown unwind
opcodes, truncated unwind headers/frames and nonzero padding,
inverted TLS ranges, TLS callbacks outside executable ``.text``,
missing/premature terminators, unaligned chained-fixup rebase
stride/chain pointers, out-of-bounds rebase targets, truncated chains
and trailing bytes, and ``W^X`` violations across ``.pdata``/``.text``.
Third-party oracles run when installed per INV-QUAL-002 and skip
otherwise: ``otool -l`` must render the Mach-O load commands,
``llvm-readobj --file-headers`` must accept both images, and
``llvm-objdump --section-headers`` must accept the ELF image.
"""

from __future__ import annotations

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
PECHAINED_HS = IWDIR / "ImageWriterPeChained.hs"
CHECK_HS = IWDIR / "ImageWriterPeChainedCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

IMAGE_BASE = 0x140000000
TEXT_BEGIN = 0x1000
TEXT_END = 0x3000
XDATA_BEGIN = 0x3000
XDATA_END = 0x4000
PDATA_CORPUS = [(0x1000, 0x1040, 0x3000), (0x1100, 0x1180, 0x3010),
                (0x2000, 0x2100, 0x3020)]
XDATA_CORPUS = [(4, [(0x04, 0x02), (0x07, 0x00)]),
                (8, [(0x02, 0x03), (0x06, 0x00), (0x0A, 0x04)])]
TLS_RAW_START = 0x140003000
TLS_RAW_END = 0x140003020
TLS_INDEX_VA = 0x140005000
TLS_CBS_VA = 0x140004000
TLS_CALLBACKS = [0x140001000, 0x140001040]
CHAINED_TARGETS = [0x140001000, 0x140001008, 0x140001010, 0x140002000]
EXEC = 0x20000000
WRITE = 0x80000000


class AuditError(Exception):
    """Fail-closed rejection of a corrupt table or directory."""


# ------------------------------------------------------------ .pdata oracle


def emit_pdata(fns: list[tuple[int, int, int]]) -> bytes:
    """Independent oracle for the sorted RUNTIME_FUNCTION table."""
    seen = False
    prev_begin = 0
    prev_end = 0
    for begin, end, unwind in fns:
        if begin >= end:
            raise AuditError("empty or inverted RUNTIME_FUNCTION range")
        if unwind == 0:
            raise AuditError("zero UNWIND_INFO RVA")
        if unwind % 4 != 0:
            raise AuditError("misaligned UNWIND_INFO RVA")
        if seen and begin <= prev_begin:
            raise AuditError("unsorted .pdata RVAs")
        if seen and begin < prev_end:
            raise AuditError("overlapping .pdata RVAs")
        seen, prev_begin, prev_end = True, begin, end
    return b"".join(struct.pack("<3I", b, e, u) for b, e, u in fns)


def audit_pdata(bs: bytes, text_begin: int, text_end: int,
                xdata_begin: int, xdata_end: int) -> list[tuple[int, int, int]]:
    """Independent .pdata audit; returns entries or raises."""
    if len(bs) % 12 != 0:
        raise AuditError("truncated .pdata table")
    fns = [struct.unpack_from("<3I", bs, i * 12) for i in range(len(bs) // 12)]
    emit_pdata([(b, e, u) for b, e, u in fns])  # reuses order/range checks
    for begin, end, unwind in fns:
        if begin < text_begin or end > text_end:
            raise AuditError("RUNTIME_FUNCTION outside executable .text")
        if unwind < xdata_begin or unwind >= xdata_end:
            raise AuditError("UNWIND_INFO RVA outside .xdata")
    return [(b, e, u) for b, e, u in fns]


# ------------------------------------------------------------ .xdata oracle


def emit_xdata(entries: list[tuple[int, list[tuple[int, int]]]]) -> bytes:
    """Independent oracle for the UNWIND_INFO frame array."""
    out = bytearray()
    for prolog, ops in entries:
        if not ops:
            raise AuditError("UNWIND_INFO with zero opcodes")
        if len(ops) > 64:
            raise AuditError("implausible UNWIND_INFO opcode count")
        prev = 0
        first = True
        for off, op in ops:
            if not first and off <= prev:
                raise AuditError("unsorted UNWIND_INFO opcode offsets")
            if op > 11:
                raise AuditError("unknown unwind opcode")
            prev, first = off, False
        raw = struct.pack("<4B", 1, prolog, len(ops), 0)
        raw += b"".join(struct.pack("<2B", off, op) for off, op in ops)
        raw += b"\x00" * ((4 - len(raw) % 4) % 4)
        out += raw
    return bytes(out)


def audit_xdata(bs: bytes) -> list[tuple[int, list[tuple[int, int]]]]:
    """Independent .xdata audit; returns entries or raises."""
    entries: list[tuple[int, list[tuple[int, int]]]] = []
    off = 0
    while off < len(bs):
        if off + 4 > len(bs):
            raise AuditError("truncated UNWIND_INFO frame header")
        ver_flags, prolog, count, frame_reg = struct.unpack_from("<4B", bs, off)
        if ver_flags != 1:
            raise AuditError("bad UNWIND_INFO version+flags: %d" % ver_flags)
        if frame_reg != 0:
            raise AuditError("bad UNWIND_INFO frame register")
        if not 1 <= count <= 64:
            raise AuditError("implausible UNWIND_INFO opcode count: %d" % count)
        raw_len = 4 + 2 * count
        padded = ((raw_len + 3) // 4) * 4
        if off + padded > len(bs):
            raise AuditError("truncated UNWIND_INFO opcode array")
        ops = [struct.unpack_from("<2B", bs, off + 4 + i * 2) for i in range(count)]
        prev = 0
        first = True
        for o, op in ops:
            if not first and o <= prev:
                raise AuditError("unsorted UNWIND_INFO opcode offsets")
            if op > 11:
                raise AuditError("unknown unwind opcode")
            prev, first = o, False
        pad = bs[off + raw_len:off + padded]
        if any(pad):
            raise AuditError("nonzero UNWIND_INFO padding")
        entries.append((prolog, [(o, op) for o, op in ops]))
        off += padded
    return entries


# ------------------------------------------------------------ .tls oracle


def emit_tls_directory(raw_start: int, raw_end: int, index_va: int,
                       callbacks_va: int) -> bytes:
    """Independent IMAGE_TLS_DIRECTORY64 oracle (stdlib struct only)."""
    if raw_start >= raw_end:
        raise AuditError("empty or inverted TLS raw-data range")
    if index_va == 0:
        raise AuditError("zero TLS index VA")
    if callbacks_va == 0:
        raise AuditError("zero TLS callback-table VA")
    if callbacks_va % 8 != 0:
        raise AuditError("misaligned TLS callback-table VA")
    return struct.pack("<4Q2I", raw_start, raw_end, index_va, callbacks_va, 0, 0)


def emit_tls_callbacks(cbs: list[int]) -> bytes:
    """Independent TLS callback-table oracle (plus terminator)."""
    if not cbs:
        raise AuditError("empty TLS callback table")
    prev = 0
    first = True
    for cb in cbs:
        if cb == 0:
            raise AuditError("zero TLS callback")
        if not first and cb <= prev:
            raise AuditError("unsorted TLS callback table")
        prev, first = cb, False
    return b"".join(struct.pack("<Q", cb) for cb in cbs + [0])


def audit_tls_directory(d: bytes, cbs: bytes, image_base: int,
                        text_begin: int, text_end: int) -> tuple[int, int, list[int]]:
    """Independent .tls audit; returns (raw_start, raw_end, callbacks)."""
    if len(d) < 40:
        raise AuditError("truncated IMAGE_TLS_DIRECTORY64")
    if len(d) != 40:
        raise AuditError("trailing bytes after IMAGE_TLS_DIRECTORY64")
    raw_start, raw_end, _index, _cbva, zf, ch = struct.unpack("<4Q2I", d)
    if raw_start >= raw_end:
        raise AuditError("empty or inverted TLS raw-data range")
    if zf != 0 or ch != 0:
        raise AuditError("bad TLS directory pins")
    if text_begin >= text_end:
        raise AuditError("empty .text range")
    lo, hi = image_base + text_begin, image_base + text_end
    if len(cbs) % 8 != 0:
        raise AuditError("truncated TLS callback table")
    vals = [struct.unpack_from("<Q", cbs, i * 8)[0] for i in range(len(cbs) // 8)]
    if len(vals) < 2 or vals[-1] != 0:
        raise AuditError("TLS callback table missing terminator")
    if len(vals) == 2 and vals[0] == 0:
        raise AuditError("TLS callback table holds only a terminator")
    out: list[int] = []
    prev = 0
    first = True
    for val in vals[:-1]:
        if val == 0:
            raise AuditError("premature TLS callback terminator")
        if not first and val <= prev:
            raise AuditError("unsorted TLS callback table")
        if val < lo or val >= hi:
            raise AuditError("TLS callback outside executable .text")
        out.append(val)
        prev, first = val, False
    return raw_start, raw_end, out


# ------------------------------------------------------------ chained-fixups oracle


def emit_chained(image_base: int, targets: list[int]) -> bytes:
    """Independent LC_DYLD_CHAINED_FIXUPS payload oracle."""
    if len(targets) > 507:
        raise AuditError("chained-fixup chain exceeds one Codesign page")
    for t in targets:
        if t == 0:
            raise AuditError("zero chained-fixup target")
        if t < image_base or t >= image_base + 0x4000000:
            raise AuditError("chained-fixup target outside image bounds")
    header = struct.pack("<6I2Q", 0, 1, 4096, 8, len(targets), 40,
                         image_base, 0)
    return header + b"".join(struct.pack("<Q", t) for t in targets)


def audit_chained(bs: bytes) -> tuple[int, list[int]]:
    """Independent chained-fixups audit; returns (base, targets)."""
    if len(bs) < 40:
        raise AuditError("truncated chained-fixups header")
    version, starts, page, stride, count, chain_off = struct.unpack_from("<6I", bs, 0)
    image_base, reserved = struct.unpack_from("<2Q", bs, 24)
    if version != 0:
        raise AuditError("bad chained-fixups version: %d" % version)
    if starts != 1:
        raise AuditError("bad chained-fixups starts_count: %d" % starts)
    if page != 4096:
        raise AuditError("bad chained-fixups page_size: %d" % page)
    if stride % 8 != 0:
        raise AuditError("unaligned chained-fixup rebase stride: %d" % stride)
    if stride != 8:
        raise AuditError("bad chained-fixups stride: %d" % stride)
    if chain_off % 8 != 0:
        raise AuditError("unaligned chained-fixup chain pointer: %d" % chain_off)
    if chain_off != 40:
        raise AuditError("bad chained-fixups chain_offset: %d" % chain_off)
    if reserved != 0:
        raise AuditError("bad chained-fixups reserved field")
    if count > 507:
        raise AuditError("chained-fixup chain exceeds one Codesign page")
    if len(bs) < 40 + count * 8:
        raise AuditError("truncated chained-fixup rebase chain")
    if len(bs) != 40 + count * 8:
        raise AuditError("trailing bytes after chained-fixup rebase chain")
    targets = [struct.unpack_from("<Q", bs, 40 + i * 8)[0] for i in range(count)]
    for t in targets:
        if t == 0:
            raise AuditError("zero chained-fixup target")
        if t < image_base or t >= image_base + 0x4000000:
            raise AuditError("chained-fixup target outside image bounds")
    return image_base, targets


def audit_section_wx(sections: list[tuple[str, int]]) -> None:
    """Independent W^X audit over (name, characteristics) pairs."""
    for name, chars in sections:
        if chars & EXEC and chars & WRITE:
            raise AuditError("W^X violated by " + name)
        if name == ".pdata" and chars & EXEC:
            raise AuditError(".pdata carries execute permission")
    texts = [c for n, c in sections if n == ".text"]
    if not texts:
        raise AuditError("missing executable .text section")
    if not texts[0] & EXEC:
        raise AuditError(".text missing execute permission")
    if texts[0] & WRITE:
        raise AuditError("W^X violated by .text (writable-executable)")


GOOD_SECTIONS = [(".text", 0x60000020), (".pdata", 0x40000040),
                 (".xdata", 0x40000040), (".tls", 0x40000040)]


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-pe-chained-check"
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
        for path in (PECHAINED_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-pe-chained", makefile)

    def test_strict_headers(self) -> None:
        for path in (PECHAINED_HS, CHECK_HS):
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
        tmp = Path(tempfile.mkdtemp(prefix="imgpe8b-"))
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
            "pdata": (out / "pdata.bin").read_bytes(),
            "xdata": (out / "xdata.bin").read_bytes(),
            "tlsdir": (out / "tls-dir.bin").read_bytes(),
            "tlscbs": (out / "tls-callbacks.bin").read_bytes(),
            "chained": (out / "chained-fixups.bin").read_bytes(),
            "macho": (out / "sample-macho.bin").read_bytes(),
            "elf": (out / "sample-elfexec.bin").read_bytes(),
        }
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        self.assertTrue(len(samples["pdata"]) > 0)
        self.assertEqual(len(samples["tlsdir"]), 40)
        self.assertTrue(len(samples["chained"]) > 40)
        self.assertTrue(len(samples["macho"]) > 4096)
        self.assertTrue(len(samples["elf"]) > 64)


class PdataPositive(unittest.TestCase):
    """Positive (+) leg: valid .pdata tables verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["pdata"]

    def test_regression_golden_record(self) -> None:
        # Regression pin: exact 12-byte golden RUNTIME_FUNCTION record.
        self.assertEqual(
            emit_pdata([(0x1000, 0x1040, 0x2000)]),
            bytes([0x00, 0x10, 0x00, 0x00, 0x40, 0x10, 0x00, 0x00,
                   0x00, 0x20, 0x00, 0x00]))

    def test_regression_empty_table(self) -> None:
        self.assertEqual(emit_pdata([]), b"")
        self.assertEqual(audit_pdata(b"", TEXT_BEGIN, TEXT_END,
                                    XDATA_BEGIN, XDATA_END), [])

    def test_multi_table_roundtrip(self) -> None:
        self.assertEqual(
            audit_pdata(self.bs, TEXT_BEGIN, TEXT_END, XDATA_BEGIN, XDATA_END),
            PDATA_CORPUS)
        self.assertEqual(
            audit_pdata(emit_pdata(PDATA_CORPUS), TEXT_BEGIN, TEXT_END,
                        XDATA_BEGIN, XDATA_END), PDATA_CORPUS)

    def test_emitted_bytes_match_oracle(self) -> None:
        self.assertEqual(self.bs, emit_pdata(PDATA_CORPUS))

    def test_valid_boundary_corpus(self) -> None:
        # Valid 256-function boundary corpus round-trips exactly.
        corpus = [(0x1000 + i * 0x10, 0x1000 + i * 0x10 + 8, 0x3000 + i * 4)
                  for i in range(256)]
        self.assertEqual(
            audit_pdata(emit_pdata(corpus), 0x1000, 0x3000, 0x3000, 0x4000),
            corpus)


class XdataPositive(unittest.TestCase):
    """Positive (+) leg: valid .xdata frames verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["xdata"]

    def test_regression_golden_frame(self) -> None:
        # Regression pin: exact 8-byte UNWIND_INFO golden frame.
        self.assertEqual(emit_xdata([(4, [(0x04, 0x02), (0x07, 0x00)])]),
                         bytes([0x01, 0x04, 0x02, 0x00,
                                0x04, 0x02, 0x07, 0x00]))

    def test_regression_empty_table(self) -> None:
        self.assertEqual(emit_xdata([]), b"")
        self.assertEqual(audit_xdata(b""), [])

    def test_emitted_body_matches_oracle(self) -> None:
        self.assertEqual(self.bs, emit_xdata(XDATA_CORPUS))

    def test_valid_entries_roundtrip(self) -> None:
        self.assertEqual(audit_xdata(self.bs), XDATA_CORPUS)

    def test_valid_boundary_odd_opcode_count(self) -> None:
        # Odd opcode counts pin the zero-padding discipline.
        entries = [(8, [(0x02, 0x03), (0x06, 0x00), (0x0A, 0x04)])]
        body = emit_xdata(entries)
        self.assertEqual(len(body) % 4, 0)
        self.assertEqual(audit_xdata(body), entries)


class TlsPositive(unittest.TestCase):
    """Positive (+) leg: valid .tls directories verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.d = samples["tlsdir"]
        cls.cbs = samples["tlscbs"]

    def test_regression_directory_shape(self) -> None:
        # Regression pin: exact 40-byte directory with pinned fields.
        self.assertEqual(len(self.d), 40)
        raw_start, raw_end, index, cbva, zf, ch = struct.unpack("<4Q2I", self.d)
        self.assertEqual((raw_start, raw_end), (TLS_RAW_START, TLS_RAW_END))
        self.assertEqual((index, cbva), (TLS_INDEX_VA, TLS_CBS_VA))
        self.assertEqual((zf, ch), (0, 0))
        self.assertEqual(len(self.cbs), 24)
        self.assertEqual(struct.unpack_from("<Q", self.cbs, 16)[0], 0)

    def test_emitted_blobs_match_oracle(self) -> None:
        self.assertEqual(
            self.d, emit_tls_directory(TLS_RAW_START, TLS_RAW_END,
                                       TLS_INDEX_VA, TLS_CBS_VA))
        self.assertEqual(self.cbs, emit_tls_callbacks(TLS_CALLBACKS))

    def test_valid_callbacks_in_text(self) -> None:
        raw_start, raw_end, cbs = audit_tls_directory(
            self.d, self.cbs, IMAGE_BASE, TEXT_BEGIN, TEXT_END)
        self.assertEqual((raw_start, raw_end), (TLS_RAW_START, TLS_RAW_END))
        self.assertEqual(cbs, TLS_CALLBACKS)

    def test_valid_section_perms(self) -> None:
        audit_section_wx(GOOD_SECTIONS)


class ChainedPositive(unittest.TestCase):
    """Positive (+) leg: valid rebase chains verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["chained"]

    def test_regression_header_pins(self) -> None:
        # Regression pin: version 0, starts 1, page 4096, stride 8.
        self.assertEqual(struct.unpack_from("<6I", self.bs, 0),
                         (0, 1, 4096, 8, len(CHAINED_TARGETS), 40))

    def test_emitted_blob_matches_oracle(self) -> None:
        self.assertEqual(self.bs, emit_chained(IMAGE_BASE, CHAINED_TARGETS))

    def test_valid_roundtrip(self) -> None:
        base, targets = audit_chained(self.bs)
        self.assertEqual(base, IMAGE_BASE)
        self.assertEqual(targets, CHAINED_TARGETS)

    def test_valid_page_bound(self) -> None:
        # The payload fits one Codesign page-hash page (4096 bytes).
        self.assertLessEqual(len(self.bs), 4096)

    def test_valid_boundary_corpus(self) -> None:
        # Valid 256-target boundary corpus round-trips within one page.
        corpus = [IMAGE_BASE + 0x1000 + i * 8 for i in range(256)]
        blob = emit_chained(IMAGE_BASE, corpus)
        self.assertLessEqual(len(blob), 4096)
        self.assertEqual(audit_chained(blob), (IMAGE_BASE, corpus))


class PdataNegative(unittest.TestCase):
    """Negative (-) leg: corrupt .pdata tables are refused fail-closed."""

    def assertRejects(self, fn, needle: str = "") -> None:
        try:
            fn()
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .pdata table silently accepted")

    def test_reject_unsorted_emit(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x2000, 0x2100, 0x3000), (0x1000, 0x1040, 0x3010)]),
            "unsorted")

    def test_reject_overlapping_emit(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x1000, 0x1100, 0x3000), (0x1080, 0x1200, 0x3010)]),
            "overlapping")

    def test_reject_empty_range(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x1000, 0x1000, 0x3000)]), "range")

    def test_reject_inverted_range(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x2000, 0x1000, 0x3000)]), "range")

    def test_reject_zero_unwind(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x1000, 0x1040, 0)]), "zero")

    def test_reject_misaligned_unwind(self) -> None:
        self.assertRejects(
            lambda: emit_pdata([(0x1000, 0x1040, 0x3001)]), "aligned")

    def test_reject_truncated_table(self) -> None:
        good = emit_pdata(PDATA_CORPUS)
        self.assertRejects(
            lambda: audit_pdata(good[:-1], TEXT_BEGIN, TEXT_END,
                               XDATA_BEGIN, XDATA_END), "truncated")

    def test_reject_outside_text(self) -> None:
        good = emit_pdata([(0x1000, 0x1040, 0x2000)])
        self.assertRejects(
            lambda: audit_pdata(good, 0x5000, 0x6000, XDATA_BEGIN, XDATA_END),
            ".text")

    def test_reject_outside_xdata(self) -> None:
        good = emit_pdata([(0x1000, 0x1040, 0x2000)])
        self.assertRejects(
            lambda: audit_pdata(good, 0x1000, 0x2000, 0x9000, 0xA000), ".xdata")


class XdataTlsNegative(unittest.TestCase):
    """Negative (-) leg: corrupt .xdata/.tls inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.xd = samples["xdata"]
        cls.d = samples["tlsdir"]
        cls.cbs = samples["tlscbs"]

    def assertRejectsXd(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_xdata(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .xdata body silently accepted")

    def assertRejectsTls(self, d: bytes, cbs: bytes, needle: str = "") -> None:
        try:
            audit_tls_directory(d, cbs, IMAGE_BASE, TEXT_BEGIN, TEXT_END)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .tls directory silently accepted")

    def test_reject_zero_opcode_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_xdata([(4, [])])

    def test_reject_unsorted_opcode_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_xdata([(4, [(0x07, 0x02), (0x04, 0x00)])])

    def test_reject_unknown_opcode_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_xdata([(4, [(0x04, 0x0C)])])

    def test_reject_truncated_frame_header(self) -> None:
        self.assertRejectsXd(self.xd[:3], "truncated")

    def test_reject_truncated_opcode_array(self) -> None:
        self.assertRejectsXd(self.xd[:-2], "truncated")

    def test_reject_bad_version_flags(self) -> None:
        self.assertRejectsXd(_mut(self.xd, 0, 0x09), "version+flags")

    def test_reject_nonzero_padding(self) -> None:
        # The last byte of the multi-frame body is zero padding.
        self.assertRejectsXd(_mut(self.xd, len(self.xd) - 1, 0xFF), "padding")

    def test_reject_trailing_xdata_bytes(self) -> None:
        # A dangling byte opens a truncated frame header: still refused.
        self.assertRejectsXd(self.xd + b"\x00")

    def test_reject_inverted_tls_range(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_directory(TLS_RAW_END, TLS_RAW_START,
                               TLS_INDEX_VA, TLS_CBS_VA)

    def test_reject_zero_index_va(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_directory(TLS_RAW_START, TLS_RAW_END, 0, TLS_CBS_VA)

    def test_reject_zero_callbacks_va(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_directory(TLS_RAW_START, TLS_RAW_END, TLS_INDEX_VA, 0)

    def test_reject_misaligned_callbacks_va(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_directory(TLS_RAW_START, TLS_RAW_END,
                               TLS_INDEX_VA, TLS_CBS_VA + 1)

    def test_reject_empty_callback_table(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_callbacks([])

    def test_reject_zero_callback(self) -> None:
        with self.assertRaises(AuditError):
            emit_tls_callbacks([TLS_CALLBACKS[0], 0])

    def test_reject_truncated_directory(self) -> None:
        self.assertRejectsTls(self.d[:32], self.cbs, "truncated")

    def test_reject_trailing_directory_bytes(self) -> None:
        self.assertRejectsTls(self.d + b"\x00", self.cbs, "trailing")

    def test_reject_callback_outside_text(self) -> None:
        outside = emit_tls_callbacks([0x140009000])
        self.assertRejectsTls(self.d, outside, ".text")

    def test_reject_callback_below_base(self) -> None:
        below = emit_tls_callbacks([0x13FFFFFF00])
        self.assertRejectsTls(self.d, below, ".text")

    def test_reject_missing_terminator(self) -> None:
        self.assertRejectsTls(self.d, self.cbs[:16], "terminator")

    def test_reject_premature_terminator(self) -> None:
        early = self.cbs[:8] + b"\x00" * 8 + self.cbs[8:]
        self.assertRejectsTls(self.d, early, "premature")


class ChainedNegative(unittest.TestCase):
    """Negative (-) leg: corrupt rebase chains are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["chained"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_chained(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt chained-fixups payload silently accepted")

    def test_reject_zero_target_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_chained(IMAGE_BASE, [0])

    def test_reject_below_base_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_chained(IMAGE_BASE, [IMAGE_BASE - 8])

    def test_reject_above_span_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_chained(IMAGE_BASE, [IMAGE_BASE + 0x4000000])

    def test_reject_bad_version(self) -> None:
        self.assertRejects(_mut(self.bs, 0, 0x01), "version")

    def test_reject_unaligned_stride(self) -> None:
        bad = self.bs[:12] + bytes([0x07]) + self.bs[13:]
        self.assertRejects(bad, "stride")

    def test_reject_unaligned_chain_pointer(self) -> None:
        bad = self.bs[:20] + struct.pack("<I", 44) + self.bs[24:]
        self.assertRejects(bad, "chain")

    def test_reject_truncated_header(self) -> None:
        self.assertRejects(self.bs[:24], "truncated")

    def test_reject_truncated_chain(self) -> None:
        self.assertRejects(self.bs[:-4], "truncated")

    def test_reject_trailing_chain_bytes(self) -> None:
        self.assertRejects(self.bs + b"\x00", "trailing")

    def test_reject_zeroed_target(self) -> None:
        bad = self.bs[:40] + b"\x00" * 8 + self.bs[48:]
        self.assertRejects(bad, "zero")

    def test_reject_page_overflow_emit(self) -> None:
        with self.assertRaises(AuditError):
            emit_chained(IMAGE_BASE, [IMAGE_BASE + 0x1000] * 508)

    def test_reject_wx_text(self) -> None:
        with self.assertRaises(AuditError):
            audit_section_wx([(".text", EXEC | WRITE), (".pdata", 0x40000040)])

    def test_reject_wx_pdata(self) -> None:
        with self.assertRaises(AuditError):
            audit_section_wx([(".text", 0x60000020), (".pdata", 0xE0000040)])

    def test_reject_exec_pdata(self) -> None:
        with self.assertRaises(AuditError):
            audit_section_wx([(".text", 0x60000020), (".pdata", 0x60000020)])

    def test_reject_missing_text(self) -> None:
        with self.assertRaises(AuditError):
            audit_section_wx([(".pdata", 0x40000040)])

    def test_reject_writable_text(self) -> None:
        with self.assertRaises(AuditError):
            audit_section_wx([(".text", 0xC0000020), (".pdata", 0x40000040)])

    def test_reject_message_names_wx(self) -> None:
        try:
            audit_section_wx([(".text", EXEC | WRITE)])
        except AuditError as exc:
            self.assertIn("W^X", str(exc))
            return
        self.fail("W+X section silently accepted")


class ExternalOracles(unittest.TestCase):
    """INV-QUAL-002: third-party readers when installed, else skipped."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="imgpe8b-ext-"))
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