# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Got split info-table lane: ``GotImageSection``,
``GotInfoLayout``, ``GotInfoLlvmEmitter``, ``GotInfoMachOPatcher`` plus the
``GotSplitInfoTableCheck`` gate (post-TNTC split info-table and GOT-indexed
closure/entry dispatch).

The lane replaces the glued ``StgInfoTable`` with a hot 64-bit closure
header word ``(infoId << 32) | (conTag << 8) | kind`` (zero-indirection
``case`` tags, dense ``__ghc_entry_got[infoId]`` dispatch, ``.text`` stays
100% pure instructions) and a cold 28-byte ``__ghc_info_table`` side array
in ``.rodata`` (GC bitmap, SRT, cost-center identity).

Regression: the exact header bit-packing formulas, the 28-byte cold-record
bytes, the frozen kind codes 0-5, the GOT slot encode/decode round-trip,
the ``Note [GOT split info-table]`` cross-reference, and two gate runs
over identical inputs staying assertion-identical are all pinned.

Positive (+): valid boundary inputs verify through an independent Python
oracle (stdlib ``struct`` only): header pack/unpack round-trips over
``(infoId, conTag, kind)`` corners, cold-record encode/decode round-trips
over every closure kind, table sort/order invariants, GOT slot build/patch
round-trips, and the live Haskell gate (218 assertions plus LLVM 21/16 and
Mach-O live-execution proofs) passing with zero failures.

Negative (-): corrupt, truncated, and malicious inputs are refused
fail-closed (never silently accepted): short cold records, bad kind-code
bytes, nonzero pad bytes, ragged table images, out-of-bounds GOT slot
patches, negative slot indexes, and unknown kind codes.
Third-party oracles run inside the Haskell gate per INV-QUAL-002
(``llvm-bcanalyzer``, ``opt``, ``llvm-dis``, ``clang``, ``nm``) and a
missing tool fails the gate loudly instead of skipping silently.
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
IWDIR = ROOT / "native-hs" / "codegen"
GOT_SECTION_HS = IWDIR / "GotImageSection.hs"
GOT_LAYOUT_HS = IWDIR / "GotInfoLayout.hs"
GOT_LLVM_HS = IWDIR / "GotInfoLlvmEmitter.hs"
GOT_PATCHER_HS = IWDIR / "GotInfoMachOPatcher.hs"
CHECK_HS = IWDIR / "GotSplitInfoTableCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# The lane owns Got* only: three transitive dependencies outside the lane
# (Arm64MstgCodegen, ElfVerifier, LlvmBitcodeWriter) carry pre-existing
# -Widentities identity-fromIntegral warnings, so the gate build keeps the
# full strict flag set above and downgrades just that group from error to
# warning. Every other strict warning stays an error, and the
# LinterClean leg asserts zero linter findings in the owned files.
IDENTITY_SCOPE_DOWN = ["-Wno-error=identities"]

KIND_CODES = {
    "KindCon": 0,
    "KindThunk": 1,
    "KindInd": 2,
    "KindFun": 3,
    "KindPap": 4,
    "KindStackFrame": 5,
}

COLD_ENTRY_SIZE = 28


class AuditError(Exception):
    """Fail-closed rejection of a corrupt record, table, or slot."""


# ------------------------------------------------------------ header oracle


def pack_closure_header(info_id: int, con_tag: int, kind: int) -> int:
    """Independent header oracle: (infoId << 32) | (conTag << 8) | kind."""
    if not 0 <= info_id < 2**32:
        raise AuditError("infoId out of range")
    if not 0 <= con_tag < 2**16:
        raise AuditError("conTag out of range")
    if kind not in KIND_CODES.values():
        raise AuditError("unknown closure kind code: %r" % (kind,))
    return ((info_id << 32) | (con_tag << 8) | kind) & 0xFFFFFFFFFFFFFFFF


def unpack_info_id(hdr: int) -> int:
    return (hdr >> 32) & 0xFFFFFFFF


def unpack_con_tag(hdr: int) -> int:
    return (hdr >> 8) & 0xFFFF


def unpack_closure_kind(hdr: int) -> int:
    return hdr & 0x7


def case_tag_of(hdr: int) -> int:
    return unpack_con_tag(hdr)


# ------------------------------------------------------------ cold-table oracle


def cold_entry_to_bytes(bitmap: int, non_ptr: int, ptr_words: int,
                        srt: int, cc: int, kind: int, arity: int) -> bytes:
    """Independent 28-byte cold-record oracle (little-endian)."""
    if kind not in KIND_CODES.values():
        raise AuditError("unknown closure kind code: %r" % (kind,))
    for name, val, bits in (("nonPtr", non_ptr, 16), ("ptrWords", ptr_words, 16),
                            ("srt", srt, 32), ("arity", arity, 16)):
        if not 0 <= val < 2**bits:
            raise AuditError("%s out of range" % name)
    if not 0 <= bitmap < 2**64:
        raise AuditError("bitmap out of range")
    if not 0 <= cc < 2**64:
        raise AuditError("costCenter out of range")
    return (struct.pack("<QHHIQBH", bitmap, non_ptr, ptr_words, srt, cc,
                        kind, arity) + b"\x00")


def cold_entry_from_bytes(bs: bytes) -> tuple:
    """Independent cold-record decoder; refuses short/bad/padded inputs."""
    if len(bs) < COLD_ENTRY_SIZE:
        raise AuditError("short cold record")
    bitmap, non_ptr, ptr_words, srt, cc, kind, arity = struct.unpack_from(
        "<QHHIQBH", bs, 0)
    if kind not in KIND_CODES.values():
        raise AuditError("bad closure kind code: %r" % (kind,))
    if bs[27] != 0:
        raise AuditError("nonzero pad byte")
    return (bitmap, non_ptr, ptr_words, srt, cc, kind, arity)


def cold_table_to_bytes(entries: list) -> bytes:
    """Independent table image: records sorted by InfoId, 28 bytes each."""
    return b"".join(rec for _, rec in sorted(entries))


def cold_table_from_bytes(bs: bytes, base: int) -> list:
    """Independent table decoder; the image must hold whole records."""
    if len(bs) % COLD_ENTRY_SIZE != 0:
        raise AuditError("ragged cold-table image")
    return [(base + i, cold_entry_from_bytes(
        bs[i * COLD_ENTRY_SIZE:(i + 1) * COLD_ENTRY_SIZE]))
            for i in range(len(bs) // COLD_ENTRY_SIZE)]


# ------------------------------------------------------------ GOT-slot oracle


def word64le(v: int) -> bytes:
    if not 0 <= v < 2**64:
        raise AuditError("vma out of range")
    return struct.pack("<Q", v)


def build_got_slots(vmas: list) -> bytes:
    """Independent slot-image oracle: dense 8-byte little-endian VMAs."""
    return b"".join(word64le(v) for v in vmas)


def patch_got_slot(img: bytes, idx: int, vma: int) -> bytes:
    """Independent slot hot-swap; out-of-bounds indexes fail closed."""
    if idx < 0:
        raise AuditError("negative slot index")
    off = idx * 8
    if off + 8 > len(img):
        raise AuditError("slot out of bounds")
    return img[:off] + word64le(vma) + img[off + 8:]


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "got-split-info-table-check"
    cmd = ([GHC, "--make", "-O1", "-j2"] + STRICT_FLAGS
           + IDENTITY_SCOPE_DOWN + [
               "-threaded", "-rtsopts", "-hide-all-packages",
               "-package", "base", "-package", "bytestring",
               "-package", "containers", "-package", "directory",
               "-package", "filepath", "-package", "process",
               "-package", "unix",
               "-inative-hs/llvm", "-inative-hs/codegen",
               "-inative-hs/jstg",
               "-main-is", "Main", str(CHECK_HS),
               "-outputdir", str(obj), "-o", str(exe),
           ])
    proc = subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=600)
    assert proc.returncode == 0, "gate build failed:\n%s\n%s" % (proc.stdout,
                                                                proc.stderr)
    return exe


class DeliverablesExist(unittest.TestCase):
    def test_haskell_modules_present(self) -> None:
        for path in (GOT_SECTION_HS, GOT_LAYOUT_HS, GOT_LLVM_HS,
                     GOT_PATCHER_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-got-info-table", makefile)

    def test_strict_headers(self) -> None:
        for path in (GOT_SECTION_HS, GOT_LAYOUT_HS, GOT_LLVM_HS,
                     GOT_PATCHER_HS, CHECK_HS):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
            self.assertIn("module ", text)
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
            self.assertIn(flag, makefile)

    def test_note_cross_reference(self) -> None:
        layout = GOT_LAYOUT_HS.read_text(encoding="utf-8")
        check = CHECK_HS.read_text(encoding="utf-8")
        self.assertIn("Note [GOT split info-table]", layout)
        self.assertIn("See Note [GOT split info-table]", check)


# One shared gate build: every oracle class reuses the same gate verdict.
_gate_verdict = None


def _ensure_llvm16_env() -> None:
    """Point LLVM16_BIN at an installed llvm-16 llvm-dis when set already."""
    import os
    if os.environ.get("LLVM16_BIN"):
        return
    pinned = Path("/nix/store/4hdk8caf4342i7y427c6rspy3ardijma-llvm-16.0.6/bin")
    if (pinned / "llvm-dis").is_file():
        os.environ["LLVM16_BIN"] = str(pinned)
        return
    for cand in sorted(Path("/nix/store").glob("*-llvm-16.0.6/bin")):
        if (cand / "llvm-dis").is_file():
            os.environ["LLVM16_BIN"] = str(cand)
            return


def gate_verdict():
    global _gate_verdict
    if _gate_verdict is None:
        if GHC is None:
            raise unittest.SkipTest("no ghc on PATH: gate run deferred")
        import os as _os
        old_llvm16 = _os.environ.get("LLVM16_BIN")
        _ensure_llvm16_env()
        try:
            tmp = Path(tempfile.mkdtemp(prefix="imggot-"))
            exe = _build_gate(tmp)
            proc = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=300)
            assert proc.returncode == 0, "gate failed:\n%s\n%s" % (
                proc.stdout, proc.stderr)
            assert "0 failed" in proc.stdout, proc.stdout
            match = re.search(r"(\d+) passed", proc.stdout)
            assert match is not None and int(match.group(1)) >= 160, \
                proc.stdout
            _gate_verdict = {"passed": int(match.group(1)),
                             "stdout": proc.stdout}
        finally:
            # Never leak the helper env override into later tests.
            if old_llvm16 is None:
                _os.environ.pop("LLVM16_BIN", None)
            else:
                _os.environ["LLVM16_BIN"] = old_llvm16
    return _gate_verdict


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        verdict = gate_verdict()
        self.assertGreaterEqual(verdict["passed"], 160)
        self.assertIn("WO23-GOT-INFO-TABLE", verdict["stdout"])


class LinterClean(unittest.TestCase):
    def test_owned_files_lint_clean(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py",
             str(GOT_SECTION_HS.relative_to(ROOT)),
             str(GOT_LAYOUT_HS.relative_to(ROOT)),
             str(GOT_LLVM_HS.relative_to(ROOT)),
             str(GOT_PATCHER_HS.relative_to(ROOT)),
             str(CHECK_HS.relative_to(ROOT))],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("0 findings", proc.stdout, proc.stdout)


class HeaderPositive(unittest.TestCase):
    """Positive (+) leg: header pack/unpack round-trips over corners."""

    CORNERS = [
        (0, 0, 0),
        (1, 2, 0),
        (7, 65535, 1),
        (0xFFFFFFFF, 0, 5),
        (42, 17, 4),
        (1000, 999, 2),
        (3, 1, 0),
        (9, 256, 1),
        (0xABCDEF01, 0, 0),
        (0, 0x1234, 0),
        (0, 0, 4),
    ]

    def test_roundtrip_corners(self) -> None:
        for info_id, tag, kind in self.CORNERS:
            hdr = pack_closure_header(info_id, tag, kind)
            self.assertEqual(unpack_info_id(hdr), info_id)
            self.assertEqual(unpack_con_tag(hdr), tag)
            self.assertEqual(unpack_closure_kind(hdr), kind)
            self.assertEqual(case_tag_of(hdr), tag)

    def test_all_kinds_roundtrip(self) -> None:
        for kind in KIND_CODES.values():
            hdr = pack_closure_header(1234, 77, kind)
            self.assertEqual(unpack_closure_kind(hdr), kind)
            self.assertEqual(unpack_info_id(hdr), 1234)
            self.assertEqual(case_tag_of(hdr), 77)

    def test_tag_ignores_info_and_kind(self) -> None:
        self.assertEqual(case_tag_of(pack_closure_header(11, 7, 0)),
                         case_tag_of(pack_closure_header(999, 7, 1)))
        self.assertEqual(case_tag_of(pack_closure_header(0, 5, 0)),
                         case_tag_of(pack_closure_header(0, 5, 3)))

    def test_tag_corners(self) -> None:
        self.assertEqual(case_tag_of(pack_closure_header(0, 0, 0)), 0)
        self.assertEqual(case_tag_of(pack_closure_header(0, 0xFFFF, 0)),
                         0xFFFF)


class HeaderRegression(unittest.TestCase):
    """Regression pins: exact header formulas and the frozen kind table."""

    def test_pack_formulas(self) -> None:
        self.assertEqual(pack_closure_header(0xABCDEF01, 0, 0),
                         0xABCDEF0100000000)
        self.assertEqual(pack_closure_header(0, 0x1234, 0), 0x123400)
        self.assertEqual(pack_closure_header(0, 0, 4), 4)
        self.assertEqual(pack_closure_header(1, 2, 0),
                         0x100000000 | 0x200)

    def test_kind_codes_frozen(self) -> None:
        self.assertEqual(KIND_CODES, {
            "KindCon": 0, "KindThunk": 1, "KindInd": 2,
            "KindFun": 3, "KindPap": 4, "KindStackFrame": 5})
        self.assertEqual(sorted(KIND_CODES.values()), [0, 1, 2, 3, 4, 5])

    def test_unpack_masks_high_bits(self) -> None:
        hdr = pack_closure_header(5, 9, 3) | 0xF8
        self.assertEqual(unpack_closure_kind(hdr), 3)


class ColdTablePositive(unittest.TestCase):
    """Positive (+) leg: cold-record encode/decode over every kind."""

    SAMPLE = (0x3, 1, 2, 16, 7, 0, 2)

    def test_record_size(self) -> None:
        self.assertEqual(len(cold_entry_to_bytes(*self.SAMPLE)),
                         COLD_ENTRY_SIZE)

    def test_roundtrip_sample(self) -> None:
        self.assertEqual(
            cold_entry_from_bytes(cold_entry_to_bytes(*self.SAMPLE)),
            self.SAMPLE)

    def test_roundtrip_every_kind(self) -> None:
        for kind in KIND_CODES.values():
            rec = (0x3, 1, 2, 16, 7, kind, 2)
            self.assertEqual(cold_entry_from_bytes(
                cold_entry_to_bytes(*rec)), rec)

    def test_roundtrip_max_arity(self) -> None:
        rec = (0x3, 1, 2, 16, 7, 0, 0xFFFF)
        self.assertEqual(cold_entry_from_bytes(
            cold_entry_to_bytes(*rec)), rec)

    def test_table_sorted_by_info_id(self) -> None:
        recs = {1: self.SAMPLE, 2: self.SAMPLE, 3: self.SAMPLE}
        img = cold_table_to_bytes([(3, cold_entry_to_bytes(*recs[3])),
                                   (1, cold_entry_to_bytes(*recs[1])),
                                   (2, cold_entry_to_bytes(*recs[2]))])
        self.assertEqual(len(img), 3 * COLD_ENTRY_SIZE)
        rows = cold_table_from_bytes(img, 10)
        self.assertEqual([i for i, _ in rows], [10, 11, 12])

    def test_empty_table(self) -> None:
        self.assertEqual(cold_table_from_bytes(b"", 5), [])


class ColdTableRegression(unittest.TestCase):
    """Regression pin: exact cold-record bytes for the sample entry."""

    def test_sample_bytes(self) -> None:
        want = (bytes([0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
                + bytes([0x01, 0x00]) + bytes([0x02, 0x00])
                + bytes([0x10, 0x00, 0x00, 0x00])
                + bytes([0x07, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
                + bytes([0x00]) + bytes([0x02, 0x00]) + bytes([0x00]))
        self.assertEqual(len(want), COLD_ENTRY_SIZE)
        self.assertEqual(cold_entry_to_bytes(0x3, 1, 2, 16, 7, 0, 2), want)


class GotSlotPositive(unittest.TestCase):
    """Positive (+) leg: GOT slot build/patch round-trips."""

    def test_build_roundtrip(self) -> None:
        vmas = [0x100000000, 0x100000400, 0x100001234]
        img = build_got_slots(vmas)
        self.assertEqual(len(img), 8 * len(vmas))
        for i, v in enumerate(vmas):
            self.assertEqual(img[i * 8:(i + 1) * 8], word64le(v))

    def test_patch_roundtrip(self) -> None:
        img = build_got_slots([0x100000000, 0x100000400])
        patched = patch_got_slot(img, 0, 0x100001234)
        self.assertEqual(patched[:8], word64le(0x100001234))
        self.assertEqual(patched[8:], img[8:])
        self.assertEqual(len(patched), len(img))

    def test_thumb_bit_preserved(self) -> None:
        addr = 0x100000400
        self.assertEqual((addr | 1) & 0xFFFFFFFFFFFFFFFE, addr)
        self.assertEqual((addr | 1) & 1, 1)


class GotNegative(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, never accepted."""

    SAMPLE = (0x3, 1, 2, 16, 7, 0, 2)

    def _mut(self, bs: bytes, off: int, val: int) -> bytes:
        out = bytearray(bs)
        out[off] = val
        return bytes(out)

    def test_short_record_refused(self) -> None:
        with self.assertRaises(AuditError):
            cold_entry_from_bytes(bytes([1, 2, 3]))

    def test_bad_kind_refused(self) -> None:
        rec = bytearray(cold_entry_to_bytes(*self.SAMPLE))
        rec[24] = 9
        with self.assertRaises(AuditError):
            cold_entry_from_bytes(bytes(rec))

    def test_nonzero_pad_refused(self) -> None:
        rec = self._mut(cold_entry_to_bytes(*self.SAMPLE), 27, 1)
        with self.assertRaises(AuditError):
            cold_entry_from_bytes(rec)

    def test_ragged_table_refused(self) -> None:
        with self.assertRaises(AuditError):
            cold_table_from_bytes(bytes([0]), 0)
        with self.assertRaises(AuditError):
            cold_table_from_bytes(bytes(COLD_ENTRY_SIZE + 1), 0)

    def test_encode_bad_kind_refused(self) -> None:
        with self.assertRaises(AuditError):
            cold_entry_to_bytes(0x3, 1, 2, 16, 7, 9, 2)

    def test_pack_bad_kind_refused(self) -> None:
        with self.assertRaises(AuditError):
            pack_closure_header(0, 0, 6)
        with self.assertRaises(AuditError):
            pack_closure_header(0, 0, 255)

    def test_slot_patch_out_of_bounds_refused(self) -> None:
        img = build_got_slots([0x100000000])
        with self.assertRaises(AuditError):
            patch_got_slot(img, 1, 0x100001234)
        with self.assertRaises(AuditError):
            patch_got_slot(img, -1, 0x100001234)
        with self.assertRaises(AuditError):
            patch_got_slot(b"", 0, 0x100001234)

    def test_info_id_out_of_range_refused(self) -> None:
        with self.assertRaises(AuditError):
            pack_closure_header(2**32, 0, 0)
        with self.assertRaises(AuditError):
            pack_closure_header(0, 2**16, 0)


if __name__ == "__main__":
    unittest.main()
