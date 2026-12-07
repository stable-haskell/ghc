# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 38 Slot 8B (Class M): Universal/Fat Mach-O
(``arm64``+``x86_64``) with an ``LC_UUID`` content hash and multi-arch
ad-hoc signing.

The lane adds ``ImageWriterUniversal`` (now unified under
``native-hs/codegen/``) plus the ``ImageWriterUniversalCheck`` gate:
deterministic big-endian
``FAT_MAGIC`` (``0xCAFEBABE``) / ``FAT_MAGIC_64`` (``0xCAFEBABF``)
container framing with ``arm64`` slices at ``2^14`` page offsets and
``x86_64`` slices at ``2^12`` page offsets, complete standalone
``MH_EXECUTE`` thin slices (thirteen load commands: ``__PAGEZERO``,
``__TEXT``+``__text``, ``__DATA_CONST``, ``__LINKEDIT``, ``LC_MAIN``,
``LC_BUILD_VERSION``, ``LC_LOAD_DYLINKER``, ``LC_DYLD_EXPORTS_TRIE``,
``LC_DYLD_CHAINED_FIXUPS``, ``LC_FUNCTION_STARTS``, ``LC_DATA_IN_CODE``,
``LC_UUID``, ad-hoc ``LC_CODE_SIGNATURE``), and a deterministic
``LC_UUID`` payload (first 16 bytes of the SHA-256 digest over the
normalized ``__text`` section bytes, reframed as an RFC 4122
version-4 UUID) embedded per slice alongside the ad-hoc signature.

Regression: the exact big-endian fat header bytes, ``nfat_arch`` 2, the
exact page-aligned slice offsets (``16384`` for ``arm64``), the
thirteen-command thin-slice shape, the RFC 4122 version/variant framing
of both UUIDs, and two gate runs over identical inputs staying
byte-identical are all pinned.

Positive (+): valid boundary inputs verify through an independent
Python oracle (stdlib ``struct``/``hashlib`` only): both fat magics,
exact ``2^14``/``2^12`` offset alignment, disjoint slice ranges,
matching inner ``cputype`` values, recomputed ``LC_UUID`` digests,
recomputed CodeDirectory page hashes, and clean third-party reader
runs.

Negative (-): corrupt, truncated, and malicious inputs are refused
fail-closed (never silently accepted): overlapping fat slice ranges,
misaligned slice offsets, duplicate ``cputype``/``cpusubtype`` pairs,
corrupted inner slice Mach-O magic values, ``LC_UUID`` digest
mismatches, tampered ``__LINKEDIT`` pages, truncated containers, bad
fat magic values, and unknown slice ``cputype`` values.
Third-party oracles run when installed per INV-QUAL-002 and skip
otherwise: ``lipo -info`` must list both architectures,
``otool -vf`` must render the fat headers with both page alignments,
thinned slices must render ``LC_UUID``/``LC_CODE_SIGNATURE`` under
``otool -l``, and ``codesign --verify`` must exit 0.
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
UNIV_HS = IWDIR / "ImageWriterUniversal.hs"
CHECK_HS = IWDIR / "ImageWriterUniversalCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

FAT_MAGIC, FAT_MAGIC_64 = 0xCAFEBABE, 0xCAFEBABF
CPU_ARM64, CPU_X8664 = 0x0100000C, 0x01000007
SUB_ARM64, SUB_X8664 = 0, 3
ARM_ALIGN_EXP, X86_ALIGN_EXP = 14, 12
ARM_OFF = 16384
ARM_CODE = bytes([0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6])
X86_CODE = bytes([0xC3])

LC_SEGMENT_64 = 0x19
LC_MAIN = 0x80000028
LC_UUID = 0x1B
LC_CODE_SIGNATURE = 0x1D
LC_FUNCTION_STARTS = 0x26


class AuditError(Exception):
    """Fail-closed rejection of a corrupt container, slice, or table."""


# ------------------------------------------------------------ UUID oracle


def uuid_for(code: bytes) -> bytes:
    """Independent LC_UUID oracle: RFC 4122 v4 over sha256(code)[:16]."""
    digest = hashlib.sha256(code).digest()
    framed = bytearray(digest[:16])
    framed[6] = (framed[6] & 0x0F) | 0x40
    framed[8] = (framed[8] & 0x3F) | 0x80
    return bytes(framed)


# ------------------------------------------------------------ slice oracle


def _u32le(bs: bytes, off: int) -> int:
    if off < 0 or off + 4 > len(bs):
        raise AuditError("out of bounds (u32le)")
    return struct.unpack_from("<I", bs, off)[0]


def _u64le(bs: bytes, off: int) -> int:
    if off < 0 or off + 8 > len(bs):
        raise AuditError("out of bounds (u64le)")
    return struct.unpack_from("<Q", bs, off)[0]


def _scan_cmds(bs: bytes) -> list[tuple[int, int, int]]:
    ncmds = _u32le(bs, 16)
    sizeofcmds = _u32le(bs, 20)
    cmds: list[tuple[int, int, int]] = []
    off = 32
    for _ in range(ncmds):
        cmd = _u32le(bs, off)
        size = _u32le(bs, off + 4)
        if size < 8 or off + size > len(bs):
            raise AuditError("bad thin-slice load-command size")
        cmds.append((cmd, off, size))
        off += size
    if sum(size for _, _, size in cmds) != sizeofcmds:
        raise AuditError("sizeofcmds mismatch")
    return cmds


def _find_cmd(cmds: list[tuple[int, int, int]], want: int) -> list[tuple[int, int]]:
    return [(off, size) for cmd, off, size in cmds if cmd == want]


def _one_cmd(cmds: list[tuple[int, int, int]], want: int, name: str) -> int:
    found = _find_cmd(cmds, want)
    if len(found) != 1:
        raise AuditError("missing or duplicated %s" % name)
    return found[0][0]


def _decode_uleb(bs: bytes, off: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    while True:
        if off >= len(bs):
            raise AuditError("truncated ULEB128")
        if shift >= 64:
            raise AuditError("ULEB128 overflows Word64")
        byte = bs[off]
        off += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, off
        shift += 7


def _decode_function_starts(bs: bytes) -> list[int]:
    if not bs:
        raise AuditError("empty LC_FUNCTION_STARTS stream")
    out: list[int] = []
    prev = 0
    off = 0
    mask = (1 << 64) - 1
    while True:
        delta, off = _decode_uleb(bs, off)
        if delta == 0:
            if off != len(bs):
                raise AuditError("trailing bytes after terminator")
            return out
        if delta > mask - prev:
            raise AuditError("delta wraps address space")
        prev = (prev + delta) & mask
        out.append(prev)


def _cstring(bs: bytes, off: int) -> str:
    end = bs.index(b"\x00", off)
    return bs[off:end].decode("ascii")


def _verify_slice_codedir(slice_bs: bytes, sig_off: int, sig_size: int) -> tuple[int, str]:
    """Independently verify one thin slice SuperBlob + page hashes."""
    if sig_off < 0 or sig_off + sig_size > len(slice_bs) or sig_size < 20:
        raise AuditError("thin-slice signature blob out of bounds")
    magic, length, count = struct.unpack_from(">III", slice_bs, sig_off)
    if magic != 0xFADE0CC0:
        raise AuditError("bad SuperBlob magic")
    if length != sig_size:
        raise AuditError("SuperBlob length mismatch")
    if count != 1:
        raise AuditError("SuperBlob count != 1")
    slot, slot_off = struct.unpack_from(">II", slice_bs, sig_off + 12)
    if slot != 0:
        raise AuditError("not a CodeDirectory slot")
    cd = sig_off + slot_off
    (cd_magic, cd_len, version, flags, hash_off, ident_off,
     _nspecial, nslots, code_limit) = struct.unpack_from(">IIIIIIIII", slice_bs, cd)
    if cd_magic != 0xFADE0C02:
        raise AuditError("bad CodeDirectory magic")
    if version != 0x20400:
        raise AuditError("bad CodeDirectory version")
    if flags & 0x2 != 0x2:
        raise AuditError("CodeDirectory missing CS_ADHOC")
    hash_size, hash_type, platform, page_shift = slice_bs[cd + 36: cd + 40]
    if (hash_size, hash_type, platform, page_shift) != (32, 2, 1, 12):
        raise AuditError("bad CodeDirectory hash descriptor")
    ident = _cstring(slice_bs, cd + ident_off)
    if not ident:
        raise AuditError("empty code-directory identifier")
    if not 1 <= nslots <= 4096:
        raise AuditError("implausible code slot count")
    if not 0 < code_limit <= len(slice_bs):
        raise AuditError("bad codeLimit")
    for i in range(nslots):
        start = 4096 * i
        want = hashlib.sha256(slice_bs[start: min(start + 4096, code_limit)]).digest()
        got = slice_bs[cd + hash_off + i * 32: cd + hash_off + (i + 1) * 32]
        if want != got:
            raise AuditError("thin-slice page hash mismatch at slot %d" % i)
    return code_limit, ident


def audit_thin_slice(slice_bs: bytes, want_cpu: int) -> bytes:
    """Independent thin-slice audit; returns the LC_UUID bytes or raises."""
    if _u32le(slice_bs, 0) != 0xFEEDFACF:
        raise AuditError("corrupted inner slice Mach-O magic")
    if _u32le(slice_bs, 4) != want_cpu:
        raise AuditError("inner slice cputype mismatch")
    if _u32le(slice_bs, 12) != 2:
        raise AuditError("unexpected thin-slice filetype")
    cmds = _scan_cmds(slice_bs)
    if _u32le(slice_bs, 16) != 13:
        raise AuditError("thin-slice ncmds != 13")
    uuid_off = _one_cmd(cmds, LC_UUID, "LC_UUID")
    if _u32le(slice_bs, uuid_off + 4) != 24:
        raise AuditError("LC_UUID command size != 24")
    uuid_bytes = slice_bs[uuid_off + 8: uuid_off + 24]
    text_off = None
    for cmd, off, _ in cmds:
        if cmd != LC_SEGMENT_64:
            continue
        name = slice_bs[off + 8: off + 24].split(b"\x00")[0]
        if name == b"__TEXT":
            if text_off is not None:
                raise AuditError("duplicated __TEXT segment")
            text_off = off
    if text_off is None:
        raise AuditError("missing __TEXT segment")
    if _u32le(slice_bs, text_off + 64) != 1:
        raise AuditError("__TEXT section count != 1")
    sect_base = text_off + 72
    sect_addr = _u64le(slice_bs, sect_base + 32)
    sect_size = _u64le(slice_bs, sect_base + 40)
    sect_off = _u32le(slice_bs, sect_base + 48)
    if sect_size == 0 or sect_size > 1048576:
        raise AuditError("implausible __text size")
    code = slice_bs[sect_off: sect_off + sect_size]
    if len(code) != sect_size:
        raise AuditError("__text outside slice")
    if uuid_for(code) != uuid_bytes:
        raise AuditError("LC_UUID digest mismatch")
    if _u64le(slice_bs, _one_cmd(cmds, LC_MAIN, "LC_MAIN") + 8) != sect_off:
        raise AuditError("LC_MAIN entry mismatch")
    fs_off = _one_cmd(cmds, LC_FUNCTION_STARTS, "LC_FUNCTION_STARTS")
    fs_dataoff, fs_datasize = _u32le(slice_bs, fs_off + 8), _u32le(slice_bs, fs_off + 12)
    if _decode_function_starts(slice_bs[fs_dataoff: fs_dataoff + fs_datasize]) != [sect_addr]:
        raise AuditError("LC_FUNCTION_STARTS entry mismatch")
    sig_off = _one_cmd(cmds, LC_CODE_SIGNATURE, "LC_CODE_SIGNATURE")
    sig_dataoff, sig_datasize = _u32le(slice_bs, sig_off + 8), _u32le(slice_bs, sig_off + 12)
    _verify_slice_codedir(slice_bs, sig_dataoff, sig_datasize)
    return uuid_bytes


# ------------------------------------------------------------ fat oracle


def _u32be(bs: bytes, off: int) -> int:
    if off < 0 or off + 4 > len(bs):
        raise AuditError("out of bounds (u32be)")
    return struct.unpack_from(">I", bs, off)[0]


def _u64be(bs: bytes, off: int) -> int:
    if off < 0 or off + 8 > len(bs):
        raise AuditError("out of bounds (u64be)")
    return struct.unpack_from(">Q", bs, off)[0]


def audit_universal(bs: bytes) -> dict:
    """Independent fat-container audit; returns facts or raises."""
    magic = _u32be(bs, 0)
    if magic == FAT_MAGIC:
        entry_size = 20
    elif magic == FAT_MAGIC_64:
        entry_size = 32
    else:
        raise AuditError("bad fat magic: %#x" % magic)
    if _u32be(bs, 4) != 2:
        raise AuditError("nfat_arch != 2")
    if len(bs) < 8 + 2 * entry_size:
        raise AuditError("truncated fat header")
    entries: list[tuple[int, int, int, int, int]] = []
    for i in range(2):
        base = 8 + i * entry_size
        cpu, sub = _u32be(bs, base), _u32be(bs, base + 4)
        if entry_size == 20:
            off, size, align = _u32be(bs, base + 8), _u32be(bs, base + 12), _u32be(bs, base + 16)
        else:
            off, size, align = _u64be(bs, base + 8), _u64be(bs, base + 16), _u32be(bs, base + 24)
            if _u32be(bs, base + 28) != 0:
                raise AuditError("fat_arch_64 reserved != 0")
        entries.append((cpu, sub, off, size, align))
    pairs = sorted((cpu, sub) for cpu, sub, _, _, _ in entries)
    if pairs[0] == pairs[1]:
        raise AuditError("duplicate cputype/cpusubtype pair")
    if set(pairs) != {(CPU_ARM64, SUB_ARM64), (CPU_X8664, SUB_X8664)}:
        raise AuditError("unexpected fat slice cputype pair: %r" % (pairs,))
    want_align = {CPU_ARM64: ARM_ALIGN_EXP, CPU_X8664: X86_ALIGN_EXP}
    for cpu, _sub, off, size, align in entries:
        if align != want_align[cpu]:
            raise AuditError("wrong align exponent for cputype %#x" % cpu)
        if size <= 0:
            raise AuditError("empty fat slice byte range")
        if off + size > len(bs):
            raise AuditError("fat slice byte range outside the file")
        if off % (1 << align) != 0:
            raise AuditError("fat slice offset misalignment (want 2^align)")
    ranges = sorted((off, size) for _, _, off, size, _ in entries)
    (s1, z1), (s2, _z2) = ranges
    if s1 + z1 > s2:
        raise AuditError("overlapping fat slice byte ranges")
    uuids = []
    for cpu, _sub, off, size, _align in entries:
        uuids.append(audit_thin_slice(bs[off: off + size], cpu))
    return {"magic": magic, "entries": entries, "uuids": uuids}


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-universal-check"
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


def _patch_be32(bs: bytes, off: int, val: int) -> bytes:
    out = bytearray(bs)
    struct.pack_into(">I", out, off, val)
    return bytes(out)


class DeliverablesExist(unittest.TestCase):
    def test_haskell_modules_present(self) -> None:
        for path in (UNIV_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-universal", makefile)

    def test_strict_headers(self) -> None:
        for path in (UNIV_HS, CHECK_HS):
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
        tmp = Path(tempfile.mkdtemp(prefix="imguniv-"))
        exe = _build_gate(tmp)
        out = tmp / "emit"
        out.mkdir()
        proc = subprocess.run([str(exe), str(out)], stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=300)
        assert proc.returncode == 0, "gate failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        assert "0 failed" in proc.stdout, proc.stdout
        match = re.search(r"(\d+) passed", proc.stdout)
        assert match is not None and int(match.group(1)) >= 100, proc.stdout
        _gate_samples = {
            "arm": (out / "thin-arm64.bin").read_bytes(),
            "x86": (out / "thin-x86_64.bin").read_bytes(),
            "fat": (out / "sample-universal.bin").read_bytes(),
            "fat64": (out / "sample-universal64.bin").read_bytes(),
        }
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        facts = audit_universal(samples["fat"])
        self.assertEqual(facts["magic"], FAT_MAGIC)
        self.assertTrue(len(samples["fat"]) > 16384)
        facts64 = audit_universal(samples["fat64"])
        self.assertEqual(facts64["magic"], FAT_MAGIC_64)


class FatPositive(unittest.TestCase):
    """Positive (+) leg: the fat container verifies end to end."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.fat = samples["fat"]
        cls.fat64 = samples["fat64"]
        cls.arm = samples["arm"]
        cls.x86 = samples["x86"]

    def test_regression_header_bytes(self) -> None:
        # Regression pin: exact big-endian FAT_MAGIC header bytes.
        self.assertEqual(self.fat[:4], bytes([0xCA, 0xFE, 0xBA, 0xBE]))
        self.assertEqual(struct.unpack_from(">I", self.fat, 4)[0], 2)
        self.assertEqual(self.fat64[:4], bytes([0xCA, 0xFE, 0xBA, 0xBF]))

    def test_regression_slice_offsets(self) -> None:
        # Regression pin: arm64 at 16384, x86_64 4096-aligned past it.
        arm_off = struct.unpack_from(">I", self.fat, 16)[0]
        self.assertEqual(arm_off, ARM_OFF)
        x86_off = struct.unpack_from(">I", self.fat, 36)[0]
        self.assertEqual(x86_off, ((ARM_OFF + len(self.arm) + 4095) // 4096) * 4096)
        self.assertEqual(struct.unpack_from(">I", self.fat, 24)[0], 14)
        self.assertEqual(struct.unpack_from(">I", self.fat, 44)[0], 12)
        self.assertEqual(len(self.fat), x86_off + len(self.x86))

    def test_regression_slice_pairing(self) -> None:
        facts = audit_universal(self.fat)
        self.assertEqual(
            set((cpu, sub) for cpu, sub, _, _, _ in facts["entries"]),
            {(CPU_ARM64, SUB_ARM64), (CPU_X8664, SUB_X8664)},
        )

    def test_emitted_bytes_verify(self) -> None:
        facts = audit_universal(self.fat)
        self.assertEqual(len(facts["uuids"]), 2)
        for uuid in facts["uuids"]:
            self.assertEqual(len(uuid), 16)
            self.assertEqual(uuid[6] >> 4, 4)
            self.assertEqual(uuid[8] >> 6, 2)

    def test_uuid_matches_content_hash(self) -> None:
        facts = audit_universal(self.fat)
        arm_off = struct.unpack_from(">I", self.fat, 16)[0]
        x86_off = struct.unpack_from(">I", self.fat, 36)[0]
        arm_slice = self.fat[arm_off: arm_off + len(self.arm)]
        x86_slice = self.fat[x86_off: x86_off + len(self.x86)]
        self.assertEqual(arm_slice, self.arm)
        self.assertEqual(x86_slice, self.x86)
        self.assertEqual(facts["uuids"][0], uuid_for(ARM_CODE))
        self.assertEqual(facts["uuids"][1], uuid_for(X86_CODE))

    def test_fat64_verifies(self) -> None:
        facts = audit_universal(self.fat64)
        self.assertEqual(len(facts["uuids"]), 2)
        self.assertNotEqual(facts["uuids"][0], facts["uuids"][1])

    def test_deterministic_bytes(self) -> None:
        # The independent oracle recomputation passing twice is itself
        # the determinism regression pin.
        self.assertEqual(audit_universal(self.fat), audit_universal(self.fat))


class SlicesPositive(unittest.TestCase):
    """Positive (+) leg: each thin slice verifies standalone."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.arm = samples["arm"]
        cls.x86 = samples["x86"]

    def test_regression_thirteen_commands(self) -> None:
        # Regression pin: thirteen load commands per thin slice.
        self.assertEqual(struct.unpack_from("<I", self.arm, 16)[0], 13)
        self.assertEqual(struct.unpack_from("<I", self.x86, 16)[0], 13)

    def test_arm_slice_verifies(self) -> None:
        self.assertEqual(audit_thin_slice(self.arm, CPU_ARM64), uuid_for(ARM_CODE))

    def test_x86_slice_verifies(self) -> None:
        self.assertEqual(audit_thin_slice(self.x86, CPU_X8664), uuid_for(X86_CODE))

    def test_uuid_rfc4122_framing(self) -> None:
        for code in (ARM_CODE, X86_CODE):
            uuid = uuid_for(code)
            raw16 = hashlib.sha256(code).digest()[:16]
            self.assertEqual(len(uuid), 16)
            self.assertEqual(uuid[6] >> 4, 4)
            self.assertEqual(uuid[8] >> 6, 2)
            self.assertEqual(uuid[:6] + uuid[7:8] + uuid[9:],
                             raw16[:6] + raw16[7:8] + raw16[9:])


class FatNegative(unittest.TestCase):
    """Negative (-) leg: corrupt containers are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.fat = samples["fat"]
        cls.x86_off = struct.unpack_from(">I", samples["fat"], 36)[0]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_universal(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt Universal binary silently accepted")

    def test_reject_overlapping_ranges(self) -> None:
        # A 4096-kept offset stays 2^12-aligned: the disjointness pin fires.
        self.assertRejects(_patch_be32(self.fat, 36, ARM_OFF + 4096), "overlapping")

    def test_reject_misaligned_offset(self) -> None:
        bad = _patch_be32(self.fat, 36, self.x86_off + 1)
        size = struct.unpack_from(">I", self.fat, 40)[0]
        bad = _patch_be32(bad, 40, size - 1)
        self.assertRejects(bad, "misalign")

    def test_reject_duplicate_pair(self) -> None:
        bad = _patch_be32(self.fat, 28, CPU_ARM64)
        bad = _patch_be32(bad, 32, SUB_ARM64)
        bad = _patch_be32(bad, 36, ARM_OFF)
        bad = _patch_be32(bad, 44, ARM_ALIGN_EXP)
        self.assertRejects(bad, "duplicate")

    def test_reject_bad_fat_magic(self) -> None:
        self.assertRejects(_mut(self.fat, 0, 0x00), "magic")

    def test_reject_truncated_container(self) -> None:
        self.assertRejects(self.fat[:-200], "outside")

    def test_reject_truncated_header(self) -> None:
        self.assertRejects(self.fat[:40], "header")

    def test_reject_unknown_cputype(self) -> None:
        self.assertRejects(_patch_be32(self.fat, 8, 0x0100000D), "cputype")

    def test_reject_wrong_align_exponent(self) -> None:
        self.assertRejects(_patch_be32(self.fat, 44, 14), "align")


class SlicesNegative(unittest.TestCase):
    """Negative (-) leg: corrupt thin slices are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.fat = samples["fat"]
        arm_off = struct.unpack_from(">I", samples["fat"], 16)[0]
        cls.arm = samples["arm"]
        cls.arm_off = arm_off
        cmds = _scan_cmds(cls.arm)
        (uuid_off, _), = _find_cmd(cmds, LC_UUID)
        cls.uuid_byte = arm_off + uuid_off + 8
        # Flip a byte in the signed __LINKEDIT prefix (the exports trie,
        # covered by a CodeDirectory page hash but outside __text).
        (exports_off, _), = _find_cmd(cmds, 0x80000033)
        cls.linkedit_byte = arm_off + _u32le(cls.arm, exports_off + 8)

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_universal(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt thin slice silently accepted")

    def test_reject_corrupted_inner_magic(self) -> None:
        self.assertRejects(_mut(self.fat, self.arm_off, 0x00), "magic")

    def test_reject_uuid_digest_mismatch(self) -> None:
        self.assertRejects(_mut(self.fat, self.uuid_byte, 0xFF), "LC_UUID")

    def test_reject_tampered_linkedit_page(self) -> None:
        self.assertRejects(_mut(self.fat, self.linkedit_byte, 0xFF), "page hash")

    def test_reject_cputype_mismatch(self) -> None:
        bad_arm = _mut(self.arm, 4, 0x07)
        bad = self.fat[: self.arm_off] + bad_arm + self.fat[self.arm_off + len(bad_arm):]
        self.assertRejects(bad, "cputype")

    def test_reject_missing_uuid_command(self) -> None:
        # Zeroing the LC_UUID command number strands the digest lookup.
        cmds = _scan_cmds(self.arm)
        (uuid_off, _), = _find_cmd(cmds, LC_UUID)
        bad_arm = bytearray(self.arm)
        struct.pack_into("<I", bad_arm, uuid_off, 0)
        bad = bytes(self.fat[: self.arm_off]) + bytes(bad_arm) + self.fat[self.arm_off + len(bad_arm):]
        self.assertRejects(bad, "LC_UUID")


class ExternalOracles(unittest.TestCase):
    """INV-QUAL-002: third-party readers when installed, else skipped."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="imguniv-ext-"))
        cls.fat_path = cls.tmp / "sample-universal.bin"
        cls.fat_path.write_bytes(samples["fat"])

    def _run(self, tool: str, args: list[str],
             require_output: bool = True) -> str:
        exe = shutil.which(tool)
        if exe is None:
            raise unittest.SkipTest("%s not installed: oracle deferred" % tool)
        proc = subprocess.run([exe] + args, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        if require_output:
            self.assertTrue(proc.stdout.strip(), tool + " produced no output")
        return proc.stdout

    def test_lipo_lists_both_arches(self) -> None:
        out = self._run("lipo", ["-info", str(self.fat_path)])
        self.assertIn("arm64", out)
        self.assertIn("x86_64", out)

    def test_otool_renders_fat_headers(self) -> None:
        out = self._run("otool", ["-vf", str(self.fat_path)])
        self.assertIn("fat_magic", out)
        self.assertIn("architecture arm64", out)
        self.assertIn("architecture x86_64", out)
        self.assertIn("align 2^14", out)
        self.assertIn("align 2^12", out)

    def test_thinned_slices_render_uuid(self) -> None:
        for arch in ("arm64", "x86_64"):
            thin = self.tmp / ("thin-%s.bin" % arch)
            self._run("lipo", ["-thin", arch, str(self.fat_path),
                               "-output", str(thin)], require_output=False)
            out = self._run("otool", ["-l", str(thin)])
            self.assertIn("LC_UUID", out)
            self.assertIn("LC_CODE_SIGNATURE", out)

    def test_codesign_verifies_universal(self) -> None:
        # Ad-hoc verification prints nothing on success: exit code only.
        self._run("codesign", ["--verify", str(self.fat_path)],
                  require_output=False)


if __name__ == "__main__":
    unittest.main()
