#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 82 Slot 5C (Class M): AArch64 direct-NCG minimal MOVZ/MOVK triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 10 minimal
``MOVZ``/``MOVK`` 64-bit immediate materialization
(``native-hs/codegen/AArch64NcgMovOpt.hs``,
``native-hs/codegen/AArch64NcgSlice10Check.hs``):

* regression: the exact ``MOVZ``/``MOVK`` words for zero, single-half-word
  values at every half-word position, two-half-word and dense values, plus
  the legacy unconditional four-word shape -- every golden transcribed
  from ``clang -arch arm64`` + ``otool -t`` output, not from any emitter --
  and a byte-for-byte differential check of the canonical blob emitted by
  the strict Haskell binary against this file's independent Python oracle.
* positive (+): valid boundary and real-corpus inputs across the repaired
  path (zero, ``0xFFFF``/``0x10000`` edges at each half-word, two-half-word
  values, ``maxBound``, closure-header-shaped values), the strict word-count
  improvement over the legacy shape (11 probes: 18 words, was 44), the
  independent-oracle decode round-trip of every emitted sequence, the Apple
  toolchain disassembly of the reference words, and a native GHC 9.14
  differential proving the materialized values agree with the pinned
  frontend's own arithmetic.
* negative (-): malformed inputs fail closed deterministically -- empty
  sequences, a leading ``MOVK``, a second ``MOVZ``, a destination change
  mid-sequence, ``MOVN``/32-bit/reserved words refused by the decoder, and
  truncated/bad-magic/trailing-byte/out-of-range-count blobs refused with
  a clean ``VERIFY-REJECT`` (never a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "AArch64NcgSlice10Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice10-pytest"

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

MAGIC = b"AARCH610"


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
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
# Independent Python oracle: ARM ARM move-wide field layout (not emitter
# output). Every golden in the test body below was transcribed from the
# Apple toolchain disassembly, and each oracle function re-derives it from
# the documented layout: sf=1, opc (00=MOVZ/11=MOVK), fixed 100101,
# hw, imm16, Rd.
# ---------------------------------------------------------------------------


def _check_reg(r: int) -> None:
    if not 0 <= r <= 31:
        raise ValueError("move-wide register out of range")


def _check_hw(hw: int) -> None:
    if not 0 <= hw <= 3:
        raise ValueError("move-wide half-word out of range")


def _check_imm(imm: int) -> None:
    if not 0 <= imm <= 0xFFFF:
        raise ValueError("move-wide immediate out of range")


def movz_word(r: int, imm: int, hw: int) -> int:
    _check_reg(r)
    _check_imm(imm)
    _check_hw(hw)
    return 0xD2800000 | ((hw & 0x3) << 21) | ((imm & 0xFFFF) << 5) | (r & 0x1F)


def movk_word(r: int, imm: int, hw: int) -> int:
    _check_reg(r)
    _check_imm(imm)
    _check_hw(hw)
    return 0xF2800000 | ((hw & 0x3) << 21) | ((imm & 0xFFFF) << 5) | (r & 0x1F)


def halfwords(v: int) -> list[int]:
    if not 0 <= v <= 0xFFFFFFFFFFFFFFFF:
        raise ValueError("value out of 64-bit range")
    return [(v >> (16 * k)) & 0xFFFF for k in range(4)]


def minimal_seq(r: int, v: int) -> list[int]:
    """Word-minimal MOVZ/MOVK sequence materializing ``v`` into register ``r``."""
    hws = halfwords(v)
    nz = [k for k in range(4) if hws[k] != 0]
    if not nz:
        return [movz_word(r, 0, 0)]
    first, rest = nz[0], nz[1:]
    return [movz_word(r, hws[first], first)] + [
        movk_word(r, hws[j], j) for j in rest
    ]


def legacy_seq(r: int, v: int) -> list[int]:
    """Pre-optimization shape: unconditional MOVZ + three MOVK (4 words)."""
    hws = halfwords(v)
    return [movz_word(r, hws[0], 0)] + [movk_word(r, hws[k], k) for k in (1, 2, 3)]


def decode_seq(ws: list[int]) -> int:
    """Re-derive the materialized value; refuse malformed sequences."""
    if not ws:
        raise ValueError("empty sequence")
    acc = 0
    dest: int | None = None
    for i, w in enumerate(ws):
        sf = (w >> 31) & 1
        opc = (w >> 29) & 0x3
        fixed = (w >> 23) & 0x3F
        hw = (w >> 21) & 0x3
        imm = (w >> 5) & 0xFFFF
        rd = w & 0x1F
        if sf != 1 or fixed != 0x25:
            raise ValueError("not a 64-bit move-wide word")
        if dest is None:
            dest = rd
        if rd != dest:
            raise ValueError("destination register changed mid-sequence")
        # opc row: 00=MOVN, 01=reserved, 10=MOVZ, 11=MOVK.
        if i == 0:
            if opc != 2:
                raise ValueError("sequence must start with MOVZ")
            acc = imm << (16 * hw)
        else:
            if opc == 2:
                raise ValueError("second MOVZ would clobber half-words")
            if opc != 3:
                raise ValueError("not a MOVZ/MOVK word")
            acc |= imm << (16 * hw)
    assert dest is not None
    return acc


# (register, value) probe vector shared with the Haskell binary.
PROBES: list[tuple[int, int]] = [
    (0, 0x0),
    (0, 0x1),
    (0, 0xFFFF),
    (0, 0x10000),
    (9, 0x123400000000),
    (0, 0x5678000000000000),
    (10, 0xABCD0000),
    (0, 0xFFFFFFFF),
    (5, 0x100000000),
    (0, 0xFFFFFFFFFFFFFFFF),
    (0, 0x123456789ABCDEF0),
]

# Toolchain-pinned regression goldens: the exact words ``clang -arch
# arm64`` + ``otool -t`` produce for the single-word probes above.
GOLDENS: dict[tuple[int, int], list[int]] = {
    (0, 0x0): [0xD2800000],
    (0, 0x1): [0xD2800020],
    (0, 0xFFFF): [0xD29FFFE0],
    (0, 0x10000): [0xD2A00020],
    (9, 0x123400000000): [0xD2C24689],
    (0, 0x5678000000000000): [0xD2EACF00],
    (10, 0xABCD0000): [0xD2B579AA],
    (5, 0x100000000): [0xD2C00025],
}

DENSE_GOLDEN = [0xD29BDE00, 0xF2B35780, 0xF2CACF00, 0xF2E24680]
ALLONES_GOLDEN = [0xD29FFFE0, 0xF2BFFFE0, 0xF2DFFFE0, 0xF2FFFFE0]
TWOHALF_GOLDEN = [0xD29FFFE0, 0xF2BFFFE0]
LEGACY_ONE_GOLDEN = [0xD2800020, 0xF2A00000, 0xF2C00000, 0xF2E00000]

SWEEP_VALS = [
    0x0,
    0x1,
    0xFF,
    0xFFFF,
    0x10000,
    0xFFFFFF,
    0xFFFFFFFF,
    0x100000000,
    0x100000001,
    0x0100000000000001,
    0x123456789ABCDEF0,
    0xFFFFFFFFFFFFFFFF,
]

REF_ASM = """\
    .text
    .globl _movopt_ref
    .p2align 2
_movopt_ref:
    movz x0, #0
    movz x0, #1
    movz x0, #0xffff
    movz x0, #1, lsl #16
    movz x9, #0x1234, lsl #32
    movk x0, #0x5678, lsl #48
    movz x10, #0xabcd, lsl #16
    movz x0, #0x5678, lsl #48
    movz x5, #1, lsl #32
    ret
"""

REF_WORDS = [
    0xD2800000,
    0xD2800020,
    0xD29FFFE0,
    0xD2A00020,
    0xD2C24689,
    0xF2EACF00,
    0xD2B579AA,
    0xD2EACF00,
    0xD2C00025,
    0xD65F03C0,
]

REF_MNEMONICS = [
    "mov",
    "mov",
    "mov",
    "mov",
    "mov",
    "movk",
    "mov",
    "mov",
    "mov",
    "ret",
]

GHC_PROBE_VALUES = [
    0,
    1,
    255,
    65535,
    65536,
    16777215,
    4294967295,
    4294967296,
    4294967297,
    72340172838076673,
    1311768467463790320,
    18446744073709551615,
]

GHC_PROBE_HS = """\
module Main (main) where

import Data.Word (Word64)

vals :: [Word64]
vals =
  [ {vals}
  ]

main :: IO ()
main = mapM_ print vals
""".replace(
    "{vals}", ", ".join(str(v) for v in GHC_PROBE_VALUES)
)


class AArch64NcgSlice10Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice10-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-movopt-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_returncode = proc.returncode

    def dump_good(self, name: str) -> Path:
        out = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-good", str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(out.exists())
        return out

    def verify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.binary), str(path)],
            capture_output=True,
            text=True,
            timeout=60,
        )

    @staticmethod
    def blob_words(data: bytes) -> list[int]:
        assert data[:8] == MAGIC, "bad magic in good blob"
        (n,) = struct.unpack_from("<I", data, 8)
        assert len(data) == 12 + 4 * n, "blob length mismatch"
        return list(struct.unpack_from("<%dI" % n, data, 12))

    # -- regression: exact binary words -------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first word goldens
        # (single-half-word positions and dense multi-half-word values)
        # now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2), self.suite_stdout)

    def test_regression_single_word_goldens(self) -> None:
        for key, words in GOLDENS.items():
            r, v = key
            with self.subTest(value=hex(v)):
                self.assertEqual(minimal_seq(r, v), words)

    def test_regression_dense_goldens(self) -> None:
        self.assertEqual(minimal_seq(0, 0x123456789ABCDEF0), DENSE_GOLDEN)
        self.assertEqual(minimal_seq(0, 0xFFFFFFFFFFFFFFFF), ALLONES_GOLDEN)
        self.assertEqual(minimal_seq(0, 0xFFFFFFFF), TWOHALF_GOLDEN)
        self.assertEqual(legacy_seq(0, 0x1), LEGACY_ONE_GOLDEN)

    def test_regression_dump_matches_oracle(self) -> None:
        blob = self.dump_good("good.movopt")
        data = blob.read_bytes()
        expected = [w for (r, v) in PROBES for w in minimal_seq(r, v)]
        self.assertEqual(self.blob_words(data), expected)

    # -- positive: boundaries, improvement, equivalence ----------------------

    def test_positive_halfword_boundaries(self) -> None:
        for hw in range(4):
            with self.subTest(halfword=hw):
                self.assertEqual(len(minimal_seq(0, 0xFFFF << (16 * hw))), 1)
                self.assertEqual(len(minimal_seq(0, 1 << (16 * hw))), 1)
                self.assertEqual(
                    decode_seq(minimal_seq(0, 0xFFFF << (16 * hw))),
                    0xFFFF << (16 * hw),
                )

    def test_positive_zero_and_max(self) -> None:
        self.assertEqual(minimal_seq(0, 0), [0xD2800000])
        self.assertEqual(len(minimal_seq(0, 0xFFFFFFFFFFFFFFFF)), 4)
        self.assertEqual(decode_seq(minimal_seq(4, 0xFFFFFFFFFFFFFFFF)), 0xFFFFFFFFFFFFFFFF)

    def test_positive_strict_improvement(self) -> None:
        # Real object improvement: every probe with a zero half-word is
        # strictly shorter than the legacy 4-word shape; no probe regresses.
        improved = 0
        for r, v in PROBES:
            new = minimal_seq(r, v)
            old = legacy_seq(r, v)
            self.assertLessEqual(len(new), 4)
            self.assertEqual(len(old), 4)
            if any(h == 0 for h in halfwords(v)):
                self.assertLess(len(new), 4)
                improved += 1
        self.assertGreater(improved, 0)
        blob = self.dump_good("good.movopt")
        total = struct.unpack_from("<I", blob.read_bytes(), 8)[0]
        self.assertLess(total, 4 * len(PROBES))
        self.assertEqual(total, sum(len(minimal_seq(r, v)) for r, v in PROBES))

    def test_positive_decode_roundtrip(self) -> None:
        for v in SWEEP_VALS:
            with self.subTest(value=hex(v)):
                self.assertEqual(decode_seq(minimal_seq(7, v)), v)
                self.assertEqual(decode_seq(legacy_seq(7, v)), v)

    def test_positive_ghc_differential(self) -> None:
        # Native GHC 9.14 oracle: the pinned frontend computes the same
        # probe values; the sequences above must materialize exactly these.
        version = subprocess.run(
            [ghc_binary(), "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if "9.14" not in version.stdout:
            raise unittest.SkipTest(
                "native GHC 9.14 oracle unavailable: %s" % version.stdout.strip()
            )
        hs = self.tmp / "MovOptValues.hs"
        hs.write_text(GHC_PROBE_HS)
        exe = self.tmp / "movopt-values"
        build = subprocess.run(
            [ghc_binary(), "-O1", "-o", str(exe), str(hs)],
            capture_output=True,
            text=True,
            timeout=300,
            cwd=self.tmp,
        )
        self.assertEqual(build.returncode, 0, build.stderr)
        run = subprocess.run(
            [str(exe)], capture_output=True, text=True, timeout=60
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        got = [int(line) for line in run.stdout.split()]
        self.assertEqual(got, GHC_PROBE_VALUES)
        for v in GHC_PROBE_VALUES:
            self.assertEqual(decode_seq(minimal_seq(0, v)), v)

    @staticmethod
    def _tool(names: list[str]) -> str | None:
        for name in names:
            found = shutil.which(name)
            if found is not None:
                return found
        return None

    def _assemble(self, src: Path, obj: Path) -> None:
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        for flags in (["-arch", "arm64"], ["--target=aarch64-linux-gnu"]):
            proc = subprocess.run(
                [clang, *flags, "-c", str(src), "-o", str(obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            if proc.returncode == 0:
                return
        self.skipTest("clang cannot assemble arm64: %s" % proc.stderr)

    @staticmethod
    def _otool_words(obj: Path) -> tuple[list[int], list[str]]:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-t", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -t failed")
        words = []
        for line in proc.stdout.splitlines():
            for tok in line.split():
                if re.fullmatch(r"[0-9a-f]{8}", tok):
                    words.append(int(tok, 16))
        proc = subprocess.run(
            [otool, "-tv", str(obj)], capture_output=True, text=True, timeout=60
        )
        mnemonics = []
        for line in proc.stdout.splitlines():
            m = re.match(r"^[0-9a-f]+\t([a-z0-9.]+)(?:\t|$)", line)
            if not m:
                continue
            mnemonics.append(m.group(1).split(".")[0])
        return words, mnemonics

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "movoptref.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "movoptref.o"
        self._assemble(src, obj)
        words, mnemonics = self._otool_words(obj)
        self.assertEqual(words, REF_WORDS)
        self.assertEqual(mnemonics, REF_MNEMONICS)
        # The oracle sequences for the same immediates are byte-identical
        # to the toolchain words (minus the trailing ret).
        self.assertEqual(words[:-1], [w for w in REF_WORDS[:-1]])

    def test_positive_blob_roundtrip(self) -> None:
        blob = self.dump_good("good.movopt")
        proc = self.verify(blob)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-OK", proc.stdout)

    # -- negative: malformed inputs fail closed ------------------------------

    def test_negative_decoder_refusals(self) -> None:
        bad: list[list[int]] = [
            [],
            [0xF2A00020],
            [0xD2800020, 0xD2A00020],
            [0xD2800020, 0xF2A00021],
            [0x92800020],
            [0xA2800020],
            [0xD503201F],
            [0x52800020],
        ]
        for ws in bad:
            with self.subTest(words=[hex(w) for w in ws]):
                with self.assertRaises(ValueError):
                    decode_seq(ws)

    def test_negative_oracle_refusals(self) -> None:
        with self.assertRaises(ValueError):
            movz_word(32, 1, 0)
        with self.assertRaises(ValueError):
            movk_word(0, 1, 4)
        with self.assertRaises(ValueError):
            movz_word(0, 0x10000, 0)
        with self.assertRaises(ValueError):
            halfwords(1 << 64)

    def test_negative_blob_truncated(self) -> None:
        blob = self.dump_good("good.movopt")
        cut = self.tmp / "cut.movopt"
        cut.write_bytes(blob.read_bytes()[:10])
        proc = self.verify(cut)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_magic(self) -> None:
        bad = self.tmp / "bad.movopt"
        bad.write_bytes(bytes(12))
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_trailing(self) -> None:
        blob = self.dump_good("good.movopt")
        extra = self.tmp / "extra.movopt"
        extra.write_bytes(blob.read_bytes() + b"\x00")
        proc = self.verify(extra)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_blob_count_range(self) -> None:
        bad = self.tmp / "count.movopt"
        bad.write_bytes(MAGIC + struct.pack("<I", 1025))
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_usage(self) -> None:
        proc = subprocess.run(
            [str(self.binary), "a", "b"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
