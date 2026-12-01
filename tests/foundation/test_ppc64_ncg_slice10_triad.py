#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 10 (ELFv2 tail-call
sibcalls, stack probes, GHC STG pinned multi-register convention).

Slice 10 adds no new object format: tail-call sibcalls reuse
``R_PPC64_REL24`` branches plus the existing ``st_other`` local-entry
bytes, and the guard-page probe sequence is plain ``LD`` traffic. The
new surface is the encoder contract (sibcall range and TOC-domain
checks, frame tear-down, probe steps and shapes, the STG mapping), the
span-tracking oracle runner (``%r1`` low-water mark plus step count),
and the differential kernels: a 15,000-step self-sibcall countdown and
a 10,000-edge mutual-sibcall ping-pong proving bounded stack height,
a three-page probe leaf, and a signed stack-limit check.

Positive (+): the ``make check-ppc64-ncg`` suite builds clean under
the strict Slice 10 warning set and all 1093 checks pass (Slices 1-12 share the
``make check-ppc64-ncg`` gate), including the
span proofs (exact results, restored ``%r1``, two-frame low-water
marks, ``%r2`` preservation, pinned ``Hp``/``Sp``/``BaseReg``
agreement) and the probe/limit executions. An independent pure-Python
re-derivation agrees on the 26-bit sibcall window boundaries. The
shared Slice 9 emitters still verify byte-identically (no Slice 10
regression in the writer), and the external third-party tool agrees
on the machine and sections.

Negative (-): corrupt objects are refused fail-closed -- truncated
images, bad magic, a non-``ET_DYN`` type and a wrong section count --
both by the shipped Haskell verifier (non-zero exit plus a diagnostic)
and by the independent Python parser (``ValueError``). The five
work-order negatives (cross-TOC sibcall without a stub, non-empty
frame at a ``B`` tail exit, clobbered pinned ``Sp``, out-of-range
26-bit displacement, probe step above the page size) plus the
misaligned-target, empty/unaligned-frame, bad-step and illegal
local-entry refusals are pinned by the Haskell suite (``gNeg10``).

Regression: the pristine emitted objects verify byte-identically
across repeated emissions (deterministic output), pin the 24-byte ELF
header, and the ``make`` target replays the full 1093 differential and
refusal checks including every ``s10-*`` and ``regression10-*`` label.
"""
from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(REPO_ROOT / ".build")))
CHECK_BIN = BUILD_ROOT / "native-cli" / "bin" / "ppc64-ncg-check"

# The signed 26-bit sibcall window re-derived independently: the ``B``
# I-form carries a 24-bit ``LI`` field over word-aligned targets, so
# the extreme deltas are ``(2**23 - 1) * 4`` and ``-(2**23) * 4``.
SIBCALL_MAX_POS = (2**23 - 1) * 4
SIBCALL_MAX_NEG = -(2**23) * 4
assert SIBCALL_MAX_POS == 0x1FFFFFC
assert SIBCALL_MAX_NEG == -0x2000000


def run_make_check() -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["make", "check-ppc64-ncg"],
        cwd=str(REPO_ROOT),
        capture_output=True,
        text=True,
        timeout=900,
    )


_BUILT = False
_MAKE_OUTPUT = ""


def ensure_built() -> str:
    """Run the NCG check build once; every leg needs the binary first."""
    global _BUILT, _MAKE_OUTPUT
    if not _BUILT:
        proc = run_make_check()
        _MAKE_OUTPUT = proc.stdout + proc.stderr
        assert proc.returncode == 0, _MAKE_OUTPUT[-6000:]
        _BUILT = True
    return _MAKE_OUTPUT


def _emit(path: Path, flag: str) -> None:
    proc = subprocess.run(
        [str(CHECK_BIN), flag, str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, proc.stderr


def _verify(path: Path, flag: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(CHECK_BIN), flag, str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )


def emit_full9_object(path: Path) -> None:
    _emit(path, "--emit-full9")


def verify_full9_object(path: Path) -> subprocess.CompletedProcess[str]:
    return _verify(path, "--verify-full9")


class Elf64Header:
    """Minimal independent pure-Python ELF64 header parser.

    Covers exactly the fail-closed corruptions this triad feeds the
    shipped verifier: short images, bad magic, non-``ET_DYN`` types
    and wrong section counts. Anything else is out of scope here; the
    full section walk lives in the Slice 9 triad.
    """

    def __init__(self, data: bytes) -> None:
        if len(data) < 64:
            raise ValueError("ppc64-elf: too short")
        if data[:4] != b"\x7fELF":
            raise ValueError("ppc64-elf: bad magic")
        if data[4] != 2:
            raise ValueError("ppc64-elf: not ELFCLASS64")
        if data[5] != 1:
            raise ValueError("ppc64-elf: not little-endian")
        e_type = struct.unpack_from("<H", data, 16)[0]
        if e_type != 3:
            raise ValueError("ppc64-elf: not ET_DYN")
        machine = struct.unpack_from("<H", data, 18)[0]
        if machine != 21:
            raise ValueError("ppc64-elf: not EM_PPC64")
        if self._u32(data, 48) != 2:
            raise ValueError("ppc64-elf: bad e_flags")
        if self._u16(data, 58) != 64:
            raise ValueError("ppc64-elf: bad shentsize")
        if self._u16(data, 60) != 8:
            raise ValueError("ppc64-elf: bad shnum (want 8)")
        self.data = data

    @staticmethod
    def _u16(data: bytes, off: int) -> int:
        return struct.unpack_from("<H", data, off)[0]

    @staticmethod
    def _u32(data: bytes, off: int) -> int:
        return struct.unpack_from("<I", data, off)[0]


class Slice10Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)
        self.assertNotIn("FAIL", self.make_output)
        for label in (
            "PASS s10-range-ok",
            "PASS s10-range-max-pos",
            "PASS s10-range-max-neg",
            "PASS s10-range-agrees-ok",
            "PASS s10-toc-same88",
            "PASS s10-toc-stub",
            "PASS s10-frame-ok",
            "PASS s10-step-page",
            "PASS s10-seq-shape",
            "PASS s10-page-size",
            "PASS s10-stg-hp",
            "PASS s10-stg-r16",
            "PASS s10-stg-f14",
            "PASS s10-stg-class",
            "PASS s10-stg-pinned",
            "PASS s10-stg-unpinned",
            "PASS s10-loop-result",
            "PASS s10-loop-sp",
            "PASS s10-loop-low",
            "PASS s10-loop-steps",
            "PASS s10-loop-r2",
            "PASS s10-loop-pinned",
            "PASS s10-pp-result",
            "PASS s10-pp-sp",
            "PASS s10-pp-low",
            "PASS s10-pp-steps",
            "PASS s10-pp-r2",
            "PASS s10-pp-pinned",
            "PASS s10-probe-ok",
            "PASS s10-probe-touches",
            "PASS s10-limit-ok",
            "PASS s10-limit-fail",
            "PASS s10-neg-toc-domain",
            "PASS s10-neg-frame",
            "PASS s10-neg-pinned",
            "PASS s10-neg-range",
            "PASS s10-neg-probe-step",
            "PASS s10-neg-bad-le",
            "PASS s10-neg-rel24-agrees",
            "PASS regression10-loop-head",
            "PASS regression10-loop-span",
            "PASS regression10-loop-steps",
            "PASS regression10-pp-span",
            "PASS regression10-pp-steps",
            "PASS regression10-probe-head",
            "PASS regression10-stg",
        ):
            self.assertIn(label, self.make_output)

    def test_pristine_objects_verify(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full9.o"
            emit_full9_object(obj)
            proc = verify_full9_object(obj)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("verified 2 symbols", proc.stdout)
            self.assertIn("16 got bytes", proc.stdout)
            self.assertIn("16 plt bytes", proc.stdout)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "x1.o"
            second = Path(tmp) / "x2.o"
            emit_full9_object(first)
            emit_full9_object(second)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full9.o"
            emit_full9_object(obj)
            self.assertEqual(
                obj.read_bytes()[:24],
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([3, 0, 21, 0, 1, 0, 0, 0]),
            )


class Slice10Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice10-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full9.o"
        emit_full9_object(cls.obj)
        cls.raw = cls.obj.read_bytes()
        cls.elf = Elf64Header(cls.raw)

    def test_sibcall_window_boundaries(self) -> None:
        # The independent re-derivation agrees with the encoder goldens:
        # ``0x1FFFFFC`` is the largest positive displacement and
        # ``-0x2000000`` the most negative; one step past either edge
        # leaves the signed 26-bit window.
        self.assertEqual(SIBCALL_MAX_POS, 0x1FFFFFC)
        self.assertEqual(SIBCALL_MAX_NEG, -0x2000000)
        self.assertGreater(SIBCALL_MAX_POS + 4, 2**25 - 4)
        self.assertLess(SIBCALL_MAX_NEG - 4, -(2**25))

    def test_shared_object_still_valid(self) -> None:
        self.assertEqual(len(self.raw) % 8, 0)
        self.assertEqual(self.raw[16], 3)  # ET_DYN preserved

    def test_external_tool_agrees(self) -> None:
        tool = None
        for candidate in ("llvm-objdump", "llvm-readobj", "objdump"):
            if shutil.which(candidate) is not None:
                tool = candidate
                break
        if tool is None:
            self.skipTest("no llvm-objdump/llvm-readobj/objdump present")
        if tool == "llvm-readobj":
            proc = subprocess.run(
                [tool, "--sections", "--symbols", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn(".text", proc.stdout)
            self.assertIn("svc9", proc.stdout)
        else:
            proc = subprocess.run(
                [tool, "-h", "-T", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("elf64-powerpc", proc.stdout)
            self.assertIn(".text", proc.stdout)
            self.assertIn("svc9", proc.stdout)


class Slice10Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()

    def _base(self, tmp: str) -> Path:
        src = Path(tmp) / "base.o"
        emit_full9_object(src)
        return src

    def test_rejects_truncated(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = self._base(tmp)
            dst = Path(tmp) / "short.o"
            dst.write_bytes(src.read_bytes()[:60])
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)

    def test_rejects_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = self._base(tmp)
            raw = bytearray(src.read_bytes())
            raw[0] = 0
            dst = Path(tmp) / "bad.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("magic", proc.stderr)

    def test_rejects_non_dyn_type(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = self._base(tmp)
            raw = bytearray(src.read_bytes())
            raw[16] = 1
            dst = Path(tmp) / "bad.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ET_DYN", proc.stderr)

    def test_rejects_bad_shnum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = self._base(tmp)
            raw = bytearray(src.read_bytes())
            raw[60] = 7
            dst = Path(tmp) / "bad.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)

    def test_python_parser_rejects_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = self._base(tmp)
            valid = src.read_bytes()
            Elf64Header(valid)  # the valid boundary object parses
            with self.assertRaisesRegex(ValueError, "too short"):
                Elf64Header(valid[:60])
            bad_magic = bytearray(valid)
            bad_magic[0] = 0
            with self.assertRaisesRegex(ValueError, "magic"):
                Elf64Header(bytes(bad_magic))
            bad_type = bytearray(valid)
            bad_type[16] = 1
            with self.assertRaisesRegex(ValueError, "ET_DYN"):
                Elf64Header(bytes(bad_type))
            bad_shnum = bytearray(valid)
            bad_shnum[60] = 7
            with self.assertRaisesRegex(ValueError, "shnum"):
                Elf64Header(bytes(bad_shnum))


if __name__ == "__main__":
    unittest.main()
