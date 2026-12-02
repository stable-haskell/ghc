#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the BCOv2 pipeline.

Covers ``native-hs/codegen/BcoV2*.hs`` (AST, canonical codec, verifier,
interpreter, bundle linker, ``ghc-bcov2`` driver, file-boundary oracle)
and ``native-hs/codegen/MstgToBcoV2*.hs`` (STG/MSTG lowering, move resolver):

* regression: the exact strict-clean failures caught during this slice
  (``-Widentities`` in ``BcoV2Ast``/``MstgCodec``, ``-Wredundant-constraints``
  in ``BcoV2Codec``) now build green, and the live ``bcov2-check`` suite
  reports 650+ passing assertions with 0 failures.
* positive (+): valid boxed/unboxed/multi-module programs compile
  end-to-end through the shipping path, artifacts decode and re-encode to
  byte identity, the canonical header/section layout matches this file's
  independent ``struct`` oracle, and repeated compilation is deterministic.
* negative (-): corrupt, out-of-range, bad-version, bad-magic, truncated and
  trailing-byte artifacts fail closed deterministically (``DECODE-REJECT``
  on stderr, exit 1, never a crash or silent acceptance), and the CLIs
  refuse unknown flags.
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "bco-v2-triad"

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

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

API_PKGS = PURE_PKGS + [
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "ghc",
    "-package", "ghc-boot",
]

MAGIC = bytes([0x42, 0x43, 0x4F, 0x56, 0x32, 0x00, 0x01, 0x00])
SECTION_TAGS = [1, 2, 3, 4, 5, 6]
# Transcribed from BcoV2Codec: featWide64|featForeign|featSwitch|
# featDebug|featRecGroup, primop/rts ABI version 1.
KNOWN_FEATURES = 0x01 | 0x02 | 0x04 | 0x08 | 0x10
ABI_VERSION = 1

PAP_SRC = """{-# LANGUAGE MagicHash #-}
module PapT where
import GHC.Exts
add3 :: Int -> Int -> Int -> Int
add3 a b c = a + b + c
tExact :: Int
tExact = add3 1 2 3
fibI :: Int -> Int
fibI 0 = 0
fibI 1 = 1
fibI n = fibI (n - 1) + fibI (n - 2)
"""

WORD_SRC = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WordT where
import GHC.Exts
wsum :: Word# -> Word# -> Word#
wsum a b = plusWord# a b
wqr :: Word# -> Word#
wqr w = case quotRemWord# w 7## of (# q, _ #) -> q
"""

LIB_SRC = "module TriadLib where\nlibVal :: Int\nlibVal = 40\n"
MID_SRC = "module TriadMid where\nimport TriadLib (libVal)\nmidVal :: Int\nmidVal = libVal + 1\n"


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def ghc_libdir(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--print-libdir"], capture_output=True, text=True, timeout=60
    )
    if proc.returncode != 0:
        raise unittest.SkipTest("ghc --print-libdir failed")
    return proc.stdout.strip()


def build_binary(name: str, main_mod: str, src: str, pkgs: list[str]) -> Path:
    ghc = ghc_binary()
    # A bare system ghc may not expose every package this binary needs
    # (the GHC-API toolchain only ships with the pinned oracle).
    probe = subprocess.run(
        [ghc, "--make", "-fno-code", *pkgs,
         "-inative-hs/codegen", "-inative-hs/mstg", "-inative-hs/jstg",
         str(CODEGEN / "BcoV2Ast.hs")],
        cwd=ROOT, capture_output=True, text=True, timeout=300,
    )
    if probe.returncode != 0 and "not found" in probe.stderr:
        raise unittest.SkipTest("toolchain packages unavailable: %s" % probe.stderr)
    bindir = BUILD_ROOT / "bin"
    # Object dirs are split by package set: dependency objects are shared
    # between the two GHC-API binaries, while the pure driver builds alone.
    objdir = BUILD_ROOT / ("obj-pure" if pkgs == PURE_PKGS else "obj-api")
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / name
    cmd = [
        ghc, "--make", *STRICT_FLAGS, "-threaded", "-rtsopts",
        *pkgs,
        "-inative-hs/codegen", "-inative-hs/mstg", "-inative-hs/jstg",
        "-main-is", main_mod, str(CODEGEN / src),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=1200)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build of %s failed:\n%s\n%s"
            % (src, proc.stdout, proc.stderr)
        )
    return binary


def parse_artifact(data: bytes) -> dict:
    """Independent ``struct`` oracle for the canonical container layout."""
    assert data[:8] == MAGIC, "bad magic: %r" % data[:8]
    (major,) = struct.unpack_from(">H", data, 8)
    (minor,) = struct.unpack_from(">H", data, 10)
    assert (major, minor) == (2, 0), "bad version %d.%d" % (major, minor)
    (features,) = struct.unpack_from(">I", data, 12)
    assert features & ~KNOWN_FEATURES == 0, "unknown feature bits: %#x" % features
    pos = 16
    (bits,) = struct.unpack_from(">H", data, pos)
    pos += 2
    assert bits in (32, 64), "bad profile word bits: %d" % bits
    (name_len,) = struct.unpack_from(">I", data, pos)
    pos += 4
    name = data[pos:pos + name_len]
    pos += name_len
    assert len(name) == name_len, "truncated profile name"
    (prim_abi,) = struct.unpack_from(">I", data, pos)
    pos += 4
    (rts_abi,) = struct.unpack_from(">I", data, pos)
    pos += 4
    (n_secs,) = struct.unpack_from(">I", data, pos)
    pos += 4
    assert n_secs == 6, "section count must be 6, got %d" % n_secs
    dirs = []
    for _ in range(n_secs):
        (tag,) = struct.unpack_from(">H", data, pos)
        (off,) = struct.unpack_from(">I", data, pos + 2)
        (length,) = struct.unpack_from(">I", data, pos + 6)
        pos += 10
        dirs.append((tag, off, length))
    assert [t for (t, _, _) in dirs] == SECTION_TAGS, "bad section order: %r" % dirs
    total = len(data)
    for (tag, off, length) in dirs:
        assert 0 <= off and 0 <= length and off + length <= total, \
            "section %d out of bounds" % tag
    offs = [off for (_, off, _) in dirs]
    assert offs == sorted(offs), "sections out of order"
    ends = [off + length for (_, off, length) in dirs]
    assert all(e <= o for (e, o) in zip(ends, offs[1:])), "overlapping sections"
    assert ends[-1] == total, "trailing bytes after last section"
    assert pos == offs[0], "directory size mismatch"
    return {
        "features": features, "bits": bits, "name": name,
        "prim_abi": prim_abi, "rts_abi": rts_abi, "dirs": dirs,
    }


class BcoV2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="bco-v2-triad-"))
        cls.ghc = ghc_binary()
        cls.libdir = ghc_libdir(cls.ghc)
        cls.ghc_bcov2 = build_binary("ghc-bcov2", "BcoV2Main", "BcoV2Main.hs", API_PKGS)
        cls.file_verify = build_binary(
            "bcov2-file-verify", "BcoV2FileVerify", "BcoV2FileVerify.hs", PURE_PKGS
        )
        cls.check = build_binary("bcov2-check", "Main", "BcoV2Check.hs", API_PKGS)
        proc = subprocess.run(
            [str(cls.check), "--ghc", cls.ghc, "--ghc-libdir", cls.libdir,
             "+RTS", "-M2G", "-RTS"],
            capture_output=True, text=True, timeout=1500,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_stderr = proc.stderr
        cls.suite_returncode = proc.returncode
        cls.work = cls.tmp / "work"
        cls.work.mkdir(parents=True, exist_ok=True)
        (cls.tmp / "PapT.hs").write_text(PAP_SRC)
        (cls.tmp / "WordT.hs").write_text(WORD_SRC)
        (cls.tmp / "TriadLib.hs").write_text(LIB_SRC)
        (cls.tmp / "TriadMid.hs").write_text(MID_SRC)
        cls.pap = cls.compile_module("PapT.hs")
        cls.pap_bytes = cls.pap.read_bytes()
        reparsed = cls.compile_module("PapT.hs", out="PapT2.bcov2")
        assert reparsed.read_bytes() == cls.pap_bytes, "recompile not deterministic"
        cls.word = cls.compile_module("WordT.hs")
        cls.lib = cls.compile_module("TriadLib.hs")
        cls.mid = cls.compile_module("TriadMid.hs")

    @classmethod
    def compile_module(cls, name: str, out: str | None = None) -> Path:
        target = cls.tmp / (out or (Path(name).stem + ".bcov2"))
        cmd = [str(cls.ghc_bcov2), "--ghc-libdir", cls.libdir,
               "--workdir", str(cls.work), "--out", str(target),
               str(cls.tmp / name)]
        proc = subprocess.run(cmd, capture_output=True, text=True, timeout=600)
        assert proc.returncode == 0, "ghc-bcov2 failed on %s:\n%s\n%s" % (
            name, proc.stdout, proc.stderr)
        assert target.exists(), "no artifact for %s" % name
        # The driver must name the requested target module (not a
        # dependency pulled in for the import): this pins the
        # co-located-import fix against writing the wrong artifact.
        stem = Path(name).stem
        assert ("module %s " % stem) in proc.stdout, \
            "driver did not emit target module %s:\n%s" % (stem, proc.stdout)
        return target

    def verify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.file_verify), str(path)],
            capture_output=True, text=True, timeout=120,
        )

    def mutate(self, name: str, fn) -> Path:
        raw = bytearray(self.pap_bytes)
        fn(raw)
        out = self.tmp / name
        out.write_bytes(bytes(raw))
        return out

    # -- regression: exact failing-first defects ---------------------------

    def test_regression_strict_binaries_built(self) -> None:
        # The failing-first defects of this slice: -Widentities in
        # BcoV2Ast/MstgCodec and -Wredundant-constraints in BcoV2Codec
        # broke the strict build. All three binaries link, so the strict
        # build is green.
        for binary in (self.ghc_bcov2, self.file_verify, self.check):
            self.assertTrue(binary.exists(), "missing binary %s" % binary)

    def test_regression_identity_spellings_pinned(self) -> None:
        # The exact repaired lines: no identity fromIntegral remains.
        ast = (CODEGEN / "BcoV2Ast.hs").read_text()
        self.assertIn('checkIdx "constant" c nConsts', ast)
        self.assertNotIn("fromIntegral c) nConsts", ast)
        interp = (CODEGEN / "BcoV2Interp.hs").read_text()
        self.assertIn("constValue (CWord _ w) = Right (IW w)", interp)
        codec = (CODEGEN / "BcoV2Codec.hs").read_text()
        self.assertIn(
            "checkZero :: (Eq a, Show a) => String -> a -> a -> Either String ()",
            codec,
        )
        mstg = (ROOT / "native-hs" / "mstg" / "MstgCodec.hs").read_text()
        self.assertIn("encodeMaybe SInt (miOrdinal ident)", mstg)

    def test_regression_suite_passes(self) -> None:
        # The live 650+ assertion suite passes with 0 failures.
        self.assertEqual(self.suite_returncode, 0, self.suite_stderr[-4000:])
        m = re.search(
            r"bcov2-check: PASS (\d+) FAIL (\d+) ASSERTS (\d+)", self.suite_stdout
        )
        self.assertIsNotNone(m, self.suite_stdout[-2000:])
        assert m is not None
        passed, failed, total = int(m.group(1)), int(m.group(2)), int(m.group(3))
        self.assertEqual(failed, 0, self.suite_stdout[-2000:])
        self.assertGreaterEqual(passed, 650)
        self.assertEqual(passed + failed, total)

    def test_regression_roundtrip_byte_identity(self) -> None:
        # Encode-twice byte identity through the shipping driver.
        proc = self.verify(self.pap)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("ROUNDTRIP-OK", proc.stdout)

    # -- positive (+): valid boundary and real-corpus inputs ---------------

    def test_positive_header_oracle(self) -> None:
        info = parse_artifact(self.pap_bytes)
        self.assertEqual(info["bits"], 64)
        self.assertEqual(info["prim_abi"], ABI_VERSION)
        self.assertEqual(info["rts_abi"], ABI_VERSION)

    def test_positive_unboxed_module(self) -> None:
        proc = self.verify(self.word)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("ROUNDTRIP-OK", proc.stdout)
        parse_artifact(self.word.read_bytes())

    def test_positive_multi_module_bundle_case(self) -> None:
        # Two-module real-corpus shape: library plus importer both
        # compile and decode through the shipping path.
        for path in (self.lib, self.mid):
            proc = self.verify(path)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("ROUNDTRIP-OK", proc.stdout)

    def test_positive_deterministic_bytes(self) -> None:
        # Repeated compilation is byte-identical (setUpClass already
        # compiled PapT twice and compared).
        self.assertEqual(len(self.pap_bytes), len((self.tmp / "PapT2.bcov2").read_bytes()))

    def test_positive_suite_runs_fixtures(self) -> None:
        # The live suite compiled and differentially executed its
        # end-to-end fixture corpus (fib, tail-sum, join loops, PAPs,
        # thunks, primops, ADTs, bundle linking).
        m = re.search(r"compiling (\d+) fixture sources", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout[-2000:])
        assert m is not None
        self.assertGreaterEqual(int(m.group(1)), 20)

    # -- negative (-): corrupt inputs fail closed --------------------------

    def assert_rejects(self, path: Path, fragment: str) -> None:
        proc = self.verify(path)
        self.assertNotEqual(proc.returncode, 0, "accepted corrupt %s" % path.name)
        self.assertIn("DECODE-REJECT", proc.stderr, path.name)
        self.assertIn(fragment, proc.stderr, path.name)

    def test_negative_bad_magic(self) -> None:
        out = self.mutate("badmagic.bcov2", lambda b: b.__setitem__(0, b[0] ^ 0xFF))
        self.assert_rejects(out, "bad magic")

    def test_negative_bad_version(self) -> None:
        out = self.mutate("badver.bcov2", lambda b: b.__setitem__(8, 3))
        self.assert_rejects(out, "unsupported format version")

    def test_negative_truncated(self) -> None:
        out = self.tmp / "trunc.bcov2"
        out.write_bytes(self.pap_bytes[: len(self.pap_bytes) // 2])
        proc = self.verify(out)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("DECODE-REJECT", proc.stderr)

    def test_negative_trailing_bytes(self) -> None:
        out = self.tmp / "trailing.bcov2"
        out.write_bytes(self.pap_bytes + b"\x00\x01\x02")
        self.assert_rejects(out, "trailing bytes")

    def test_negative_empty(self) -> None:
        out = self.tmp / "empty.bcov2"
        out.write_bytes(b"")
        self.assert_rejects(out, "truncated artifact")

    def test_negative_unknown_feature_bits(self) -> None:
        def flip(b: bytearray) -> None:
            (v,) = struct.unpack_from(">I", bytes(b), 12)
            struct.pack_into(">I", b, 12, v | 0x80000000)

        out = self.mutate("badfeat.bcov2", flip)
        self.assert_rejects(out, "unknown feature bits")

    def test_negative_section_out_of_bounds(self) -> None:
        info = parse_artifact(self.pap_bytes)
        header_end = info["dirs"][0][1]
        # Directory entry 0 starts 60 bytes before the header end;
        # tag(2) + offset(4) precede the length(4) field.
        entry0_len = header_end - 6 * 10 + 2 + 4

        def blowup(b: bytearray) -> None:
            struct.pack_into(">I", b, entry0_len, 0xFFFFFFFF)

        out = self.mutate("badoob.bcov2", blowup)
        self.assert_rejects(out, "section out of bounds")

    def test_negative_missing_sibling_import(self) -> None:
        # An importer compiled where its library is absent fails closed:
        # no partial artifact, and the missing module is named.
        lonely = self.tmp / "lonely"
        lonely.mkdir(exist_ok=True)
        (lonely / "TriadMid.hs").write_text(MID_SRC)
        target = lonely / "TriadMid.bcov2"
        proc = subprocess.run(
            [str(self.ghc_bcov2), "--ghc-libdir", self.libdir,
             "--workdir", str(lonely / "work"), "--out", str(target),
             str(lonely / "TriadMid.hs")],
            capture_output=True, text=True, timeout=600,
        )
        self.assertNotEqual(proc.returncode, 0, proc.stdout)
        self.assertIn("Could not find module", proc.stderr)
        self.assertFalse(target.exists(), "partial artifact emitted")

    def test_negative_cli_refuses_unknown_flag(self) -> None:
        proc = subprocess.run(
            [str(self.ghc_bcov2), "--nope"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        proc2 = subprocess.run(
            [str(self.file_verify)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(proc2.returncode, 0)


if __name__ == "__main__":
    unittest.main()

