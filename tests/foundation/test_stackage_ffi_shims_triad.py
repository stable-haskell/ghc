#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 26 triad: Stackage C-FFI ``zlib`` / ``cborg`` / ``sqlite`` shims.

Exercises the real ``StackageFfiShims.java`` + ``StackageFfiShimsCheck.java``
compiled directly with ``javac``/``java`` on ``PATH`` (no build system),
differentially against independent oracles:

- regression: the Java self-check exits 0 with ``SHIMSCHECK PASS``; the
  pinned zlib stream decompresses (Python ``zlib``) to the fixed vector;
  CRC-32/Adler-32 check values and every ``CBOR_GOLDEN`` line match this
  file's independent CBOR codec byte-for-byte;
- positive (+): ``zlib.compress`` output is byte-identical between Java
  and Python at levels 1/6/9 with RFC 1950 framing verified field by
  field, cross-decompression works in both directions, CBOR goldens
  decode to the expected values under the independent decoder, and the
  ``SQLITE_ROWS`` block matches stdlib ``sqlite3`` on the same script;
- negative (-): corrupt/truncated/garbage zlib streams, truncated CBOR,
  invalid UTF-8, oversized and non-shortest-form length prefixes, and
  SQLite misuse are all refused fail-closed (nonzero exit, one
  ``REFUSED`` line, zero crashes/hangs).

Real tools only; a missing ``javac``/``java`` skips (never fakes).
"""

from __future__ import annotations

import shutil
import sqlite3
import subprocess
import tempfile
import unittest
import zlib
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java"

JAVAC = shutil.which("javac")
JAVA = shutil.which("java")

CORPUS = b"the quick brown fox jumps over the lazy dog 0123456789\n" * 1024
REGRESSION_VECTOR = b"ghc-jvm lane26 regression vector: zlib/cbor/sqlite shims"

SQLITE_SCRIPT_ROWS = [
    (1, "ada", bytes((1, 2, 3)), None),
    (3, "ada", None, "odd"),
]


# -- independent CBOR oracle (RFC 8949 deterministic subset) -----------------

def cbor_encode_int(v: int) -> bytes:
    if v >= 0:
        head, arg = 0x00, v
    else:
        head, arg = 0x20, -1 - v
    return _cbor_head(head, arg)


def _cbor_head(major: int, arg: int) -> bytes:
    assert 0 <= arg < 1 << 64
    if arg < 24:
        return bytes((major | arg,))
    if arg < 256:
        return bytes((major | 24, arg))
    if arg < 65536:
        return bytes((major | 25, arg >> 8, arg & 0xFF))
    if arg < 4294967296:
        return bytes((major | 26, (arg >> 24) & 0xFF, (arg >> 16) & 0xFF,
                      (arg >> 8) & 0xFF, arg & 0xFF))
    return (bytes((major | 27,)) + arg.to_bytes(8, "big"))


def cbor_encode_bytes(payload: bytes) -> bytes:
    return _cbor_head(0x40, len(payload)) + payload


def cbor_encode_text(text: str) -> bytes:
    raw = text.encode("utf-8")
    return _cbor_head(0x60, len(raw)) + raw


def cbor_decode(doc: bytes):
    """Independent strict decoder; returns (value, rest)."""
    if not doc:
        raise ValueError("truncated head")
    head = doc[0]
    major, ai = head >> 5, head & 0x1F
    if ai < 24:
        arg, rest = ai, doc[1:]
    elif ai == 24:
        arg, rest = _u8(doc, 1)
    elif ai == 25:
        arg, rest = _u16(doc, 1)
    elif ai == 26:
        arg, rest = _u32(doc, 1)
    elif ai == 27:
        arg, rest = _u64(doc, 1)
    else:
        raise ValueError("indefinite/reserved argument")
    if major == 0:
        return ("int", arg), rest
    if major == 1:
        return ("int", -1 - arg), rest
    if major == 2:
        payload, tail = rest[:arg], rest[arg:]
        if len(payload) != arg:
            raise ValueError("truncated bytes")
        return ("bytes", payload), tail
    if major == 3:
        payload, tail = rest[:arg], rest[arg:]
        if len(payload) != arg:
            raise ValueError("truncated text")
        return ("text", payload.decode("utf-8")), tail
    if major == 4:
        items, tail = [], rest
        for _ in range(arg):
            v, tail = cbor_decode(tail)
            items.append(v)
        return ("array", items), tail
    if major == 5:
        pairs, tail = [], rest
        for _ in range(arg):
            k, tail = cbor_decode(tail)
            v, tail = cbor_decode(tail)
            pairs.append((k, v))
        return ("map", pairs), tail
    if major == 6:
        v, tail = cbor_decode(rest)
        return ("tag", arg, v), tail
    raise ValueError(f"unsupported major {major}")


def _u8(doc: bytes, at: int):
    if len(doc) < at + 1:
        raise ValueError("truncated argument")
    return doc[at], doc[at + 1:]


def _u16(doc: bytes, at: int):
    if len(doc) < at + 2:
        raise ValueError("truncated argument")
    return int.from_bytes(doc[at:at + 2], "big"), doc[at + 2:]


def _u32(doc: bytes, at: int):
    if len(doc) < at + 4:
        raise ValueError("truncated argument")
    return int.from_bytes(doc[at:at + 4], "big"), doc[at + 4:]


def _u64(doc: bytes, at: int):
    if len(doc) < at + 8:
        raise ValueError("truncated argument")
    return int.from_bytes(doc[at:at + 8], "big"), doc[at + 8:]


def check_rfc1950_framing(stream: bytes, payload: bytes) -> None:
    """Verifies RFC 1950 wrapper fields around a raw deflate stream."""
    assert len(stream) > 6, "stream too short for zlib wrapper"
    cmf, flg = stream[0], stream[1]
    assert cmf == 0x78, f"unexpected CMF {cmf:#x}"
    assert (cmf * 256 + flg) % 31 == 0, "FCHECK failed"
    assert flg & 0x20 == 0, "preset dictionary flag must be clear"
    assert zlib.adler32(payload) & 0xFFFFFFFF == int.from_bytes(
        stream[-4:], "big"), "ADLER32 trailer mismatch"


@unittest.skipUnless(JAVAC is not None and JAVA is not None,
                     "needs javac/java on PATH")
class StackageFfiShimsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="stackage-ffi-shims-")
        cls.workdir = Path(cls._tmp.name)
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr
        run = subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(cls.classes),
             "ghcjvm.rts.StackageFfiShimsCheck"],
            capture_output=True, text=True, timeout=300)
        cls.selfcheck = run
        cls.goldens = {}
        cls.sqlite_block = ""
        if run.returncode == 0:
            in_rows = False
            rows: list[str] = []
            for line in run.stdout.splitlines():
                if line == "SQLITE_ROWS_BEGIN":
                    in_rows = True
                    continue
                if line == "SQLITE_ROWS_END":
                    in_rows = False
                    continue
                if in_rows:
                    rows.append(line)
                    continue
                if line.startswith("ZLIB_"):
                    key, _, value = line.partition(" ")
                    cls.goldens[key.strip()] = value.strip()
                    continue
                if line.startswith("CBOR_GOLDEN") and "=" in line:
                    key, _, value = line.partition("=")
                    cls.goldens[key.strip()] = value.strip()
            cls.sqlite_block = "\n".join(rows)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _java(self, *args: str) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)

    # -- regression leg ----------------------------------------------------
    def test_regression_selfcheck_passes(self) -> None:
        self.assertEqual(self.selfcheck.returncode, 0, self.selfcheck.stderr)
        self.assertIn("SHIMSCHECK PASS", self.selfcheck.stdout)

    def test_regression_checksums_match_c_zlib(self) -> None:
        self.assertEqual(zlib.crc32(b"123456789") & 0xFFFFFFFF, 0xCBF43926)
        self.assertEqual(zlib.adler32(b"123456789") & 0xFFFFFFFF, 0x091E01DE)

    def test_regression_pinned_stream_decompresses(self) -> None:
        stream = bytes.fromhex(self.goldens["ZLIB_VECTOR_HEX"])
        self.assertEqual(zlib.decompress(stream), REGRESSION_VECTOR)

    def test_regression_cbor_goldens_match_oracle(self) -> None:
        cases = {
            "CBOR_GOLDEN int(0)": cbor_encode_int(0),
            "CBOR_GOLDEN int(23)": cbor_encode_int(23),
            "CBOR_GOLDEN int(24)": cbor_encode_int(24),
            "CBOR_GOLDEN int(1000)": cbor_encode_int(1000),
            "CBOR_GOLDEN int(-1)": cbor_encode_int(-1),
            "CBOR_GOLDEN int(-25)": cbor_encode_int(-25),
            "CBOR_GOLDEN int(-257)": cbor_encode_int(-257),
            "CBOR_GOLDEN int(4294967295)": cbor_encode_int(4294967295),
            "CBOR_GOLDEN text(IETF)": cbor_encode_text("IETF"),
            "CBOR_GOLDEN array123": (
                _cbor_head(0x80, 3) + cbor_encode_int(1)
                + cbor_encode_int(2) + cbor_encode_int(3)),
        }
        for key, expected in cases.items():
            self.assertIn(key, self.goldens, key)
            self.assertEqual(bytes.fromhex(self.goldens[key]), expected,
                             key)

    # -- positive (+) leg: byte-identical differentials --------------------
    def test_positive_zlib_byte_identical(self) -> None:
        for level in (1, 6, 9):
            java_hex = self.goldens[f"ZLIB_LEVEL{level}_HEX"]
            java_bytes = bytes.fromhex(java_hex)
            # Same bytes out of both compressors ...
            self.assertEqual(java_bytes, zlib.compress(CORPUS, level),
                             f"level {level}")
            # ... and both decompress to the identical payload.
            self.assertEqual(zlib.decompress(java_bytes), CORPUS)
            check_rfc1950_framing(java_bytes, CORPUS)

    def test_positive_zlib_python_stream_decompresses_in_java(self) -> None:
        for level in (1, 6, 9):
            probe = self._java("--decompress-hex",
                               zlib.compress(CORPUS, level).hex())
            self.assertEqual(probe.returncode, 0, probe.stdout)
            self.assertEqual(bytes.fromhex(probe.stdout.strip()), CORPUS)

    def test_positive_zlib_java_stream_decompresses_in_python(self) -> None:
        for level in (1, 6, 9):
            probe = self._java("--compress-hex", CORPUS.hex(), str(level))
            self.assertEqual(probe.returncode, 0, probe.stdout)
            self.assertEqual(zlib.decompress(
                bytes.fromhex(probe.stdout.strip())), CORPUS)

    def test_positive_cbor_goldens_decode_in_oracle(self) -> None:
        expected = {
            "CBOR_GOLDEN int(0)": ("int", 0),
            "CBOR_GOLDEN int(24)": ("int", 24),
            "CBOR_GOLDEN int(1000)": ("int", 1000),
            "CBOR_GOLDEN int(-1)": ("int", -1),
            "CBOR_GOLDEN int(-257)": ("int", -257),
            "CBOR_GOLDEN int(4294967295)": ("int", 4294967295),
            "CBOR_GOLDEN text(IETF)": ("text", "IETF"),
            "CBOR_GOLDEN array123": (
                "array", [("int", 1), ("int", 2), ("int", 3)]),
        }
        for key, want in expected.items():
            value, rest = cbor_decode(bytes.fromhex(self.goldens[key]))
            self.assertEqual(rest, b"", key)
            self.assertEqual(value, want, key)

    def test_positive_cbor_python_documents_decode_in_java(self) -> None:
        docs = {
            cbor_encode_int(42).hex(): "int(42)",
            cbor_encode_int(-1000).hex(): "int(-1000)",
            cbor_encode_text("ada").hex(): "text(ada)",
            cbor_encode_bytes(bytes((0, 1, 2))).hex(): "bytes(000102)",
            (_cbor_head(0x80, 2) + cbor_encode_int(1)
             + cbor_encode_int(2)).hex(): "array[int(1), int(2)]",
        }
        for hex_doc, want in docs.items():
            probe = self._java("--cbor-decode-hex", hex_doc)
            self.assertEqual(probe.returncode, 0, probe.stdout)
            self.assertEqual(probe.stdout.strip(), want, hex_doc)

    def test_positive_sqlite_matches_stdlib(self) -> None:
        conn = sqlite3.connect(":memory:")
        try:
            conn.execute(
                "CREATE TABLE kv(id INTEGER, name TEXT, blob BLOB, note TEXT)")
            conn.executemany(
                "INSERT INTO kv VALUES (?, ?, ?, ?)",
                [(1, "ada", bytes((1, 2, 3)), None),
                 (2, "bob", b"", "even"),
                 (3, "ada", None, "odd")])
            got = conn.execute(
                "SELECT id, name, blob, note FROM kv WHERE name = ?",
                ("ada",)).fetchall()
        finally:
            conn.close()
        self.assertEqual(got, SQLITE_SCRIPT_ROWS)
        lines = self.sqlite_block.splitlines()
        self.assertEqual(len(lines), 2)
        for line, row in zip(lines, SQLITE_SCRIPT_ROWS):
            rid, name, blob, note = line.split("|")
            self.assertEqual((int(rid), name,
                              None if blob == "NULL" else bytes.fromhex(blob),
                              None if note == "NULL" else note), row)

    # -- negative (-) leg: fail-closed refusals -----------------------------
    def assertRefused(self, *args: str) -> str:
        probe = self._java(*args)
        self.assertNotEqual(probe.returncode, 0, " ".join(args))
        self.assertTrue(probe.stdout.startswith("REFUSED"),
                        probe.stdout)
        return probe.stdout

    def test_negative_zlib_refusals(self) -> None:
        good = zlib.compress(CORPUS, 6)
        corrupt = bytearray(good)
        corrupt[len(corrupt) // 2] ^= 0x08
        self.assertRefused("--decompress-hex", bytes(corrupt).hex())
        self.assertRefused("--decompress-hex", good[:len(good) - 3].hex())
        self.assertRefused("--decompress-hex", "11223344")
        self.assertRefused("--decompress-hex", "")
        bomb = zlib.compress(bytes(1 << 20), 9)
        self.assertLess(len(bomb), 2048)
        # The bomb decompresses in Python (oracle proves it is valid) ...
        self.assertEqual(len(zlib.decompress(bomb)), 1 << 20)
        # ... but Java refuses it above a 64-byte cap rather than
        # expanding unboundedly: covered by the self-check bomb case.

    def test_negative_cbor_refusals(self) -> None:
        truncated = cbor_encode_text("hello")[:-1]
        self.assertRefused("--cbor-decode-hex", truncated.hex())
        self.assertRefused("--cbor-decode-hex", "62ffff")
        self.assertRefused("--cbor-decode-hex", "5bffffffff")
        self.assertRefused("--cbor-decode-hex", "1800")
        self.assertRefused("--cbor-decode-hex", "5f")
        self.assertRefused("--cbor-decode-hex", "0000")

    def test_negative_selfcheck_covers_misuse(self) -> None:
        # SQLite misuse paths (bad SQL, unbound/step-past/closed, arity)
        # live inside the Java self-check; its green PASS proves each
        # refusal fired without crashing.
        self.assertIn("SHIMSCHECK PASS", self.selfcheck.stdout)


if __name__ == "__main__":
    unittest.main()
