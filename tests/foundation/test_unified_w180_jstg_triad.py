#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w180 unified JSTG/MSTG binary contract gate.

Audit (observed): ``MstgCodec.thawBinary`` accepted corrupt frames that a
bounded decoder must refuse -- an overlong (non-minimal) ULEB128 length
prefix decoded to a silently wrapped ``Word64`` and was admitted (an
11-byte prefix was only misdiagnosed downstream as "length exceeds host
Int"), and arbitrarily deep self-nested frames (the binary analogue of
a cycle: BMSTG carries no back-references, so a cycle cannot be
expressed, only deep nesting) decoded with one stack frame per level
and no bound. No ``JstgTypecheck`` front door existed tying canonical
text and canonical bytes together (the w179 ``jstg-typecheck`` task was
never finished). A pre-fix probe built from HEAD shows
``FRAME OK`` for the overlong frame and for a depth-5000 nest.

Fix: ``Note [W180 bounded BMSTG decode]`` in
``native-hs/mstg/MstgCodec.hs`` (canonical ULEB128, nesting budget,
tail-recursive UTF-8) and the new ``native-hs/jstg/JstgTypecheck.hs``
gate (``Note [W180 unified JSTG/MSTG binary contract gate]``:
bounded thaw plus freeze-rethaw byte identity, so admission means
canonical form, not merely decodable form).

* regression: the overlong zero-length prefix and the depth-5000
  ``MTick`` nest are refused (pre-fix probe: ``FRAME OK``);
* positive (``+``): hand-built minimal and single-binding frames are
  admitted with exact reports, synthetic depth-100/wide/astral frames
  round-trip byte-identically, canonical text (including a committed
  ``canonical-native`` fixture) passes, and the probe builds clean
  under the strict flags with ``-j4``;
* negative (``-``): empty/bad-magic/trailing inputs, every proper
  prefix of an admitted frame, sampled single-bit flips (decided,
  never a crash), unknown expression tags, invalid booleans, an
  11-byte ULEB128 prefix and non-canonical texts all fail closed, and
  the touched sources stay total with cross-linked Notes.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
MSTG = ROOT / "native-hs" / "mstg"
NOTE_CODEC = "Note [W180 bounded BMSTG decode]"
NOTE_GATE = "Note [W180 unified JSTG/MSTG binary contract gate]"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/jstg", "-inative-hs/mstg"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import qualified Data.ByteString as BS
import Data.Bits (shiftL, (.|.))
import Data.Char (ord)
import JstgTypecheck (FrameReport (..), checkBinaryFrame, checkCanonicalText)
import System.Environment (getArgs)

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

fromHex :: String -> Maybe BS.ByteString
fromHex [] = Just BS.empty
fromHex [_] = Nothing
fromHex (a : b : rest) = case (hexVal a, hexVal b) of
  (Just hi, Just lo) -> fmap (BS.cons (fromIntegral (hi `shiftL` 4 .|. lo))) (fromHex rest)
  _ -> Nothing

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["framehex", hex] -> case fromHex hex of
      Nothing -> putStrLn "FRAME ERR bad hex on argv"
      Just bytes -> case checkBinaryFrame bytes of
        Left err -> putStrLn ("FRAME ERR " ++ err)
        Right rep -> putStrLn ("FRAME OK unit=" ++ show (reportUnit rep)
          ++ " name=" ++ show (reportName rep)
          ++ " bytes=" ++ show (reportBytes rep)
          ++ " items=" ++ show (reportItems rep))
    ["text", path] -> do
      raw <- readFile path
      putStrLn ("TEXT " ++ show (checkCanonicalText raw))
    _ -> putStrLn "usage: framehex HEX | text FILE"
"""

PARTIAL = re.compile(
    r"(?<![\w'.])(head|tail|init|last|fromJust|read|foldr1|foldl1)(?![\w'])"
    r"|!!|\bMap\.!|\bM\.!|\b(?:List|L)\.(?:head|tail|init|last)\b")

MAGIC = bytes.fromhex("424d535447030000")

_S: dict = {}


def _ghc() -> str:
    ghc = os.environ.get("PINNED_GHC")
    ghc = ghc if ghc and Path(ghc).exists() else shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return ghc


def _session() -> dict:
    if "bin" in _S:
        return _S
    tmp = tempfile.TemporaryDirectory(prefix="unified-w180-jstg-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", "-j4", *FLAGS,
         str(d / "src" / "Probe.hs"),
         "-outputdir", str(d / "obj"), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), tmp=tmp, dir=d)
    return _S


def frame(raw: bytes) -> str:
    out = subprocess.run([_session()["bin"], "framehex", raw.hex()],
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr[-2000:]
    return out.stdout.strip()


def text_of(doc: str) -> str:
    f = _session()["dir"] / "doc.json"
    f.write_text(doc, encoding="utf-8")
    out = subprocess.run([_session()["bin"], "text", str(f)],
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr[-2000:]
    return out.stdout.strip()


def text_file(path: Path) -> str:
    out = subprocess.run([_session()["bin"], "text", str(path)],
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr[-2000:]
    return out.stdout.strip()


def strip_code(text: str) -> str:
    """Drop comments and string/char literals so only code is linted."""
    text = re.sub(r"\{-.*?-\}", "", text, flags=re.S)
    out = []
    for line in text.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        if not line.lstrip().startswith("import "):
            out.append(line)
    return "\n".join(out)


def empty_binder() -> bytes:
    # Empty ident (6 fields) + empty reps + no export flag.
    return b"\x00" * 6 + b"\x00" + b"\x00"


def module_prefix(n_items: int) -> bytes:
    # Four empty strings (unit/name/target/version), five empty table
    # lists, then the items list with n_items entries.
    return MAGIC + b"\x00" * 4 + b"\x00" * 5 + bytes([n_items])


def thunk_item(body: bytes) -> bytes:
    # One non-recursive bind group, one binding, MThunk rhs, then body.
    return b"\x00" + b"\x00" + b"\x01" + empty_binder() + b"\x02" + body


def mvar_body() -> bytes:
    return b"\x01" + b"\x00" * 6


def tick_frame(depth: int) -> bytes:
    lit = b"\x02\x00\x03int\x011"
    return module_prefix(1) + thunk_item(b"\x08\x01t" * depth + lit)


MINIMAL = MAGIC + b"\x00" * 4 + b"\x00" * 6
MVAR = module_prefix(1) + thunk_item(mvar_body())


def wide_frame(n: int) -> bytes:
    lit = b"\x02\x00\x03int\x011"
    return module_prefix(n) + b"".join(thunk_item(lit) for _ in range(n))


def astral_frame() -> bytes:
    unit = "ü".encode("utf-8")
    return MAGIC + bytes([len(unit)]) + unit + b"\x00" * 3 + b"\x00" * 6


class W180JstgTriad(unittest.TestCase):
    # ---- regression ---------------------------------------------------
    def test_regression_notes_present(self) -> None:
        self.assertIn(NOTE_CODEC, (MSTG / "MstgCodec.hs").read_text())
        self.assertIn(NOTE_GATE, (JSTG / "JstgTypecheck.hs").read_text())

    def test_regression_overlong_uleb_refused(self) -> None:
        # Pre-fix this decoded (wrapped Word64) and admitted the frame.
        overlong = MAGIC + b"\x80\x00" + b"\x00" * 3 + b"\x00" * 6
        verdict = frame(overlong)
        self.assertTrue(verdict.startswith("FRAME ERR"), verdict)
        self.assertIn("ULEB128", verdict)

    def test_regression_deep_nesting_refused(self) -> None:
        # Pre-fix this decoded (one stack frame per level) and admitted it.
        verdict = frame(tick_frame(5000))
        self.assertTrue(verdict.startswith("FRAME ERR"), verdict)
        self.assertIn("nesting", verdict)

    # ---- positive -------------------------------------------------------
    def test_positive_minimal_frame_admitted(self) -> None:
        verdict = frame(MINIMAL)
        self.assertEqual(verdict, "FRAME OK unit=\"\" name=\"\" bytes=18 items=0")

    def test_positive_single_binding_frame_admitted(self) -> None:
        verdict = frame(MVAR)
        self.assertEqual(verdict, "FRAME OK unit=\"\" name=\"\" bytes=37 items=1")

    def test_positive_synthetic_frames_roundtrip(self) -> None:
        for raw in (tick_frame(100), wide_frame(50), astral_frame()):
            verdict = frame(raw)
            self.assertTrue(verdict.startswith("FRAME OK"), (raw[:8], verdict))
            self.assertIn("bytes=%d" % len(raw), verdict)

    def test_positive_canonical_text_passes(self) -> None:
        self.assertEqual(text_of("[0,1]"), "TEXT Pass")
        self.assertEqual(text_of('{"a":[0,1]}'), "TEXT Pass")
        fixture = JSTG / "fixtures" / "canonical-native" / "control-00-escaped.json"
        self.assertEqual(text_file(fixture), "TEXT Pass")

    # ---- negative -------------------------------------------------------
    def test_negative_empty_bad_magic_and_trailing(self) -> None:
        self.assertTrue(frame(b"").startswith("FRAME ERR"))
        self.assertIn("magic", frame(bytes(range(32))))
        self.assertIn("trailing", frame(MINIMAL + b"\x00"))

    def test_negative_every_prefix_truncated(self) -> None:
        for raw in (MINIMAL, MVAR, tick_frame(100)):
            for i in range(len(raw)):
                verdict = frame(raw[:i])
                self.assertTrue(verdict.startswith("FRAME ERR"), (len(raw), i, verdict))
            self.assertTrue(frame(raw).startswith("FRAME OK"))

    def test_negative_bit_flips_decided(self) -> None:
        raw = bytearray(tick_frame(100))
        step = max(1, len(raw) // 24)
        for i in range(0, len(raw), step):
            for bit in (0, 5):
                raw[i] ^= 1 << bit
                try:
                    verdict = frame(bytes(raw))
                finally:
                    raw[i] ^= 1 << bit
                self.assertRegex(verdict, r"^FRAME (OK|ERR)")

    def test_negative_unknown_tag_and_bad_bool(self) -> None:
        skel = module_prefix(1) + thunk_item(b"")
        verdict = frame(skel + b"\x63")
        self.assertTrue(verdict.startswith("FRAME ERR"), verdict)
        self.assertIn("unknown", verdict)
        bad_bool = bytearray(MVAR)
        bad_bool[19] = 2
        verdict = frame(bytes(bad_bool))
        self.assertTrue(verdict.startswith("FRAME ERR"), verdict)
        self.assertIn("boolean", verdict)

    def test_negative_long_uleb_refused(self) -> None:
        eleven = MAGIC + b"\xff" * 10 + b"\x00" + b"\x00" * 3 + b"\x00" * 6
        verdict = frame(eleven)
        self.assertTrue(verdict.startswith("FRAME ERR"), verdict)
        self.assertIn("ULEB128", verdict)

    def test_negative_noncanonical_text_refused(self) -> None:
        self.assertNotIn("Pass", text_of('{"b":0,"a":0}'))
        self.assertNotIn("Pass", text_of("[0, 1]"))
        self.assertNotIn("Pass", text_of('{"a":null}'))

    def test_negative_source_hygiene(self) -> None:
        gate = (JSTG / "JstgTypecheck.hs").read_text(encoding="utf-8")
        codec = (MSTG / "MstgCodec.hs").read_text(encoding="utf-8")
        self.assertEqual(
            [m.group(0) for m in PARTIAL.finditer(strip_code(gate))], [])
        self.assertEqual(
            [m.group(0) for m in PARTIAL.finditer(strip_code(codec))], [])
        self.assertIn("[W180 bounded BMSTG decode]", gate)
        self.assertIn("[W180 unified JSTG/MSTG binary contract gate]", codec)
        self.assertIn("See Note", gate)
        self.assertIn("See Note", codec)


if __name__ == "__main__":
    unittest.main()
