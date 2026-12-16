#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w310 JSTG typecheck/header bounds.

Audit: (1) BoundedInput enforces its 4194304 cap in UTF-8 *bytes*, but
CanonicalValidate's preflight counted *characters*, so a String with
2.1M two-byte chars (< cap chars, > cap bytes) passed the text gate.
(2) HeaderValidate version/profile refusals already fail closed
(V1.2 version enum, V2.6 jstg_abi==jstg-<version>, machine jvm64,
word_bits 64) -- pinned here so the byte fix cannot weaken them.
(3) JstgTypecheck admitted BMSTG frames whose constructor table
rep/arity disagreed (datacon arity != FieldReps length, con-use arg
count != table arity, negative external arity): thaw+refreeze is
byte-canonical yet semantically unbalanced.
"""
from __future__ import annotations
import copy, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
FLAGS = ["-Wall", "-Werror", "-hide-all-packages", "-package", "base", "-package", "containers", "-package", "bytestring", "-inative-hs/jstg", "-inative-hs/mstg"]
PROBE = """module Main (main) where
import qualified Data.ByteString as BS
import Data.Bits (shiftL, (.|.))
import Data.Char (ord)
import HeaderValidate (validateHeader)
import Jstg.Json (parseJson)
import JstgTypecheck (checkBinaryFrame, checkCanonicalText)
import System.Environment (getArgs)
hexVal :: Char -> Maybe Int
hexVal c | c >= '0' && c <= '9' = Just (ord c - ord '0')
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
    ["framehex", hx] -> case fromHex hx of
      Nothing -> putStrLn "FRAME ERR bad hex"
      Just bs -> case checkBinaryFrame bs of
        Left e -> putStrLn ("FRAME ERR " ++ e)
        Right _ -> putStrLn "FRAME OK"
    ["text", p] -> putStrLn . show . checkCanonicalText =<< readFile p
    ["header", p] -> do
      raw <- readFile p
      case parseJson raw of
        Left e -> putStrLn ("PARSE ERR " ++ e)
        Right doc -> putStrLn (show (validateHeader doc))
    _ -> putStrLn "usage"
"""
S: dict = {}
def session() -> dict:
    if "bin" in S: return S
    ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
    if not ghc or not Path(ghc).exists(): raise unittest.SkipTest("no GHC")
    d = Path(tempfile.mkdtemp(prefix="w310-")); (d / "Probe.hs").write_text(PROBE)
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    r = subprocess.run([ghc, "--make", "-O1", *FLAGS, str(d / "Probe.hs"),
                        "-outputdir", str(d), "-o", str(d / "probe")],
                       capture_output=True, text=True, timeout=900, cwd=str(ROOT), env=env)
    assert r.returncode == 0, r.stderr[-3000:]
    S.update(bin=str(d / "probe"), dir=d); return S
def run(*a: str) -> str:
    r = subprocess.run([session()["bin"], *a], capture_output=True, text=True, timeout=300)
    assert r.returncode == 0, r.stderr[-2000:]; return r.stdout.strip()
def text(doc: str) -> str:
    p = session()["dir"] / "doc.json"; p.write_text(doc, encoding="utf-8"); return run("text", str(p))
def header(doc: dict) -> str:
    p = session()["dir"] / "hdr.json"; p.write_text(json.dumps(doc), encoding="utf-8"); return run("header", str(p))
MAGIC = bytes.fromhex("424d535447030000")
def uleb(n: int) -> bytes:
    out = bytearray()
    while True:
        b = n & 0x7F; n >>= 7
        if n: out.append(b | 0x80)
        else: out.append(b); return bytes(out)
def pstr(s: str) -> bytes:
    b = s.encode(); return uleb(len(b)) + b
def pint(n: int) -> bytes:
    return (b"\x01" if n < 0 else b"\x00") + uleb((abs(n).bit_length() + 7) // 8) + abs(n).to_bytes((abs(n).bit_length() + 7) // 8, "big")
def ident(name: str) -> bytes:
    return b"\x00\x00" + pstr("d") + pstr(name) + b"\x00\x00"
def binder() -> bytes:
    return b"\x00" * 6 + b"\x00\x00"
LIT = b"\x01\x00\x03int\x011"
def datacon(arity: int, reps: list) -> bytes:
    return (ident("MkT") + ident("T") + pint(1) + pint(arity)
            + b"\x00" + uleb(len(reps)) + b"".join(pstr(r) for r in reps))
def frame(dc: bytes, nargs: int, ext: bytes = b"") -> bytes:
    mod = MAGIC + b"\x00" * 4 + b"\x00\x00" + uleb(1) + dc + b"\x00" + (ext if ext else b"\x00")
    item = b"\x00\x00\x01" + binder() + b"\x02\x03" + ident("MkT") + uleb(nargs) + LIT * nargs
    return mod + b"\x01" + item
GOOD = frame(datacon(2, ["int", "lifted"]), 2)
class W310Triad(unittest.TestCase):
    def test_regression_text_byte_bound(self) -> None:
        doc = '"' + "é" * 2100000 + '"'  # 2100002 chars, 4200002 bytes
        self.assertLess(len(doc), 4194304); self.assertGreater(len(doc.encode()), 4194304)  # chars < cap < bytes
        self.assertIn("Uncovered", text(doc))
    def test_regression_table_rep_arity(self) -> None:
        v = run("framehex", frame(datacon(2, ["int"]), 2).hex())
        self.assertTrue(v.startswith("FRAME ERR"), v); self.assertIn("rep/arity", v)
    def test_regression_con_use_arity(self) -> None:
        v = run("framehex", frame(datacon(2, ["int", "lifted"]), 1).hex())
        self.assertTrue(v.startswith("FRAME ERR"), v); self.assertIn("rep/arity", v)
    def test_positive_text_bounds(self) -> None:
        self.assertEqual(text('"' + "a" * 4194302 + '"'), "Pass")
        self.assertEqual(text('"é😀"'), "Pass")
    def test_positive_frames(self) -> None:
        self.assertEqual(run("framehex", GOOD.hex()), "FRAME OK")
        unknown = frame(datacon(2, ["int", "lifted"]), 2).replace(ident("MkT"), ident("Other"), 1); self.assertEqual(run("framehex", unknown.hex()), "FRAME OK")
    def test_positive_header_baseline(self) -> None:
        base = json.loads((JSTG / "fixtures/header-native/pos-baseline.json").read_text())
        self.assertEqual(header(base), "Pass")
    def test_negative_header_version_profile(self) -> None:
        base = json.loads((JSTG / "fixtures/header-native/pos-baseline.json").read_text())
        for mutate, needle in [
            (lambda d: d.update(version="2.9-draft"), "V1.2"),
            (lambda d: d["profile"].update(jstg_abi="jstg-2.3-draft"), "V2.6"),
            (lambda d: d["profile"].update(machine_model="native64"), "V2.6"),
            (lambda d: d["profile"].update(word_bits=32), "V2.6"),
            (lambda d: d["profile"].pop("source_profile"), "V2.6")]:
            d = copy.deepcopy(base); mutate(d)
            v = header(d)
            self.assertTrue(v.startswith("Fail"), v); self.assertIn(needle, v)
    def test_negative_text_and_frame(self) -> None:
        self.assertNotEqual(text("[0, 1]"), "Pass")
        ext = uleb(1) + ident("ext") + pint(-1) + pstr("") + pstr("") + b"\x00\x00"
        v = run("framehex", frame(datacon(0, []), 0, ext).hex())
        self.assertTrue(v.startswith("FRAME ERR"), v); self.assertIn("rep/arity", v)
        self.assertTrue(run("framehex", (GOOD + b"\x00").hex()).startswith("FRAME ERR"))
if __name__ == "__main__":
    unittest.main()
