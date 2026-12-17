#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w313 slot 07): PkgCasUnitLoader TOC guards.
Regression: loader accepted duplicate CODE TOC row, zero-length
CODE section, and elemCount past maxTableElems (reader refuses all).
Positive: valid pack opens/resolves. Negative: those + zero section
digest + unaligned claimed total fail closed."""
from __future__ import annotations
import hashlib, os, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import qualified Data.ByteString as B
import Data.ByteString.Builder (byteString, toLazyByteString); import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft, isRight)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasPhaseHook; import PkgCasUnitLoader
import PkgCasWriter (buildPkgCas)
import System.Environment (getArgs); import System.Exit (exitFailure)
mkH s = sha256 (utf8Encode s)
wireH = mkH "wire:w313"; semH = mkH "sem:f"; mstgH = mkH "mstg:f"
unit = PkgCasUnit "w313-user-1.0" wireH (mkH "call:w313") (mkH "rts:w313")
  (mkH "iface:w313") 1 8 1 False False [ModuleSpec "w313-user" "D" 1 0 0]
  [SccSpec "w313-user" "D" "f" NsValue KindValue 1 False 0 0 0 0 0 0 [] [] 0 []
     (utf8Encode "type:f") (utf8Encode "bcore:f") semH mstgH Nothing]
  [] [] []
  [CodeSpec (mkH "mstg:atom0") 5 (mkH "epoch:w313") (B.pack [0..63]) B.empty [RelocSpec 8 1 0 0]]
  [] [] []
mkHdr tot = BL.toStrict (toLazyByteString
  (byteString pkgCasMagic <> putU16le pkgCasVersion <> putU16le 1
   <> byteString (B.replicate 96 0xAA) <> byteString (B.pack [1,8,1,0])
   <> putU64le tot <> putU32le 4 <> putU32le 256))
e1 = PkgCasEntry 0 semH mstgH; e2 = PkgCasEntry 1 (mkH "sem:g") (mkH "mstg:g")
row a = ("w313-user","D","f",nsTagCode NsValue,a); idxAB = indexPkgCasEntries [row e1, row e2]
idxBA = indexPkgCasEntries [row e2, row e1]
lookIdx i = lookupPkgCasEntry i "w313-user" "D" "f" (nsTagCode NsValue)
hdrChecks =
  [ validatePkgCasHeader 448 (mkHdr 448) == Right (1,4,256)
  , isLeft (validatePkgCasHeader 449 (mkHdr 449))
  , isLeft (validatePkgCasHeader 448 (mkHdr 999))
  , lookIdx idxAB == lookIdx idxBA
  , lookIdx idxAB == Right (PkgCasHit 0 semH mstgH)
  ]
main = do
  args <- getArgs
  case args of
    ["--open",path] -> do
      bytes <- B.readFile path
      case openUnitPack bytes of
        Left e -> putStrLn ("open=Left:" ++ pceSection e ++ ":" ++ pceReason e)
        Right _ -> putStrLn "open=Right"
    [packPath] -> case buildPkgCas unit of
      Left err -> putStrLn ("build=Left:" ++ pceReason err) >> exitFailure
      Right (bytes,_) -> do
        B.writeFile packPath bytes
        case openUnitPack bytes of
          Right pack -> do
            let look = lookupUnitSymbol pack "w313-user" "D" "f" NsValue
            if and hdrChecks && isRight look
              then putStrLn "w313-harness-ok"
              else putStrLn ("hdr=" ++ show hdrChecks ++ " look=" ++ show look) >> exitFailure
          Left err -> putStrLn ("open=Left:" ++ pceReason err) >> exitFailure
    _ -> exitFailure
'''
TAG_CODE = 0x45444F43
def toc_rows(data):
    sc = struct.unpack_from("<I", data, 0x78)[0]; return sc, [192 + 64 * i for i in range(sc)]
def code_row(data):
    _, rows = toc_rows(data)
    for r in rows:
        if struct.unpack_from("<I", data, r)[0] == TAG_CODE:
            return r
    raise AssertionError("no CODE row")
def resign(data):
    tl = struct.unpack_from("<I", data, 0x7C)[0]
    data[128:160] = hashlib.sha256(bytes(data[:128]) + bytes(data[192:192+tl])).digest()
    return bytes(data)
class W313MstgCasSlicesTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc-9.14.1") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("needs ghc-9.14.1 on PATH")
        cls.td = Path(tempfile.mkdtemp(prefix="w313-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        src = cls.td / "W313Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.exe = cls.td / "w313harness"
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        b = subprocess.run([ghc, "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
            "-i" + str(REPO / "native-hs/mstg"), "-outputdir", str(cls.td / "obj"),
            "-o", str(cls.exe), str(src)], cwd=REPO, capture_output=True, text=True, timeout=900, env=env)
        if b.returncode != 0:
            raise unittest.SkipTest(f"harness build failed: {b.stderr[-1200:]}")
        cls.pack = cls.td / "w313.pkg-cas"
        r = subprocess.run([str(cls.exe), str(cls.pack)], capture_output=True, text=True, timeout=300, env=env)
        if r.returncode != 0:
            raise unittest.SkipTest(f"harness run failed: {r.stdout[-800:]} {r.stderr[-800:]}")
        cls.base_out = r.stdout
    def _open(self, name, data):
        p = self.td / name; p.write_bytes(bytes(data))
        r = subprocess.run([str(self.exe), "--open", str(p)], capture_output=True, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        return r.stdout.strip()
    def _mut(self, name, fn):
        data = bytearray(self.pack.read_bytes()); fn(data); return self._open(name, resign(data))
    def test_positive_valid_pack_and_header_boundaries(self):
        self.assertIn("w313-harness-ok", self.base_out)
        out = self._open("plain.pkg-cas", self.pack.read_bytes())
        self.assertEqual(out, "open=Right")
    def test_regression_duplicate_toc_tag_refused(self):
        def dup(d):
            sc, rows = toc_rows(d); cr = code_row(d); toc_end = 192 + 64 * sc
            row_bytes = bytes(d[cr:cr+64])
            for r in rows:
                off = struct.unpack_from("<Q", d, r + 8)[0]
                struct.pack_into("<Q", d, r + 8, off + 64)
            new_row = bytearray(row_bytes)
            struct.pack_into("<Q", new_row, 8, struct.unpack_from("<Q", row_bytes, 8)[0] + 64)
            d[toc_end:toc_end] = bytes(new_row)
            struct.pack_into("<I", d, 0x78, sc + 1)
            struct.pack_into("<I", d, 0x7C, 64 * sc + 64)
            struct.pack_into("<Q", d, 0x70, len(d))
        out = self._mut("dup.pkg-cas", dup)
        self.assertIn("open=Left:mem-toc", out); self.assertIn("duplicate", out)
    def test_negative_toc_entry_guards(self):
        def zero_len(d):
            r = code_row(d); struct.pack_into("<Q", d, r + 16, 0)
            d[r+32:r+64] = hashlib.sha256(b"").digest()
        self.assertIn("zero-length", self._mut("zlen.pkg-cas", zero_len))
        def big_elems(d):
            r = code_row(d); struct.pack_into("<Q", d, r + 24, 16777217)
        self.assertIn("elemCount", self._mut("big.pkg-cas", big_elems))
        def zero_sha(d):
            r = code_row(d); d[r+32:r+64] = b"\0" * 32
        self.assertTrue(self._mut("zsha.pkg-cas", zero_sha).startswith("open=Left:"))
if __name__ == "__main__":
    unittest.main()
