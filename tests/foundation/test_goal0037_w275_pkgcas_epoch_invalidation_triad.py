#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s8b: .pkg-cas INV-COMP-008 epoch invalidation triad.
Keys strictly bind compiler SHA + RTS + codegen + target triple + RTS ABI
+ opt tier + CAS schema: drift derives a different (missing) key, a
malformed fingerprint is refused, and flipped/truncated/trailing/
unknown-flag/reserved-byte packs are refused at open. The harness links
the real PkgCas{Format,Hash,Reader,Writer} modules in-process."""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w275-s8b/harness"
HS_FILES = ("PkgCasFormat.hs", "PkgCasHash.hs", "PkgCasReader.hs", "PkgCasWriter.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word8)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (CasKeyProfile (..), MmapMode (..), closePack, openPkgCas, verifyPackFull)
import PkgCasWriter
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
h :: String -> B.ByteString; h = sha256 . utf8Encode
mkFp :: String -> String -> String -> String -> String -> Word8 -> CasFingerprint
mkFp c r g t a o = case mkCasFingerprintWithProfile c r g (CasKeyProfile t a o) of Right fp -> fp; Left e -> error e
fp0 :: CasFingerprint; fp0 = mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2
src :: B.ByteString; src = utf8Encode "module Alpha where\nx :: Int\nx = 1\n"
bmstg :: B.ByteString; bmstg = B.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 3, 0, 0] <> utf8Encode "module Alpha"
hi :: B.ByteString; hi = utf8Encode "hi-bytes"
keyOf :: CasFingerprint -> String; keyOf fp = casKeyHex (casSourceKey fp "unit-1" src [])
scc0 :: SccSpec
scc0 = SccSpec "p" "Alpha" "x" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (utf8Encode "type:x") (utf8Encode "unfold:x") (h "sem:x") (h "mstg:x") Nothing
unit0 :: PkgCasUnit
unit0 = PkgCasUnit { puUnitId = "unit-1", puWireHash = cfCompiler fp0, puCallHash = cfCodegen fp0, puRtsHash = cfRts fp0, puIfaceHash = sha256 bmstg, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = False, puModules = [ModuleSpec "p" "Alpha" 1 0 0], puSccs = [scc0], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
die :: String -> IO a; die msg = do hPutStrLn stderr msg; exitFailure
tag :: Either String CasLoaded -> String; tag (Left e) = "Left " ++ e; tag (Right (CasLoaded k _ _ _ _)) = "Right " ++ casKeyHex k
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["keys"] -> mapM_ (\(n, fp) -> putStrLn (n ++ " " ++ keyOf fp))
      [ ("base", fp0), ("again", mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2)
      , ("compiler", mkFp "compiler-2" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2)
      , ("rts", mkFp "compiler-1" "rts-2" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2)
      , ("codegen", mkFp "compiler-1" "rts-1" "codegen-2" "aarch64-apple-darwin" "rts-abi-1" 2)
      , ("triple", mkFp "compiler-1" "rts-1" "codegen-1" "x86_64-pc-linux-gnu" "rts-abi-1" 2)
      , ("abi", mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-2" 2)
      , ("opt", mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 3)
      , ("aliasA", fp0 { cfCompiler = B.replicate 31 0xAA, cfRts = B.pack [0xBB] <> B.replicate 31 0xCC })
      , ("aliasB", fp0 { cfCompiler = B.replicate 31 0xAA <> B.pack [0xBB], cfRts = B.replicate 31 0xCC }) ]
    ["roundtrip", dir, packPath] -> do
      case buildPkgCas unit0 of Left e -> die (show e); Right (bytes, _) -> B.writeFile packPath bytes
      stored <- storeCasModule dir fp0 "unit-1" src [] bmstg hi unit0
      case stored of Left e -> die (show e); Right res -> putStrLn ("stored=" ++ csrKeyHex res)
      same <- loadCasModule dir fp0 "unit-1" src []
      drift <- loadCasModule dir (mkFp "compiler-2" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2) "unit-1" src []
      bad <- loadCasModule dir (fp0 { cfCompiler = B.replicate 31 7 }) "unit-1" src []
      putStrLn ("same=" ++ tag same); putStrLn ("drift=" ++ tag drift); putStrLn ("badfp=" ++ tag bad)
    ["open", path] -> do
      opened <- openPkgCas ForcePRead path
      case opened of
        Left e -> putStrLn ("OPEN-REFUSED " ++ pceReason e)
        Right pack -> do
          v <- verifyPackFull pack; closePack pack
          case v of Left e -> putStrLn ("OPEN-REFUSED " ++ pceReason e); Right _ -> putStrLn "OPEN-OK"
    _ -> die "usage: keys | roundtrip <dir> <pack> | open <path>"
'''
def run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [MSTG / n for n in HS_FILES] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True)
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath unix".split() for x in ("-package", p)]
    proc = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-hide-all-packages", *pkgs, f"-i{MSTG}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
class PkgCasEpochTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275s8b-"); cls.work = Path(cls.tmp.name); cls.bin = build_harness(cls.work)
        cls.pack = cls.work / "good.pkg-cas"
        proc = run([str(cls.bin), "roundtrip", str(cls.work / "cas"), str(cls.pack)], cls.work, 300)
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.roundtrip = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
        proc = run([str(cls.bin), "keys"], cls.work, 120); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.keys = dict(line.split() for line in proc.stdout.splitlines())
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def open_out(self, data: bytes, name: str) -> str:
        path = self.work / name; path.write_bytes(data)
        proc = run([str(self.bin), "open", str(path)], self.work, 120)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:]); return proc.stdout.strip()
    def test_1_regression_store_load_hit_and_open(self) -> None:
        self.assertTrue(self.roundtrip["same"].startswith("Right "))
        self.assertEqual(self.open_out(self.pack.read_bytes(), "good2.pkg-cas"), "OPEN-OK")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_each_component_rekeys(self) -> None:
        k = self.keys; self.assertEqual(k["base"], k["again"])
        for drift in ("compiler", "rts", "codegen", "triple", "abi", "opt"): self.assertNotEqual(k["base"], k[drift], drift)
        self.assertNotEqual(k["aliasA"], k["aliasB"])
    def test_3_negative_miss_refuse_and_corrupt_blobs(self) -> None:
        self.assertIn("cas-miss", self.roundtrip["drift"]); self.assertIn("cas-refuse: fingerprint", self.roundtrip["badfp"])
        good = bytearray(self.pack.read_bytes()); flipped = bytearray(good); flipped[len(flipped) // 2] ^= 0xFF
        cases = {"flip": bytes(flipped), "trunc": bytes(good[: len(good) // 2]), "trail": bytes(good) + b"\x00"}
        for name, mutate in (("flag", lambda b: b.__setitem__(slice(0x0A, 0x0C), (int.from_bytes(b[0x0A:0x0C], "little") | 0x8000).to_bytes(2, "little"))), ("rsvd", lambda b: b.__setitem__(0x6F, 1))):
            blob = bytearray(good); mutate(blob); toc_len = int.from_bytes(blob[0x7C:0x80], "little")
            blob[128:160] = hashlib.sha256(bytes(blob[:128]) + bytes(blob[0xC0:0xC0 + toc_len])).digest(); cases[name] = bytes(blob)
        for name, data in cases.items(): self.assertTrue(self.open_out(data, f"{name}.pkg-cas").startswith("OPEN-REFUSED"), name)
if __name__ == "__main__":
    unittest.main()
