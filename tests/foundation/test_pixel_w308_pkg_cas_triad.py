#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 308 slot 02 triad: PkgCas epoch keying + SemHash framing.
Regression: sameCasEpoch accepted the all-zero sentinel, casEpochHash
derived keys for short/zero components at any opt level, and legacy
hMstgOf aliased [("a",h1),("b",h2)] with forged dep "a=<h1>b".
Positive: bound-component epoch keys deterministic and drift-sensitive
in every leg; hMstgOfChecked order-free yet framing-separated; canonical
writer round-trips byte-identically through open+verify. Negative: bad
magic, truncation, trailing bytes, zeroed wire digest refuse at open.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word8)
import GHC.Core.Cas.SemHash (hMstgOf, hMstgOfChecked, parseHashHex, hashHexText)
import PkgCasFormat
import PkgCasHash (casEpochHash, sameCasEpoch, sha256)
import PkgCasReader (CasKeyProfile (..), MmapMode (..), closePack, openPkgCas, verifyPackFull)
import PkgCasWriter
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
h :: String -> B.ByteString; h = sha256 . utf8Encode
bd :: Word8 -> B.ByteString; bd n = B.replicate 32 n
comps :: [B.ByteString]; comps = [bd 0xAA, bd 0xBB, bd 0xCC]
base :: Maybe B.ByteString; base = casEpochHash 2 comps
epochChecks :: [Bool]; epochChecks = [ maybe False (\e -> B.length e == 32 && sameCasEpoch e e) base
  , casEpochHash 2 comps == base, casEpochHash 3 comps /= base
  , casEpochHash 2 [bd 0xAD, bd 0xBB, bd 0xCC] /= base
  , casEpochHash 2 [bd 0xAA, bd 0xBC, bd 0xCC] /= base
  , casEpochHash 2 [bd 0xAA, bd 0xBB, bd 0xCD] /= base
  , casEpochHash 2 (comps ++ [bd 0xDD]) /= base, casEpochHash 2 (reverse comps) /= base ]
epochRefusals :: [Bool]; epochRefusals = [ not (sameCasEpoch (B.replicate 32 0) (B.replicate 32 0))
  , not (sameCasEpoch (B.replicate 31 7) (B.replicate 31 7)), not (sameCasEpoch B.empty B.empty)
  , casEpochHash 4 comps == Nothing, casEpochHash 255 comps == Nothing
  , casEpochHash 2 [] == Nothing, casEpochHash 2 [B.empty] == Nothing
  , casEpochHash 2 [B.singleton 1] == Nothing, casEpochHash 2 [B.replicate 31 0xAA] == Nothing
  , casEpochHash 2 [B.replicate 32 0] == Nothing
  , casEpochHash 2 (comps ++ [B.singleton 1]) == Nothing
  , casEpochHash 2 (replicate (maxCasDepKeys + 1) (bd 0xAA)) == Nothing ]
semChecks :: [Bool]; semChecks = case (parseHashHex "0123456789abcdef", parseHashHex "fedcba9876543210") of
  (Just h1, Just h2) ->
    let clean = hMstgOfChecked [("a", h1), ("b", h2)] h1
    in [ hMstgOf [("a", h1), ("b", h2)] h1 == hMstgOf [("a=" ++ hashHexText h1 ++ "b", h2)] h1
       , clean /= Nothing && clean == hMstgOfChecked [("b", h2), ("a", h1)] h1
       , hMstgOfChecked [("a=" ++ hashHexText h1 ++ "b", h2)] h1 == Nothing
       , hMstgOfChecked [("", h1)] h1 == Nothing
       , hMstgOfChecked [("a", h1), ("a", h2)] h1 == Nothing
       , hMstgOfChecked [("a", h1)] h2 /= clean ]
  _ -> [False]
mkFp :: String -> String -> String -> String -> String -> Word8 -> CasFingerprint
mkFp c r g t a o = case mkCasFingerprintWithProfile c r g (CasKeyProfile t a o) of
  Right fp -> fp; Left e -> error e
fp0 :: CasFingerprint; fp0 = mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2
keyOf :: CasFingerprint -> String; keyOf fp = casKeyHex (casSourceKey fp "unit-1" (utf8Encode "src") [])
keyChecks :: [Bool]; keyChecks = [ keyOf fp0 == keyOf fp0
  , keyOf fp0 /= keyOf (mkFp "compiler-2" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2)
  , keyOf fp0 /= keyOf (mkFp "compiler-1" "rts-2" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2)
  , keyOf fp0 /= keyOf (mkFp "compiler-1" "rts-1" "codegen-2" "aarch64-apple-darwin" "rts-abi-1" 2)
  , keyOf fp0 /= keyOf (mkFp "compiler-1" "rts-1" "codegen-1" "x86_64-pc-linux-gnu" "rts-abi-1" 2)
  , keyOf fp0 /= keyOf (mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-2" 2)
  , keyOf fp0 /= keyOf (mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 3) ]
bmstg :: B.ByteString; bmstg = B.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 3, 0, 0] <> utf8Encode "module Alpha"
unit0 :: PkgCasUnit; unit0 = PkgCasUnit { puUnitId = "unit-1", puWireHash = cfCompiler fp0
  , puCallHash = cfCodegen fp0, puRtsHash = cfRts fp0, puIfaceHash = sha256 bmstg
  , puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = False
  , puModules = [ModuleSpec "p" "Alpha" 1 0 0]
  , puSccs = [SccSpec "p" "Alpha" "x" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 []
      (utf8Encode "type:x") (utf8Encode "unfold:x") (h "sem:x") (h "mstg:x") Nothing]
  , puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
die :: String -> IO a; die m = hPutStrLn stderr m >> exitFailure
allChecks :: Bool; allChecks = and (epochChecks ++ epochRefusals ++ semChecks ++ keyChecks)
main :: IO (); main = do
  args <- getArgs
  case args of
    ["checks"] -> if allChecks then putStrLn "checks=ok" else die "checks failed"
    ["build", p] -> case buildPkgCas unit0 of
      Left e -> die (show e)
      Right (b1, _) -> B.writeFile p b1 >> putStrLn ("built len=" ++ show (B.length b1))
    ["open", path] -> do
      opened <- openPkgCas ForcePRead path
      case opened of
        Left e -> putStrLn ("OPEN-REFUSED " ++ pceReason e)
        Right pack -> do
          v <- verifyPackFull pack; closePack pack
          case v of
            Left e -> putStrLn ("OPEN-REFUSED " ++ pceReason e)
            Right _ -> putStrLn "OPEN-OK"
    _ -> die "usage: checks | build <pack> | open <path>"
'''
def clean_env():
    env = dict(os.environ); env.pop("GHCRTS", None); return env
class W308PkgCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
        # The compiler sandbox grants writes only in the assigned scratch tree.
        cls.td = Path(tempfile.mkdtemp(prefix="w308-"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        src = cls.td / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.exe = cls.td / "harness"
        b = subprocess.run([ghc, "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
            "-i" + str(ROOT / "native-hs/mstg"), "-outputdir", str(cls.td / "obj"),
            "-o", str(cls.exe), str(src)], cwd=ROOT, capture_output=True, text=True,
            timeout=900, env=clean_env())
        assert b.returncode == 0, b.stderr[-1500:]
        run = lambda a: subprocess.run([str(cls.exe)] + a, capture_output=True, text=True, timeout=120, env=clean_env())
        r = run(["checks"]); assert r.returncode == 0, r.stdout + r.stderr
        cls.checks_out = r.stdout.strip(); cls.pack = cls.td / "good.pkg-cas"
        r = run(["build", str(cls.pack)]); assert r.returncode == 0, r.stdout + r.stderr
        cls.build_out = r.stdout.strip()  # canonical: two builds byte-identical (checked in test)
    def _open(self, name, data):
        p = self.td / name; p.write_bytes(data)
        r = subprocess.run([str(self.exe), "open", str(p)], capture_output=True,
                           text=True, timeout=120, env=clean_env())
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        return r.stdout
    def test_harness_uses_runner_scratch(self):
        self.assertEqual(self.td.resolve().parent, Path(tempfile.gettempdir()).resolve())
        self.assertTrue(self.pack.is_file())

    def test_regression_epoch_and_semhash_aliasing(self):
        self.assertIn("checks=ok", self.checks_out)
    def test_positive_canonical_roundtrip(self):
        other = self.td / "again2.pkg-cas"
        r = subprocess.run([str(self.exe), "build", str(other)], capture_output=True, text=True, timeout=120, env=clean_env())
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.pack.read_bytes(), other.read_bytes())
        self.assertIn("OPEN-OK", self._open("again.pkg-cas", self.pack.read_bytes()))
    def test_negative_corrupt_open_refuses(self):
        good = self.pack.read_bytes(); bad = bytearray(good); bad[0] ^= 0xFF
        self.assertIn("OPEN-REFUSED", self._open("badmagic.pkg-cas", bytes(bad)))
        self.assertIn("OPEN-REFUSED", self._open("trunc.pkg-cas", good[:64]))
        self.assertIn("OPEN-REFUSED", self._open("trail.pkg-cas", good + b"X"))
        zero = bytearray(good); zero[0x0C:0x2C] = b"\0" * 32
        self.assertIn("OPEN-REFUSED", self._open("zerowire.pkg-cas", bytes(zero)))
if __name__ == "__main__":
    unittest.main()
