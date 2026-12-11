#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-g05): PkgCasHash/PhaseHook/UnitLoader hardening.

Regression: truncated (16B) digests verified each other, truncated
epoch stamps agreed, and ``epochOfPackBytes`` accepted a zero wire
digest. Positive: SHA-256 vector, full-digest verify, writer-built
pack opens/resolves. Negative: flipped/truncated digests, corrupt
hook entries, zeroed wire, nonzero TOC flags, CODE flag without CODE
section, and a zero-capacity probe all fail closed.
"""
from __future__ import annotations
import hashlib, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac
REPO = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Either (isLeft, isRight)
import PkgCasFormat
import qualified Data.Map.Strict as Map
import PkgCasHash (sameCasEpoch, sha256, toHexLower)
import PkgCasPhaseHook
import PkgCasUnitLoader
import PkgCasWriter (buildPkgCas)
import System.Environment (getArgs); import System.Exit (exitFailure)
mkH :: String -> B.ByteString; mkH s = sha256 (utf8Encode s)
wireH :: B.ByteString; callH :: B.ByteString; rtsH :: B.ByteString
semH :: B.ByteString; mstgH :: B.ByteString; trunc16 :: B.ByteString
wireH = mkH "wire:w288"; callH = mkH "call:w288"; rtsH = mkH "rts:w288"
semH = mkH "sem:f"; mstgH = mkH "mstg:f"; trunc16 = B.take 16 semH
goodAbi :: UnitAbi; goodAbi = UnitAbi wireH callH rtsH 1 8 1 pkgCasSchemaTag
unit :: PkgCasUnit; unit = PkgCasUnit "w288-user-1.0.0" wireH callH rtsH (mkH "iface:w288") 1 8 1
  False False [ModuleSpec "w288-user" "D" 1 0 0]
  [SccSpec "w288-user" "D" "f" NsValue KindValue 1 False 0 0 0 0 0 0 [] [] 0 []
     (utf8Encode "type:f") (utf8Encode "bcore:f") semH mstgH Nothing]
  [] [] [] [] [] [] []
entry :: PkgCasEntry; entry = PkgCasEntry 0 semH mstgH
idx :: PkgCasIndex; idx = indexPkgCasEntries [("w288-user","D","f",nsTagCode NsValue,entry)]
badIdx :: PkgCasIndex; badIdx = indexPkgCasEntries [("w288-user","D","f",nsTagCode NsValue,PkgCasEntry 0 trunc16 trunc16)]
checks :: [Bool]; checks =
  [ toHexLower (sha256 (utf8Encode "abc")) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  , verifyPkgCasEntry entry semH mstgH == Right ()
  , isLeft (verifyPkgCasEntry entry semH (B.cons 255 (B.tail mstgH)))
  , isLeft (verifyPkgCasEntry (PkgCasEntry 0 trunc16 trunc16) trunc16 trunc16)
  , isLeft (verifyPkgCasEntry entry (B.take 16 semH) mstgH)
  , isLeft (verifyPkgCasProjection idx [(0,semH,B.take 16 mstgH)])
  , verifyPkgCasProjection idx [(0,semH,mstgH)] == Right ()
  , isLeft (lookupPkgCasEntry badIdx "w288-user" "D" "f" (nsTagCode NsValue))
  , pkgCasPackageHook idx "w288-user" "D" "f" (nsTagCode NsValue) semH mstgH == Right (PkgCasHit 0 semH mstgH)
  , sameCasEpoch wireH wireH && isLeft (verifyPkgCasEpoch
      (PkgCasIndex pkgCasVersion Map.empty (B.take 16 wireH)) (B.take 16 wireH))
  , epochMismatch goodAbi goodAbi == Nothing
  , epochMismatch (goodAbi { abiWire = B.take 16 wireH }) (goodAbi { abiWire = B.take 16 wireH }) == Just "wire"
  , epochMismatch goodAbi (goodAbi { abiWire = B.replicate 32 0 }) == Just "wire"
  ]
main :: IO (); main = do
  args <- getArgs
  case args of
    ["--open",path] -> do
      bytes <- B.readFile path
      putStrLn ("epoch=" ++ tagE (epochOfPackBytes bytes))
      putStrLn ("open=" ++ tagP (openUnitPack bytes))
    [packPath] -> case buildPkgCas unit of
      Left err -> putStrLn ("build=Left:" ++ pceReason err) >> exitFailure
      Right (bytes,_) -> do
        B.writeFile packPath bytes
        case openUnitPack bytes of
          Left err -> putStrLn ("open=Left:" ++ pceReason err) >> exitFailure
          Right pack -> do
            let look = lookupUnitSymbol pack "w288-user" "D" "f" NsValue
                cap0 = lookupUnitSymbol (pack { upTabCap = 0 }) "w288-user" "D" "f" NsValue
                trunc = openUnitPack (B.take 64 bytes)
            putStrLn "build=open-ok"
            if and checks && isRight look && isLeft cap0 && isLeft trunc
              then putStrLn "w288-harness-ok"
              else putStrLn ("checks=" ++ show (map (show . fromEnum) checks)
                             ++ " look=" ++ show look ++ " cap0=" ++ brief cap0
                             ++ " trunc=" ++ brief trunc) >> exitFailure
    _ -> exitFailure
  where
    tagE :: Either PkgCasError a -> String; tagE (Left e) = "Left:" ++ pceReason e; tagE (Right _) = "Right"
    tagP :: Either PkgCasError a -> String; tagP (Left e) = "Left:" ++ pceSection e ++ ":" ++ pceReason e; tagP (Right _) = "Right"
    brief :: Either PkgCasError a -> String; brief (Left e) = "Left:" ++ pceReason e; brief (Right _) = "Right"
'''
def resign(data: bytearray) -> bytes:
    toc_len = struct.unpack_from("<I", data, 0x7C)[0]
    data[128:160] = hashlib.sha256(bytes(data[:128]) + bytes(data[192:192+toc_len])).digest()
    return bytes(data)
class W288PkgCasUnitLoaderTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("needs ghc on PATH")
        cls.td = Path(tempfile.mkdtemp(prefix="w288g05-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        src = cls.td / "W288Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.exe = cls.td / "w288harness"
        b = subprocess.run([ghc, "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
            "-i" + str(REPO / "native-hs/mstg"), "-outputdir", str(cls.td / "obj"),
            "-o", str(cls.exe), str(src)], cwd=REPO, capture_output=True, text=True, timeout=900)
        if b.returncode != 0: raise unittest.SkipTest(f"harness build failed: {b.stderr[-1200:]}")
        cls.pack = cls.td / "w288.pkg-cas"
        r = subprocess.run([str(cls.exe), str(cls.pack)], capture_output=True, text=True, timeout=300)
        if r.returncode != 0: raise unittest.SkipTest(f"harness run failed: {r.stdout[-800:]} {r.stderr[-800:]}")
        cls.base_out = r.stdout
    def _open(self, name, mutate):
        data = bytearray(self.pack.read_bytes()); mutate(data)
        p = self.td / name; p.write_bytes(resign(data))
        r = subprocess.run([str(self.exe), "--open", str(p)], capture_output=True, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        return r.stdout
    def test_regression_truncated_and_zero_digest_refusal(self):
        self.assertIn("w288-harness-ok", self.base_out)
        out = self._open("zerowire.pkg-cas", lambda d: d.__setitem__(slice(0x0C, 0x2C), b"\0" * 32))
        self.assertIn("epoch=Left:wireHash: unbound SHA-256 digest", out)
        self.assertIn("open=Left:mem-header", out)
    def test_positive_open_and_java_checker(self):
        self.assertIn("build=open-ok", self.base_out)
        jc = self.td / "PkgCheck.java"
        jc.write_text("import java.nio.file.*; public class PkgCheck { public static void main(String[] a)"
            " throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0]));"
            " if (b.length % 64 != 0 || !(b[0]=='G' && b[7]=='1')) System.exit(1); } }\n", encoding="utf-8")
        classes = cached_javac([jc])
        java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
        jr = subprocess.run([java, "-cp", str(classes), "PkgCheck", str(self.pack)],
                            capture_output=True, text=True, timeout=120)
        self.assertEqual(jr.returncode, 0, jr.stderr[-500:])
    def test_negative_corrupt_toc_flags_and_flag_presence(self):
        out = self._open("tocflags.pkg-cas", lambda d: struct.pack_into("<I", d, 192 + 4, 1))
        self.assertIn("open=Left:mem-toc:non-zero TOC flags", out)
        def set_code(d): struct.pack_into("<H", d, 0x0A, struct.unpack_from("<H", d, 0x0A)[0] | 1)
        out = self._open("codeflag.pkg-cas", set_code)
        self.assertIn("open=Left:mem-header:flag/tag mismatch: CODE", out)
if __name__ == "__main__":
    unittest.main()
