#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w289-g11: PkgCas codec fuzz-hardening + epoch keying (<=140 LOC).
Regression: zero-sentinel wire/epoch digests, duplicate TOC tags and zero-length
sections were accepted (auth recomputed after patching). Positive: valid pack
opens on both paths, epoch root bound, key drifts with compiler/RTS/codegen.
Negative: truncated pack/header, zero code epoch, zero TOC sha refuse."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w289-g11"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as B
import Data.List (isInfixOf)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader
import PkgCasWriter
mkH = sha256 . utf8Encode
zero32 = B.replicate 32 0
unit = PkgCasUnit { puUnitId = "w289-pkg-1.0", puWireHash = mkH "wire:1", puCallHash = mkH "call:1"
  , puRtsHash = mkH "rts:1", puIfaceHash = mkH "iface:1", puBackend = 1, puBits = 8, puPurity = 1
  , puPureProfile = False, puIndefinite = False, puModules = [ModuleSpec "p" "Alpha" 1 0 0]
  , puSccs = [SccSpec "p" "Alpha" "entry" NsValue KindValue 1 False 2 2 0 1 0 0 [] [] 0 []
      (utf8Encode "type:entry") (utf8Encode "bcore:entry") (mkH "sem:entry") (mkH "mstg:entry") Nothing]
  , puReexports = [], puCoh = [], puFixities = [], puCodes = [mkCode (mkH "epoch:0")]
  , puHeaders = [], puLibs = [], puHoles = [] }
mkCode ep = CodeSpec (mkH "mstg:atom0") 5 ep (B.pack [0 .. 63]) B.empty [RelocSpec 8 1 0 0]
poke off bs b = B.copy (B.take off b <> bs <> B.drop (off + B.length bs) b)
reauth b = case getU32le b 0x7C of
  Right tl -> poke 0x80 (sha256 (B.take 128 b <> B.take (fromIntegral tl) (B.drop 0xC0 b))) b
  Left _ -> b
isL (Left _) = True; isL (Right _) = False
reason (Left e) = show e; reason (Right _) = "accepted"
main = do
  (bytes, _) <- case buildPkgCas unit of { Right r -> pure r; Left e -> error (show e) }
  putStrLn ("POS-BUILD " ++ show (not (isL (buildPkgCas unit))))
  let fp1 = mkCasFingerprint "ghc-9.14" "rts-1" "jvm"
      fp2 = mkCasFingerprint "ghc-9.15" "rts-1" "jvm"
      fp3 = mkCasFingerprint "ghc-9.14" "rts-2" "jvm"
      k1 = casSourceKey fp1 "u" (utf8Encode "src") []
  putStrLn ("POS-KEY " ++ show (validCasFingerprint fp1 && k1 /= casSourceKey fp2 "u" (utf8Encode "src") []
    && k1 /= casSourceKey fp3 "u" (utf8Encode "src") [] && k1 == casSourceKey fp1 "u" (utf8Encode "src") []))
  putStrLn ("REG-WRITER-ZERO " ++ show (isL (buildPkgCas unit { puCodes = [mkCode zero32] })
    && isL (buildPkgCas unit { puWireHash = zero32 })))
  B.writeFile "good.pkg-cas" bytes
  g1 <- openPkgCas ForceMMap "good.pkg-cas"; g2 <- openPkgCas ForcePRead "good.pkg-cas"
  case (g1, g2) of
    (Right p1, Right p2) -> do
      root <- packEpochRoot p1; ce <- readCodeEntry p1 0
      putStrLn ("POS-OPEN " ++ show (either (const False) (\r -> isBoundEpochDigest r) root
        && either (const False) (\e -> ceEpoch e == mkH "epoch:0") ce))
      closePack p1; closePack p2
    _ -> error "good pack refused"
  trunc <- openPkgCas ForcePRead =<< writeTrunc bytes
  putStrLn ("NEG-TRUNC " ++ show (isL trunc))
  let zw = reauth (poke 0x0C zero32 bytes)
  B.writeFile "zero-wire.pkg-cas" zw
  zwE <- openPkgCas ForcePRead "zero-wire.pkg-cas"
  putStrLn ("REG-ZERO-WIRE " ++ show (isL zwE && "bound" `isInfixOf` reason zwE))
  dup <- openPkgCas ForcePRead =<< writeTok (reauth (poke (0xC0 + 64) (B.take 4 (B.drop 0xC0 bytes)) bytes)) "dup.pkg-cas"
  putStrLn ("NEG-DUP-TOC " ++ show (isL dup && "duplicate" `isInfixOf` reason dup))
  zlE <- openPkgCas ForcePRead =<< writeZeroLen bytes
  putStrLn ("NEG-ZERO-LEN " ++ show (isL zlE && "zero-length" `isInfixOf` reason zlE))
  zeE <- openPkgCas ForcePRead =<< writeZeroEpoch bytes
  putStrLn ("NEG-ZERO-EPOCH " ++ show (isL zeE && "bound" `isInfixOf` reason zeE))
  putStrLn ("NEG-HDR " ++ show (isL (validatePkgCasHeader (fromIntegral (B.length bytes)) (poke 0x0C zero32 (B.take 128 bytes)))
    && isL (validatePkgCasHeader 448 (B.take 64 (B.take 128 bytes)))))
writeTrunc b = B.writeFile "trunc.pkg-cas" (B.take 100 b) >> pure "trunc.pkg-cas"
writeTok b fp = B.writeFile fp b >> pure fp
writeZeroLen b = case getU32le b 0x7C of
  Right _ -> B.writeFile "zl.pkg-cas" (reauth (poke (0xC0 + 16) (renderW64 0) b)) >> pure "zl.pkg-cas"
  Left _ -> error "hdr"
renderW64 w = renderBuilder (putU64le w)
writeZeroEpoch b = case tocEntry b tagCODE of
  Just (off, len) -> do
    let sec = B.take (fromIntegral len) (B.drop (fromIntegral off) b)
        patched = poke 56 zero32 sec
        b2 = poke (fromIntegral off) patched b
    B.writeFile "ze.pkg-cas" (reauth (poke 0xC0 (renderL3 b2 off (sha256 patched)) b2)) >> pure "ze.pkg-cas"
  Nothing -> error "no code"
tocEntry b want = go (0 :: Int)
  where go i = case getU32le b (0xC0 + fromIntegral i * 64) of
          Right t | t == want -> case (getU64le b (0xC0 + fromIntegral i * 64 + 8), getU64le b (0xC0 + fromIntegral i * 64 + 16)) of
                      (Right o, Right l) -> Just (o, l); _ -> Nothing
          Right _ -> go (i + 1); Left _ -> Nothing
renderL3 b off sha = case getU32le b 0x7C of
  Right tl -> go 0 (fromIntegral tl `div` 64 :: Int)
  Left _ -> B.empty
  where go :: Int -> Int -> B.ByteString
        go _ 0 = B.empty
        go i k = (if entryOff i == off then poke 32 sha (entry i) else entry i) <> go (i + 1) (k - 1)
        entry i = B.take 64 (B.drop (0xC0 + fromIntegral i * 64) b)
        entryOff i = case getU64le (entry i) 8 of { Right o -> o; Left _ -> maxBound }
"""
JAVA = r"""
import java.nio.file.*; public class Hdr { static boolean nz(byte[] b,int o){boolean z=true; for(int i=o;i<o+32;i++) z&=b[i]==0; return !z;}
 public static void main(String[] a) throws Exception { byte[] b=Files.readAllBytes(Path.of(a[0]));
  System.out.println("magic=" + new String(b,0,8) + " wire=" + nz(b,12) + " call=" + nz(b,44) + " rts=" + nz(b,76)); } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
class PkgCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w289-g11-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath", "unix")), [])
        r = run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wno-missing-signatures", "-hide-all-packages", *pkgs,
                 f"-i{ROOT}/native-hs/mstg", "-main-is", "Main", str(cls.tmp / "Harness.hs"),
                 "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        r = subprocess.run([str(BUILD / "harness")], capture_output=True, text=True, timeout=300, cwd=cls.tmp); assert r.returncode == 0, r.stderr; cls.log = r.stdout
        (cls.tmp / "Hdr.java").write_text(JAVA, encoding="utf-8"); cls.fcp = Path(cached_javac([cls.tmp / "Hdr.java"]))
    def test_regression_zero_sentinel_refused(self):
        self.assertIn("REG-ZERO-WIRE True", self.log); self.assertIn("REG-WRITER-ZERO True", self.log)
    def test_positive_valid_pack_and_epoch_key(self):
        for line in ("POS-BUILD True", "POS-OPEN True", "POS-KEY True"): self.assertIn(line, self.log)
        java = shutil.which("java"); assert java
        for f, want in (("good.pkg-cas", "wire=true call=true rts=true"), ("zero-wire.pkg-cas", "wire=false")):
            r = run([java, "-cp", str(self.fcp), "Hdr", str(self.tmp / f)], timeout=300)
            self.assertEqual(r.returncode, 0, r.stderr); self.assertIn(want, r.stdout)
    def test_negative_truncated_cyclic(self):
        for line in ("NEG-TRUNC True", "NEG-DUP-TOC True", "NEG-ZERO-LEN True", "NEG-ZERO-EPOCH True", "NEG-HDR True"):
            self.assertIn(line, self.log)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
