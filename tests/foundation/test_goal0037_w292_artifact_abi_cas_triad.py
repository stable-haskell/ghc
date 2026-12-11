#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w292-g04: INV-COMP-008 cryptographic epoch invalidation (<=140 LOC).
Regression: malformed stamps wrapped, epoch-inconsistent CAS receipts
regenerated/reused, duplicate/empty corpus paths minted a boot epoch.
Positive: well-formed wrap+epoch round-trip (Java-verified envelope epoch),
consistent receipts reuse/regen, valid corpus verifies. Negative: empty
fingerprint components, equal-malformed epochs, stale-epoch links, forced
inconsistent receipts, empty/dup/malformed-epoch corpora all fail closed."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w292-g04"
HARNESS = r"""
module Main (main) where
import qualified ArtifactAbi as ABI
import qualified AbiReusePlanner as P
import qualified CasBoot207 as C
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
die :: String -> IO a
die m = hPutStrLn stderr m >> exitFailure
isL :: Either a b -> Bool
isL (Left _) = True; isL (Right _) = False
tgt :: ABI.TargetProfileId
tgt = ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure
good :: ABI.ArtifactABI
good = ABI.ArtifactABI tgt (ABI.wireSchemaHash "jstg-2.2") (ABI.callingClosureHash ["c"]) (ABI.rtsPrimopHash ["r"]) (ABI.exportedInterfaceHash ["i"]) ABI.epochZero
layerOf :: Either ABI.AbiMismatch a -> String
layerOf (Left m) = ABI.mismatchLayer m; layerOf (Right _) = "none"
main :: IO ()
main = do
  args <- getArgs
  dir <- case args of [d] -> return d; _ -> die "usage: harness DIR"
  let payload = ABI.utf8Bytes "payload-w292g04"
      badWire = good {ABI.abiWireSchemaHash = B.empty}
      badEpoch = good {ABI.abiBackendEpoch = ABI.BackendPassEpoch B.empty}
      badIface = good {ABI.abiExportedInterfaceHash = B.pack [1, 2, 3]}
      fp n = ABI.hashText n
      drifted = ABI.cryptographicEpoch (fp "compiler") (fp "rts2") (fp "codegen") (fp "cas")
      stable = ABI.cryptographicEpoch (fp "compiler") (fp "rts") (fp "codegen") (fp "cas")
      staleStamp = good {ABI.abiBackendEpoch = ABI.epochOf "stale"}
      envelope = ABI.wrapArtifactWithAbi good payload
  putStrLn ("REGRESSION-WRAP-MALFORMED " ++ show (isL (ABI.wrapArtifactWithAbi badWire payload) && isL (ABI.wrapArtifactWithAbi badEpoch payload) && isL (ABI.wrapArtifactWithAbi badIface payload)))
  putStrLn ("POSITIVE-WRAP-ROUNDTRIP " ++ show (case envelope of Right e -> ABI.unwrapArtifactWithAbi e == Right (good, payload); Left _ -> False))
  putStrLn ("POSITIVE-CRYPTO-STABLE " ++ show (stable == ABI.cryptographicEpoch (fp "compiler") (fp "rts") (fp "codegen") (fp "cas") && not (isL stable)))
  putStrLn ("POSITIVE-DRIFT-DIFFERS " ++ show (stable /= drifted && stable /= Left (ABI.AbiMismatch "" "")))
  putStrLn ("NEG-CRYPTO-COMPONENT " ++ show (isL (ABI.cryptographicEpoch (fp "c") (fp "r") (fp "g") B.empty)))
  putStrLn ("NEG-SAMEEPOCH-MALFORMED " ++ show (not (ABI.sameEpoch (ABI.BackendPassEpoch B.empty) (ABI.BackendPassEpoch B.empty))))
  putStrLn ("NEG-EPOCH-DRIFT-LAYER " ++ layerOf (ABI.checkEpochCompatible staleStamp good))
  putStrLn ("POSITIVE-EPOCH-COMPAT " ++ show (ABI.checkEpochCompatible good good == Right ()))
  case envelope of
    Left e -> die e
    Right env -> do
      B.writeFile (dir ++ "/envelope.bin") env
      putStrLn ("POSITIVE-UNWRAP-EPOCH " ++ show (ABI.unwrapAndCheckEpoch good env == Right payload))
      putStrLn ("NEG-UNWRAP-STALE-EPOCH " ++ show (isL (ABI.unwrapAndCheckEpoch staleStamp env)))
      putStrLn ("POSITIVE-LINK-IGNORES-EPOCH " ++ show (ABI.unwrapAndCheck staleStamp env == Right payload))
      putStrLn ("ENVELOPE-PATH " ++ (dir ++ "/envelope.bin"))
      putStrLn ("EPOCH-HEX " ++ ABI.toHex (ABI.unBackendEpoch ABI.epochZero))
  let stamp = P.CompilerBuildStamp "bin" tgt (ABI.abiWireSchemaHash good) (ABI.abiCallingAndClosureHash good) (ABI.abiRtsAndPrimopHash good) (Map.fromList [("M", ABI.abiExportedInterfaceHash good)]) ABI.epochZero
      cons = P.CachedArtifact "M" good (fp "hsem") (fp "hmstg") ABI.epochZero "bin"
      incons = cons {P.caArtifactAbi = good {ABI.abiBackendEpoch = ABI.epochOf "other"}}
      act mode c = case Map.lookup "M" (P.rpActions (P.planRebuild mode stamp (Map.fromList [("M", c)]) P.emptyGraph)) of Just a -> a; Nothing -> P.RefusedAbiMismatch "missing"
      fact c = case Map.lookup "M" (P.rpActions (P.planForcedLink stamp (Map.fromList [("M", c)]))) of Just a -> a; Nothing -> P.RefusedAbiMismatch "missing"
  putStrLn ("REGRESSION-REGEN-INCONSISTENT " ++ show (act P.ModeRegenCodegen incons == P.RecompileFromSource))
  putStrLn ("REGRESSION-REUSE-INCONSISTENT " ++ show (act P.ModeReuseAbi incons == P.RecompileFromSource))
  putStrLn ("POSITIVE-REGEN-CONSISTENT " ++ show (act P.ModeRegenCodegen cons == P.RegenBackendFromCachedMstg))
  putStrLn ("POSITIVE-REUSE-CONSISTENT " ++ show (act P.ModeReuseAbi cons == P.ReuseCached && fact cons == P.ReuseCached))
  putStrLn ("NEG-FORCED-INCONSISTENT " ++ show (fact incons == P.RefusedAbiMismatch "backendEpoch"))
  let ha = C.fnv1a64Hex "a"; hb = C.fnv1a64Hex "b"
      entries = [("a.hs", ha, hb), ("b.hs", hb, ha)]
  putStrLn ("REGRESSION-CAS-DUP-EMPTY " ++ show (C.bootEpochDigest [("a.hs", ha, hb), ("a.hs", ha, hb)] == Nothing && C.bootEpochDigest [("", ha, hb)] == Nothing))
  putStrLn ("POSITIVE-CAS-VERIFY " ++ show (case C.bootEpochDigest entries of Just e -> C.verifyBootEpoch e entries == Right e; Nothing -> False))
  putStrLn ("NEG-CAS-EMPTY " ++ show (C.bootEpochDigest [] == Nothing))
  putStrLn ("NEG-CAS-MALFORMED-EXPECTED " ++ show (isL (C.verifyBootEpoch (C.EpochHex "junk") entries)))
  putStrLn ("NEG-CAS-DUP-VERIFY " ++ show (isL (C.verifyBootEpoch (C.EpochHex (replicate 64 'a')) [("a.hs", ha, hb), ("a.hs", ha, hb)])))
"""
JAVA = """
import java.nio.file.*;
public class Probe292g04 { public static void main(String[] a) throws Exception {
  byte[] b = Files.readAllBytes(Path.of(a[0])); int len = ((b[8]&255)<<24)|((b[9]&255)<<16)|((b[10]&255)<<8)|(b[11]&255);
  int off = 12 + len + 3 + 128, hex = 0; StringBuilder sb = new StringBuilder();
  for (int i = off; i < off + 32; i++) sb.append(String.format("%02x", b[i]));
  boolean magic = b[0]=='G' && b[1]=='A' && b[2]=='B' && b[3]=='I';
  System.out.println(magic && sb.toString().equals(a[1]) ? "EPOCH-OK" : "EPOCH-BAD " + sb); } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def _jdk_bin(name):
    cands = [Path(os.environ.get("JAVA_HOME", "")) / "bin" / name, *sorted(Path("/nix/store").glob(f"*-temurin-bin-25*/bin/{name}")), *sorted(Path("/nix/store").glob(f"*-graalvm-ce-25*/bin/{name}"))]
    return next((str(c) for c in cands if c.exists()), None) or shutil.which(name)
class ArtifactAbiCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w292-g04-")); ghc = shutil.which("ghc") or str(Path.home() / ".ghcup/bin/ghc"); assert Path(ghc).exists()
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath", "process")), [])
        r = run([ghc, "--make", "-Wall", "-Werror", "-O0", "-threaded", "-hide-all-packages", *pkgs, f"-i{ROOT}/native-hs/mstg", f"-i{ROOT}/native-hs/jstg", "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        r = run([str(BUILD / "harness"), str(cls.tmp)], timeout=300); assert r.returncode == 0, r.stderr; cls.log = r.stdout
        cls.javacbin = _jdk_bin("javac"); assert cls.javacbin, "no javac (JAVA_HOME/nix temurin)"
        (cls.tmp / "Probe292g04.java").write_text(JAVA, encoding="utf-8"); cls.jcp = Path(cached_javac([cls.tmp / "Probe292g04.java"], javac_bin=cls.javacbin))
        cls.kv = dict(l.split(" ", 1) for l in cls.log.splitlines() if " " in l)
    def test_regression_fail_closed(self):
        for k in ("REGRESSION-WRAP-MALFORMED", "REGRESSION-REGEN-INCONSISTENT", "REGRESSION-REUSE-INCONSISTENT", "REGRESSION-CAS-DUP-EMPTY"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_epoch_roundtrip_and_java_envelope(self):
        for k in ("POSITIVE-WRAP-ROUNDTRIP", "POSITIVE-CRYPTO-STABLE", "POSITIVE-DRIFT-DIFFERS", "POSITIVE-EPOCH-COMPAT", "POSITIVE-UNWRAP-EPOCH", "POSITIVE-LINK-IGNORES-EPOCH", "POSITIVE-REGEN-CONSISTENT", "POSITIVE-REUSE-CONSISTENT", "POSITIVE-CAS-VERIFY"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        java = str(Path(self.javacbin).with_name("java")); assert Path(java).exists()
        r = run([java, "-cp", str(self.jcp), "Probe292g04", self.kv["ENVELOPE-PATH"], self.kv["EPOCH-HEX"]], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("EPOCH-OK", r.stdout)
    def test_negative_fail_closed(self):
        for k in ("NEG-CRYPTO-COMPONENT", "NEG-SAMEEPOCH-MALFORMED", "NEG-UNWRAP-STALE-EPOCH", "NEG-FORCED-INCONSISTENT", "NEG-CAS-EMPTY", "NEG-CAS-MALFORMED-EXPECTED", "NEG-CAS-DUP-VERIFY"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        self.assertEqual(self.kv.get("NEG-EPOCH-DRIFT-LAYER"), "backendEpoch", self.log)
        self.assertIn("validateArtifactAbi abi", (ROOT / "native-hs/mstg/ArtifactAbi.hs").read_text(encoding="utf-8"))
        self.assertIn("cachedEpochConsistent cached", (ROOT / "native-hs/mstg/AbiReusePlanner.hs").read_text(encoding="utf-8"))
        self.assertIn("bootEpochEntriesWellFormed entries", (ROOT / "native-hs/mstg/CasBoot207.hs").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
