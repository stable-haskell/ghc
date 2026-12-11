#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w289-g08: warm cache + sidecar shard binary SHA drift (INV-COMP-008).
Regression: legacy unbound-sealed entries (no binary SHA) were reused by an
epoch-bound plan while the handshake refused that cache; GhcdMain minted a
well-formed epoch from placeholder "unavailable" for any unreadable exe; the
sidecar index fingerprint bound content only, surviving binary replacement.
Positive (+): matching SHA-256 epoch reuses/reseals; daemon-bound index
handshakes; Java SHA-256 oracle (cached_javac) recomputes the epoch digest.
Negative (-): unbound/malformed/uppercase sealed epochs, stale daemon epochs
and malformed index fingerprints all fail closed."""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest, sys, re
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w289-g08/harness"; OBJ = ROOT / ".build/w289-g08/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
JAVA_SRC = r'''
import java.security.MessageDigest;
public class Sha256 {
  public static void main(String[] args) throws Exception {
    byte[] d = MessageDigest.getInstance("SHA-256").digest(System.in.readAllBytes());
    StringBuilder sb = new StringBuilder();
    for (byte x : d) sb.append(String.format("%02x", x));
    System.out.println(sb);
  }
}
'''
HARNESS = r'''
module Main (main) where
import DaemonWarmCache (WarmCache, checkWarmCacheEpochQ, emptyWarmCache, newWarmCacheQ,
  planWarmRecompile, planWarmRecompileForEpochQ, planWarmRecompileForEpochQG,
  rebindWarmCacheEpoch, validSealedWarmEpoch, warmCacheEpoch, warmCacheGeneration, warmCacheModules)
import GHC.Driver.Daemon (DaemonEpochInputs (..), daemonEpochFingerprint, daemonEpochPayload)
import IncrementalChecker (HSig (..), Hash256 (..), buildModGraph)
import SidecarShard (checkIndexEpoch, checkIndexEpochForDaemon, decodeShardSummaryForEpoch,
  emptyIndex, emptyShard, encodeShardSummaryForEpoch, indexEpochFingerprint, indexEpochFingerprintForDaemon)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO ()
failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO ()
chk n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
sig :: Integer -> HSig
sig n = HSig (Hash256 (fromInteger n) 0 0 0)
exeA, exeB :: String
exeA = replicate 64 'a'; exeB = replicate 64 'b'
inputsA, inputsB :: DaemonEpochInputs
inputsA = DaemonEpochInputs "ghc-9.14" ("jvm-rts/v1+exe-sha256:" ++ exeA) "-O1" "aarch64-apple-darwin"
inputsB = DaemonEpochInputs "ghc-9.14" ("jvm-rts/v1+exe-sha256:" ++ exeB) "-O1" "aarch64-apple-darwin"
fpA, fpB :: String
fpA = daemonEpochFingerprint inputsA; fpB = daemonEpochFingerprint inputsB
entries :: [(String, HSig, HSig)]
entries = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
dirtyOf :: Either String ([String], [String], WarmCache) -> String
dirtyOf (Right (d, c, _)) = show d ++ "/" ++ show c
dirtyOf (Left e) = "LEFT:" ++ e
main :: IO ()
main = do
  let graph = buildModGraph [("A", []), ("B", ["A"])]
      (_ld, _lc, legacyCache) = planWarmRecompile graph emptyWarmCache entries
      rLegacy = planWarmRecompileForEpochQ fpA "" graph legacyCache entries
      bound = newWarmCacheQ fpA "q1"
  chk "regression-unbound-legacy-never-reused" (dirtyOf rLegacy == "[\"A\",\"B\"]/[]")
  chk "regression-unbound-handshake-refused" (case checkWarmCacheEpochQ legacyCache fpA "" of Left e -> "unbound" `isInfixOf` e; Right () -> False)
  chk "regression-placeholder-sealed-epoch-malformed" (not (validSealedWarmEpoch "unavailable") && validSealedWarmEpoch "" && validSealedWarmEpoch fpA && not (validSealedWarmEpoch (map upHex fpA)))
  case (rLegacy, bound) of
    (Right (_d1, _c1, resealed), Right cold) -> do
      chk "positive-resealed-under-epoch-reuses" (warmCacheEpoch resealed == fpA && dirtyOf (planWarmRecompileForEpochQ fpA "" graph resealed entries) == "[]/[\"A\",\"B\"]")
      case planWarmRecompileForEpochQG (warmCacheGeneration cold) False fpA "q1" graph cold entries of
        Left e -> failWith ("P-cold: " ++ e)
        Right (d1, c1, mc1) -> do
          chk "positive-bound-cold-then-cached" (d1 == ["A", "B"] && null c1 && dirtyOf (planWarmRecompileForEpochQG (warmCacheGeneration mc1) False fpA "q1" graph mc1 entries) == "[]/[\"A\",\"B\"]")
          chk "positive-handshake-and-rebind-keep" (checkWarmCacheEpochQ mc1 fpA "q1" == Right () && fmap warmCacheModules (rebindWarmCacheEpoch mc1 fpA "q1") == Right ["A", "B"])
          chk "negative-stale-epoch-invalidates-and-refuses" (dirtyOf (planWarmRecompileForEpochQ fpB "q1" graph mc1 entries) == "[\"A\",\"B\"]/[]" && isLeft (checkWarmCacheEpochQ mc1 fpB "q1"))
    _other -> failWith "positive setup plan refused"
  chk "positive-daemon-bound-index-handshake" (checkIndexEpochForDaemon emptyIndex fpA (indexEpochFingerprintForDaemon fpA emptyIndex) == Right () && checkIndexEpoch emptyIndex (indexEpochFingerprint emptyIndex) == Right () && indexEpochFingerprintForDaemon fpA emptyIndex /= indexEpochFingerprintForDaemon fpB emptyIndex)
  chk "negative-drifted-daemon-index-refused" (case checkIndexEpochForDaemon emptyIndex fpB (indexEpochFingerprintForDaemon fpA emptyIndex) of Left e -> "stale sidecar index" `isInfixOf` e; Right () -> False)
  chk "negative-malformed-daemon-or-index-refused" (isLeft (checkIndexEpochForDaemon emptyIndex "nope" (indexEpochFingerprintForDaemon fpA emptyIndex)) && isLeft (checkIndexEpochForDaemon emptyIndex fpA "zz") && isLeft (checkIndexEpochForDaemon emptyIndex (map upHex fpA) (indexEpochFingerprintForDaemon fpA emptyIndex)))
  chk "negative-epoch-bound-summary" (case encodeShardSummaryForEpoch fpA emptyShard of Just line -> decodeShardSummaryForEpoch fpA line == Just (0, 0, 0) && decodeShardSummaryForEpoch fpB line == Nothing; Nothing -> False)
  putStrLn ("FPA " ++ fpA); putStrLn ("FPB " ++ fpB)
  putStrLn "PAYLOAD-A-BEGIN"; putStr (daemonEpochPayload inputsA); putStrLn ""; putStrLn "PAYLOAD-A-END"
  putStrLn "PAYLOAD-B-BEGIN"; putStr (daemonEpochPayload inputsB); putStrLn ""; putStrLn "PAYLOAD-B-END"
  where upHex c | 'a' <= c && c <= 'f' = toEnum (fromEnum c - 32) :: Char
                | otherwise = c
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("DaemonWarmCache.hs", "SidecarShard.hs", "GhcdMain.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in ("base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath") for x in ("-package", p)]; iconv = [f"-optl-L{d}" for d in [str(x.parent) for x in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-hide-all-packages", *pkgs, f"-i{GHCD}", f"-i{ROOT/'native-hs/codegen'}", f"-i{ROOT/'native-hs/declscc'}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN), *iconv], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class WarmShardDriftTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_regression_binary_drift_fails_closed(self):
        for n in ("regression-unbound-legacy-never-reused", "regression-unbound-handshake-refused", "regression-placeholder-sealed-epoch-malformed"):
            self.assertIn("OK " + n, self.out, n)
        main = (GHCD / "GhcdMain.hs").read_text(encoding="utf-8")
        for n in ("daemonEpochForExeHex", "liveDaemonEpoch :: Maybe String -> IO (Either String String)", "unreadable executable (binary SHA unavailable)"):
            self.assertIn(n, main)
        self.assertNotIn('-> "unavailable"', main)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_epoch_bound_reuse(self):
        for n in ("positive-resealed-under-epoch-reuses", "positive-bound-cold-then-cached", "positive-handshake-and-rebind-keep", "positive-daemon-bound-index-handshake"):
            self.assertIn("OK " + n, self.out, n)
    def test_negative_refusals_fail_closed(self):
        for n in ("negative-stale-epoch-invalidates-and-refuses", "negative-drifted-daemon-index-refused", "negative-malformed-daemon-or-index-refused", "negative-epoch-bound-summary"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_recomputes_binary_epoch(self):
        fps = dict(re.findall(r"^FP([AB]) ([0-9a-f]{64})$", self.out, re.M))
        self.assertEqual(set(fps), {"A", "B"}); self.assertNotEqual(fps["A"], fps["B"])
        java = shutil.which("java"); self.assertIsNotNone(java)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Sha256.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        for tag in ("A", "B"):
            m = re.search(rf"PAYLOAD-{tag}-BEGIN\n(.*?)PAYLOAD-{tag}-END$", self.out, re.M | re.S)
            self.assertIsNotNone(m, tag)
            payload = m.group(1)[:-1] if m.group(1).endswith("\n") else m.group(1)
            r = run([java, "-cp", str(classes), "Sha256"], 120, payload.encode())
            self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
            self.assertEqual(r.stdout.decode().strip(), fps[tag], tag)
if __name__ == "__main__":
    unittest.main()
