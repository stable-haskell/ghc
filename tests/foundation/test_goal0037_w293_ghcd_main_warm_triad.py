#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w293-g06: DaemonWarmCache/GhcdMain/SidecarShard hardening triad.
Regression: C1-control seals accepted; empty/blank modules sealed as cached;
seal-mismatch errors echoed raw seals; SHARD1 non-canonical checksum accepted;
unbounded shard decode (quadratic split on huge lines); index fingerprint
ignored shard content (same-count drift verified); splitQualified returned
empty parts; --backend refusals echoed raw argv (newline injection).
Positive (+): epoch-bound reuse, unicode seals, shard round-trips, daemon
epoch/info. Negative (-): stale epochs, duplicates, control seals/names,
drifted index fingerprints fail closed. Java oracle recomputes the SHA-256."""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w293-g06/harness"; OBJ = ROOT / ".build/w293-g06/obj"; FARM = ROOT / ".build/w293-g06/farm"; GBIN = None
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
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
import DaemonWarmCache (checkWarmCacheEpochQ, newWarmCacheQ, planWarmRecompile, planWarmRecompileForEpochQ, planWarmRecompileForEpochQG, validQuerySeal, warmCacheGeneration, warmCacheModules)
import GHC.Driver.Daemon (DaemonEpochInputs (..), daemonEpochFingerprint, daemonEpochPayload)
import IncrementalChecker (HSig (..), Hash256 (..), InlinePragma (..), ModSymIdx (..), NameSpaceTag (..), OccStrIdx (..), SymId (..), UnitIdHash (..), Wave2SigFacts (..), buildModGraph)
import SidecarShard (AstNode (..), EpochIndex (..), SourceSpan (..), checkIndexEpoch, checkIndexEpochForDaemon, decodeShardSummary, decodeShardSummaryForEpoch, emptyIndex, emptyShard, encodeShardSummary, encodeShardSummaryForEpoch, indexEpochFingerprint, indexEpochFingerprintForDaemon, insertShard, splitQualified)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO ()
failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO ()
chk n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
isRight :: Either a b -> Bool
isRight (Right _) = True; isRight (Left _) = False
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
sym0 :: SymId
sym0 = SymId (UnitIdHash 1) (ModSymIdx 1) (NameSpaceTag 1) (OccStrIdx 1)
facts0 :: Wave2SigFacts
facts0 = Wave2SigFacts "Int" 0 InlineDefault Nothing
mkIdx :: Int -> String -> EpochIndex
mkIdx col ty = insertShard emptyIndex sym0 [(SourceSpan 1 1 col 1 (col + 4), [], AstNode 7 sym0 ty facts0)] []
main :: IO ()
main = do
  let graph = buildModGraph [("A", []), ("B", ["A"])]
  case newWarmCacheQ fpA "q1" of
    Left e -> failWith ("P-setup: " ++ e)
    Right cold -> case planWarmRecompileForEpochQG (warmCacheGeneration cold) False fpA "q1" graph cold entries of
      Left e -> failWith ("P-cold: " ++ e)
      Right (d1, c1, mc1) -> do
        chk "positive-bound-cold-then-cached" (d1 == ["A", "B"] && null c1 && case planWarmRecompileForEpochQG (warmCacheGeneration mc1) False fpA "q1" graph mc1 entries of Right (_d, c, _w) -> c == ["A", "B"]; Left _ -> False) >> chk "positive-handshake" (checkWarmCacheEpochQ mc1 fpA "q1" == Right ()) >> chk "positive-unicode-seal-kept" (validQuerySeal "pkg-\233" && isRight (newWarmCacheQ fpA "pkg-\233"))
        chk "regression-c1-seal-refused" (not (validQuerySeal "a\133b") && not (validQuerySeal "a\147b") && isLeft (newWarmCacheQ fpA "a\133b") && isLeft (planWarmRecompileForEpochQ fpA "a\133b" graph mc1 entries)) >> chk "regression-empty-module-refused" (isLeft (planWarmRecompileForEpochQ fpA "q1" graph mc1 [("", sig 1, sig 11)]) && isLeft (planWarmRecompileForEpochQ fpA "q1" graph mc1 [("A B", sig 1, sig 11)]) && case planWarmRecompile graph mc1 [("", sig 1, sig 11)] of (d, c, w) -> null d && null c && null (warmCacheModules w))
        chk "regression-seal-mismatch-no-raw-echo" (case checkWarmCacheEpochQ mc1 fpA "q2" of Left e -> "query seal mismatch" `isInfixOf` e && not ("q1" `isInfixOf` e) && not ("q2" `isInfixOf` e); Right () -> False) >> chk "regression-shard1-noncanonical-checksum" (decodeShardSummary "SHARD1|0|0|0|0249681728" == Nothing && decodeShardSummary "SHARD1|0|0|0|249681728" == Just (0, 0, 0))
        chk "regression-index-fingerprint-content-sensitive" (indexEpochFingerprint (mkIdx 1 "Int") /= indexEpochFingerprint (mkIdx 9 "Int") && indexEpochFingerprint (mkIdx 1 "Int") /= indexEpochFingerprint (mkIdx 1 "Bool") && indexEpochFingerprint (mkIdx 1 "Int") == indexEpochFingerprint (mkIdx 1 "Int")) >> chk "regression-splitqualified-empty-parts" (splitQualified "Mod." == (Nothing, "Mod.") && splitQualified ".inc" == (Nothing, ".inc") && splitQualified "." == (Nothing, ".") && splitQualified "" == (Nothing, ""))
        chk "positive-splitqualified" (splitQualified "Lib.inc" == (Just "Lib", "inc") && splitQualified "A.B.C" == (Just "A.B", "C") && splitQualified "inc" == (Nothing, "inc")) >> chk "positive-shard-roundtrips" (decodeShardSummary (encodeShardSummary emptyShard) == Just (0, 0, 0) && checkIndexEpoch (mkIdx 1 "Int") (indexEpochFingerprint (mkIdx 1 "Int")) == Right () && case encodeShardSummaryForEpoch fpA emptyShard of Just line -> decodeShardSummaryForEpoch fpA line == Just (0, 0, 0); Nothing -> False)
        chk "negative-stale-epoch-refused" (isLeft (checkWarmCacheEpochQ mc1 fpB "q1") && case planWarmRecompileForEpochQ fpB "q1" graph mc1 entries of Right (d, c, _w) -> d == ["A", "B"] && null c; Left _ -> False) >> chk "negative-duplicate-and-tab-seal-refused" (isLeft (planWarmRecompileForEpochQG (warmCacheGeneration mc1) False fpA "q1" graph mc1 (entries ++ entries)) && isLeft (planWarmRecompileForEpochQ fpA "a\tb" graph mc1 entries)) >> chk "negative-control-module-name-refused" (isLeft (planWarmRecompileForEpochQ fpA "q1" graph mc1 [("A\133B", sig 1, sig 11)]))
        chk "negative-drifted-index-refused" (isLeft (checkIndexEpochForDaemon (mkIdx 1 "Int") fpB (indexEpochFingerprintForDaemon fpA (mkIdx 1 "Int"))) && null (indexEpochFingerprintForDaemon "nope" emptyIndex)) >> chk "regression-oversized-summary-refused" (decodeShardSummary (replicate 100000 'x') == Nothing && decodeShardSummaryForEpoch fpA (replicate 100000 'x') == Nothing)
  putStrLn ("FPA " ++ fpA); putStrLn ("FPB " ++ fpB)
  putStrLn "PAYLOAD-A-BEGIN"; putStr (daemonEpochPayload inputsA); putStrLn ""; putStrLn "PAYLOAD-A-END"
  putStrLn "PAYLOAD-B-BEGIN"; putStr (daemonEpochPayload inputsB); putStrLn ""; putStrLn "PAYLOAD-B-END"
'''
def run(cmd, timeout=1200, inp=None, env=None, cwd=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp, env=env, cwd=cwd)
def build_harness():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or ""); assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("DaemonWarmCache.hs", "SidecarShard.hs", "GhcdMain.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in ("base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath") for x in ("-package", p)]; iconv = [f"-optl-L{d}" for d in [str(x.parent) for x in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-hide-all-packages", *pkgs, f"-i{GHCD}", f"-i{ROOT/'native-hs/codegen'}", f"-i{ROOT/'native-hs/declscc'}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN), *iconv], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def build_binary():
    global GBIN
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or ""); assert ghc, "pinned GHC 9.14 not found"
    FARM.mkdir(parents=True, exist_ok=True); GBIN = FARM / "ghcd-bin"; obj = FARM / "obj"
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix", "ghc", "ghc-boot", "process", "time") for x in ("-package", p)]
    dirs = [f"-i{ROOT/'native-hs'/d}" for d in ("ghcd", "mstg", "codegen", "clr", "jstg", "declscc", "driver", "wasmgc", "llvm", "frontend-tools")]
    iconv = [f"-optl-L{d}" for d in [str(x.parent) for x in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]] if sys.platform == "darwin" else ["-optl-lcrypto"]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wredundant-constraints", "-Wmissing-export-lists", "-Wno-name-shadowing", "-Wno-identities", "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *dirs, str(GHCD / "GhcdMain.hs"), "-outputdir", str(obj), "-o", str(GBIN), *iconv], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class GhcdMainWarmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build_harness(); build_binary(); r = run([str(BIN)], 600); assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore"); cls.out = r.stdout.decode(errors="ignore")
    def test_regression_holes_closed(self):
        for n in ("regression-c1-seal-refused", "regression-empty-module-refused", "regression-seal-mismatch-no-raw-echo", "regression-shard1-noncanonical-checksum", "regression-index-fingerprint-content-sensitive", "regression-splitqualified-empty-parts", "regression-oversized-summary-refused"): self.assertIn("OK " + n, self.out, n)
        r = run([str(GBIN), "--backend", "jvm\nINJECTED"], 300); self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b""); self.assertNotIn(b"\nINJECTED", r.stderr); self.assertIn(b"unknown backend", r.stderr)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), []); self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_paths(self):
        for n in ("positive-bound-cold-then-cached", "positive-handshake", "positive-unicode-seal-kept", "positive-splitqualified", "positive-shard-roundtrips"): self.assertIn("OK " + n, self.out, n)
        r = run([str(GBIN), "--backend", "jvm"], 300); self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")); self.assertIn(b"jvm", r.stdout)
        r = run([str(GBIN), "--daemon"], 300, b"epoch\nquit\n"); self.assertEqual(r.returncode, 0); self.assertRegex(r.stdout.decode(), r"(?m)^epoch: [0-9a-f]{64}$")
        r = run([str(GBIN), "--daemon", "--target=jvm"], 300, b"info\nquit\n"); self.assertEqual(r.returncode, 0); self.assertIn(b"target: jvm", r.stdout)
    def test_negative_refusals(self):
        for n in ("negative-stale-epoch-refused", "negative-duplicate-and-tab-seal-refused", "negative-control-module-name-refused", "negative-drifted-index-refused"): self.assertIn("OK " + n, self.out, n)
        r = run([str(GBIN), "--backend", "jvm", "jvm"], 300); self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
    def test_java_oracle_recomputes_binary_epoch(self):
        fps = dict(re.findall(r"^FP([AB]) ([0-9a-f]{64})$", self.out, re.M)); self.assertEqual(set(fps), {"A", "B"}); self.assertNotEqual(fps["A"], fps["B"])
        java = shutil.which("java"); self.assertIsNotNone(java)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Sha256.java"; src.write_text(JAVA_SRC, encoding="utf-8"); classes = cached_javac([src])
        for tag in ("A", "B"):
            m = re.search(rf"PAYLOAD-{tag}-BEGIN\n(.*?)PAYLOAD-{tag}-END$", self.out, re.M | re.S); self.assertIsNotNone(m, tag)
            payload = m.group(1)[:-1] if m.group(1).endswith("\n") else m.group(1)
            r = run([java, "-cp", str(classes), "Sha256"], 120, payload.encode()); self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")); self.assertEqual(r.stdout.decode().strip(), fps[tag], tag)
if __name__ == "__main__":
    unittest.main()
