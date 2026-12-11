#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w284-s7b INV-QUAL-007 triad: INV-COMP-008 stale-reuse refusal (<=140 LOC).

Regression: empty/short-but-equal SHA256 layer hashes, same-lane target
profile drift (tpGhcSource), and empty H_mstg checkpoints were served as
ReuseCached / RegenBackendFromCachedMstg, and planForcedLink refused 0.
Positive (+): valid 32-byte stamps reuse (binary-hash-only drift still
reuses under ModeReuseAbi), cross-lane artifacts stay untouched, and a
matching-fingerprint stamped write skips a byte-identical rewrite.
Negative (-): empty/short/drifted wire+RTS fingerprints, same-lane target
drift, empty checkpoint, empty legacy binary hash, forced-link drift,
and malformed/drifted UnifiedReuse fingerprints all fail closed
(recompile / refuse / rewrite), never silent reuse.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
PROBE = r'''
module Main (main) where
import qualified AbiReusePlanner as P
import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as Map
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import UnifiedReuse (isSha256, sameFingerprint, writeBytesReuseStamped)
tgt :: ABI.TargetProfileId
tgt = ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure
wire, calling, rts, fp, fp2 :: B.ByteString
wire = ABI.wireSchemaHash "jstg-2.2"; calling = ABI.callingClosureHash ["c:v1"]
rts = ABI.rtsPrimopHash ["rts:v1"]; fp = ABI.hashText "epoch-v1"; fp2 = ABI.hashText "epoch-v2"
mkArt :: ABI.TargetProfileId -> B.ByteString -> B.ByteString -> B.ByteString -> P.CachedArtifact
mkArt t w c r = P.CachedArtifact { P.caModule="M", P.caArtifactAbi=ABI.ArtifactABI t w c r (ABI.exportedInterfaceHash ["i:1"]) ABI.epochZero, P.caHsem=ABI.hashText "h", P.caHmstg=ABI.hashText "mh", P.caBackendEpoch=ABI.epochZero, P.caCompilerBinaryHash="old" }
mkStamp :: ABI.TargetProfileId -> B.ByteString -> B.ByteString -> B.ByteString -> String -> P.CompilerBuildStamp
mkStamp t w c r b = P.CompilerBuildStamp { P.cbCompilerBinaryHash=b, P.cbTarget=t, P.cbWireSchemaHash=w, P.cbCallingAndClosureHash=c, P.cbRtsAndPrimopHash=r, P.cbPerModuleInterface=Map.empty, P.cbBackendEpoch=ABI.epochZero }
act :: P.ReuseMode -> P.CompilerBuildStamp -> P.CachedArtifact -> P.RebuildAction
act m s a = case Map.lookup "M" (P.rpActions (P.planRebuild m s (Map.fromList [("M",a)]) P.emptyGraph)) of { Just x -> x; Nothing -> P.RecompileFromSource }
refused :: P.CompilerBuildStamp -> P.CachedArtifact -> Int
refused s a = P.planRefusedCount (P.planForcedLink s (Map.fromList [("M",a)]))
main :: IO ()
main = do
  let good = mkArt tgt wire calling rts; st = mkStamp tgt wire calling rts "new"
      driftT = tgt { ABI.tpGhcSource="ghc-9.15" }
      clrT = tgt { ABI.tpBackend=ABI.TargetClr10 }
      checks =
        [ ("pos-valid-reuse", act P.ModeReuseAbi st good == P.ReuseCached)
        , ("pos-valid-regen", act P.ModeRegenCodegen st good == P.RegenBackendFromCachedMstg)
        , ("pos-crosslane-untouched", act P.ModeReuseAbi st (mkArt clrT wire calling rts) == P.ReuseCached)
        , ("pos-legacy-same-binary", act P.ModeStrictLegacy (mkStamp tgt wire calling rts "old") good == P.ReuseCached)
        , ("neg-empty-wire-equal", act P.ModeReuseAbi (mkStamp tgt B.empty calling rts "new") (mkArt tgt B.empty calling rts) == P.RecompileFromSource)
        , ("neg-short-rts-equal", act P.ModeReuseAbi (mkStamp tgt wire calling (B.take 31 rts) "new") (mkArt tgt wire calling (B.take 31 rts)) == P.RecompileFromSource)
        , ("neg-drifted-rts", act P.ModeReuseAbi (mkStamp tgt wire calling (ABI.rtsPrimopHash ["rts:v2"]) "new") good == P.RecompileFromSource)
        , ("neg-samelane-target-drift", act P.ModeReuseAbi (mkStamp driftT wire calling rts "new") good == P.RecompileFromSource)
        , ("neg-regen-empty-hmstg", act P.ModeRegenCodegen st (good { P.caHmstg=B.empty }) == P.RecompileFromSource)
        , ("neg-legacy-empty-binary", act P.ModeStrictLegacy (mkStamp tgt wire calling rts "") (good { P.caCompilerBinaryHash="" }) == P.RecompileFromSource)
        , ("neg-forced-target-drift", refused (mkStamp driftT wire calling rts "new") good == 1)
        , ("neg-forced-empty-wire", refused (mkStamp tgt B.empty calling rts "new") (mkArt tgt B.empty calling rts) == 1)
        , ("neg-fp-malformed", not (isSha256 B.empty) && not (sameFingerprint B.empty B.empty) && sameFingerprint fp fp && not (sameFingerprint fp fp2))
        ]
  dir <- getTemporaryDirectory; let path = dir </> "w284-s7b-reuse.bin"; bytes = BC.pack "artifact"
  _ <- writeBytesReuseStamped False fp fp path bytes
  rSame <- writeBytesReuseStamped True fp fp path bytes
  rDrift <- writeBytesReuseStamped True fp fp2 path bytes
  rEmpty <- writeBytesReuseStamped True B.empty B.empty path bytes
  let wchecks = [ ("pos-stamped-skip", rSame == Right False), ("neg-stamped-drift-writes", rDrift == Right True), ("neg-stamped-empty-writes", rEmpty == Right True) ]
  mapM_ (\(n,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) (checks ++ wchecks)
  removeFile path
  if all snd (checks ++ wchecks) then return () else exitFailure
'''
def _ghc() -> str | None:
    found = shutil.which("ghc")
    if found: return found
    cand = Path.home() / ".ghcup" / "bin" / "ghc"
    return str(cand) if cand.is_file() else None
_CACHE: list[subprocess.CompletedProcess] = []
def _run_probe() -> subprocess.CompletedProcess | None:
    if _CACHE: return _CACHE[0]
    result = _run_probe_fresh()
    if result is not None: _CACHE.append(result)
    return result
def _run_probe_fresh() -> subprocess.CompletedProcess | None:
    ghc = _ghc()
    if ghc is None: return None
    with tempfile.TemporaryDirectory(prefix="w284s7b-") as td:
        src = Path(td) / "Probe.hs"; src.write_text(PROBE, encoding="utf-8")
        flags = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
                 "-Wmissing-export-lists", "--make", str(src), "-inative-hs/mstg",
                 "-inative-hs/jstg", "-outputdir", str(Path(td) / "out"), "-o", str(Path(td) / "probe")]
        build = subprocess.run([ghc, *flags], cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        if build.returncode != 0: return build
        return subprocess.run([str(Path(td) / "probe")], capture_output=True, text=True, timeout=120)
POS = ("pos-valid-reuse", "pos-valid-regen", "pos-crosslane-untouched", "pos-legacy-same-binary", "pos-stamped-skip")
NEG = ("neg-empty-wire-equal", "neg-short-rts-equal", "neg-drifted-rts", "neg-samelane-target-drift",
       "neg-regen-empty-hmstg", "neg-legacy-empty-binary", "neg-forced-target-drift",
       "neg-forced-empty-wire", "neg-fp-malformed", "neg-stamped-drift-writes", "neg-stamped-empty-writes")
class ReuseShaDriftTriad(unittest.TestCase):
    def test_positive_valid_stamps_reuse(self) -> None:
        r = _run_probe()
        if r is None: self.skipTest("ghc unavailable")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for m in POS: self.assertIn("PASS " + m, r.stdout)
    def test_negative_drift_fails_closed(self) -> None:
        r = _run_probe()
        if r is None: self.skipTest("ghc unavailable")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for m in NEG: self.assertIn("PASS " + m, r.stdout)
        self.assertNotIn("FAIL ", r.stdout)
    def test_regression_source_pins(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        planner = (MSTG / "AbiReusePlanner.hs").read_text(encoding="utf-8")
        reuse = (MSTG / "UnifiedReuse.hs").read_text(encoding="utf-8")
        self.assertIn("validSha256", planner); self.assertIn("sameBackendLane", planner)
        self.assertIn("writeBytesReuseStamped", reuse); self.assertIn("sameFingerprint", reuse)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
