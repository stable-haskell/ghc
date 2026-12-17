#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w311 AbiReusePlanner/ArtifactAbi/CoreSem/CAS audit.
Regression: ArtifactAbi accepted trailing envelope bytes, the all-zero
sentinel fingerprint, overlong/surrogate UTF-8 (refusing valid 4-byte),
and duplicate/trailing JSON. Positive (+): honest round-trips/reuse hold.
Negative (-): every corrupt shape fails closed. Real Haskell, offline.
"""
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PROBE = r"""
module Main (main) where
import qualified AbiReusePlanner as P
import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
valid :: ABI.ArtifactABI
valid = ABI.ArtifactABI (ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure)
  (B.pack (replicate 32 17)) (B.pack (replicate 32 34)) (B.pack (replicate 32 51))
  (B.pack (replicate 32 68)) (ABI.BackendPassEpoch (B.pack (replicate 32 85)))
zero :: ABI.ArtifactABI
zero = valid { ABI.abiWireSchemaHash = B.pack (replicate 32 0)
             , ABI.abiCallingAndClosureHash = B.pack (replicate 32 0)
             , ABI.abiRtsAndPrimopHash = B.pack (replicate 32 0)
             , ABI.abiExportedInterfaceHash = B.pack (replicate 32 0)
             , ABI.abiBackendEpoch = ABI.BackendPassEpoch (B.pack (replicate 32 0)) }
isRight :: Either a b -> Bool
isRight (Right _) = True
isRight (Left _) = False
main :: IO ()
main = do
  let payload = B.pack [1, 2, 3]
  case ABI.wrapArtifactWithAbi valid payload of
    Left e -> putStrLn ("WRAPFAIL " ++ e)
    Right env -> do
      putStrLn ("roundtrip=" ++ show (isRight (ABI.unwrapArtifactWithAbi env)))
      putStrLn ("trailing-refused=" ++ show (not (isRight (ABI.unwrapArtifactWithAbi (env `B.append` B.pack [9])))))
      putStrLn ("truncated-refused=" ++ show (not (isRight (ABI.unwrapArtifactWithAbi (B.init env)))))
  putStrLn ("zero-link-refused=" ++ show (not (isRight (ABI.checkLinkCompatible zero zero))))
  putStrLn ("zero-validate-refused=" ++ show (not (isRight (ABI.validateArtifactAbi zero))))
  putStrLn ("zero-epoch-refused=" ++ show (not (ABI.sameEpoch (ABI.abiBackendEpoch zero) (ABI.abiBackendEpoch zero))))
  putStrLn ("zero-wrap-refused=" ++ show (not (isRight (ABI.wrapArtifactWithAbi zero (B.pack [1])))))
  putStrLn ("valid-link=" ++ show (isRight (ABI.checkLinkCompatible valid valid)))
  putStrLn ("json-roundtrip=" ++ show (ABI.artifactAbiFromJson (ABI.artifactAbiToJson valid) == Right valid))
  let js = ABI.artifactAbiToJson valid
      dup = take (length js - 1) js ++ ",\"wire\":\"" ++ replicate 64 '0' ++ "\"}"
  putStrLn ("json-dup-refused=" ++ show (not (isRight (ABI.artifactAbiFromJson dup))))
  putStrLn ("json-trailing-refused=" ++ show (not (isRight (ABI.artifactAbiFromJson (js ++ " junk")))))
  let astral = valid { ABI.abiTarget = ABI.TargetProfileId "ghc-\128512" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure }
  case ABI.wrapArtifactWithAbi astral payload of
    Left _ -> putStrLn "astral-roundtrip=False"
    Right env -> putStrLn ("astral-roundtrip=" ++ show (ABI.unwrapArtifactWithAbi env == Right (astral, payload)))
  case ABI.wrapArtifactWithAbi valid payload of
    Left _ -> putStrLn "badutf8-refused=False"
    Right env -> do
      let patch bs = B.pack (take 12 (B.unpack env) ++ bs ++ drop (12 + length bs) (B.unpack env))
      putStrLn ("overlong-refused=" ++ show (not (isRight (ABI.decodeAbiHeader (patch [0xC0, 0x81])))))
      putStrLn ("surrogate-refused=" ++ show (not (isRight (ABI.decodeAbiHeader (patch [0xED, 0xA0, 0x80])))))
  let tgt = ABI.abiTarget valid
      epoch = ABI.abiBackendEpoch valid
      stamp w c r e = P.CompilerBuildStamp "newbin" tgt w c r (Map.fromList [("m:GHC.Base", e)]) epoch
      cached abi = P.CachedArtifact "m:GHC.Base" abi (B.pack (replicate 32 99)) (B.pack (replicate 32 98)) (ABI.abiBackendEpoch abi) "oldbin"
      graph = P.DependencyGraph (Map.fromList [("m:GHC.Base", [])])
      act s abi = P.rpActions (P.planRebuild P.ModeReuseAbi s (Map.fromList [("m:GHC.Base", cached abi)]) graph)
  putStrLn ("planner-honest-reuse=" ++ show (act (stamp (ABI.abiWireSchemaHash valid) (ABI.abiCallingAndClosureHash valid) (ABI.abiRtsAndPrimopHash valid) (ABI.abiExportedInterfaceHash valid)) valid == Map.fromList [("m:GHC.Base", P.ReuseCached)]))
  putStrLn ("planner-zero-recompile=" ++ show (act (stamp (B.pack (replicate 32 0)) (B.pack (replicate 32 0)) (B.pack (replicate 32 0)) (B.pack (replicate 32 0))) zero == Map.fromList [("m:GHC.Base", P.RecompileFromSource)]))
"""


def _ghc():
    for cand in (os.environ.get("PINNED_GHC", ""), "/Users/angerman/.ghcup/bin/ghc-9.14.1", shutil.which("ghc") or ""):
        if cand and Path(cand).is_file():
            return cand
    return None


class AbiBoundDigestTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("pinned GHC 9.14 not found")
        cls.tmp = tempfile.TemporaryDirectory()
        root = Path(cls.tmp.name)
        probe = root / "Probe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        cmd = [ghc, "--make", "-Wall", "-Werror", "-threaded", "-hide-all-packages",
               "-package", "base", "-package", "bytestring", "-package", "containers",
               "-i" + str(ROOT / "native-hs/mstg"), "-i" + str(ROOT / "native-hs/jstg"),
               "-main-is", "Main", str(probe), "-outputdir", str(root / "obj"),
               "-o", str(root / "probe")]
        built = subprocess.run(cmd, capture_output=True, text=True, timeout=300, env=env)
        if built.returncode != 0:
            raise AssertionError("probe build failed:\n" + built.stdout + built.stderr)
        run = subprocess.run([str(root / "probe")], capture_output=True, text=True, timeout=60, env=env)
        if run.returncode != 0:
            raise AssertionError("probe run failed: " + run.stderr)
        cls.out = run.stdout

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def _yes(self, key):
        self.assertIn(key + "=True", self.out)

    def test_regression_trailing_and_zero_sentinel_refused(self):
        self._yes("trailing-refused")
        self._yes("zero-link-refused")
        self._yes("zero-validate-refused")
        self._yes("zero-epoch-refused")
        self._yes("zero-wrap-refused")
        self._yes("planner-zero-recompile")

    def test_positive_honest_roundtrips_and_reuse(self):
        self._yes("roundtrip")
        self._yes("valid-link")
        self._yes("json-roundtrip")
        self._yes("astral-roundtrip")
        self._yes("planner-honest-reuse")

    def test_negative_corrupt_shapes_fail_closed(self):
        self._yes("truncated-refused")
        self._yes("json-dup-refused")
        self._yes("json-trailing-refused")
        self._yes("overlong-refused")
        self._yes("surrogate-refused")


if __name__ == "__main__":
    unittest.main(verbosity=2)
