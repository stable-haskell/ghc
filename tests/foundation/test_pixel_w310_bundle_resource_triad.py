#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w310 bundle/resource/policy hardening.
Regression shapes (admitted before, refused after): extra admission
snapshots ignored, duplicate requests double-admitted, empty digests
verified, vacuous admission, unrenderable readable paths staging a silent deny-only profile, digest parser splitting before bounding."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main where
import BootCanonicalJson (decodeBootCanonical)
import CompilerPolicy (StageInputs(..))
import Control.Exception (IOException, catch)
import Control.Monad (forM_)
import Data.Char (chr)
import Data.List (intercalate, isInfixOf)
import InstalledResources (DigestRequest(..), DigestSnapshot(..), DiscoveredResources(..), InstalledLayout(..), JavaBinding(..), ResourceRefusal(..))
import ResourceAdmission (admitResources, maxAdmittedDigests)
import ResourceDigestBatch (parseSha256ZeroOutput, planDigestBatches)
import StagePolicyIO (canonicalStagePaths, makePolicyDir, resolveExecTarget, validStagePathShape, withFreshPolicyRoot, withStagedPolicy)
import System.Directory (canonicalizePath, createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getExecutablePath)
import System.FilePath ((</>))
pr n v = putStrLn (n ++ " => " ++ v)
acc s = either (const "refuse") (const "accept") (decodeBootCanonical s)
lay = InstalledLayout "/h" "/h/fe" "/h/c" "/h/r" "/h/b" "/h/v" "/h/rts" "/h/nat" "/h/lic" "/h/sch" "/h/idx" "/h/jdk" "/h/tools" "/h/roots" "/h/seeds" "/h/ps"
disc rs = DiscoveredResources lay SearchPathJava [] [] rs ["obl"] [] [] []
snap l p e s = DigestSnapshot (DigestRequest l p e) s
rqA = DigestRequest "frontend" "/h/fe" (Just "aa11")
rqB = DigestRequest "jar" "/h/c" Nothing
good = [snap "frontend" "/h/fe" (Just "aa11") "aa11", snap "jar" "/h/c" Nothing "bb22"]
adm rs ss = either (\e -> "refuse:" ++ refusalDetail e) (const "accept") (admitResources (disc rs) ss)
widetext n = "[" ++ intercalate "," (replicate n "0") ++ "]"
rec p = map (fromIntegral . fromEnum) (replicate 64 'a' ++ " *") ++ map (fromIntegral . fromEnum) p ++ [0]
tryRemove p = removeDirectoryRecursive p `catch` \(_ :: IOException) -> pure ()
stageLeg self root fileName tag = do
  let dir = root </> ("case-" ++ tag); file = dir </> fileName
  createDirectory dir >> writeFile file "x"
  canon <- canonicalStagePaths [file]
  outcome <- withFreshPolicyRoot root ("w310" ++ tag) $ \fresh -> do
    mp <- makePolicyDir (fresh </> "policy")
    case mp of
      Left why -> pure ("refused:" ++ why)
      Right pd -> do
        mw <- makePolicyDir (fresh </> "work")
        case mw of
          Left why -> pure ("refused:" ++ why)
          Right wd -> do
            let inp = StageInputs [file] [wd] ["/usr/bin/env", "/usr/bin/sandbox-exec", self] [("PATH", "/usr/bin:/bin"), ("LC_ALL", "C"), ("TMPDIR", wd)]
            staged <- withStagedPolicy pd inp $ \(_e, profile) -> readFile profile >>= \content -> pure (if "(allow file-read*" `isInfixOf` content then "granted" else "deny-only")
            pure (either ("refused:" ++) id staged)
  pure ("canon=" ++ either (const "refuse") (const "accept") canon ++ " stage=" ++ either id id outcome)
main = do
  forM_ [("dupkey", "{\"a\":0,\"a\":1}"), ("misorder", "{\"b\":0,\"a\":1}"), ("surrlit", "\"" ++ [chr 0xd800] ++ "\""), ("neg", "[-1]"), ("lead0", "[01]"), ("overflow", "[2147483648]"), ("ok", "{\"a\":0,\"b\":[true,false]}"), ("deep512", replicate 512 '[' ++ "0" ++ replicate 512 ']'), ("deep513", replicate 513 '[' ++ "0" ++ replicate 513 ']'), ("siblings", "[" ++ widetext 32768 ++ "," ++ widetext 32768 ++ "]")] $ \(n, s) -> pr ("BOOT-" ++ n) (acc s)
  pr "ADM-ok" (adm [rqA, rqB] good) >> pr "ADM-extra" (adm [rqA, rqB] (good ++ [snap "other" "/h/z" Nothing "cc33"])) >> pr "ADM-dupreq" (adm [rqA, rqA] [snap "frontend" "/h/fe" (Just "aa11") "aa11"])
  pr "ADM-emptysha" (adm [DigestRequest "x" "/h/x" (Just "")] [snap "x" "/h/x" (Just "") ""]) >> pr "ADM-vacuous" (adm [] []) >> pr "ADM-dropped" (adm [rqA, rqB] (take 1 good))
  pr "ADM-dupsnap" (adm [rqA, rqB] (good ++ take 1 good)) >> pr "ADM-changed" (adm [rqA, rqB] (snap "frontend" "/h/fe" (Just "aa11") "zz99" : drop 1 good)) >> pr "ADM-cap" (adm (replicate (maxAdmittedDigests + 1) rqA) good)
  pr "DIG-ok" (either id (const "accept") (parseSha256ZeroOutput ["a"] (rec "a"))) >> pr "DIG-oversize" (either id (const "accept") (parseSha256ZeroOutput ["a"] (rec "a" ++ rec "b")))
  pr "DIG-plan4096" (either (const "refuse") (const "accept") (planDigestBatches (replicate 4096 "x"))) >> pr "DIG-plan4097" (either (const "refuse") (const "accept") (planDigestBatches (replicate 4097 "x")))
  pr "SHAPE-quote" (show (validStagePathShape "/tmp/a\"b")) >> pr "SHAPE-backslash" (show (validStagePathShape "/tmp/a\\b")) >> pr "SHAPE-space" (show (validStagePathShape "/tmp/a b"))
  ex <- resolveExecTarget "/tmp/with\"quote/tool"
  pr "EXEC-quote" (either id (const "accept") ex)
  tmp <- getTemporaryDirectory >>= canonicalizePath
  let root = tmp </> "w310-triad-root"
  tryRemove root >> createDirectory root
  self <- getExecutablePath >>= canonicalizePath
  pr "STAGE-clean" =<< stageLeg self root "with space" "clean"
  pr "STAGE-quote" =<< stageLeg self root "with\"quote" "quo"
  tryRemove root
'''
OUT: dict[str, str] = {}
BIN: Path | None = None
def setUpModule() -> None:
    global OUT, BIN
    pinned = os.environ.get("PINNED_GHC")
    g = pinned if pinned and Path(pinned).exists() else shutil.which("ghc")
    if g is None:
        return
    tmp = Path(tempfile.mkdtemp(prefix="w310-triad-")); src = tmp / "W310Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    cmd = [g, "--make", "-Wall", "-Werror", "-threaded", "-hide-all-packages",
           "-package", "base", "-package", "directory", "-package", "filepath", "-package", "unix",
           "-package", "bytestring", "-package", "text", "-package", "containers",
           "-inative-hs/driver", "-inative-hs/frontend-tools", "-inative-hs/jstg", "-inative-hs/native-cli",
           str(src), "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe")]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT), env=env)
    assert proc.returncode == 0, proc.stderr[-2000:]
    BIN = tmp / "probe"
    proc = subprocess.run([str(BIN)], capture_output=True, text=True, timeout=120, cwd=str(ROOT), env=env)
    assert proc.returncode == 0, proc.stderr[-2000:]
    for line in proc.stdout.splitlines():
        name, _, verdict = line.partition(" => ")
        OUT[name] = verdict
def tearDownModule() -> None:
    if BIN is not None:
        shutil.rmtree(BIN.parent, ignore_errors=True)
def need(t: unittest.TestCase) -> None:
    if BIN is None:
        t.skipTest("no GHC available")
class Regression(unittest.TestCase):
    def test_admission_exact_coverage(self) -> None:
        need(self)
        for needle, key in [("unmatched digest snapshot", "ADM-extra"), ("duplicated digest request", "ADM-dupreq"), ("empty digest snapshot", "ADM-emptysha"), ("vacuous admission", "ADM-vacuous"), ("exceeds admission cap", "ADM-cap")]:
            self.assertIn(needle, OUT[key])
    def test_stage_refuses_unrenderable(self) -> None:
        need(self)
        self.assertIn("canon=refuse", OUT["STAGE-quote"])
        self.assertIn("cannot be staged", OUT["STAGE-quote"]); self.assertIn("cannot be staged", OUT["EXEC-quote"])
        self.assertEqual(OUT["SHAPE-quote"], "False")
    def test_source_pins(self) -> None:
        self.assertIn("unmatched digest snapshot", (DRIVER / "ResourceAdmission.hs").read_text())
        self.assertIn("renderableStagePath", (DRIVER / "StagePolicyIO.hs").read_text())
        self.assertIn("exceeds the expected record bytes", (DRIVER / "ResourceDigestBatch.hs").read_text())
class Positive(unittest.TestCase):
    def test_happy_paths(self) -> None:
        need(self)
        for n in ("BOOT-ok", "BOOT-deep512", "BOOT-siblings", "ADM-ok", "DIG-ok", "DIG-plan4096"):
            self.assertEqual(OUT[n], "accept", n)
        self.assertIn("stage=granted", OUT["STAGE-clean"])
        self.assertEqual(OUT["SHAPE-space"], "True")
class Negative(unittest.TestCase):
    def test_boot_and_admission_refusals(self) -> None:
        need(self)
        for n in ("BOOT-dupkey", "BOOT-misorder", "BOOT-surrlit", "BOOT-neg", "BOOT-lead0", "BOOT-overflow", "BOOT-deep513"):
            self.assertEqual(OUT[n], "refuse", n)
        self.assertIn("no digest snapshot", OUT["ADM-dropped"])
        self.assertIn("duplicated digest snapshot", OUT["ADM-dupsnap"])
        self.assertIn("changed; refusing substitution", OUT["ADM-changed"])
    def test_digest_and_shape_refusals(self) -> None:
        need(self)
        self.assertIn("expected record bytes", OUT["DIG-oversize"])
        self.assertEqual(OUT["DIG-plan4097"], "refuse")
        self.assertEqual(OUT["SHAPE-backslash"], "False")
