#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w310 unified flags, ways, reuse epoch.
Regression: -j/-working-dir unknown or loosely stripped (-j0,
--jobs=abc, trailing -j); -dynamic-too up-front strip could swallow
operands; empty --mstg-out= accepted; truncated FNV epoch seed.
Plus: strict -j[N]/--jobs, bare -j, -working-dir, way aliases, FNV
tag. Negative: zero/empty/overflow counts, bad operands, malformed
epochs, unknown targets. Fresh stage1 driven via triple-named
mode; pipeline/intree/driver surfaces source-scanned.
"""
from __future__ import annotations
import hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
OWNED = ["UnifiedCliFlags.hs", "UnifiedBackendPipeline.hs", "UnifiedInTreePipeline.hs", "UnifiedMstgDriverMain.hs",
         "UnifiedMultiTargetLink.hs", "UnifiedReuse.hs", "WayDynShim.hs", "WayErasure.hs"]
STAGE1 = ROOT / ".build/goal0037/stage1/ghc"
EPOCH_EMPTY = [37, 35, 34, 132, 228, 156, 242, 203, 150, 34, 34, 132, 228, 157, 242, 203, 67, 32, 34, 132, 228, 158, 242, 203, 60, 38, 34, 132, 228, 159, 242, 203]
HARNESS = r'''
module Main (main) where
import System.Exit (exitFailure)
import UnifiedCliFlags
import UnifiedReuse
import WayErasure
import qualified Data.ByteString as BS
ck :: String -> Bool -> IO Bool
ck n c = if c then putStrLn ("ok - " ++ n) >> return True
         else putStrLn ("FAIL - " ++ n) >> return False
refuse :: [String] -> Bool
refuse a = case parseCliFlags a of { Left _ -> True; Right _ -> False }
jobs :: [String] -> Maybe Int
jobs a = case parseCliFlags a of { Right f -> flagJobs f; Left _ -> Just (-1) }
wd :: [String] -> Maybe FilePath
wd a = case parseCliFlags a of { Right f -> flagWorkingDir f; Left _ -> Just "ERR" }
main :: IO ()
main = do
  rs <- sequence
    [ ck "reg-j-bare-ok" $ jobs ["-j"] == Nothing && jobs ["--jobs"] == Nothing
    , ck "reg-j0-refused" $ refuse ["-j0"] && refuse ["--jobs=0"]
    , ck "reg-jobs-abc-refused" $ refuse ["--jobs=abc"] && refuse ["-jabc"]
    , ck "reg-working-dir" $ wd ["-working-dir", "sub"] == Just "sub"
          && refuse ["-working-dir"] && refuse ["-working-dir="]
    , ck "reg-mstg-out-empty" $ refuse ["--mstg-out="] && refuse ["--mstg-out", ""]
    , ck "reg-dyntoo-not-operand" $ refuse ["--mstg-out", "-dynamic-too"]
    , ck "plus-jobs-forms" $ jobs ["-j2"] == Just 2 && jobs ["-j", "3"] == Just 3
          && jobs ["--jobs=4"] == Just 4 && jobs ["--jobs", "5"] == Just 5
    , ck "plus-j-bare-with-input" $
        case parseCliFlags ["-j", "Main.hs"] of
          Right f -> flagJobs f == Nothing && flagInputs f == ["Main.hs"]
          Left _ -> False
    , ck "plus-working-dir-eq" $ wd ["-working-dir=sub"] == Just "sub"
    , ck "plus-dyntoo-and-prof" $
        case parseCliFlags ["-dynamic-too", "-prof", "Main.hs"] of
          Right f -> flagDynamicTooSeen f && flagProf f
          Left _ -> False
    , ck "plus-epoch-fnv-basis" $ BS.unpack (hiEpochFingerprint []) == epochVal
    , ck "plus-epoch-set" $ hiEpochFingerprint [BS.pack [1], BS.pack [1], BS.pack [2]]
          == hiEpochFingerprint [BS.pack [2], BS.pack [1]]
    , ck "plus-way-aliases" $ parseLegacyWay "prof" == WayProf
          && parseLegacyWay "dynamic" == WayDyn && parseLegacyWay "threaded" == WayThreaded
          && eraseWay (WayUnknown "future-x") == UnifiedPicWay
    , ck "neg-jobs-overflow-empty" $ refuse ["--jobs="] && refuse ["-j"]
          == False && refuse ["-j9999999999999999999999999999999999999"]
    , ck "neg-operands" $ refuse ["-o", ""] && refuse ["--socket="]
          && refuse ["-hidir", "-O2"] && refuse ["--ghc-settings="]
    , ck "neg-epoch" $ not (sameFingerprint BS.empty BS.empty)
          && case checkHiEpoch BS.empty [] of { Left _ -> True; Right _ -> False }
    , ck "neg-target-backend" $ refuse ["--target=bogus"]
          && refuse ["-fbackend=jvm", "--target=clr10"] ]
  if and rs then return () else exitFailure
  where epochVal = EPOCHVAL
'''
def ghc_bin():
    for c in (os.environ.get("PINNED_GHC"), shutil.which("ghc-9.14.1"),
              shutil.which("ghc"), "/Users/angerman/.ghcup/bin/ghc-9.14.1"):
        if c and Path(c).is_file():
            return c
    raise unittest.SkipTest("no ghc available")
class SourceScan(unittest.TestCase):
    def test_pipeline_intree_driver_surfaces(self):
        bp, it, dm = [(MSTG / f).read_text() for f in
            ("UnifiedBackendPipeline.hs", "UnifiedInTreePipeline.hs", "UnifiedMstgDriverMain.hs")]
        self.assertIn('"-fbackend=" `isPrefixOf` flag', bp)
        self.assertIn('need1 "--rts-abi" rest', it)
        self.assertIn('arg == "-dynamic-too"', it)
        self.assertNotIn('"-j" `isPrefixOf` arg && length arg > 2', dm)
        self.assertIn("resolveWorkingDir", dm)
        self.assertNotIn("1469598103934665603 ::", (MSTG / "UnifiedReuse.hs").read_text())
class Harness(unittest.TestCase):
    def test_parse_reuse_way(self):
        ghc = ghc_bin()
        digest = hashlib.sha256(b"".join((MSTG / f).read_bytes()
            for f in OWNED) + HARNESS.encode()).hexdigest()[:16]
        cache = Path(tempfile.gettempdir()) / "w310-flags" / digest
        exe = cache / "probe"
        if not exe.is_file():
            cache.mkdir(parents=True, exist_ok=True)
            src = cache / "Probe.hs"
            src.write_text(HARNESS.replace("EPOCHVAL", repr(EPOCH_EMPTY)
                .replace("[", "[ ").replace("]", " ]")), encoding="utf-8")
            env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
            r = subprocess.run([ghc, "--make", "-O0", "-Wall", "-Werror",
                "-outputdir", str(cache / "obj"), f"-i{MSTG}",
                f"-i{ROOT / 'native-hs/driver'}", str(src), "-o", str(exe)],
                capture_output=True, text=True, timeout=900, env=env)
            self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        r = subprocess.run([str(exe)], capture_output=True, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertNotIn("FAIL", r.stdout)
class Stage1E2E(unittest.TestCase):
    def test_triple_driver_jobs_working_dir(self):
        if not STAGE1.is_file():
            raise unittest.SkipTest("stage1 not built")
        newest = max((MSTG / f).stat().st_mtime for f in OWNED)
        if STAGE1.stat().st_mtime < newest:
            raise unittest.SkipTest("stage1 stale; rebuild stage1")
        ghc = ghc_bin()
        libdir = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                                text=True, timeout=60).stdout.strip()
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); link = STAGE1
            (td / "sub").mkdir()
            (td / "sub" / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
            env = {k: v for k, v in os.environ.items() if k not in ("GHCRTS", "GHC_JVM_TEST_COMPILER_PROFILE")}
            env["GHC_JVM_GHC_LIBDIR"] = libdir
            ok = subprocess.run([str(link), "--target=jvm25", "--entry", "main", "-j2",
                "-dynamic-too", "-working-dir", "sub", "Main.hs", "-o", "prog.jar"], cwd=td, capture_output=True,
                text=True, timeout=300, env=env)
            self.assertEqual(ok.returncode, 0, (ok.stdout + ok.stderr)[-1500:])
            self.assertTrue((td / "prog.jar").is_file())
            bad = subprocess.run([str(link), "--target=jvm25", "--entry", "main", "-j0",
                "-working-dir", "sub", "Main.hs", "-o", "bad.jar"], cwd=td, capture_output=True, text=True,
                timeout=300, env=env)
            self.assertNotEqual(bad.returncode, 0, ok.stdout + ok.stderr)
            self.assertFalse((td / "bad.jar").exists())
if __name__ == "__main__":
    unittest.main()
