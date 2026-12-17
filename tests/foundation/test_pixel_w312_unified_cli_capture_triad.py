#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-312 slot-04 unified-CLI/capture triad (INV-QUAL-007).

Regression: validateBackendSelection silently accepted a backend
mismatch and a conflicting flag pair; backend/daemon/-fno-code scans
ran past the ``--`` end-of-options marker; DriverSlice help/version
hijacked option values and post-``--`` operands; --timeout accepted
negative/NaN/Infinity/zero; supervisor exit codes outside 0-255
mapped to ProcExit.
Positive (+): matching/default selections, clean daemon shapes,
canonical JSON, capture caps and frozen exit codes still answer.
Negative (-): duplicates, surrogates, excess depth, mixed daemon
modes, backend conflicts, unknown options, bad timeouts, relative
tools and subsecond CPU limits all fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED = Path("/Users/angerman/.ghcup/bin/ghc-9.14.1")
HS = r'''
module Main (main) where
import BootCanonicalJson (decodeBootCanonical)
import Capture (captureCapped, captureKept, captureTotal, feedBytes, newCapture, validateCap)
import Control.Monad (unless)
import Data.Char (chr)
import DriverSlice (CompileRequest (..), DriverRequest (..), ParseError (..), parseArgs)
import GHC.Driver.Daemon (DaemonMode (..))
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..), buildSupervisorArgv, mapSupervisorExit)
import System.Exit (ExitCode (..), exitFailure)
import UnifiedBackend (UnifiedBackend (..), selectBackend, validateBackendSelection)
import UnifiedCli (UnifiedCmd (..), classifyUnifiedEither)
isL :: Either a b -> Bool; isL (Left _) = True; isL _ = False
isR :: Either a b -> Bool; isR (Right _) = True; isR _ = False
refused :: ProcOutcome -> Bool; refused (ProcRefused _) = True; refused _ = False
outIs :: String -> Either ParseError DriverRequest -> Bool
outIs want (Right (Compile r)) = crOutput r == want
outIs _ _ = False
tmoIs :: Double -> Either ParseError DriverRequest -> Bool
tmoIs want (Right (Compile r)) = crTimeoutSecs r == want
tmoIs _ _ = False
req :: Double -> Double -> Either String [String]
req t c = buildSupervisorArgv (SupervisedRequest "/bin/sup" "/bin/tool" [] t c 1)
checks :: [(String, Bool)]
checks =
  [ ("reg-validate-mismatch", isL (validateBackendSelection BackendJvm ["-fllvm", "Main.hs"]))
  , ("reg-validate-conflict", isL (validateBackendSelection BackendJvm ["-fllvm", "-fasm", "Main.hs"]))
  , ("reg-select-after-dd", selectBackend ["-fjvm", "--", "-fasm"] == Right BackendJvm)
  , ("reg-classify-after-dd", classifyUnifiedEither ["--", "--lsp", "Main.hs"] == Right (RunCompiler ["--", "--lsp", "Main.hs"]))
  , ("reg-parse-help-as-output", outIs "--help" (parseArgs ["-o", "--help", "Foo.hs"]))
  , ("reg-parse-after-dd", parseArgs ["--", "--help"] == Left (NonHsSource "--help"))
  , ("reg-timeout-negative", parseArgs ["--timeout=-5", "Foo.hs"] == Left (BadTimeout "-5"))
  , ("reg-exit-negative", refused (mapSupervisorExit (ExitFailure (-1))))
  , ("reg-exit-over255", refused (mapSupervisorExit (ExitFailure 300)))
  , ("pos-validate-match", validateBackendSelection BackendLlvm ["-fllvm", "Main.hs"] == Right BackendLlvm)
  , ("pos-validate-default-nocode", validateBackendSelection BackendJvm ["-fno-code", "Main.hs"] == Right BackendJvm)
  , ("pos-select-single", selectBackend ["-fasm", "Main.hs"] == Right BackendAsm)
  , ("pos-classify-daemon", classifyUnifiedEither ["--lsp"] == Right (RunDaemon DaemonLsp))
  , ("pos-parse-help-wins", parseArgs ["--version", "-h"] == Right ShowHelp)
  , ("pos-timeout-fractional", tmoIs 0.5 (parseArgs ["--timeout", "0.5", "Foo.hs"]))
  , ("pos-exit-127-tool", mapSupervisorExit (ExitFailure 127) == ProcExit 127)
  , ("pos-exit-124-timeout", mapSupervisorExit (ExitFailure 124) == ProcTimeout)
  , ("pos-bc-accepts", isR (decodeBootCanonical "{\"a\":0,\"b\":[true]}"))
  , ("pos-capture-feed", let st = feedBytes (newCapture 3) [1, 2, 3, 4, 5] in captureKept st == [1, 2, 3] && captureTotal st == 5 && captureCapped st)
  , ("neg-bc-duplicate", isL (decodeBootCanonical "{\"a\":0,\"a\":1}"))
  , ("neg-bc-surrogate", isL (decodeBootCanonical ("\"" ++ [chr 0xD800] ++ "\"")))
  , ("neg-bc-depth", isL (decodeBootCanonical (replicate 513 '[' ++ replicate 513 ']')))
  , ("neg-classify-mixed", isL (classifyUnifiedEither ["--lsp", "Main.hs"]))
  , ("neg-backend-conflict", isL (selectBackend ["-fjvm", "-fasm"]))
  , ("neg-parse-unknown", parseArgs ["--bogus", "Main.hs"] == Left (UnknownOption "--bogus"))
  , ("neg-timeout-nan", isL (parseArgs ["--timeout=NaN", "Foo.hs"]))
  , ("neg-timeout-infinity", isL (parseArgs ["--timeout=Infinity", "Foo.hs"]))
  , ("neg-timeout-zero", parseArgs ["--timeout", "0", "Foo.hs"] == Left (BadTimeout "0"))
  , ("neg-relative-tool", isL (buildSupervisorArgv (SupervisedRequest "/bin/sup" "tool" [] 1 0 1)))
  , ("neg-cpu-subsecond", isL (req 1 0.5))
  , ("neg-capture-cap0", isL (validateCap 0))
  , ("neg-validate-nocode-explicit", isL (validateBackendSelection BackendJvm ["-fno-code", "-fjvm", "Main.hs"]))
  ]
main :: IO ()
main = do
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) checks
  unless (all snd checks) exitFailure
'''
def ghc_bin():
    for c in (PINNED, Path(shutil.which("ghc") or "")):
        if c.is_file():
            return str(c)
    raise AssertionError("no pinned ghc-9.14.1 or ghc on PATH")
class W312UnifiedCliCaptureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        work = Path(cls.tmp.name)
        src = work / "Probe.hs"; src.write_text(HS)
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        inc = [f"-i{ROOT}/native-hs/{d}" for d in ("driver", "ghcd", "jstg")]
        r = subprocess.run([ghc_bin(), "-Wall", "-Werror", "-threaded", *inc,
                            "-outputdir", str(work / "obj"), "-o", str(work / "probe"), str(src)],
                           capture_output=True, timeout=600, env=env)
        assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
        r = subprocess.run([str(work / "probe")], capture_output=True, timeout=120, env=env)
        cls.out = r.stdout.decode(errors="ignore") + r.stderr.decode(errors="ignore")
        assert r.returncode == 0, cls.out
    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()
    def assertCases(self, prefix):
        names = [line[5:] for line in self.out.splitlines() if line.startswith("PASS ")]
        want = [n for n, _ in self._cases(prefix)]
        for n in want:
            self.assertIn(n, names, self.out)
    def _cases(self, prefix):
        return [(l[5:], True) for l in self.out.splitlines()
                if l.startswith("PASS ") and l[5:].startswith(prefix)]
    def test_regression(self):
        self.assertCases("reg-")
    def test_positive(self):
        self.assertCases("pos-")
    def test_negative(self):
        self.assertCases("neg-")
if __name__ == "__main__":
    unittest.main()
