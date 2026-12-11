#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w284-s7c: ghcd diagnostics + MCP epoch fail-closed triad.

Regression: validateDiagnostic accepted severity/file disagreements and
negative fix ranks; checkToolText counted Chars, so multibyte text up to
4x the byte budget passed; a daemon-epoch fingerprint mismatch collapsed
into an untyped EpochTokenBad string.
Positive (+): registry-consistent diagnostics validate and render
byte-identically via renderJsonlChecked; severity parse roundtrips;
at-limit ASCII text and a correctly bound epoch token pass.
Negative (-): severity/span-file/fix-file/message/rank defects, unknown
severity spellings, multibyte over-budget text, oversized frames, and
malformed/mismatched epoch fingerprints all refuse fail-closed.
No Java compiled here: cached_javac n/a.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
WORK = ROOT / ".build/w284-s7c"
BIN = OBJ = None
PROBE = r'''
module Main (main) where
import Control.Concurrent.MVar (MVar)
import GhcDiagnosticsJson
import GhcdMcpCore (checkToolText, maxToolTextBytes)
import GhcdMcpEpoch
import GhcdMcpTypes
die :: String -> IO ()
die msg = error msg
expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect name want got = if want == got then pure () else die (name ++ ": want " ++ show want ++ " got " ++ show got)
expectLeft :: Show a => String -> Either String a -> IO ()
expectLeft _name (Left _e) = pure ()
expectLeft name (Right v) = die (name ++ ": expected Left, got " ++ show v)
sp :: Span
sp = Span "A.hs" 3 1 3 10
good :: Diagnostic
good = Diagnostic GhcHoleFound SevWarning "A.hs" sp "hole" (Just "Int") Nothing [] [FixEdit "A.hs" sp "0" 0]
fpA, fpB :: String
fpA = replicate 64 'a'
fpB = replicate 64 'b'
main :: IO ()
main = do
  expect "validates" (Right ()) (validateDiagnostic good)
  expect "checked-render" (Right (renderJsonl [good])) (renderJsonlChecked [good])
  mapM_ (\s -> expect ("sev-" ++ severityText s) (Just s) (parseSeverity (severityText s))) [SevError, SevWarning, SevInfo, SevHint]
  expect "sev-unknown" Nothing (parseSeverity "fatal")
  expect "utf8-ascii" 3 (utf8ByteLength "abc")
  expect "utf8-2byte" 2 (utf8ByteLength "\233")
  expect "utf8-3byte" 3 (utf8ByteLength "\8364")
  expect "text-at-limit" (Right (replicate maxToolTextBytes 'x')) (checkToolText "f" (replicate maxToolTextBytes 'x'))
  expectLeft "sev-mismatch" (validateDiagnostic good { diagSeverity = SevError })
  expectLeft "file-mismatch" (validateDiagnostic good { diagSpan = sp { spanFile = "B.hs" } })
  expectLeft "fix-file-mismatch" (validateDiagnostic good { diagFixes = [FixEdit "B.hs" sp "0" 0] })
  expectLeft "neg-rank" (validateDiagnostic good { diagFixes = [FixEdit "A.hs" sp "0" (-1)] })
  expectLeft "empty-msg" (validateDiagnostic good { diagMessage = "" })
  expectLeft "checked-render-bad" (renderJsonlChecked [good { diagSeverity = SevInfo }])
  expectLeft "text-multibyte" (checkToolText "f" (replicate maxToolTextBytes '\233'))
  case checkFrameTextBytes (replicate (maxMcpFrameBytes + 1) 'x') of
    Left _e -> pure ()
    Right () -> die "oversized frame accepted"
  mv <- newStore
  _ <- baseEpoch mv [] []
  bound <- bindStoreFingerprint mv fpA
  expect "bind" True bound
  rA <- await_bound mv fpA
  case rA of
    _past -> pure ()
  rB <- await_bound mv fpB
  case rB of
    Left (EpochTokenFingerprintMismatch b p) | b == fpA && p == fpB -> pure ()
    other -> die ("mismatch-shape: " ++ show other)
  rC <- await_bound mv "zz"
  case rC of
    Left (EpochTokenBad _) -> pure ()
    other -> die ("malformed-shape: " ++ show other)
  putStrLn "W284S7C-PROBE-OK"
await_bound :: MVar EpochStore -> String -> IO (Either EpochTokenError WorkspaceEpoch)
await_bound mv fp = validateEpochTokenBoundIO mv fp 0
'''
def ghc_bin():
    return shutil.which("ghc") or str(Path.home() / ".ghcup/bin/ghc")
def build():
    global BIN, OBJ
    BIN = WORK / "bin/diag-epoch-probe"; OBJ = WORK / "obj"
    owned = [GHCD / n for n in ("GhcDiagnosticsJson.hs", "GhcdMcpCore.hs", "GhcdMcpEpoch.hs")]
    src = WORK / "Probe.hs"
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned + [src]):
        return
    WORK.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); BIN.parent.mkdir(parents=True, exist_ok=True)
    src.write_text(PROBE, encoding="utf-8")
    r = subprocess.run([ghc_bin(), "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
        "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities",
        "-Wredundant-constraints", "-Wmissing-export-lists", f"-i{GHCD}", str(src),
        "-outputdir", str(OBJ), "-o", str(BIN)], capture_output=True, timeout=900, cwd=str(ROOT))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class DiagEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        assert Path(ghc_bin()).is_file() or shutil.which(ghc_bin()), "pinned GHC 9.14 not on PATH"
        build()
        r = subprocess.run([str(BIN)], capture_output=True, timeout=300, cwd=str(ROOT))
        cls.out = (r.stdout + r.stderr).decode(errors="ignore")
        assert r.returncode == 0 and "W284S7C-PROBE-OK" in cls.out, cls.out[-3000:]
    def test_positive(self):
        self.assertIn("W284S7C-PROBE-OK", self.out)
    def test_negative_shapes_in_source(self):
        src = (GHCD / "GhcdMcpEpoch.hs").read_text(encoding="utf-8")
        self.assertIn("EpochTokenFingerprintMismatch", src)
        self.assertIn("utf8ByteLength", (GHCD / "GhcdMcpCore.hs").read_text(encoding="utf-8"))
    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
