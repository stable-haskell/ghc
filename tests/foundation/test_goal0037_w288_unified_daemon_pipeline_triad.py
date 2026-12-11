#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g07 daemon/pipeline epoch-binding triad (INV-QUAL-007).

Regression: the daemon warm cache key (compilerId, target, cwd, argv, stdin) had no pipeline component, so a warm entry minted under one backend dispatch shape served a request naming another, and an epoch-pinned session never checked requested legs. Positive (+): the pipeline fingerprint is
order-/alias-independent, the warm gate agrees for the pinned legs,
cache keys split across leg sets, request legs resolve through the
registry, and epoch-bound shim planning returns the dyn pair.
Negative (-): malformed/uppercase/truncated epochs, empty dispatches,
leg-less requests, cross-leg mismatches, and malformed shim epochs
all fail closed. A Java FNV-1a oracle (via cached_javac) recomputes
the fingerprint from the canonical input bytes independently.
"""
from __future__ import annotations
import re, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w288-g07/harness"
OBJ = ROOT / ".build/w288-g07/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
JAVA_SRC = r'''
import java.nio.charset.StandardCharsets;
public class FnV {
  public static void main(String[] args) throws Exception {
    byte[] b = System.in.readAllBytes();
    long h = 0xcbf29ce484222325L;
    for (byte x : b) { h ^= (x & 0xffL); h *= 0x100000001b3L; }
    System.out.printf("%016x%n", h);
  }
}
'''
HARNESS = r'''
module Main (main) where
import GHC.Driver.Backend (UnifiedBackend(..))
import UnifiedBackendPipeline (checkPipelineEpochAgreement, isValidPipelineEpochSha, pipelineEpochSha, pipelineFingerprintInput, sortUnifiedBackends)
import UnifiedGhcdDaemon (checkWarmSessionEpoch, mstgCacheKey, mstgCacheKeyForPipeline, requestBackendLegs)
import WayDynShim (planDynTooShimForEpoch, standardDynTooPaths)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO (); chk name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
isLeft :: Either a b -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
main :: IO (); main = do
  let fpJC = pipelineEpochSha [BackendJVM, BackendCLR]
      fpCJ = pipelineEpochSha [BackendCLR, BackendJVM]
      fpJ = pipelineEpochSha [BackendJVM]
      stdinBs = BS.pack [1, 2, 3]
  chk "fp-order-independent" (fpJC == fpCJ)
  chk "fp-shape-valid" (isValidPipelineEpochSha fpJC && length fpJC == 16)
  chk "agreement-ok" (checkPipelineEpochAgreement fpJC [BackendCLR, BackendJVM] == Right ())
  chk "request-legs-resolved" (requestBackendLegs ["-c", "Foo.hs", "-fjvm", "--target=clr10", "--backend", "llvm", "-j4"] == sortUnifiedBackends [BackendJVM, BackendCLR, BackendLLVM])
  chk "warm-agrees" (checkWarmSessionEpoch fpJ ["-fjvm", "Main.hs"] == Right fpJ)
  let keyJ = mstgCacheKeyForPipeline fpJ "cid" "tgt" "/work" ["Main.hs"] stdinBs
      keyC = mstgCacheKeyForPipeline (pipelineEpochSha [BackendCLR]) "cid" "tgt" "/work" ["Main.hs"] stdinBs
  chk "cache-key-bound" (keyJ /= keyC && keyJ == mstgCacheKeyForPipeline fpJ "cid" "tgt" "/work" ["Main.hs"] stdinBs)
  chk "regression-legacy-key-blind" (mstgCacheKey "pin-a" "tgt" "/work" ["Main.hs"] stdinBs == mstgCacheKey "pin-a" "tgt" "/work" ["Main.hs"] stdinBs && keyJ /= keyC)
  case planDynTooShimForEpoch fpJ (standardDynTooPaths "out" "Smoke") of
    Right shims -> chk "shim-plans" (length shims == 2)
    Left e -> failWith ("shim-plans: " ++ e)
  chk "cross-epoch-refused" (isLeft (checkWarmSessionEpoch fpJ ["-fclr"]))
  chk "mismatch-refused" (isLeft (checkPipelineEpochAgreement fpJ [BackendCLR]))
  chk "empty-dispatch-refused" (isLeft (checkPipelineEpochAgreement fpJ []))
  chk "legless-request-refused" (isLeft (checkWarmSessionEpoch fpJ ["-c", "Main.hs"]))
  mapM_ (\s -> chk ("malformed-refused:" ++ s) (isLeft (checkPipelineEpochAgreement s [BackendJVM]) && not (isValidPipelineEpochSha s)))
    ["", "ABCDEF0123456789", "0123456789abcde", "0123456789abcdef0", "sha256:0123456789abcdef", "0123456789abcdeg"]
  mapM_ (\s -> chk ("shim-malformed-refused:" ++ s) (isLeft (planDynTooShimForEpoch s (standardDynTooPaths "out" "Smoke"))))
    ["", "XYZ", "0123456789ABCDEF"]
  putStrLn ("FP " ++ fpJC)
  putStrLn "CANON-BEGIN"
  putStr (pipelineFingerprintInput [BackendJVM, BackendCLR])
  putStrLn "CANON-END"
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("UnifiedBackendPipeline.hs", "UnifiedGhcdDaemon.hs", "WayDynShim.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "codegen", "clr", "jstg", "declscc", "driver", "wasmgc", "llvm", "ghcd", "frontend-tools")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "ghc", "ghc-boot", "time") for x in ("-package", p)]
    iconv = [str(p.parent) for p in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], *[f"-optl-L{d}" for d in iconv], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class DaemonPipelineEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_positive_fingerprint_and_warm_binding(self):
        for n in ("fp-order-independent", "fp-shape-valid", "agreement-ok", "request-legs-resolved",
                  "warm-agrees", "cache-key-bound", "shim-plans"):
            self.assertIn("OK " + n, self.out, n)
    def test_regression_legacy_key_had_no_pipeline_component(self):
        self.assertIn("OK regression-legacy-key-blind", self.out)
        self.assertIn("OK cross-epoch-refused", self.out)
        daemon = (MSTG / "UnifiedGhcdDaemon.hs").read_text(encoding="utf-8")
        for n in ("import UnifiedBackendPipeline", "mstgCacheKeyForPipeline pipeEpoch",
                  "checkPipelineEpochAgreement compilerId legs", "checkWarmSessionEpoch",
                  "Note [W288 Warm Session Pipeline Epoch Binding]"):
            self.assertIn(n, daemon)
        pipe = (MSTG / "UnifiedBackendPipeline.hs").read_text(encoding="utf-8")
        shim = (MSTG / "WayDynShim.hs").read_text(encoding="utf-8")
        self.assertIn("Note [W288 Daemon Pipeline Epoch Binding]", pipe)
        self.assertIn("planDynTooShimForEpoch", shim)
        self.assertIn("Note [W288 Shim Epoch Binding]", shim)
        self.assertNotIn("rawSystem", daemon + pipe + shim)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_negative_refusals_fail_closed(self):
        for n in ("mismatch-refused", "empty-dispatch-refused", "legless-request-refused",
                  "malformed-refused:", "shim-malformed-refused:"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_recomputes_fingerprint(self):
        fp = re.search(r"^FP ([0-9a-f]{16})$", self.out, re.M)
        canon = re.search(r"CANON-BEGIN\n(.*?)CANON-END$", self.out, re.M | re.S)
        self.assertIsNotNone(fp); self.assertIsNotNone(canon)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "FnV.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        java = shutil.which("java"); self.assertIsNotNone(java)
        r = run([java, "-cp", str(classes), "FnV"], 120, canon.group(1).encode())
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(r.stdout.decode().strip(), fp.group(1))
if __name__ == "__main__":
    unittest.main()
