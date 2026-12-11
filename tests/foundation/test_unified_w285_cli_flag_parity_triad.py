# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Goal 0037 GHC 9.14 CLI flag parity (w285).

Regression: ``-fbackend=jvm``, ``-fbackend jvm``, bare ``-fmstg-in``
and ``--dump-mstg`` were rejected as ``unknown flag``, so real GHC
9.14 command lines and the ``ghc | ghc | ghc`` stdio door failed.

Positive (+): every ``-fbackend=<leg>`` (and space form) selects its
leg through the same fail-closed path as ``--backend``/``-fasm``;
``-fmstg-in`` names a file or, bare / ``-``, stdin (a following flag
is reprocessed, not swallowed); a bare positional ``-`` still reads
stdin; ``--dump-mstg`` aliases ``-ddump-mstg``; ``--daemon`` and lone
``--lsp``/``--dap``/``--mcp`` still parse; identical repeats pass.
Negative (-): empty/uppercase/unknown ``-fbackend=`` values, a bare
trailing ``-fbackend``, backend/target conflicts, empty or
conflicting ``-fmstg-in`` sources, ``-fmstg-in -`` plus positional
``-``, and engaged-daemon + protocol mode all fail closed.
"""
from __future__ import annotations
import hashlib, io, os, shutil, subprocess, sys, tarfile, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
FILES = (MSTG / "UnifiedCliFlags.hs", MSTG / "UnifiedTargetSettings.hs")
FLAGS = ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-Wmissing-export-lists")
HARNESS = r'''
module Main (main) where
import System.Exit (exitFailure)
import UnifiedCliFlags
import UnifiedTargetSettings (BackendLeg (..))
import qualified UnifiedTargetSettings as TS
ck :: String -> Bool -> IO Bool
ck n c = if c then putStrLn ("ok - " ++ n) >> return True
  else putStrLn ("FAIL - " ++ n) >> return False
refuse :: [String] -> Bool
refuse a = case parseCliFlags a of { Left _ -> True; Right _ -> False }
bak :: [String] -> Maybe String
bak a = case parseCliFlags a of
  Right f -> flagBackend f; Left _ -> Nothing
min' :: [String] -> Maybe String
min' a = case parseCliFlags a of
  Right f -> flagMstgIn f; Left _ -> Nothing
main :: IO ()
main = do
  rs <- sequence
    [ ck "regression-fbackend-eq" $ bak ["-fbackend=jvm"] == Just "jvm"
    , ck "regression-fmstg-in-bare-stdin" $ min' ["-fmstg-in"] == Just "-"
    , ck "regression-dump-mstg-long" $
        case parseCliFlags ["--dump-mstg"] of
          Right f -> flagDumpMstg f; Left _ -> False
    , ck "plus-fbackend-space-and-eq" $
        bak ["-fbackend", "llvm"] == Just "llvm"
          && bak ["-fbackend=wasmgc"] == Just "wasmgc"
          && map parseBackendFlag knownBackendEqualsFlags
               == map Right knownBackendNames
    , ck "plus-fmstg-in-forms" $
        min' ["-fmstg-in", "x.mstg"] == Just "x.mstg"
          && min' ["-fmstg-in=x.mstg"] == Just "x.mstg"
          && min' ["-fmstg-in", "-"] == Just "-"
    , ck "plus-fmstg-in-flag-next-reprocessed" $
        case parseCliFlags ["-fmstg-in", "-fasm"] of
          Right f -> flagMstgIn f == Just "-" && flagBackend f == Just "ncg"
          Left _ -> False
    , ck "plus-stdin-dash" $
        case parseCliFlags ["-"] of
          Right f -> hasStdinInput f && flagInputs f == ["-"]
          Left _ -> False
    , ck "plus-benign-repeats" $
        bak ["-fbackend=jvm", "-fjvm"] == Just "jvm"
          && min' ["-fmstg-in", "x.mstg", "-fmstg-in=x.mstg"] == Just "x.mstg"
    , ck "plus-legs-roundtrip" $
        map TS.parseBackendFlagLeg TS.knownBackendEqualsFlags
          == map Right [LegCLR, LegJVM, LegLLVM, LegNCG, LegWasmGC]
          && map TS.backendLegFlag [LegCLR, LegJVM, LegLLVM, LegNCG, LegWasmGC]
               == TS.knownBackendEqualsFlags
          && TS.knownBackendEqualsFlags == knownBackendEqualsFlags
    , ck "plus-protocol-lone-modes" $
        refuse [] == False && not (refuse ["--lsp"]) && not (refuse ["--dap"])
          && not (refuse ["--mcp"]) && not (refuse ["--daemon"])
    , ck "refuse-fbackend-bad-values" $
        refuse ["-fbackend="] && refuse ["-fbackend=JVM"]
          && refuse ["-fbackend"] && refuse ["-fbackend=bogus"]
    , ck "refuse-fbackend-conflicts" $
        refuse ["-fbackend=jvm", "-fclr"]
          && refuse ["-fbackend=jvm", "--target=clr10"]
    , ck "refuse-fmstg-in-bad" $
        refuse ["-fmstg-in="] && refuse ["-fmstg-in", "a.mstg", "-fmstg-in=b.mstg"]
          && refuse ["-fmstg-in", "-", "-"]
    , ck "refuse-daemon-protocol" $ refuse ["--daemon", "--mcp"] ]
  if and rs then return () else exitFailure
'''
def _ghc():
    return shutil.which("ghc") or os.environ.get("PINNED_GHC") or None
class SourceScan(unittest.TestCase):
    def test_parity_surface_and_no_subprocess(self):
        cli, settings = (p.read_text(encoding="utf-8") for p in FILES)
        for tok in ("-fbackend=", "-fmstg-in", "flagMstgIn", "hasStdinInput", "--dump-mstg"):
            self.assertIn(tok, cli)
        for tok in ("backendLegFlag", "parseBackendFlagLeg", "knownBackendEqualsFlags"):
            self.assertIn(tok, settings)
        for tok in ("System.Process", "createProcess", "readProcess"):
            self.assertNotIn(tok, cli + settings)
class BuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = _ghc()
        if not ghc: raise unittest.SkipTest("no ghc available")
        key = hashlib.sha256(b"".join(p.read_bytes() for p in FILES)
                             + "".join(FLAGS).encode()).hexdigest()[:16]
        cached = Path(tempfile.gettempdir()) / "w285-cli-parity" / key / "probe"
        if cached.is_file(): cls._exe = cached; return
        cls._tmp = tempfile.TemporaryDirectory(prefix="w285-cli-parity-")
        tmp = Path(cls._tmp.name); overlay = tmp / "overlay"; overlay.mkdir()
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs"], cwd=str(ROOT),
                             stdout=subprocess.PIPE, timeout=180)
        assert arc.returncode == 0, "git archive failed"
        with tarfile.open(fileobj=io.BytesIO(arc.stdout)) as tar: tar.extractall(overlay)
        for p in FILES: shutil.copy(str(p), str(overlay / "native-hs" / "mstg" / p.name))
        harness = tmp / "W285ProbeMain.hs"; harness.write_text(HARNESS, encoding="utf-8")
        (tmp / "obj").mkdir(); (tmp / "bin").mkdir()
        incs = ["-i" + str(overlay / "native-hs" / d) for d in ("mstg", "driver")]
        build = subprocess.run([ghc, "--make", "-O0", *FLAGS, "-threaded", *incs,
                                str(harness), "-odir", str(tmp / "obj"),
                                "-hidir", str(tmp / "obj"), "-o", str(tmp / "bin" / "probe")],
                               cwd=str(ROOT), stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT, timeout=1200)
        assert build.returncode == 0, build.stdout.decode()[-3000:]
        cached.parent.mkdir(parents=True, exist_ok=True); shutil.copy(str(tmp / "bin" / "probe"), str(cached))
        cls._exe = cached
    def test_probe(self):
        run = subprocess.run([str(self._exe)], cwd=str(ROOT),
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=300)
        out = run.stdout.decode()
        self.assertEqual(run.returncode, 0, out)
        for label in ("regression-", "plus-", "refuse-"): self.assertIn(label, out)
if __name__ == "__main__": unittest.main()
