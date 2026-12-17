# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w308 backend/target registry normalization.

Regression: canonical triples (``backendTriple`` output such as
``jvm-unknown-java25``) were refused by ``resolveBackendForTarget`` /
``resolveBackendTarget`` for 4 of 5 legs, ``selectBackend`` refused the
``-fbackend=``/``--backend=``/``-f`` spellings its sibling registry
accepts, and ``targetFromProgramName`` refused full paths.
Positive: every leg round-trips name -> triple -> leg through both
registries, selection spellings agree, list renderings are stable.
Negative: empty/uppercase/suffixed/bare-flag spellings, duplicate
manifest legs, empty digests, and unknown program paths fail closed.
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHC = "/Users/angerman/.ghcup/bin/ghc-9.14.1"
MSTG = ROOT / "native-hs" / "mstg"

PROBE = r"""
module Main (main) where
import Data.Either (isLeft)
import GHC.Driver.Backend
  ( UnifiedBackend (..), allBackends, backendName, backendTriple
  , knownTargetSpellings, parseBackend, renderBackendList
  , renderTargetList, resolveBackendForTarget, selectBackend )
import qualified UnifiedTargetSettings as UTS
import UnifiedTargetSettings
  ( BackendLeg (..), allBackendLegs, backendLegName, backendLegTriple
  , parseBackendSelection, resolveBackendTarget, resolveInTreeTargetLeg
  , targetFromProgramName, validateBackendManifestRows )
import System.Exit (exitFailure)
dieF :: String -> IO ()
dieF n = putStrLn ("FAIL " ++ n) >> exitFailure
ok :: String -> Bool -> IO ()
ok _ True = pure ()
ok n False = dieF n
main :: IO ()
main = do
  -- Regression: canonical triple round-trips in both registries.
  ok "reg-triple-backend" (and [resolveBackendForTarget (backendTriple l) == Right l | l <- allBackends])
  ok "reg-triple-unified" (and [resolveBackendTarget (backendLegTriple l) == Right l | l <- allBackendLegs])
  ok "reg-intree-canonical" (resolveInTreeTargetLeg "jvm-unknown-java25" == Right LegJVM && resolveInTreeTargetLeg "llvm-bitcode" == Right LegLLVM && resolveInTreeTargetLeg "wasm32-wasi-wasmgc" == Right LegWasmGC && resolveInTreeTargetLeg "clr-unknown-net10" == Right LegCLR)
  ok "reg-select-fbackend" (selectBackend "-fbackend=jvm" == Right BackendJVM)
  ok "reg-prog-path" (targetFromProgramName "/opt/bin/jvm-unknown-java25-ghc" == targetFromProgramName "jvm-unknown-java25-ghc")
  -- Positive: names, spellings, lists are stable and complete.
  ok "pos-names" (and [parseBackend (backendName l) == Right l | l <- allBackends])
  ok "pos-select-spellings" (selectBackend "--backend=clr" == Right BackendCLR && selectBackend "-fllvm" == Right BackendLLVM && selectBackend "-fasm" == Right BackendNCG && selectBackend "jvm25" == Right BackendJVM && selectBackend "aarch64-apple-darwin" == Right BackendNCG)
  ok "pos-selection-parity" (and [fmap backendLegName (parseBackendSelection s) == Right "jvm" | s <- ["jvm", "-fbackend=jvm", "--backend=jvm", "-fjvm", "jvm25", "jvm-unknown-java25"]])
  ok "pos-lists-stdin" (renderBackendList == UTS.renderBackendList && renderTargetList == UTS.renderTargetList && UTS.renderBackendList == "clr\njvm\nllvm\nncg\nwasmgc\n" && UTS.renderTargetList == "clr-unknown-net10\njvm-unknown-java25\nllvm-bitcode\naarch64-apple-darwin\nwasm32-wasi-wasmgc\n")
  ok "pos-spellings-cover-triples" (and [backendTriple l `elem` knownTargetSpellings | l <- allBackends])
  ok "pos-manifest-ok" (validateBackendManifestRows [(LegJVM, "aa"), (LegCLR, "bb")] == Right ())
  ok "pos-prog-exe-path" (targetFromProgramName "C:\\bin\\aarch64-apple-darwin-ghc.exe" == targetFromProgramName "aarch64-apple-darwin-ghc")
  -- Negative: everything malformed fails closed.
  ok "neg-select" (and [isLeft (selectBackend s) | s <- ["", "JVM", "jvm ", "-fbackend", "--backend", "--backend=", "-fbackend=JVM", "-fblas", "cuda"]])
  ok "neg-target" (and [isLeft (resolveBackendForTarget s) | s <- ["", "JVM-unknown-java25", "jvm-unknown-java25 ", "x86_64-linux-gnu"]])
  ok "neg-intree-native" (isLeft (resolveInTreeTargetLeg "ncg") && isLeft (resolveInTreeTargetLeg "aarch64-apple-darwin"))
  ok "neg-manifest-dup" (isLeft (validateBackendManifestRows [(LegJVM, "aa"), (LegJVM, "bb")]))
  ok "neg-manifest-empty" (isLeft (validateBackendManifestRows [(LegJVM, "")]))
  ok "neg-prog" (targetFromProgramName "/opt/bin/bogus-ghc" == Nothing && targetFromProgramName "jvm-unknown-java25-prof-ghc" == Nothing && targetFromProgramName "" == Nothing)
  putStrLn "W308 BACKEND TARGETS PASS"
"""
def _env():
    e = dict(os.environ); e.pop("GHCRTS", None); return e

class W308BackendTargetsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory(prefix="w308-")
        src = Path(cls._tmp.name) / "Probe.hs"; src.write_text(PROBE)
        exe = str(Path(cls._tmp.name) / "probe")
        p = subprocess.run([GHC, "--make", "-O1", "-Wall", "-Werror",
            "-i" + str(MSTG), "-i" + str(ROOT / "native-hs" / "codegen"), str(src), "-odir", cls._tmp.name, "-hidir", cls._tmp.name, "-o", exe],
            capture_output=True, text=True, timeout=600, env=_env(), cwd=str(ROOT))
        if p.returncode != 0:
            raise AssertionError("probe compile failed:\n" + p.stdout + p.stderr)
        cls.exe = exe
    @classmethod
    def tearDownClass(cls): cls._tmp.cleanup()
    def _run(self):
        p = subprocess.run([self.exe], capture_output=True, text=True, timeout=120, env=_env())
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        return p.stdout
    def test_regression_triple_roundtrip(self):
        self.assertIn("W308 BACKEND TARGETS PASS", self._run())
    def test_positive_selection_and_lists(self):
        out = self._run(); self.assertIn("PASS", out)
    def test_source_pins(self):
        b = (MSTG / "GHC/Driver/Backend.hs").read_text()
        u = (MSTG / "UnifiedTargetSettings.hs").read_text()
        for t in ("jvm-unknown-java25", "clr-unknown-net10", "wasm32-wasi-wasmgc", "llvm-bitcode"):
            self.assertIn('"' + t + '"', b); self.assertIn('"' + t + '"', u)
        self.assertIn("validateBackendManifestRows", u)

if __name__ == "__main__":
    unittest.main()
