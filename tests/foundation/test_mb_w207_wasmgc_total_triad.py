#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: total indexing across WasmGC (w207).

Defect: the seven owned ``native-hs/wasmgc`` lowering/verifier/sim
modules used the partial list index operator ``(!!)`` (plus
``last``/``init`` in the lowering case splitters and one bare
``foldl'`` in the JSON geomean), so out-of-bounds indices crashed
with an exception instead of failing closed with a ``Left`` refusal.

Fix (INV-QUAL-004): every code ``(!!)`` becomes a total
``totalIndex*`` walk (``Nothing`` on negative/past-the-end indices,
mapped to the existing refusal string at each call site);
``splitAlts`` uses a total ``splitLastWasm`` unsnoc instead of
``last``/``init``; the JSON geomean uses ``Data.List.foldl'`` behind
``import qualified Data.List (foldl')``. Pre-existing redundant
``fromIntegral`` identities flagged by the same strict gate are
removed. Behaviour on in-range indices and all refusal strings are
unchanged.

Triad (INV-QUAL-007), self-authored in-memory MSTG fixtures
(INV-TEST-004):

* regression: the ``42`` module lowers, verifies, and both sim legs
  agree; the phase-2 sim agrees; the probe builds ``-Wall -Werror``
  clean; the seven sources carry no code ``(!!)``/bare ``foldl'``
  and compile under the strict gate into a temp ``-outputdir``.
* positive (+): JSON cell rendering carries the benchmark name, B3
  twins stay byte-identical, the NoFib kernel index resolves ``tak``
  and agrees B3/legacy, and the lowered module verifies.
* negative (-): unknown-constructor and selector refusals, bad-magic
  and truncated bytes, garbage sim/phase-2 inputs, and an
  out-of-range function type index all return ``Left`` (fail closed,
  never a crash).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = (
    "native-hs/wasmgc/MstgToWasmGc.hs",
    "native-hs/wasmgc/WasmGcLiveJson.hs",
    "native-hs/wasmgc/WasmGcLiveNofibCorpus.hs",
    "native-hs/wasmgc/WasmGcPhase2Sim.hs",
    "native-hs/wasmgc/WasmGcPhase2Verifier.hs",
    "native-hs/wasmgc/WasmGcSimOracle.hs",
    "native-hs/wasmgc/WasmGcVerifier.hs",
)

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w207 probe: total indexing across WasmGC lowering/verifier/sim.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcLiveJson
import WasmGcLiveNofibCorpus
import WasmGcPhase2Sim
import WasmGcPhase2Verifier
import WasmGcTailAndWasiAst (Phase2Module (..))
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

mkModule :: MstgExpr -> MstgModule
mkModule body =
  MstgModule
    { mstgUnit = "main"
    , mstgName = "Main"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind
                (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] [] body (Just [intR]) Nothing)
            ]
        ]
    }

-- | Minimal main returning 42.
lit42 :: MstgModule
lit42 = mkModule (MLit (NumberLit "int" "42"))

-- | Unknown constructor stays refused.
unknownCon :: MstgModule
unknownCon = mkModule (MCon (glob "Nope") [])

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

infixOf :: String -> String -> Bool
infixOf needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    isPrefixOf :: String -> String -> Bool
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    tails :: String -> [String]
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

lower42 :: Either String WasmModule
lower42 = compileModule wasmGcProfile lit42 (glob "main")

runVals :: Either String [Integer]
runVals = case lower42 of
  Left err -> Left err
  Right wm -> case verifyWasmModule wm of
    Left verr -> Left ("verify: " ++ verr)
    Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
      (Right o1, Right o2)
        | outValues o1 == outValues o2 -> Right (outValues o1)
        | otherwise -> Left "sim/bytes disagree"
      (Left e, _) -> Left ("sim: " ++ e)
      (_, Left e) -> Left ("bytes: " ++ e)

phase2Vals :: Either String [Integer]
phase2Vals = case lower42 of
  Left err -> Left err
  Right wm -> case runPhase2Module defaultSimConfig wm [] of
    Left e -> Left e
    Right o -> Right (poValues o)

badFuncModule :: WasmModule
badFuncModule =
  WasmModule [] [] [WasmFunc 99 [] [I_Unreachable] "bad"] [] [] Nothing [] []

benchSample :: BenchMeasured
benchSample =
  BenchMeasured
    { bmBenchmark = "w207-probe"
    , bmVariant = "temurin-jar"
    , bmNativeMeanNs = 100.0
    , bmTargetMeanNs = 110.0
    , bmRatio = 1.1
    , bmCiLo = 1.0
    , bmCiHi = 1.2
    , bmBlocks = 7
    }

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/lower-42" (runVals == Right [42])
      , check "regression/verify-accepts" (case lower42 of
          Right wm -> case verifyWasmModule wm of
            Right _ -> True
            Left _ -> False
          Left _ -> False)
      , check "regression/sim-agree" (runVals == Right [42])
      , check "regression/phase2-sim-42" (phase2Vals == Right [42])
      , check "positive/json-cell-has-benchmark"
          ("w207-probe" `infixOf` renderBenchCell "r" benchSample True)
      , check "positive/json-b3-identical"
          (renderBenchCell "r" benchSample True == renderBenchCellB3 "r" benchSample True)
      , check "positive/nofib-tak-found" (case nofibKernelByName "tak" of
          Just _ -> True
          Nothing -> False)
      , check "positive/nofib-b3-matches"
          (nofibKernelByName "tak" == nofibKernelByNameB3 "tak")
      , check "positive/nofib-unknown-misses" (case nofibKernelByName "no-such-bench" of
          Nothing -> True
          Just _ -> False)
      , check "positive/phase2-verify-accepts" (case lower42 of
          Right wm -> case verifyPhase2Module (Phase2Module wm []) of
            Right _ -> True
            Left _ -> False
          Left _ -> False)
      , check "negative/unknown-con-refuses" (case compileModule wasmGcProfile unknownCon (glob "main") of
          Left err -> "unknown constructor" `infixOf` err
          Right _ -> False)
      , check "negative/bad-magic-refuses"
          (isLeft (verifyWasmGcBytes (BC.pack "garbage!!!")))
      , check "negative/truncated-refuses"
          (isLeft (verifyWasmGcBytes (BS.pack [0x00, 0x61, 0x73, 0x6d])))
      , check "negative/sim-garbage-refuses"
          (isLeft (runWasmBytes (BS.pack [0x00, 0x01, 0x02]) ([] :: [Integer])))
      , check "negative/phase2-garbage-refuses"
          (isLeft (verifyPhase2Bytes (BS.pack [0x00, 0x01, 0x02])))
      , check "negative/oob-functype-refuses" (case verifyWasmModule badFuncModule of
          Left err -> "function type index out of range" `infixOf` err
          Right _ -> False)
      , check "negative/escape-total"
          (escapeJson "\x1f" == "\\u001f")
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w207 total indexing"
      exitFailure
"""


def _strip_code(line: str) -> str:
    """Remove string literals then ``--`` comments for source checks."""
    out: list[str] = []
    in_str = False
    i = 0
    while i < len(line):
        c = line[i]
        if in_str:
            if c == "\\" and i + 1 < len(line):
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_text(path: Path) -> str:
    return "\n".join(_strip_code(ln) for ln in path.read_text(encoding="utf-8").splitlines())


REGRESSION_LINES = (
    "PASS regression/lower-42",
    "PASS regression/verify-accepts",
    "PASS regression/sim-agree",
    "PASS regression/phase2-sim-42",
)

POSITIVE_LINES = (
    "PASS positive/json-cell-has-benchmark",
    "PASS positive/json-b3-identical",
    "PASS positive/nofib-tak-found",
    "PASS positive/nofib-b3-matches",
    "PASS positive/nofib-unknown-misses",
    "PASS positive/phase2-verify-accepts",
)

NEGATIVE_LINES = (
    "PASS negative/unknown-con-refuses",
    "PASS negative/bad-magic-refuses",
    "PASS negative/truncated-refuses",
    "PASS negative/sim-garbage-refuses",
    "PASS negative/phase2-garbage-refuses",
    "PASS negative/oob-functype-refuses",
    "PASS negative/escape-total",
)


def _ghc() -> str | None:
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"), PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
    subprocess.CompletedProcess[str], subprocess.CompletedProcess[str]]:
    src = tmp / "MbW207Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "array", "-package", "binary",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _strict_gate(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / "gate-obj"
    objdir.mkdir()
    return subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "array", "-package", "binary",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         "-no-link",
         *[str(ROOT / p) for p in OWNED],
         "-outputdir", str(objdir)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )


class MbW207Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.gate = _strict_gate(ghc, tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression -----------------------------------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n" + self.probe_build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_strict_gate_clean(self) -> None:
        self.assertEqual(
            self.gate.returncode, 0,
            msg="strict gate failed:\n" + (self.gate.stderr[-4000:]))

    def test_no_code_index_operator(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                self.assertNotIn("!!", code, msg=f"{rel} still uses (!!)")

    def test_no_bare_foldl(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                for raw in (ROOT / rel).read_text(encoding="utf-8").splitlines():
                    code = _strip_code(raw)
                    if code.lstrip().startswith("import"):
                        continue
                    for m in re.finditer(r"foldl'", code):
                        start = m.start()
                        prefix = code[max(0, start - 12):start]
                        self.assertIn(".", prefix,
                                      msg=f"{rel} has bare foldl'")

    def test_no_partial_prelude_calls(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for name in ("head", "last", "init", "fromJust"):
                    for m in re.finditer(rf"(?<![A-Za-z0-9_']){name}(?![A-Za-z0-9_'])", code):
                        self.fail(f"{rel} still uses partial {name}")

    def test_no_artifacts_in_tree(self) -> None:
        found = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        found += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(found, [], msg=f"stray artifacts: {found[:5]}")

    # -- positive (+) ---------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ---------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)


if __name__ == "__main__":
    unittest.main(verbosity=2)
