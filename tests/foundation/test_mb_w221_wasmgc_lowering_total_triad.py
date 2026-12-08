#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: total Prelude across WasmGC lowering/live-bench/E2E (w221).

Defect: the five owned ``native-hs/wasmgc`` lowering/live-bench/E2E
modules risked partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, ``read``) and bare ``foldl'``, which
crash on out-of-domain inputs instead of failing closed with a
``Left`` refusal. ``MstgToWasmGc`` additionally shadowed Prelude
``tail`` with a ``Bool`` parameter behind
``import Prelude hiding (tail)``.

Fix (INV-QUAL-004): every code ``(!!)`` is a total ``totalIndexWasm``
walk (``Nothing`` on negative/past-the-end indices, mapped to the
existing refusal at each call site); ``splitLastWasm`` unsnocs totally
instead of ``last``/``init``; decimal literals fold by hand via
``Data.List.foldl'`` behind
``import qualified Data.List as List (foldl')``; the ``tail`` position
flag is renamed to ``isTail`` so no identifier shadows a partial and
the ``hiding`` import is gone. Behaviour on in-range inputs and all
refusal strings are unchanged.

Triad (INV-QUAL-007), self-authored in-memory MSTG fixtures
(INV-TEST-004):

* regression: the ``42`` module lowers, verifies, and both sim legs
  agree; the heap probe emits ``-Wall -Werror`` clean; the five
  sources carry no code ``(!!)``/bare ``foldl'``/partial calls and
  compile under the strict gate into a temp ``-outputdir`` on both
  GHC 9.8.4 and GHC 9.14.
* positive (+): lowered module verifies; Con/Thunk/Pap narrow the
  closure header, the thunk slot stays mutable, and ``i31ref``
  bounds round-trip; every live-bench cell renders an identical B3
  identity and resolves through the B3 index.
* negative (-): unknown-constructor and reversed-cast refusals,
  bad-magic and truncated bytes, garbage sim inputs, an
  out-of-range function type index, and ``i31ref`` overflow all
  return ``Left`` (fail closed, never a crash).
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
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcCanonicalE2eCheck.hs",
    "native-hs/wasmgc/WasmGcJsFfiCheck.hs",
    "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
)

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w221 probe: total Prelude across WasmGC lowering/live-bench/E2E.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcHeapLowering
import WasmGcLiveBenchCorpus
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

badFuncModule :: WasmModule
badFuncModule =
  WasmModule [] [] [WasmFunc 99 [] [I_Unreachable] "bad"] [] [] Nothing [] []

heapFlat :: [SubType]
heapFlat = flattenTypes [closureRecGroup]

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
      , check "regression/heap-probe-emits" (case emitProbeBytes probeHeapModule of
          Right _ -> True
          Left _ -> False)
      , check "positive/heap-subtyping-holds"
          ( isHeapSubtype heapFlat conStructIdx closureHeaderIdx
              && isHeapSubtype heapFlat thunkStructIdx closureHeaderIdx
              && isHeapSubtype heapFlat papStructIdx closureHeaderIdx
              && thunkValueMutable
          )
      , check "positive/i31-bounds-roundtrip"
          ( fmap unboxI31 (boxI31 (i31UpperBound - 1)) == Right (i31UpperBound - 1)
              && fmap unboxI31 (boxI31 i31LowerBound) == Right i31LowerBound
          )
      , check "positive/cast-edge-admits" (case checkBrOnCastEdge heapFlat closureHeaderIdx conStructIdx of
          Right () -> True
          Left _ -> False)
      , check "positive/probe-bytes-verify" (case emitProbeBytes probeHeapModule of
          Right (bytes, _) -> case verifyWasmGcBytes bytes of
            Right _ -> True
            Left _ -> False
          Left _ -> False)
      , check "positive/live-cells-nonempty" (not (null liveBenchCells))
      , check "positive/cellid-b3-identical"
          (all (\c -> cellId c == cellIdB3 c) liveBenchCells)
      , check "positive/cell-lookup-agrees"
          (all (\c -> cellByLiveNameB3 (lbcLiveName c) == Just c) liveBenchCells)
      , check "negative/unknown-con-refuses" (case compileModule wasmGcProfile unknownCon (glob "main") of
          Left err -> "unknown constructor" `infixOf` err
          Right _ -> False)
      , check "negative/reversed-cast-refuses" (case checkBrOnCastEdge heapFlat conStructIdx closureHeaderIdx of
          Left _ -> True
          Right _ -> False)
      , check "negative/bad-magic-refuses"
          (isLeft (verifyWasmGcBytes (BC.pack "garbage!!!")))
      , check "negative/truncated-refuses"
          (isLeft (verifyWasmGcBytes (BS.pack [0x00, 0x61, 0x73, 0x6d])))
      , check "negative/sim-garbage-refuses"
          (isLeft (runWasmBytes (BS.pack [0x00, 0x01, 0x02]) ([] :: [Integer])))
      , check "negative/oob-functype-refuses" (case verifyWasmModule badFuncModule of
          Left err -> "function type index out of range" `infixOf` err
          Right _ -> False)
      , check "negative/i31-overflow-refuses"
          (isLeft (boxI31 i31UpperBound) && isLeft (boxI31 (i31LowerBound - 1)))
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w221 lowering totality"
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
    "PASS regression/heap-probe-emits",
)

POSITIVE_LINES = (
    "PASS positive/heap-subtyping-holds",
    "PASS positive/i31-bounds-roundtrip",
    "PASS positive/cast-edge-admits",
    "PASS positive/probe-bytes-verify",
    "PASS positive/live-cells-nonempty",
    "PASS positive/cellid-b3-identical",
    "PASS positive/cell-lookup-agrees",
)

NEGATIVE_LINES = (
    "PASS negative/unknown-con-refuses",
    "PASS negative/reversed-cast-refuses",
    "PASS negative/bad-magic-refuses",
    "PASS negative/truncated-refuses",
    "PASS negative/sim-garbage-refuses",
    "PASS negative/oob-functype-refuses",
    "PASS negative/i31-overflow-refuses",
)

PARTIAL_NAMES = ("head", "tail", "init", "last", "fromJust", "read")

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

INCLUDE_PKGS = [
    "-hide-all-packages",
    "-package", "base", "-package", "bytestring",
    "-package", "containers", "-package", "array", "-package", "binary",
    "-package", "directory", "-package", "filepath", "-package", "process",
    "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
]


def _ghc_candidates() -> list[str]:
    cands = [os.environ.get("PINNED_GHC"), shutil.which("ghc"), PINNED_GHC_DEFAULT]
    found = [c for c in cands if c and Path(c).is_file() and os.access(c, os.X_OK)]
    seen: list[str] = []
    for c in found:
        if c not in seen:
            seen.append(c)
    return seen


def _ghc98() -> str | None:
    for c in [os.environ.get("PINNED_GHC98"), shutil.which("ghc-9.8.4")]:
        if c and Path(c).is_file() and os.access(c, os.X_OK):
            return c
    for parent in Path("/nix/store").glob("*-ghc-9.8.4/bin/ghc"):
        if parent.is_file() and os.access(parent, os.X_OK):
            return str(parent)
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
    subprocess.CompletedProcess[str], subprocess.CompletedProcess[str]]:
    src = tmp / "MbW221Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", *STRICT_FLAGS,
         *INCLUDE_PKGS,
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


LIB_OWNED = [p for p in OWNED if "E2eCheck" not in p and "JsFfiCheck" not in p]
MAIN_OWNED = [p for p in OWNED if p not in LIB_OWNED]


def _strict_gate(ghc: str, tmp: Path, tag: str) -> list[subprocess.CompletedProcess[str]]:
    """Compile every owned file under the strict gate.

    The two ``module Main`` checks cannot share one ``--make``
    invocation (duplicate ``main:Main``), so the libraries compile as
    one unit and each ``Main`` compiles as its own unit, every unit
    into a temp ``-outputdir`` (zero ``.hi``/``.o`` under
    ``native-hs/``).
    """
    runs: list[subprocess.CompletedProcess[str]] = []
    units = [LIB_OWNED, *[[p] for p in MAIN_OWNED]]
    for i, unit in enumerate(units):
        objdir = tmp / f"gate-obj-{tag}-{i}"
        objdir.mkdir()
        runs.append(subprocess.run(
            [ghc, "--make", "-O0", *STRICT_FLAGS,
             *INCLUDE_PKGS,
             "-no-link",
             *[str(ROOT / p) for p in unit],
             "-outputdir", str(objdir)],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        ))
    return runs


class MbW221Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cands = _ghc_candidates()
        if not cands:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = cands[0]
        cls.ghc98 = _ghc98()
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(cls.ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.gate = _strict_gate(cls.ghc, tmp, "default")
        if cls.ghc98 is not None and cls.ghc98 != cls.ghc:
            cls.gate98 = _strict_gate(cls.ghc98, tmp, "ghc98")
        else:
            cls.gate98 = None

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
        for run in self.gate:
            with self.subTest(cmd=" ".join(run.args[-4:-1])):
                self.assertEqual(
                    run.returncode, 0,
                    msg="strict gate failed:\n" + (run.stderr[-4000:]))

    def test_strict_gate_ghc98_clean(self) -> None:
        if self.gate98 is None:
            self.skipTest("no GHC 9.8.4 in /nix/store")
        assert self.gate98 is not None
        for run in self.gate98:
            with self.subTest(cmd=" ".join(run.args[-4:-1])):
                self.assertEqual(
                    run.returncode, 0,
                    msg="strict gate (9.8.4) failed:\n" + (run.stderr[-4000:]))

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
                        self.assertIn(".",
                                      prefix,
                                      msg=f"{rel} has bare foldl'")

    def test_no_partial_prelude_calls(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                code = _code_text(ROOT / rel)
                for name in PARTIAL_NAMES:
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
