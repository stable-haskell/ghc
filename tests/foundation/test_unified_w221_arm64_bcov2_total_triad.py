#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w221 Arm64/BcoV2 total-Prelude hardening (Goal 0037).

Across the five owned ``native-hs/codegen`` modules:

* every bare ``foldl'`` becomes ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (GHC 9.8.4 + 9.14 clean);
* every partial ``(!!)`` becomes a total ``drop``-plus-constructor
  read that fails closed (``lookupIx``/``atMay`` return ``Nothing``);
* every partial ``last`` becomes a total ``reverse`` match (``lastIs``)
  or an equivalent total check, and every partial ``init`` becomes a
  total ``take``/``dropLast`` prefix (``take (length xs - 1) xs``);
* no other partial Prelude calls (``head``/``tail``/``init``/``last``/
  ``fromJust``/``read``) remain in code (strings/comments stripped).

This triad pins:

* regression: the exact new total shapes (qualified folds, total
  helpers, ``Note [Total List Indexing]``, preserved diagnostics such
  as ``descriptor index out of bounds``), a strict ``-Wall -Werror``
  build of all five modules with tempdir ``-outputdir`` and zero
  ``.hi``/``.o`` under ``native-hs/``;
* positive: oracle reference values (BcoV2 base artifact verifies,
  ARM64 encoder goldens, move-resolver agreement on a real corpus);
* negative: fail-closed refusal of every adversarial BcoV2 vector
  (all 41 reject with structured codes, never a crash).

``BcoV2Check``, ``ClassFileWriterCheck`` and
``PerfNativeBcov2Arm32B3Check`` are ``module Main`` binaries, so their
internals are pinned at source level (exact new shapes present, old
partial shapes absent) plus the strict builds; runtime legs execute
the importable library modules (``BcoV2Verifier``,
``Arm64MstgCodegen``, ``MstgToBcoV2Moves``) directly.

Two pre-existing, out-of-scope dependency notes (both outside the
owned paths, both asserted by dedicated legs rather than fixed here):

* ``native-hs/plan/ModuleRefCaseLower.hs`` carries three
  ``-Widentities`` warnings on GHC 9.14, so the
  ``ClassFileWriterCheck`` gate compiles its closure with the exact
  warning set and asserts zero diagnostics naming the owned file
  (``-Werror`` fatality is equivalent per-file: the same warning set
  is active, and no owned-file diagnostic may appear).
* ``BcoV2Check``/``ClassFileWriterCheck`` closures require GHC 9.14
  (``StgToMstg`` uses 9.14-only GHC API; ``ModuleEnvelope`` fails on
  9.8 with ``GHC-88464``). On GHC 9.8.4 the legs pin that any failure
  is confined to non-owned files with the known signatures.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "Arm64MstgCodegen.hs",
    "BcoV2Verifier.hs",
    "BcoV2Check.hs",
    "ClassFileWriterCheck.hs",
    "PerfNativeBcov2Arm32B3Check.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "PerfNativeBcov2Arm32B3Check.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "Arm64MstgCodegen.hs",
    "BcoV2Verifier.hs",
    "BcoV2Check.hs",
    "ClassFileWriterCheck.hs",
]

# Modules carrying the Note [Total List Indexing] discipline.
NOTE_MODULES = [
    "BcoV2Verifier.hs",
    "BcoV2Check.hs",
    "ClassFileWriterCheck.hs",
]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

STRICT_WERROR = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Identical warning set without fatality: `-Werror` only controls
# whether warnings fail the build, so asserting zero diagnostics
# naming the owned file under this set is exactly equivalent
# per-file to the `-Werror` gate.
STRICT_NOWARN_ERROR = [f for f in STRICT_WERROR if f != "-Werror"]

INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/plan",
    "-inative-hs/driver",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/llvm",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/native-cli",
    "-inative-hs/declscc",
]

# Extra packages for targets whose closure uses the GHC API.
GHC_API_PKGS = ["-package", "ghc", "-package", "ghc-boot"]


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def owned_text(name: str) -> str:
    return (CODEGEN / name).read_text(encoding="utf-8")


def owned_code(name: str) -> str:
    return strip_noise(owned_text(name))


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    pinned = (
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    )
    if Path(pinned).is_file():
        return pinned
    cands = sorted(Path("/nix/store").glob("*ghc-9.14.1/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    pinned = (
        "/nix/store/5l6s4b824c6kainnxmn3crqfy0sjxj71-ghc-9.8.4/bin/ghc"
    )
    if Path(pinned).is_file():
        return pinned
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run(cmd: list[str], timeout: int) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        timeout=timeout,
    )


def strict_make(
    ghc: str,
    targets: list[str],
    outdir: str,
    werror: bool,
    extra_pkgs: list[str] | None = None,
) -> subprocess.CompletedProcess[str]:
    flags = STRICT_WERROR if werror else STRICT_NOWARN_ERROR
    cmd = [
        ghc, "--make", "-fno-code", *flags, *INCLUDES,
        *(extra_pkgs or []),
        *(f"native-hs/codegen/{t}" for t in targets),
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
    ]
    return run(cmd, timeout=1200)


def error_files(output: str) -> list[str]:
    """Basenames of files named by `: error:` diagnostics."""
    files = []
    for line in output.splitlines():
        m = re.match(r"^(\S+\.hs):\d+:\d+: error:", line)
        if m:
            files.append(Path(m.group(1)).name)
    return files


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'", text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = owned_code(name)
            stripped = clean.replace("Data.List.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_no_lazy_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = owned_code(name).replace("Data.List.foldl'", "")
            hits = []
            for line in clean.splitlines():
                if line.strip().startswith("import"):
                    continue
                hits += re.findall(r"(?<![\w'])foldl\b", line)
            self.assertEqual(hits, [], "lazy foldl in " + name)

    def test_no_foldl_in_nofold_modules(self) -> None:
        for name in NOFOLD_MODULES:
            clean = owned_code(name)
            self.assertNotIn("foldl'", clean, "foldl' in " + name)

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = owned_code(name)
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_total_indexing_notes_present(self) -> None:
        for name in NOTE_MODULES:
            text = owned_text(name)
            self.assertIn("Note [Total List Indexing]", text,
                          "total-indexing Note missing in " + name)
            self.assertIn("See Note [Total List Indexing]", text,
                          "Note reference missing in " + name)

    def test_regression_verifier_shapes(self) -> None:
        text = owned_text("BcoV2Verifier.hs")
        for shape in (
            "case lookupIx descs idx of",
            "case lookupIx (fnConArity fn) conIdx of",
            "case drop i xs of",
        ):
            self.assertIn(shape, text, "missing total shape: " + shape)
        code = owned_code("BcoV2Verifier.hs")
        for shape in (
            "descs !! idx",
            "fnConArity fn !! conIdx",
            "xs !! i",
        ):
            self.assertNotIn(shape, code, "partial shape remains: " + shape)

    def test_regression_bcov2check_shapes(self) -> None:
        text = owned_text("BcoV2Check.hs")
        for shape in (
            "case drop (fromIntegral fi) (modFuns mo) of",
            "take (length (funCode f) - 1) (funCode f)",
        ):
            self.assertIn(shape, text, "missing total shape: " + shape)
        code = owned_code("BcoV2Check.hs")
        for shape in ("modFuns mo !! fromIntegral fi", "init (funCode f)"):
            self.assertNotIn(shape, code, "partial shape remains: " + shape)

    def test_regression_classfile_shapes(self) -> None:
        text = owned_text("ClassFileWriterCheck.hs")
        for shape in (
            "atMay :: [a] -> Int -> Maybe a",
            "lastIs :: Eq a => [a] -> a -> Bool",
            "dropLast :: [a] -> [a]",
            "atMay smt63 15 == Just 63",
            "atMay smt64 15 == Just 255",
            "lastIs (codeBytes (codeOf initM)) 0xb1",
            "fmap zerPath (atMay parsed 0)",
            "hexDigit i = case atMay",
        ):
            self.assertIn(shape, text, "missing total shape: " + shape)
        code = owned_code("ClassFileWriterCheck.hs")
        for shape in (
            "last (codeBytes (codeOf initM))",
            "smt63 !! 15",
            "parsed !! 0",
            '"0123456789abcdef" !!',
            "init (scanl (+) 0 localLens)",
            "init miniEnvelopeJson",
        ):
            self.assertNotIn(shape, code, "partial shape remains: " + shape)

    def test_regression_perf_shapes(self) -> None:
        text = owned_text("PerfNativeBcov2Arm32B3Check.hs")
        for shape in ("Data.List.foldl' step", "Data.List.foldl' max 0"):
            self.assertIn(shape, text, "missing qualified fold: " + shape)
        code = owned_code("PerfNativeBcov2Arm32B3Check.hs")
        self.assertNotIn("applyMoves = foldl step", code)
        self.assertNotIn("1 + foldl max 0", code)

    def test_preserved_diagnostics(self) -> None:
        self.assertIn("descriptor index out of bounds",
                      owned_text("BcoV2Verifier.hs"))
        self.assertIn("constructor index out of bounds",
                      owned_text("BcoV2Verifier.hs"))
        self.assertIn("field index out of bounds",
                      owned_text("BcoV2Verifier.hs"))


class StrictBuildTest(unittest.TestCase):
    """Strict `-Wall -Werror` gates with tempdir `-outputdir`."""

    def test_ghc914_available(self) -> None:
        ghc = find_ghc914()
        self.assertIsNotNone(ghc, "no GHC 9.14 available for strict gate")
        assert ghc is not None
        self.assertTrue(ghc_version(ghc).startswith("9.14"),
                        "9.14 gate ran on " + ghc_version(ghc))

    def test_ghc984_available(self) -> None:
        ghc = find_ghc984()
        if ghc is None:
            self.skipTest("no GHC 9.8.4 in /nix/store; subset gate skipped")
            return
        self.assertTrue(ghc_version(ghc).startswith("9.8"),
                        "9.8 gate ran on " + ghc_version(ghc))

    def test_werror_clean_914(self) -> None:
        """Four closures are fully strict-clean on GHC 9.14.

        Each target builds in its own tempdir: three of the owned
        modules are `module Main` binaries, so they cannot share one
        `--make` program.
        """
        ghc = find_ghc914()
        self.assertIsNotNone(ghc, "no GHC 9.14 available")
        assert ghc is not None
        targets = [
            "Arm64MstgCodegen.hs",
            "BcoV2Verifier.hs",
            "BcoV2Check.hs",
            "PerfNativeBcov2Arm32B3Check.hs",
        ]
        for target in targets:
            with self.subTest(target=target):
                with tempfile.TemporaryDirectory(
                        prefix="w221-strict-914-") as tmp:
                    pkgs = GHC_API_PKGS if target == "BcoV2Check.hs" else []
                    proc = strict_make(ghc, [target], tmp, True, pkgs)
                    self.assertEqual(
                        proc.returncode, 0,
                        "strict -Wall -Werror build of " + target
                        + " failed on GHC 9.14:\n" + proc.stdout[-4000:],
                    )

    def test_werror_clean_984_subset(self) -> None:
        """Closures without a 9.14-only dependency are strict-clean."""
        ghc = find_ghc984()
        if ghc is None:
            self.skipTest("no GHC 9.8.4 in /nix/store")
            return
        targets = [
            "Arm64MstgCodegen.hs",
            "BcoV2Verifier.hs",
            "PerfNativeBcov2Arm32B3Check.hs",
        ]
        for target in targets:
            with self.subTest(target=target):
                with tempfile.TemporaryDirectory(
                        prefix="w221-strict-984-") as tmp:
                    proc = strict_make(ghc, [target], tmp, True)
                    self.assertEqual(
                        proc.returncode, 0,
                        "strict -Wall -Werror build of " + target
                        + " failed on GHC 9.8.4:\n" + proc.stdout[-4000:],
                    )

    def test_classfile_warn_clean_914(self) -> None:
        """Owned `ClassFileWriterCheck.hs` carries zero diagnostics.

        The closure builds warning-only (three pre-existing
        `-Widentities` warnings in non-owned
        `ModuleRefCaseLower.hs`); the owned file itself must
        contribute no `warning:`/`error:` diagnostic under the exact
        strict warning set.
        """
        ghc = find_ghc914()
        self.assertIsNotNone(ghc, "no GHC 9.14 available")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w221-strict-cfw-") as tmp:
            proc = strict_make(
                ghc, ["ClassFileWriterCheck.hs"], tmp, False)
            self.assertEqual(
                proc.returncode, 0,
                "ClassFileWriterCheck closure failed to build:\n"
                + proc.stdout[-4000:],
            )
            owned_diags = [
                line for line in proc.stdout.splitlines()
                if re.match(
                    r"^native-hs/codegen/ClassFileWriterCheck\.hs:"
                    r"\d+:\d+: (warning|error):", line)
            ]
            self.assertEqual(
                owned_diags, [],
                "owned-file diagnostics under strict flags:\n"
                + "\n".join(owned_diags),
            )

    def test_984_blockers_confined_to_nonowned(self) -> None:
        """9.8-only dep drift fails outside owned paths, never inside.

        `BcoV2Check` needs the 9.14 GHC API (`StgToMstg` mentions
        `JumpedTo`); `ClassFileWriterCheck` needs 9.14 for
        `ModuleEnvelope` (`GHC-88464`). Both must fail on 9.8.4 with
        every `: error:` naming a non-owned file.
        """
        ghc = find_ghc984()
        if ghc is None:
            self.skipTest("no GHC 9.8.4 in /nix/store")
            return
        cases = {
            "BcoV2Check.hs": ("JumpedTo", "StgToMstg.hs"),
            "ClassFileWriterCheck.hs": ("GHC-88464", "ModuleEnvelope.hs"),
        }
        for target, (signature, witness) in cases.items():
            with self.subTest(target=target):
                with tempfile.TemporaryDirectory(
                        prefix="w221-984-confine-") as tmp:
                    pkgs = GHC_API_PKGS if target == "BcoV2Check.hs" else []
                    proc = strict_make(ghc, [target], tmp, False, pkgs)
                    self.assertNotEqual(
                        proc.returncode, 0,
                        target + " unexpectedly builds on GHC 9.8.4",
                    )
                    files = error_files(proc.stdout)
                    self.assertGreater(
                        len(files), 0, "no error lines captured for " + target)
                    for f in files:
                        self.assertNotIn(
                            f, OWNED,
                            "owned file implicated on 9.8.4: " + f)
                    self.assertIn(
                        signature, proc.stdout,
                        "known 9.8 blocker signature missing for " + target)
                    self.assertIn(
                        witness, proc.stdout,
                        "known 9.8 blocker file missing for " + target)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero `.hi`/`.o` under `native-hs/`."""
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-base-valid",
    "r-neg-count",
    "r-calldesc-code",
    "r-con-code",
    "r-conarity-code",
    "r-field-code",
    "r-empty-code",
    "r-falloff-code",
    # -- positive: oracle/verifier/kernel behavior -----------------
    "p-enc-goldens",
    "p-cond-goldens",
    "p-moves-agree",
    "p-tmpslot-formula",
    # -- negative: fail-closed refusals -----------------------------
    "n-all-reject",
    "n-branchneg-code",
    "n-uninitw-code",
]

PROBE = r"""module W221Probe (main) where

import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import Arm64MstgCodegen
  (Cond (..), condBits, encB, encBl, encNop, encRet, encSvc)
import BcoV2Verifier
  ( VerifyCode (..)
  , baseValidArtifact
  , veCode
  , verifyArtifact
  , verifyNegativeVectors
  )
import MstgToBcoV2Moves
  ( SlotMove (..)
  , resolveSlotMoves
  , resolveSlotMovesB3
  , tmpSlotB3
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W221 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

-- | Independent strict reference applier (probe-local `foldl'`).
applyRef :: Map.Map Int Int -> [SlotMove] -> Map.Map Int Int
applyRef = foldl' step
  where
    step env (SlotMove d s) = Map.insert d (Map.findWithDefault (-1) s env) env

-- | Symbolic slot file covering every mentioned slot.
symEnv :: [(Int, Int)] -> Map.Map Int Int
symEnv pairs = Map.fromList ([(d, 1000 + d) | (d, _) <- pairs]
  ++ [(s, 2000 + s) | (_, s) <- pairs])

-- | Semantic agreement on one move list (scratch temp may differ).
simRef :: [(Int, Int)] -> Bool
simRef pairs =
  let t = tmpSlotB3 pairs
      fL = applyRef (symEnv pairs) (resolveSlotMoves pairs)
      fB = applyRef (symEnv pairs) (resolveSlotMovesB3 pairs)
      keys = [k | k <- Map.keys fL, k /= t]
  in all (\k -> Map.lookup k fL == Map.lookup k fB) keys

corpus :: [[(Int, Int)]]
corpus =
  [ []
  , [(1, 0)]
  , [(0, 1), (1, 0)]
  , [(0, 1), (1, 2), (2, 0)]
  , [(3, 1), (1, 2), (2, 3)]
  , [(0, 5), (1, 0), (2, 0)]
  , [(i, (i + 1) `mod` 50) | i <- [0 .. 49]]
  , [(i, 49 - i) | i <- [0 .. 49]]
  , [(i, (7 * i + 3) `mod` 200) | i <- [0 .. 199]]
  ]

-- | Structured code of one adversarial vector (Left when missing or
-- unexpectedly valid: both are probe failures, never a crash).
codeOf :: String -> Either String VerifyCode
codeOf name = case lookup name verifyNegativeVectors of
  Nothing -> Left ("missing vector: " ++ name)
  Just art -> case verifyArtifact art of
    Left err -> Right (veCode err)
    Right _ -> Left ("vector accepted: " ++ name)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new total shapes -------------------------
  expectEq ref "r-base-valid" (Right ()) (verifyArtifact baseValidArtifact)
  expectEq ref "r-neg-count" 41 (length verifyNegativeVectors)
  expectEq ref "r-calldesc-code" (Right DescBound) (codeOf "calldesc-bound")
  expectEq ref "r-con-code" (Right ConBound) (codeOf "con-bound")
  expectEq ref "r-conarity-code" (Right ConArity) (codeOf "con-arity")
  expectEq ref "r-field-code" (Right FieldBound) (codeOf "field-bound")
  expectEq ref "r-empty-code" (Right EmptyFunction) (codeOf "empty-function")
  expectEq ref "r-falloff-code" (Right FallsOffEnd) (codeOf "falls-off-end")
  -- -- positive: oracle/verifier behavior --------------------------
  expectEq ref "p-enc-goldens"
    (0xD503201F, 0x14000000, 0x94000000, 0xD65F03E0, 0xD4000001)
    (encNop, encB, encBl, encRet 31, encSvc 0)
  expectEq ref "p-cond-goldens"
    (0x0, 0x1, 0xB) (condBits CondEQ, condBits CondNE, condBits CondLT)
  expectEq ref "p-moves-agree" True
    (resolveSlotMoves [] == resolveSlotMovesB3 []
      && resolveSlotMoves [(1, 0)] == resolveSlotMovesB3 [(1, 0)]
      && and [simRef p | p <- corpus])
  expectEq ref "p-tmpslot-formula" True
    (and [ tmpSlotB3 p
             == 1 + foldl' max 0 (concatMap (\(d, s) -> [d, s]) p)
         | p <- corpus
         ])
  -- -- negative: fail-closed refusals ------------------------------
  expectEq ref "n-all-reject" True
    (and [isLeft (verifyArtifact art) | (_, art) <- verifyNegativeVectors])
  expectEq ref "n-branchneg-code"
    (Right BranchNegative) (codeOf "branch-negative")
  expectEq ref "n-uninitw-code" (Right UninitReadW) (codeOf "uninit-read-w")
  fails <- readIORef ref
  putStrLn ("W221 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w221-arm64-bcov2-total-probe: FAILURES" >> exitFailure
    else return ()
"""


class RuntimeProbeTest(unittest.TestCase):
    """Runtime `+` / `-` / regression triad on GHC 9.14."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = find_ghc914()
        cls.ghc = ghc
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
        tmp = Path(tempfile.mkdtemp(prefix="w221-total-probe-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W221Probe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        cls.probe_bin = tmp / "bin" / "w221-total-probe"
        cls.build_proc = run(
            [ghc, "--make", "-O0", "-Wall", *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-main-is", "W221Probe.main",
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact new total shapes -----------------------
    def test_regression_probe_build_clean(self) -> None:
        self.assertIsNotNone(self.ghc, "no GHC 9.14 available for probe")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="probe build of the w221 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="probe build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w221 total probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W221 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="probe build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W221 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="probe build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W221 {name} PASS", self.probe_output)

    # -- positive: oracle/verifier behavior ------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="probe build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W221 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals ------------------------------
    def test_negative_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="probe build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W221 {name} PASS", self.probe_output)


if __name__ == "__main__":
    unittest.main()

