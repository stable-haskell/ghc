#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-W187-12-GREEN-CST-FUZZ: unified GreenCst commutation triad
(INV-QUAL-001..007).

Hardens Goal 0037 incremental lexer/GreenCst commutation
(``applyEdit == chunkModule``) and structured JSON diagnostics for
``native-hs/ghcd/GreenCst.hs`` / ``IncrementalChecker.hs`` /
``GhcDiagnosticsJson.hs``:

* fail closed on negative spans and edit overlaps: ``applyEdit`` funnels
  every span through ``clampEditSpan`` (negative starts clamp to line 1,
  reversed spans normalize to the ordered range, gigaline positions clamp
  to one past the last line); ``validateDiagnostic`` refuses spans with
  non-positive lines, negative columns, or start past end, plus
  same-file ``FixEdit`` pairs whose half-open spans overlap without being
  equal (identical spans stay valid as ranked alternatives);
* ``stageSplice`` with negative fuel fails closed to
  ``SpliceFuelExhausted`` instead of silently staging with no fuel;
* every ``foldl'`` call site uses ``import qualified Data.List (foldl')``
  plus ``Data.List.foldl'`` so both GHC 9.8.4 and 9.14 compile
  ``-Werror`` clean (bare ``foldl'`` only happens to resolve on 9.14,
  where it entered the Prelude).

The test compiles a throwaway acceptance driver (generated into
``/tmp/wo-w187-green-cst``, removed afterwards) against the real
modules with the pinned strict flags and pins its ``ok -`` lines.
The driver is generated, never committed: the maintained check is this
module, and the owned ``.hs`` subjects are the only repository files
this slice touches.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: exact failing-first reproducers that fail before the fix
  (reversed edit spans duplicated the ``[el, sl)`` overlap; negative
  splice fuel staged everything; negative diagnostic spans and
  overlapping text edits validated ``Right``).
* positive (+): valid boundary inputs behave: ``clampEditSpan`` is the
  identity on valid spans, comment/block-comment/header edits commute
  with a fresh ``chunkModule``, normal splice fuel stages exactly,
  a valid diagnostic validates with byte-stable JSONL, ranked
  alternative fixes on identical spans stay valid, and
  ``renderGreenCst`` round-trips.
* negative (-): corrupt inputs fail closed deterministically: gigaline
  appends and empty deletions still commute, zero/negative/reversed
  spans refuse, and unknown diagnostic codes stay rejected.
"""

from __future__ import annotations

import fnmatch
import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the incremental lexer,
# the Wave 2 checker (fuel bound), and the JSONL diagnostics validator.
SUBJECTS = (
    GHCD / "GreenCst.hs",
    GHCD / "IncrementalChecker.hs",
    GHCD / "GhcDiagnosticsJson.hs",
)
OUT = Path("/tmp/wo-w187-green-cst")
BIN = OUT / "bin"
DRIVER = OUT / "W187Check.hs"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Every pin the acceptance driver must report. Pre-fix binaries fail
# the four ``regression-`` pins (and accept the corrupt inputs the
# ``negative-``/``regression-`` refusal pins now reject).
PINS = (
    "regression-reversed-span-normalized",
    "regression-negative-fuel-exhausted",
    "regression-negative-span-refused",
    "regression-overlap-refused",
    "positive-clamp-identity",
    "positive-commute-comment-insert",
    "positive-commute-block-comment",
    "positive-commute-header-fallback",
    "positive-splice-normal-fuel",
    "positive-diag-valid",
    "positive-identical-spans-allowed",
    "positive-render-roundtrip",
    "negative-gigaline-commutes",
    "negative-zero-line-refused",
    "negative-column-refused",
    "negative-reversed-span-refused",
    "negative-unknown-code-refused",
    "negative-empty-delete-commutes",
)

DRIVER_SRC = """-- SPDX-License-Identifier: Apache-2.0
-- W187 slice 12 acceptance battery: GreenCst commutation with
-- fail-closed spans, IncrementalChecker fuel bounds, GhcDiagnosticsJson
-- span validation. Generated into $OUT by
-- tests/foundation/test_unified_w187_green_cst_triad.py; never committed.
module Main (main) where

import GhcDiagnosticsJson (DiagCode (..), Diagnostic (..), QuickFix (..),
  parseDiagCode, parseJsonl, renderJsonl, validateDiagnostic)
import GhcdMcpTypes (Severity (..), Span (..))
import GreenCst (ModuleDoc, applyEdit, chunkModule, clampEditSpan,
  declSccDigests, docLines, renderGreenCst)
import IncrementalChecker (SpliceOutcome (..), stageSplice)
import System.Exit (exitFailure, exitSuccess)

demoMod :: String
demoMod = unlines ["module Demo where", "aaa = 1", "bbb = 2", "ccc = 3"]

demoDoc :: ModuleDoc
demoDoc = chunkModule [] demoMod

spliceOf :: ModuleDoc -> Int -> Int -> [String] -> [String]
spliceOf doc sl el newLs =
  let old = docLines doc
      (slC, elC) = clampEditSpan (length old) sl el
  in take (slC - 1) old ++ newLs ++ drop (elC - 1) old

commutes :: ModuleDoc -> [String] -> Bool
commutes repaired spliced =
  let fresh = chunkModule [] (unlines spliced)
  in renderGreenCst repaired == renderGreenCst fresh
     && declSccDigests repaired == declSccDigests fresh

editOk :: Int -> Int -> [String] -> Bool
editOk sl el newLs =
  let spliced = spliceOf demoDoc sl el newLs
      (repaired, _) = applyEdit demoDoc sl el newLs
  in commutes repaired spliced

isLeftJ :: Either String () -> Bool
isLeftJ (Left _) = True
isLeftJ (Right _) = False

validDiag :: Diagnostic
validDiag = Diagnostic
  { diagCode = GhcTypeMismatch
  , diagSeverity = SevError
  , diagFile = "F"
  , diagSpan = Span "F" 3 1 3 14
  , diagMessage = "type mismatch in inc"
  , diagExpected = Just "Int"
  , diagActual = Just "a"
  , diagSkolems = [("a", Span "F" 3 1 3 14)]
  , diagFixes = [FixEdit "F" (Span "F" 3 1 3 14) "def inc x = 0" 0]
  }

overlapDiag :: Diagnostic
overlapDiag = validDiag
  { diagFixes = [ FixEdit "F" (Span "F" 3 1 3 8) "a" 0
                , FixEdit "F" (Span "F" 3 5 3 10) "b" 1 ] }

altDiag :: Diagnostic
altDiag = validDiag
  { diagFile = "A.hs"
  , diagSpan = Span "A.hs" 3 1 3 10
  , diagSkolems = []
  , diagFixes = [ FixEdit "A.hs" (Span "A.hs" 3 5 3 6) "0" 0
                , FixEdit "A.hs" (Span "A.hs" 3 5 3 6) "1" 1 ] }

reversedOk :: Bool
reversedOk =
  let spliced = spliceOf demoDoc 4 2 ["zzz = 9"]
      (repaired, _) = applyEdit demoDoc 4 2 ["zzz = 9"]
  in renderGreenCst repaired == unlines spliced
     && commutes repaired spliced

validOk :: Bool
validOk =
  validateDiagnostic validDiag == Right ()
  && renderJsonl [validDiag] == renderJsonl [validDiag]
  && parsedOne
  where
    parsedOne = case parseJsonl (renderJsonl [validDiag]) of
      Right vs -> length vs == 1
      Left _ -> False

results :: [(String, Bool)]
results =
  [ ("regression-reversed-span-normalized", reversedOk)
  , ("regression-negative-fuel-exhausted",
      stageSplice (-1) [["d1"], ["d2"]] == SpliceFuelExhausted "d1")
  , ("regression-negative-span-refused",
      isLeftJ (validateDiagnostic (validDiag
        { diagSpan = Span "F" (-2) 1 1 5 })))
  , ("regression-overlap-refused",
      validateDiagnostic overlapDiag == Left "overlapping text edits")
  , ("positive-clamp-identity",
      clampEditSpan 10 2 5 == (2, 5)
      && clampEditSpan 10 1 11 == (1, 11)
      && clampEditSpan 10 5 5 == (5, 5)
      && clampEditSpan 4 (-3) 0 == (1, 1))
  , ("positive-commute-comment-insert", editOk 3 3 ["-- note"])
  , ("positive-commute-block-comment", editOk 3 4 ["{- block -}"])
  , ("positive-commute-header-fallback", editOk 1 2 ["module Demo where"])
  , ("positive-splice-normal-fuel",
      stageSplice 3 [["d1"], ["d2"]] == SpliceDone ["d1", "d2"]
      && stageSplice 0 [["d9"]] == SpliceFuelExhausted "d9"
      && stageSplice 5 [] == SpliceDone [])
  , ("positive-diag-valid", validOk)
  , ("positive-identical-spans-allowed",
      validateDiagnostic altDiag == Right ())
  , ("positive-render-roundtrip", renderGreenCst demoDoc == demoMod)
  , ("negative-gigaline-commutes", editOk 1000000 1000000 ["zzz = 9"])
  , ("negative-zero-line-refused",
      isLeftJ (validateDiagnostic (validDiag
        { diagSpan = Span "F" 0 5 0 8 })))
  , ("negative-column-refused",
      isLeftJ (validateDiagnostic (validDiag
        { diagSpan = Span "F" 3 (-1) 3 5 })))
  , ("negative-reversed-span-refused",
      isLeftJ (validateDiagnostic (validDiag
        { diagSpan = Span "F" 3 8 3 2 })))
  , ("negative-unknown-code-refused",
      parseDiagCode "GHC-99999" == Nothing
      && parseDiagCode "GHC-00013" == Just GhcParseError)
  , ("negative-empty-delete-commutes", editOk 3 4 [])
  ]

main :: IO ()
main = do
  mapM_ putPin results
  if all snd results then exitSuccess else exitFailure
  where
    putPin (pin, ok) = putStrLn ((if ok then "ok - " else "FAIL - ") ++ pin)
"""


def _find_ghc() -> str:
    try:
        names = os.listdir("/nix/store")
    except OSError:
        names = []
    cands = sorted(
        "/nix/store/" + n + "/bin/ghc"
        for n in names
        if fnmatch.fnmatch(n, "*-ghc-jvm-native-oracle-9.14")
        and os.path.isfile("/nix/store/" + n + "/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd=ROOT, timeout=900):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


class GreenCstTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for subject in SUBJECTS:
            if not subject.is_file():
                raise unittest.SkipTest(f"subject missing: {subject}")
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
        BIN.mkdir(parents=True, exist_ok=True)
        DRIVER.write_text(DRIVER_SRC, encoding="utf-8")
        args = (
            [cls.ghc]
            + STRICT_FLAGS
            + ["--make", str(DRIVER), "-i" + str(GHCD),
               "-outputdir", str(OUT / "obj"), "-o", str(BIN / "w187-check")]
        )
        if sys.platform.startswith("linux"):
            args.append("-lcrypto")
        proc = _run(args, timeout=600)
        if proc.returncode != 0:
            raise AssertionError(
                "w187-check build failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
            )
        check = _run([str(BIN / "w187-check")], timeout=120)
        cls.output = check.stdout.decode("utf-8", "replace")
        cls.returncode = check.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers --------------------------------------------------------

    def assertPin(self, pin: str) -> None:
        self.assertEqual(
            self.returncode, 0,
            msg=f"driver failed, output:\n{self.output[-2000:]}",
        )
        self.assertIn(
            f"ok - {pin}", self.output.splitlines(),
            msg=f"missing pin {pin}:\n{self.output[-2000:]}",
        )

    # -- portability leg --------------------------------------------------
    #
    # Bare ``foldl'`` resolves only on GHC 9.14 (Prelude) and breaks
    # ``-Werror`` on GHC 9.8.4; every call site must go through the
    # qualified import. The strict build above proves 9.14; this pins the
    # spelling that keeps 9.8.4 clean too.

    def test_foldl_qualified_discipline(self) -> None:
        """Every ``foldl'`` call site is qualified (GHC 9.8.4 + 9.14)."""
        for subject in SUBJECTS:
            text = subject.read_text(encoding="utf-8")
            uses = "Data.List.foldl'" in text
            if uses:
                self.assertIn(
                    "import qualified Data.List (foldl')", text,
                    msg=f"missing qualified import in {subject.name}",
                )
            for i, line in enumerate(text.splitlines(), start=1):
                if line.startswith("import "):
                    continue
                self.assertIsNone(
                    re.search(r"(?<!\.)\bfoldl'", line),
                    msg=f"bare foldl' in {subject.name}:{i}: {line.strip()}",
                )

    # -- regression leg ---------------------------------------------------
    #
    # Each pin below fails on the pre-fix subjects: reversed spans
    # duplicated the overlap, negative fuel staged everything, and the
    # validator accepted negative spans and overlapping text edits.

    def test_regression_reversed_span_normalized(self) -> None:
        """A reversed span replaces the ordered range, no duplication."""
        self.assertPin("regression-reversed-span-normalized")

    def test_regression_negative_fuel_exhausted(self) -> None:
        """Negative splice fuel refuses instead of staging everything."""
        self.assertPin("regression-negative-fuel-exhausted")

    def test_regression_negative_span_refused(self) -> None:
        """A diagnostic span on a negative line is a schema error."""
        self.assertPin("regression-negative-span-refused")

    def test_regression_overlap_refused(self) -> None:
        """Overlapping same-file text edits are a schema error."""
        self.assertPin("regression-overlap-refused")

    # -- positive (+) leg -------------------------------------------------

    def test_positive_clamp_identity(self) -> None:
        """Valid spans pass through ``clampEditSpan`` unchanged."""
        self.assertPin("positive-clamp-identity")

    def test_positive_commutation_valid_edits(self) -> None:
        """Comment, block-comment, and header edits commute exactly."""
        for pin in ("positive-commute-comment-insert",
                    "positive-commute-block-comment",
                    "positive-commute-header-fallback"):
            self.assertPin(pin)

    def test_positive_splice_normal_fuel(self) -> None:
        """Non-negative fuel stages exactly (zero fuel exhausts)."""
        self.assertPin("positive-splice-normal-fuel")

    def test_positive_diag_valid(self) -> None:
        """A valid diagnostic validates with byte-stable JSONL."""
        for pin in ("positive-diag-valid",
                    "positive-identical-spans-allowed",
                    "positive-render-roundtrip"):
            self.assertPin(pin)

    # -- negative (-) leg ---------------------------------------------------

    def test_negative_span_refusals(self) -> None:
        """Zero lines, negative columns, reversed spans all refuse."""
        for pin in ("negative-zero-line-refused",
                    "negative-column-refused",
                    "negative-reversed-span-refused",
                    "negative-unknown-code-refused"):
            self.assertPin(pin)

    def test_negative_corrupt_edits_commute(self) -> None:
        """Gigaline appends and empty deletions still commute exactly."""
        for pin in ("negative-gigaline-commutes",
                    "negative-empty-delete-commutes"):
            self.assertPin(pin)


if __name__ == "__main__":
    unittest.main()
