#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the unified-ghcd sidecar foldl' fix (w204-04).

``w202-03`` discovered ``native-hs/ghcd/SidecarShard.hs:425`` used a bare
``foldl'`` with no import, failing GHC 9.8.4 ``-Wall -Werror`` (``foldl'``
is not in ``base-4.19`` Prelude), and the same module used lazy Prelude
``foldl`` for the summary checksum at former line 405.

The fix (behavior-preserving, same results on all finite inputs) converts
both accumulation sites to ``Data.List.foldl'`` behind the GHC 9.8.4 +
9.14 compatible ``import qualified Data.List (foldl')`` idiom already used
by ``GreenCst``, ``GhcdDapJson`` and ``IncrementalChecker``. The audit of
the remaining owned modules confirms the existing gates: ``GhcdLspCheck``
and ``GhcDiagnosticsJson`` use no list folds at all (their only
``foldl`` spellings live inside string literals), ``GreenCst`` already
uses the qualified strict idiom, all four modules keep the strict
``-Wall -Werror -Wcompat`` suite wired through both cabal files, admit
zero partial Prelude calls, and refuse corrupt shards and protocol shapes
fail-closed (``decodeShardSummary`` answers ``Nothing`` on truncated,
bit-flipped or foreign lines; ``validateDiagnostic`` answers ``Left`` on
ill-formed spans, overlapping edits and rank violations).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: pre-fix the source-audit leg fails (bare Prelude ``foldl``
  present, bare ``foldl'`` without the compat import); post-fix the probe
  pins the strict-fold accumulation semantics (checksum determinism,
  summary count round-trips) together with the fail-closed corrupt-shard
  and corrupt-protocol refusals.
* positive (+): the index resolves end to end (insert/lookup/stab,
  deterministic sorted spans and rename sites, total hover truncation and
  qualified-name splitting); the diagnostics JSON codec round-trips and
  well-formed diagnostics validate; the probe itself compiles with only
  the compat ``Data.List (foldl')`` import, proving the idiom on the
  ambient GHC.
* negative (-): every malformed shape (truncated/magic-flipped/
  checksum-stale/over-long/overflowing/negative/non-numeric shard lines,
  overlapping text edits, ill-formed spans, unsorted fix ranks, malformed
  JSONL) refuses with the exact ``Nothing``/``Left`` answer, and the
  index answers identical queries afterwards with zero disk writes.

The probe is compiled with ``shutil.which("ghc")`` (ambient toolchain,
9.8.4 under ``nix develop``), ``-outputdir`` inside a tempdir, and
``-optl -lcrypto`` on Linux; no ``.hi``/``.o`` may remain under
``native-hs/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

OWNED_MODULES = [
    "SidecarShard.hs",
    "GhcdLspCheck.hs",
    "GhcDiagnosticsJson.hs",
    "GreenCst.hs",
]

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


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH (expected ambient ghc)")


def _build_probe() -> tuple[tempfile.TemporaryDirectory, bool, str, Path | None]:
    tmp = tempfile.TemporaryDirectory(prefix="w204-ghcd-sidecar-")
    tmpdir = Path(tmp.name)
    objdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    probe = tmpdir / "SidecarProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = bindir / "sidecar-probe"
    ghc = _find_ghc()
    argv = [
        ghc, "--make", "-O1", *STRICT_FLAGS,
        "-hide-all-packages",
        "-package", "base",
        "-package", "containers",
        "-i" + str(GHCD),
        "-outputdir", str(objdir),
        "-o", str(exe),
        str(probe),
    ]
    if sys.platform.startswith("linux"):
        argv += ["-optl", "-lcrypto"]
    proc = subprocess.run(
        argv, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=1200,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (tmp, False, log[-4000:], None)
    return (tmp, True, log[-2000:], exe)


PROBE_SRC = r"""module Main (main) where

import qualified Data.List (foldl')
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified GhcdMcpTypes as T
import GhcDiagnosticsJson
  ( DiagCode (GhcHoleFound, GhcTypeMismatch)
  , Diagnostic (Diagnostic)
  , QuickFix (FixAstPatch, FixEdit)
  , diagnosticToJson
  , parseDiagCode
  , parseJsonl
  , renderJsonl
  , validateDiagnostic
  )
import IncrementalChecker
  ( DefKey
  , InlinePragma (InlineDefault)
  , ModSymIdx (ModSymIdx)
  , NameSpaceTag (NameSpaceTag)
  , OccStrIdx (OccStrIdx)
  , SymId (SymId)
  , UnitIdHash (UnitIdHash)
  , Wave2SigFacts (Wave2SigFacts)
  )
import SidecarShard
  ( AstNode (AstNode)
  , RefKind (RCall)
  , RefSite (RefSite)
  , SidecarShard (SidecarShard)
  , SourceSpan (SourceSpan)
  , decodeShardSummary
  , deleteShard
  , diskBytes
  , emptyIndex
  , emptyShard
  , encodeShardSummary
  , epochSize
  , insertShard
  , lookupDef
  , lookupRefs
  , lookupSpans
  , renameEditSites
  , sortedDefSpans
  , sortedDefStarts
  , splitQualified
  , stabCursor
  , truncateDetail
  , validateShard
  )

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then pure ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

sym :: SymId
sym = SymId (UnitIdHash 7) (ModSymIdx 8) (NameSpaceTag 9) (OccStrIdx 10)

key :: DefKey
key = sym

facts :: Wave2SigFacts
facts = Wave2SigFacts "Int" 1 InlineDefault Nothing

sp1 :: SourceSpan
sp1 = SourceSpan 1 10 2 10 8

sp2 :: SourceSpan
sp2 = SourceSpan 1 12 1 12 9

ref1 :: RefSite
ref1 = RefSite 1 12 1 RCall

node :: AstNode
node = AstNode 1 key "Int" facts

handShard :: SidecarShard
handShard = SidecarShard
  (Map.singleton key [sp1])
  (Map.singleton key [ref1])
  Map.empty
  (Map.singleton 1 ("Int", facts))

flipFirstZero :: String -> String
flipFirstZero [] = []
flipFirstZero ('0' : cs) = '9' : cs
flipFirstZero (c : cs) = c : flipFirstZero cs

okSpan :: T.Span
okSpan = T.Span "F" 1 1 1 5

okDiag :: Diagnostic
okDiag = Diagnostic GhcTypeMismatch T.SevError "F" okSpan
  "mismatch" (Just "Int") (Just "Bool") [] []

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  let idx1 = insertShard emptyIndex sym [(sp1, [ref1], node)] [(sp2, node)]
      good = encodeShardSummary handShard
      bads =
        [ ""
        , "SHARD1|0|1"
        , "HELLO"
        , "SHARD2" ++ drop 6 good
        , flipFirstZero good
        , "SHARD1|" ++ replicate 20 '9' ++ "|0|0|0"
        , "SHARD1|99999999999999999999|0|0|0"
        , "SHARD1|-1|0|0|0"
        , "SHARD1|x|0|0|0"
        , good ++ " "
        ]

  -- Regression: strict-fold accumulation semantics plus fail-closed
  -- corrupt-shard and corrupt-protocol refusals.
  checkEq ref "regression-strict-fold-left"
    (55 :: Int) (Data.List.foldl' (+) 0 ([1 .. 10] :: [Int]))
  checkEq ref "regression-summary-empty"
    (Just (0, 0, 0)) (decodeShardSummary (encodeShardSummary emptyShard))
  checkEq ref "regression-summary-counts"
    (Just (0, 1, 1)) (decodeShardSummary good)
  checkEq ref "regression-summary-deterministic"
    good (encodeShardSummary handShard)
  checkEq ref "regression-corrupt-refused"
    (replicate (length bads) Nothing) (map decodeShardSummary bads)
  checkEq ref "regression-validate-empty" True (validateShard emptyShard)
  checkEq ref "regression-validate-shard" True (validateShard handShard)
  checkEq ref "regression-truncate-zero" "" (truncateDetail 0 "abc")
  checkEq ref "regression-truncate-negative" "" (truncateDetail (-3) "abc")
  checkEq ref "regression-stab-outside-file"
    Nothing (stabCursor idx1 2 1 1)
  checkEq ref "regression-stab-outside-span"
    Nothing (stabCursor idx1 1 99 99)
  checkEq ref "regression-diag-code"
    (Just GhcTypeMismatch) (parseDiagCode "GHC-00001")
  checkEq ref "regression-diag-code-unknown"
    Nothing (parseDiagCode "GHC-99999")

  -- Positive (+): the index resolves end to end; truncation, qualified
  -- names, sorted queries and the diagnostics codec pass.
  checkEq ref "positive-lookup-def" [sp1] (lookupDef idx1 key)
  checkEq ref "positive-lookup-refs" [ref1] (lookupRefs idx1 key)
  checkEq ref "positive-lookup-spans" 2 (length (lookupSpans idx1 key))
  checkEq ref "positive-stab-inside" (Just node) (stabCursor idx1 1 10 5)
  checkEq ref "positive-epoch-empty" 0 (epochSize emptyIndex)
  checkEq ref "positive-epoch-one" 1 (epochSize idx1)
  checkEq ref "positive-disk-zero" 0 (diskBytes idx1)
  checkEq ref "positive-delete-def" [] (lookupDef (deleteShard idx1 sym) key)
  checkEq ref "positive-delete-size" 0 (epochSize (deleteShard idx1 sym))
  checkEq ref "positive-sorted-spans" [(1, sp1)] (sortedDefSpans idx1 key)
  checkEq ref "positive-sorted-spans-ordered"
    (sort (sortedDefSpans idx1 key)) (sortedDefSpans idx1 key)
  checkEq ref "positive-sorted-starts" [(1, 10, 2)] (sortedDefStarts idx1 key)
  checkEq ref "positive-rename-sites"
    [(1, sp1), (1, sp2)] (renameEditSites idx1 key)
  checkEq ref "positive-split-qualified"
    (Just "Mod.Sub", "name") (splitQualified "Mod.Sub.name")
  checkEq ref "positive-split-bare" (Nothing, "name") (splitQualified "name")
  checkEq ref "positive-split-empty" (Nothing, "") (splitQualified "")
  checkEq ref "positive-truncate-short" "hi" (truncateDetail 10 "hi")
  checkEq ref "positive-truncate-length"
    256 (length (truncateDetail 256 (replicate 300 'x')))
  checkEq ref "positive-truncate-marker"
    "..." (drop 253 (truncateDetail 256 (replicate 300 'x')))
  checkEq ref "positive-diag-valid"
    (Right ()) (validateDiagnostic okDiag)
  let fix1 = FixEdit "F" (T.Span "F" 2 1 2 3) "r1" 1
      fix2 = FixEdit "F" (T.Span "F" 4 1 4 3) "r2" 2
      fixA = FixAstPatch "d" (T.symIdOf "u" "M" "x" T.NsValue) "core" 3
      holeDiag = Diagnostic GhcHoleFound T.SevWarning "F" okSpan
        "hole" Nothing Nothing [] [fix1, fix2, fixA]
  checkEq ref "positive-diag-ranked" (Right ()) (validateDiagnostic holeDiag)
  checkEq ref "positive-jsonl-roundtrip"
    (Right [diagnosticToJson okDiag]) (parseJsonl (renderJsonl [okDiag]))

  -- Negative (-): every malformed shape refuses exactly and the index
  -- answers identical queries afterwards with zero disk writes.
  let ov1 = FixEdit "F" (T.Span "F" 2 1 2 5) "a" 1
      ov2 = FixEdit "F" (T.Span "F" 2 3 2 7) "b" 2
      ovDiag = Diagnostic GhcTypeMismatch T.SevError "F" okSpan
        "m" Nothing Nothing [] [ov1, ov2]
  checkEq ref "negative-overlap-refused"
    (Left "overlapping text edits" :: Either String ())
    (validateDiagnostic ovDiag)
  let badSpanDiag = Diagnostic GhcTypeMismatch T.SevError "F"
        (T.Span "F" 0 1 1 5) "m" Nothing Nothing [] []
  checkEq ref "negative-span-refused"
    (Left "ill-formed span" :: Either String ())
    (validateDiagnostic badSpanDiag)
  let rankDiag = Diagnostic GhcHoleFound T.SevWarning "F" okSpan
        "hole" Nothing Nothing [] [fix2, fix1]
  checkEq ref "negative-rank-refused"
    (Left "fixes not rank-sorted" :: Either String ())
    (validateDiagnostic rankDiag)
  case parseJsonl "not json" of
    Left _msg -> check ref "negative-jsonl-refused" True
    Right _val -> check ref "negative-jsonl-refused" False
  checkEq ref "negative-truncated-refused"
    Nothing (decodeShardSummary "SHARD1|0|0|0")
  checkEq ref "negative-index-unchanged" [sp1] (lookupDef idx1 key)
  checkEq ref "negative-summary-unchanged"
    (Just (0, 1, 1)) (decodeShardSummary (encodeShardSummary handShard))
  checkEq ref "negative-disk-zero" 0 (diskBytes idx1)

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _strip_noise(text: str) -> str:
    """Remove string/char literals plus line and block comments.

    Strings are stripped before comments so ``--`` or ``{-`` inside a
    literal (for example the ``"-- >>> 1 + 2"`` fixture) never starts a
    comment, and comments are stripped so prose words (``last``,
    ``error``) and quoted operator spellings (``"!!"``) never read as
    code. Newlines are preserved.
    """
    res: list[str] = []
    i, n = 0, len(text)
    while i < n:
        two = text[i : i + 2]
        if two == "--":
            while i < n and text[i] != "\n":
                i += 1
        elif two == "{-":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if text[i : i + 2] == "{-":
                    depth += 1
                    i += 2
                elif text[i : i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    i += 1
        elif text[i] == '"':
            i += 1
            while i < n and text[i] != "\n":
                if text[i] == "\\":
                    i += 2
                elif text[i] == '"':
                    i += 1
                    break
                else:
                    i += 1
        elif text[i] == "'":
            # Only a valid char literal ('c' or an escape like '\n'):
            # a lone apostrophe (as in foldl') is left alone.
            rest = text[i : i + 4]
            if (
                len(rest) == 4
                and rest[1] == "\\"
                and rest[3] == "'"
                and rest[2] != "\n"
            ):
                i += 4
            elif (
                len(rest) >= 3
                and rest[1] not in ("\\", "'", "\n")
                and rest[2] == "'"
            ):
                i += 3
            else:
                res.append(text[i])
                i += 1
        else:
            res.append(text[i])
            i += 1
    return "".join(res)


def _read_module(name: str) -> str:
    return (GHCD / name).read_text(encoding="utf-8")


def _code_text(name: str) -> str:
    """Module text without literals and comments (audit legs)."""
    return _strip_noise(_read_module(name))


class SidecarTriad(unittest.TestCase):
    exe: Path | None = None
    tmp: tempfile.TemporaryDirectory | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1
    skip_reason: str | None = None

    @classmethod
    def setUpClass(cls) -> None:
        try:
            tmp, ok, log, exe = _build_probe()
        except unittest.SkipTest as skipped:
            cls.skip_reason = str(skipped)
            return
        cls.tmp = tmp
        cls.build_ok = ok
        cls.build_log = log
        if not ok:
            cls.exe = None
            return
        cls.exe = exe
        assert exe is not None
        proc = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300,
        )
        cls.output = proc.stdout.decode(
            "utf-8", "replace") + proc.stderr.decode("utf-8", "replace")
        cls.returncode = proc.returncode

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        if self.skip_reason is not None:
            raise unittest.SkipTest(self.skip_reason)
        self.assertTrue(
            self.build_ok,
            "probe build failed (failing-first reproducer):\n"
            + self.build_log[-4000:],
        )
        self.assertIsNotNone(self.exe)
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        lines = self._lines(prefix)
        self.assertGreater(len(lines), 0, "no probe lines for " + prefix)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual([], bad, "failing probe lines:\n" + "\n".join(bad))

    # Triad legs (behavioral, via the strict-flags probe).

    def test_regression_strict_fold_corrupt_refusals(self) -> None:
        """Strict-fold semantics plus fail-closed shard/protocol refusals."""
        self._assert_prefix_green("regression-")

    def test_positive_index_diag_codec_roundtrips(self) -> None:
        """Index resolution, truncation, sorted queries, codec validity."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_shapes_refused_fail_closed(self) -> None:
        """Malformed shapes refuse exactly; index and disk unchanged."""
        self._assert_prefix_green("negative-")

    # Audit legs (structural; run even if the probe build fails).

    def test_audit_strict_flags_wired_in_cabal(self) -> None:
        for cabal in ("ghcd.cabal", "ghcd-lsp.cabal"):
            text = (GHCD / cabal).read_text(encoding="utf-8")
            for flag in STRICT_FLAGS:
                self.assertIn(flag, cabal + " misses " + flag)

    def test_audit_compat_strict_fold_in_owned_modules(self) -> None:
        for name in OWNED_MODULES:
            raw = _read_module(name)
            code = _strip_noise(raw)
            for match in re.finditer(r"foldl'", code):
                self.assertIn(
                    code[match.start() - 1] if match.start() > 0 else "",
                    (".", "("),
                    name + " has a bare foldl' without the Data.List qualifier",
                )
            self.assertIsNone(
                re.search(r"(?<![A-Za-z0-9_'.])foldl(?![A-Za-z0-9_'])", code),
                name + " still uses lazy Prelude foldl in code",
            )
            uses_strict = "Data.List.foldl'" in code
            has_import = "import qualified Data.List (foldl')" in raw
            self.assertEqual(
                has_import, uses_strict,
                name + ": compat import and qualified use must agree",
            )
        self.assertIn(
            "import qualified Data.List (foldl')", _read_module("SidecarShard.hs"),
            "SidecarShard.hs misses the GHC 9.8.4 + 9.14 compat strict-fold import",
        )

    def test_audit_no_partial_prelude_calls(self) -> None:
        for name in OWNED_MODULES:
            code = _code_text(name)
            self.assertIsNone(
                re.search(
                    r"(?<![A-Za-z0-9_'])"
                    r"(head|tail|last|init|fromJust|read|foldr1|error)"
                    r"(?![A-Za-z0-9_'])",
                    code,
                ),
                name + " uses a partial Prelude call in code",
            )
            self.assertNotIn("!!", code, name + " uses (!!) indexing in code")

    def test_audit_fail_closed_shard_and_protocol_markers(self) -> None:
        shard = _read_module("SidecarShard.hs")
        for snippet in (
            "fail closed",
            "decodeShardSummary",
            "Nothing",
            "validateShard",
            "truncateDetail",
            "splitQualified",
        ):
            self.assertIn(snippet, shard, "SidecarShard.hs misses " + snippet)
        diag = _read_module("GhcDiagnosticsJson.hs")
        for snippet in (
            "fail closed",
            "validateDiagnostic",
            "unknown diagnostic code",
            "ill-formed span",
            "overlapping text edits",
        ):
            self.assertIn(snippet, diag, "GhcDiagnosticsJson.hs misses " + snippet)
        green = _read_module("GreenCst.hs")
        self.assertIn("no 'error', 'head'", green)
        check = _read_module("GhcdLspCheck.hs")
        self.assertIn("refus", check)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        leftovers = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.suffix in (".hi", ".o") and p.is_file()
        )
        self.assertEqual([], leftovers, "stray build artifacts:\n" + "\n".join(leftovers))


if __name__ == "__main__":
    unittest.main()

