#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 230 triad: strict totality audit across the WordBit plan slice.

Owned ``native-hs/plan/`` modules (mstg-multibackend / INV-QUAL-004):
``WordBit``, ``WordBitCaseTree``, ``WordBitCaseTreeCheck``,
``WordBitCheck``, ``WordBitLiteral``, ``WordBitLiteralCheck``,
``WordBitReverse``, ``WordBitReverseCheck``,
``WordBitReverseNative``, ``WordBitReverseNativeCheck``,
``WordBitReverseNativeRouteCheck``, ``WordBitReverseRouteCheck``.

Audit outcome: eight of the twelve modules were already total in real
code. Both digit-accumulation folds (``WordBitCaseTree``,
``WordBitLiteral``) go through qualified ``Data.List.foldl'`` behind
``import qualified Data.List (foldl')`` (portable on GHC 9.8.4, whose
``Prelude`` lacks ``foldl'``, and GHC 9.14); the ``reads``-based word
parse (``WordBitCaseTreeCheck``) is exhaustive with a wildcard
refusal; every other lookup/pattern is fail-closed ``Maybe`` or
exhaustive (``canonicalOrd``/``canonical`` with explicit ``[]`` arms,
``selectWorker`` fuel budgets, ``alter``/``put``/``dropKey`` total
fallbacks). The audit repaired two genuine defects:

R1 (``WordBitReverseCheck``): thirteen ``_ -> error ...`` fallbacks
in ``AstRhs`` mutation lambdas (partial; unreachable on the exercised
``AstClosure`` paths but not total). Totalized to ``other -> other``;
zero semantic change on admitted documents.

R2 (``WordBitReverseNativeCheck``): two multi-line ``\\case``
alternatives never parsed (``Unexpected \\case`` / ``View pattern in
expression context`` at 161:16 on both GHCs; proven pre-existing at
HEAD via a stash-and-rebuild check), so the module never compiled and
its 16-op native-plan coverage never ran. Joined to single-line
``;``-separated alternatives; plus two lazy-``foldl`` oracle folds
totalized to qualified ``Data.List.foldl'`` (same for the one lazy
fold in ``WordBitReverseCheck``).

R3 (``WordBitCaseTreeCheck``): ``fromIntegral . fst`` over an already
``(Word64, Word64)`` pair tripped ``-Widentities`` under the mandated
``-Wall -Werror`` flags, so the module never compiled either
(pre-existing at HEAD; this file is otherwise untouched). Dropped the
identity conversion; ``fst`` alone is exact.

R4 (``WordBitReverseNativeRouteCheck``): two transposed closers in the
``fixtureDoc`` tail (``])`` vs ``)]`` twice) failed parsing at 49:52
on both GHCs (pre-existing at HEAD; proven by bracket-skeleton diff
against the compiling sibling ``WordBitReverseRouteCheck``, whose
skeleton is now byte-identical). Restored the sibling order.

``WordBitReverseWideCheck`` shows the same two idioms but is NOT
owned by this lane and is left untouched (reported, not edited).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shapes present, strict ``-Wall -Werror`` compilation of all 12
  modules (each GHC reuses one tempdir ``-outputdir``/``-hidir``/
  ``-odir``; the seven ``Main`` modules build sequentially into it)
  on BOTH GHC 9.8.4 and GHC 9.14.1, zero ``.hi``/``.o`` under
  ``native-hs/``, and a runnable probe pinning admit lengths
  (R8 47 / R16 59 / generic 16), worker/method/gate shapes, and
  fail-closed refusals;
* positive (+): Python mirrors of the canonical digit/literal
  grammar agree on valid inputs, preserved physical constants
  (lane op names, code lengths, v1.2/v1.12 gates) still in source,
  and probe admit/shape cases pass;
* negative (-): mirrors and probe refuse unknown/malformed inputs
  (bad op, bad bank, bad hash, sibling widths), plus detector
  fixtures refusing bare-partial spellings while ignoring oracle
  strings and comments (notably the ``"read before local
  initialization"`` diagnostic strings, which must not trip the
  ``read`` detector).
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
PLANDIR = ROOT / "native-hs" / "plan"

OWNED = [
    "WordBit.hs",
    "WordBitCaseTree.hs",
    "WordBitCaseTreeCheck.hs",
    "WordBitCheck.hs",
    "WordBitLiteral.hs",
    "WordBitLiteralCheck.hs",
    "WordBitReverse.hs",
    "WordBitReverseCheck.hs",
    "WordBitReverseNative.hs",
    "WordBitReverseNativeCheck.hs",
    "WordBitReverseNativeRouteCheck.hs",
    "WordBitReverseRouteCheck.hs",
]

# Owned modules whose Haskell code performs a strict fold: each must
# carry the qualified import and spell every use qualified.
FOLD_MODULES = [
    "WordBitCaseTree.hs",
    "WordBitLiteral.hs",
    "WordBitReverseCheck.hs",
    "WordBitReverseNativeCheck.hs",
]

# Owned modules with no code-level fold: `foldl'` must be absent from
# code (oracle-string/comment occurrences are stripped first).
NOFOLD_MODULES = [
    "WordBit.hs",
    "WordBitCaseTreeCheck.hs",
    "WordBitCheck.hs",
    "WordBitLiteralCheck.hs",
    "WordBitReverse.hs",
    "WordBitReverseNative.hs",
    "WordBitReverseNativeRouteCheck.hs",
    "WordBitReverseRouteCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/plan",
    "-inative-hs/jstg",
]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; reads/readIdent/readAstDoc/readBank never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\\\.|[^"\\\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def owned_text(name: str) -> str:
    return (PLANDIR / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc(version: str) -> str | None:
    """Resolve one GHC by version: env pin, nix store, ghcup, then PATH.

    Nix-provided GHCs come first: they carry a working assembler/CPP
    driver even under a scrubbed devshell PATH, where a ghcup GHC
    fails with ``tool 'gcc' not found``.
    """
    env = os.environ.get(f"PINNED_GHC{version.replace('.', '')}", "")
    # job-1646: pathlib stat probes raise PermissionError when a
    # candidate's parent dir is unreadable (e.g. /root/.ghcup for
    # non-root); fail closed to the next probe.
    try:
        if env and Path(env).is_file():
            return env
    except OSError:
        pass
    store = Path("/nix/store")
    try:
        store_ok = store.is_dir()
    except OSError:
        store_ok = False
    if store_ok:
        found = sorted(store.glob(f"*ghc-{version}/bin/ghc-{version}"))
        live: list[Path] = []
        for cand in found:
            try:
                if cand.is_file() and os.access(cand, os.X_OK):
                    live.append(cand)
            except OSError:
                continue
        found = live
        if found:
            return str(found[0])
        if version.startswith("9.14"):
            oracle = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
            if oracle:
                return str(oracle[0])
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path(f"/opt/ghc/{version}/bin/ghc-{version}"),
    ]
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return shutil.which(f"ghc-{version}") or shutil.which("ghc")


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


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    return dict(os.environ)


def mirror_fold_digits(digits: str) -> int:
    """Python mirror of the strict digit fold in parseWord/wordLiteral."""
    acc = 0
    for ch in digits:
        acc = acc * 10 + (ord(ch) - ord("0"))
    return acc


def mirror_canonical(digits: str) -> bool:
    """Python mirror of the canonical unsigned-decimal grammar.

    Matches ``parseWord``/``wordLiteral``: ``"0"`` or a leading
    ``1``-``9`` run of ASCII digits (callers bound the length).
    """
    if digits == "0":
        return True
    if not digits or digits[0] < "1" or digits[0] > "9":
        return False
    return all("0" <= ch <= "9" for ch in digits)


def mirror_canonical_ord(text: str) -> bool:
    """Python mirror of ``canonicalOrd`` (bounded JSON ordinals)."""
    if text == "0":
        return True
    if not (1 <= len(text) <= 10) or text[0] < "1" or text[0] > "9":
        return False
    if not all("0" <= ch <= "9" for ch in text):
        return False
    return len(text) < 10 or text <= "2147483647"


def mirror_word_literal_ok(digits: str) -> bool:
    """Python mirror of the full ``parseWord``/``wordLiteral`` gate.

    The Haskell ``canonical`` helper checks the unsigned-decimal
    grammar only; the callers additionally bound the length to 20 and
    the value to ``2^64 - 1``. All three must hold to admit.
    """
    if not mirror_canonical(digits) or len(digits) > 20:
        return False
    return mirror_fold_digits(digits) <= 18446744073709551615


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                QUALIFIED_IMPORT,
                text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'",
                text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _bare_foldl_hits(owned_text(name)), [],
                    "bare foldl' in " + name)

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _lazy_foldl_hits(owned_text(name)), [],
                    "lazy foldl in " + name)

    def test_zero_bang(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _bang_hits(owned_text(name)), [], "(!!) in " + name)

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _partial_hits(owned_text(name)), [],
                    "partial Prelude call in " + name)

    def test_total_shapes_present(self) -> None:
        tree = owned_text("WordBitCaseTree.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
            'canonical "0" = True',
            "canonical [] = False",
        ):
            self.assertIn(needle, tree, f"missing total shape: {needle}")
        literal = owned_text("WordBitLiteral.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
            "canonical [] = False",
            "unless (leftLiteral /= rightLiteral)",
        ):
            self.assertIn(needle, literal, f"missing total shape: {needle}")
        bit = owned_text("WordBit.hs")
        for needle in ('canonicalOrd "0" = True', "canonicalOrd [] = False"):
            self.assertIn(needle, bit, f"missing total shape: {needle}")
        case_check = owned_text("WordBitCaseTreeCheck.hs")
        for needle in ('[(n, "")]', "_ -> Nothing"):
            self.assertIn(needle, case_check, f"missing total shape: {needle}")
        reverse = owned_text("WordBitReverse.hs")
        for needle in (
            "canonicalMethod _ = False",
            "items fuel found [] = Right (fuel, found)",
        ):
            self.assertIn(needle, reverse, f"missing total shape: {needle}")
        reverse_check = owned_text("WordBitReverseCheck.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
            "other -> other",
            "digits 0 _ = []",
        ):
            self.assertIn(needle, reverse_check, f"missing total shape: {needle}")
        native_check = owned_text("WordBitReverseNativeCheck.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl'",
            "; other -> other",
        ):
            self.assertIn(needle, native_check, f"missing total shape: {needle}")
        self.assertNotIn("error \"closure", native_check)
        native_route = owned_text("WordBitReverseNativeRouteCheck.hs")
        for needle in ("OutsideNativeIR", "AmbiguousLanes", "Left _ -> False"):
            self.assertIn(needle, native_route, f"missing total shape: {needle}")
        route = owned_text("WordBitReverseRouteCheck.hs")
        for needle in ("Right OutsideNativeIR", "AmbiguousLanes"):
            self.assertIn(needle, route, f"missing total shape: {needle}")


class PositiveTests(unittest.TestCase):
    """Positive (+): mirrors agree on valid inputs; constants preserved."""

    def test_mirror_fold_digits_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_fold_digits("0"), 0)
        self.assertEqual(mirror_fold_digits("123"), 123)
        self.assertEqual(mirror_fold_digits("2147483647"), 2147483647)
        self.assertEqual(
            mirror_fold_digits("18446744073709551615"), 18446744073709551615)

    def test_mirror_canonical_accepts_valid_literals(self) -> None:
        for digits in (
            "0", "1", "9", "10", "9223372036854775807",
            "9223372036854775808", "18446744073709551615",
        ):
            with self.subTest(digits=digits):
                self.assertTrue(mirror_canonical(digits))

    def test_mirror_ord_accepts_valid_ordinals(self) -> None:
        for text in ("0", "1", "7", "2147483647"):
            with self.subTest(text=text):
                self.assertTrue(mirror_canonical_ord(text))

    def test_physical_constants_preserved(self) -> None:
        reverse_check = owned_text("WordBitReverseCheck.hs")
        for needle in ("then 47 else 59", '"bitReverse8#"', '"bitReverse16#"'):
            self.assertIn(needle, reverse_check, f"lost constant: {needle}")
        native_check = owned_text("WordBitReverseNativeCheck.hs")
        for needle in ("length (pCode p) == 16", '"bitReverse#"', "planGateV112"):
            self.assertIn(needle, native_check, f"lost constant: {needle}")
        tree_check = owned_text("WordBitCaseTreeCheck.hs")
        for needle in ('"and#"', '"or#"', '"xor#"', '"ltWord#"', '"eqWord#"'):
            self.assertIn(needle, tree_check, f"lost constant: {needle}")
        bit_check = owned_text("WordBitCheck.hs")
        for needle in ("planGateV11", "exactReserved"):
            self.assertIn(needle, bit_check, f"lost constant: {needle}")


class NegativeTests(unittest.TestCase):
    """Negative (-): mirrors refuse malformed inputs; detectors bite."""

    def test_mirror_refuses_malformed_literals(self) -> None:
        for digits in (
            "", "-1", "+1", "00", "01", "-0", " 1", "1 ", "1.0", "1e2",
            "\x0661",
        ):
            with self.subTest(digits=digits):
                self.assertFalse(mirror_canonical(digits))
        # Grammar-valid but length/range-refused by the full gate.
        for digits in (
            "18446744073709551616", "99999999999999999999",
            "1" * 21,
        ):
            with self.subTest(digits=digits):
                self.assertTrue(mirror_canonical(digits))
                self.assertFalse(mirror_word_literal_ok(digits))

    def test_mirror_refuses_malformed_ordinals(self) -> None:
        for text in ("-1", "01", "2147483648", "1.0", "", "1" * 11):
            with self.subTest(text=text):
                self.assertFalse(mirror_canonical_ord(text))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_ignores_oracle_strings_and_comments(self) -> None:
        self.assertEqual(_bare_foldl_hits('x = "foldl\' sq 0"'), [])
        self.assertEqual(_bare_foldl_hits("x = 1 -- foldl' tail last"), [])
        self.assertEqual(_bang_hits('x = "a !! b"'), [])
        self.assertEqual(_partial_hits('x = "head tail last read"'), [])
        self.assertEqual(_partial_hits("x = 1 -- head tail last read"), [])
        # The real diagnostic strings in the owned Check modules must
        # not trip the `read` detector.
        self.assertEqual(
            _partial_hits('Nothing -> Left "read before local initialization"'),
            [])
        self.assertEqual(
            _partial_hits("-- digits, then read that digit list"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        self.assertTrue(_partial_hits("y = head xs"))
        self.assertTrue(_partial_hits("y = last xs"))
        self.assertTrue(_partial_hits("y = read s"))
        self.assertTrue(_partial_hits("y = fromJust m"))
        self.assertTrue(_bang_hits("y = xs !! 0"))
        self.assertTrue(_lazy_foldl_hits("y = foldl (+) 0 xs"))


class StrictCompilationTests(unittest.TestCase):
    """Strict -Wall -Werror build of all 12 owned modules on both GHCs.

    Both GHCs reuse one tempdir ``-outputdir`` per version (the owned
    modules share the ``plan``/``jstg`` dependency closure, so a
    shared dir builds it once; the seven ``Main`` modules build
    sequentially into it, which is sound for a ``-fno-code``
    verification build).
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str | None] = {
            "9.8.4": find_ghc("9.8.4"),
            "9.14.1": find_ghc("9.14.1"),
        }
        cls.env = base_env()
        cls.results: dict[str, subprocess.CompletedProcess[str]] = {}
        for version, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            tmp = tempfile.mkdtemp(prefix=f"w230-plan-word-{version}-")
            obj = os.path.join(tmp, "obj")
            os.makedirs(obj, exist_ok=True)
            for name in OWNED:
                cls.results[f"{version}/{name}"] = run(
                    [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                     *INCLUDES,
                     "-outputdir", obj, "-hidir", obj, "-odir", obj,
                     f"native-hs/plan/{name}"],
                    cls.env,
                    timeout=900,
                )

    def test_both_ghcs_found_with_expected_versions(self) -> None:
        for version, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, f"no GHC {version} available")
            assert ghc is not None
            got = ghc_version(ghc)
            self.assertTrue(
                got.startswith(version.rsplit(".", 1)[0]),
                f"GHC {version} gate ran on {got}")

    def test_strict_clean_all_owned_both_ghcs(self) -> None:
        for key, proc in self.results.items():
            with self.subTest(target=key):
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"strict build failed for {key}:\n" + proc.stdout[-4000:])

    def test_no_stray_build_products_in_repo(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact admit/code lengths ---------------------
    "r-r8-admits",
    "r-r16-admits",
    "r-native-admits",
    # -- positive: worker/method/gate shapes -----------------------
    "p-r8-shape",
    "p-native-gate",
    # -- negative: fail-closed refusals -----------------------------
    "n-narrow-refuses-wide",
    "n-native-refuses-narrow",
    "n-wrong-bank-refuses",
    "n-bad-hash-refuses",
]

PROBE = r"""module Main (main) where

import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hSetBuffering, stdout)
import WordBitReverse (projectWordBitReversePlan)
import WordBitReverseNative (projectWordBitReverseNativePlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "worker" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "worker" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)

mkDoc :: String -> String -> AstDoc
mkDoc op rep = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" []
      [AstBinder formalID [AstRep rep] Nothing]
      (AstOp (PrimOp op) [AstVar formalID] [AstRep rep] Nothing)
      (Just [AstRep rep]) Nothing)]]
  [] [] []

narrow8, narrow16, narrow32, generic :: AstDoc
narrow8 = mkDoc "bitReverse8#" "word"
narrow16 = mkDoc "bitReverse16#" "word"
narrow32 = mkDoc "bitReverse32#" "word"
generic = mkDoc "bitReverse#" "word"

isLeftRefused :: Either String a -> Bool
isLeftRefused (Left _) = True
isLeftRefused (Right _) = False

codeLength :: Either String Plan -> Int
codeLength (Right plan) = length (pCode plan)
codeLength (Left _) = -1

checks :: [(String, Bool)]
checks =
  [ ("r-r8-admits", codeLength
      (projectWordBitReversePlan wanted method docHash sourceHash narrow8) == 47)
  , ("r-r16-admits", codeLength
      (projectWordBitReversePlan wanted method docHash sourceHash narrow16) == 59)
  , ("r-native-admits", codeLength
      (projectWordBitReverseNativePlan wanted method docHash sourceHash generic) == 16)
  , ("p-r8-shape", case projectWordBitReversePlan wanted method docHash sourceHash narrow8 of
      Right plan -> pWorker plan == WorkerIdent "main" "Main" "worker" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && aGate (pAdmission plan) == planGateV12
      Left _ -> False)
  , ("p-native-gate", case projectWordBitReverseNativePlan wanted method docHash sourceHash generic of
      Right plan -> aGate (pAdmission plan) == planGateV112
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
      Left _ -> False)
  , ("n-narrow-refuses-wide", isLeftRefused
      (projectWordBitReversePlan wanted method docHash sourceHash narrow32))
  , ("n-native-refuses-narrow", isLeftRefused
      (projectWordBitReverseNativePlan wanted method docHash sourceHash narrow8))
  , ("n-wrong-bank-refuses", isLeftRefused
      (projectWordBitReversePlan wanted
        (method {msBankX = 5}) docHash sourceHash narrow8))
  , ("n-bad-hash-refuses", isLeftRefused
      (projectWordBitReversePlan wanted method "short" sourceHash narrow8))
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok) -> putStrLn ("W230 " ++ name ++ if ok then " PASS" else " FAIL")) checks
  let failures = length (filter (not . snd) checks)
  putStrLn ("W230 SUMMARY failures=" ++ show failures)
  if failures /= 0 then exitFailure else return ()
"""


class StrictProbeTest(unittest.TestCase):
    """Strict probe build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w230-plan-word-probe-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W230PlanWordTotalProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        cls.env = base_env()
        ghc = find_ghc("9.14.1") or find_ghc("9.8.4")
        cls.ghc = ghc
        cls.probe_bin = tmp / "bin" / "w230-plan-word-total-probe"
        obj = tmp / "obj"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
        cls.build_proc = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.probe_bin)],
            cls.env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], cls.env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertIsNotNone(self.ghc, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror probe build of the w230 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w230 plan-word-total probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W230 SUMMARY failures=0", self.probe_output)

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W230 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W230 {name} PASS", self.probe_output)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W230 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
