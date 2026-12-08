#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 214 LSP/driver totality (Goal 0037).

Owned slice (unified-ghc-single-binary):

* ``native-hs/ghcd/LspServer.hs``: in-memory LSP 3.17 JSON-RPC handler.
* ``native-hs/mstg/PureThParser.hs``: total pure Template Haskell parser.
* ``native-hs/driver/BootValidatorRun.hs``: supervised validator runner.
* ``native-hs/driver/SourceToJar.hs``: source-to-jar producer pipeline.
* ``native-hs/driver/StackageBuilder.hs``: Stackage snapshot builder.

Audit (observed, comment/string-stripped scan of all five modules):
no ``head``/``tail``/``init``/``last``/``fromJust``/``!!``/bare-``read``
call remains in code. Every earlier hit is a string literal
(``"pkgdb-init"`` argv, ``"... stream lost tail bytes"`` refusal text,
``"... without a module head"`` refusal text), a Note comment, or an
already-total spelling (``fromMaybe``, ``maybeToList``,
``readIORef``/``readBoundedInput``, ``isPrefixOf``/``isSuffixOf``).
``LspServer`` already carries the portable strict-fold idiom
(``import qualified Data.List (foldl')``). The genuine defects were all
in ``PureThParser``:

* the ``lexNum`` decimal accumulator and the ``pParenType`` tuple
  ``AppT`` spine folded with lazy ``foldl`` (thunk chain on long digit
  runs / long tuples), while the sibling convention (``LspServer``,
  ``SchemaValidate``) is strict qualified ``Data.List.foldl'``;
* ``pParenType`` ate ``)`` twice for tuples (``pCommaTypes`` already
  consumes the trailing ``)``), so every ``(A, B)`` was rejected and
  the strict spine fold was unreachable dead code;
* the tuple-constraint speculation ``tryTupleCxt`` propagated its
  inner failure instead of backtracking, so ``()`` never reached its
  ``TupleT 0`` branch.

Fix (owned ``native-hs/mstg/PureThParser.hs`` only): both folds go
through ``Data.List.foldl'`` with the qualified import (values
identical: ``foldl'`` forces only the spine to WHNF, which the
``Integer``/``AppT`` results already inhabit); the redundant ``eatSym
")"`` is dropped (``pCommaTypes`` documents that it owns the trailing
``)``); and a failed constraint speculation restores the entry
position. Malformed inputs still refuse fail-closed as ``Left``; only
previously-rejected valid tuple/unit types are now accepted, and
established constraint parses (``(Eq a, Show a) => ...``,
``forall a. Eq a => ...``) are byte-identical. No other owned file
changes.

INV-QUAL-007 triad mapping:

* regression: the pre-change revision (parent of the introducing
  commit, so the proof holds after the fix lands) carries bare
  ``n = foldl (`` and ``Right (foldl AppT`` spellings and lacks the
  qualified import; the live probes reference the new spellings only
  through behaviour, and the scan legs pin the exact defect absence.
* positive (+): decimal literal goldens (zero, small, 30-digit,
  and a 400-digit run exercising the strict accumulator) plus
  tuple-spine goldens (``()``, pair, triple, nested pair, ``[A]``
  list) and tuple/single/``forall`` constraint goldens pinning the
  unchanged constraint paths, all across the repaired code paths.
* negative (-): truncated/unterminated/unclosed/misseparated inputs
  refuse fail-closed as ``Left`` with exit code 0 (no partial crash,
  no exception), and the source detectors still fire on seeded partial /
  bare-fold fixtures (the scan is not vacuous).

The gate compiles the modules with the exact task flag set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints``)
and a tempdir ``-outputdir`` so the tree keeps zero ``.hi``/``.o``
artefacts. ``ghc`` on ``PATH`` (the ``nix develop`` shell provides GHC
9.8.4) builds everything; no oracle package is needed. No ``nix
develop`` wrapper is required; the suite takes no arguments
(default-on).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LSP_MOD = ROOT / "native-hs" / "ghcd" / "LspServer.hs"
PARSER_MOD = ROOT / "native-hs" / "mstg" / "PureThParser.hs"
BOOTRUN_MOD = ROOT / "native-hs" / "driver" / "BootValidatorRun.hs"
SRCJAR_MOD = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
STAK_MOD = ROOT / "native-hs" / "driver" / "StackageBuilder.hs"

SLICE_FILES = (LSP_MOD, PARSER_MOD, BOOTRUN_MOD, SRCJAR_MOD, STAK_MOD)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
# Word-shaped, so fromMaybe/maybeToList/readIORef/readBoundedInput and
# string-literal argv ("init") never match after strip_noise.
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"|!!"
)

# Bare (unqualified) strict/lazy left folds; every fold in this slice is
# the qualified ``Data.List.foldl'`` spelling, so any other occurrence
# fails. The single sanctioned line
# ``import qualified Data.List (foldl')`` is exempt.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'?")

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# Anchors of the w214 fix inside PureThParser.
DECIMAL_ANCHOR = "n = Data.List.foldl' (\\a d"
TUPLE_ANCHOR = "Right (Data.List.foldl' AppT"
BARE_DECIMAL = "n = foldl (\\a d"
BARE_TUPLE = "Right (foldl AppT"


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _bare_folds(clean: str) -> list[str]:
    """Bare folds in comment/string-stripped source.

    The sanctioned ``import qualified Data.List (foldl')`` line is
    allowed; every other unqualified ``foldl``/``foldl'`` fails.
    """
    hits: list[str] = []
    for line in clean.splitlines():
        if line.strip() == QUALIFIED_IMPORT:
            continue
        hits.extend(BARE_FOLDL.findall(line))
    return hits


PROBE_HS = r"""module Main (main) where

import PureThParser
import PureThAst

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

conBase :: Type -> Maybe String
conBase (ConT n) = Just (nameBase n)
conBase _ = Nothing

rep7 :: Int -> Integer
rep7 k = 7 * ((10 ^ k - 1) `div` 9)

main :: IO ()
main = do
  check "lit-zero" (parseExp "0" == Right (LitE (IntegerL 0)))
  check "lit-small" (parseExp "42" == Right (LitE (IntegerL 42)))
  check "lit-big"
    (parseExp "123456789012345678901234567890"
      == Right (LitE (IntegerL 123456789012345678901234567890)))
  check "lit-long-run"
    (parseExp (replicate 400 '7') == Right (LitE (IntegerL (rep7 400))))
  check "tup-unit" (parseType "()" == Right (TupleT 0))
  check "tup-pair" (case parseType "(A, B)" of
    Right (AppT (AppT (TupleT 2) a) b) ->
      conBase a == Just "A" && conBase b == Just "B"
    _ -> False)
  check "tup-triple" (case parseType "(A, B, C)" of
    Right (AppT (AppT (AppT (TupleT 3) a) b) c) ->
      conBase a == Just "A" && conBase b == Just "B"
        && conBase c == Just "C"
    _ -> False)
  check "list-type" (case parseType "[A]" of
    Right (AppT ListT a) -> conBase a == Just "A"
    _ -> False)
  check "tup-nested" (case parseType "((A, B), C)" of
    Right (AppT (AppT (TupleT 2) (AppT (AppT (TupleT 2) a) b)) c) ->
      conBase a == Just "A" && conBase b == Just "B"
        && conBase c == Just "C"
    _ -> False)
  let eqC = mkNameQ Nothing "Eq"
      shC = mkNameQ Nothing "Show"
      vaT = mkNameQ Nothing "a"
      boolC = mkNameQ Nothing "Bool"
  check "ctx-tuple" (parseType "(Eq a, Show a) => a -> Bool"
    == Right (ForallT []
        [AppT (ConT eqC) (VarT vaT), AppT (ConT shC) (VarT vaT)]
        (AppT (AppT ArrowT (VarT vaT)) (ConT boolC))))
  check "ctx-forall" (parseType "forall a. Eq a => a -> a -> Bool"
    == Right (ForallT [PlainTV vaT] []
        (ForallT [] [AppT (ConT eqC) (VarT vaT)]
          (AppT (AppT ArrowT (VarT vaT))
            (AppT (AppT ArrowT (VarT vaT)) (ConT boolC))))))
  check "neg-empty-exp" (isLeftE (parseExp ""))
  check "neg-unterminated-str" (isLeftE (parseExp "\"abc"))
  check "neg-truncated-tuple" (isLeftE (parseType "(A,"))
  check "neg-unclosed-tuple" (isLeftE (parseType "(A, B"))
  check "neg-comma-no-type" (isLeftE (parseType "(,)"))
  check "neg-unclosed-list" (isLeftE (parseType "[A"))
  check "neg-lone-paren" (isLeftE (parseExp "("))
  check "neg-bad-tuple-sep" (isLeftE (parseType "(A; B)"))
"""

EXPECTED_PROBE_LINES = [
    "lit-zero=OK",
    "lit-small=OK",
    "lit-big=OK",
    "lit-long-run=OK",
    "tup-unit=OK",
    "tup-pair=OK",
    "tup-triple=OK",
    "list-type=OK",
    "tup-nested=OK",
    "ctx-tuple=OK",
    "ctx-forall=OK",
    "neg-empty-exp=OK",
    "neg-unterminated-str=OK",
    "neg-truncated-tuple=OK",
    "neg-unclosed-tuple=OK",
    "neg-comma-no-type=OK",
    "neg-unclosed-list=OK",
    "neg-lone-paren=OK",
    "neg-bad-tuple-sep=OK",
]

# Fixtures proving the detectors are not vacuous: each fires.
PARTIAL_FIXTURES = [
    "f xs = head xs",
    "f xs = tail xs",
    "f xs = init xs",
    "f xs = last xs",
    "f m = fromJust m",
    "f xs = xs !! 0",
    "f s = read s :: Int",
]

BARE_FOLD_FIXTURES = [
    "n = foldl (+) 0 xs",
    "n = foldl' (+) 0 xs",
]

# Clean spellings the detectors must stay silent on.
CLEAN_FIXTURES = [
    "n = Data.List.foldl' (+) 0 xs",
    "import qualified Data.List (foldl')",
    "f m = fromMaybe 0 m",
    "xs = maybeToList m",
    "r <- readIORef ref",
    "b <- readBoundedInput inp",
    "ok = isPrefixOf pre s && isSuffixOf suf s",
    "runBounded 60 ghcPkg [\"init\", db] Nothing []",
]


def _ghc() -> str | None:
    return shutil.which("ghc")


def _pre_change_text_newest(anchor: str, rel: str) -> str:
    """Pre-change revision for a *removal*: newest blob holding the anchor.

    For a removed spelling the oldest touching commit is the long-ago
    introduction, so candidates run newest-first: each touching
    commit's parent, then the touching blob itself (covers the case
    where the newest touch created the file). The first candidate
    that exists and still holds the anchor is the pre-change text, so
    the proof holds after the fix lands.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split() if proc.returncode == 0 else []
    candidates = [rev + "^" for rev in revs] + list(revs) + ["HEAD"]
    for target in candidates:
        show = subprocess.run(
            ["git", "-C", str(ROOT), "show", target + ":" + rel],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        if show.returncode != 0:
            continue
        text = show.stdout.decode("utf-8", errors="replace")
        if anchor in text:
            return text
    raise unittest.SkipTest("no pre-change blob holding %r at %s" % (anchor, rel))


def _pre_change_text(anchor: str, rel: str) -> str:
    """Pre-change revision of ``rel`` for the failing-first proof.

    The oldest commit whose diff touches ``anchor`` in ``rel`` is the
    introducing commit; its parent is the pre-change text, so the proof
    holds after the fix lands. Before the fix is committed (no such
    commit exists yet), falls back to ``HEAD``.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split()
    if proc.returncode == 0 and revs:
        target = revs[-1] + "^"
    else:
        target = "HEAD"
    show = subprocess.run(
        ["git", "-C", str(ROOT), "show", target + ":" + rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("no pre-change blob at %s:%s" % (target, rel))
    return show.stdout.decode("utf-8", errors="replace")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / sub)
        for sub in ("driver", "jstg", "mstg", "codegen", "clr", "wasmgc",
                    "llvm", "ghcd", "declscc", "plan", "frontend-tools",
                    "native-cli")
    ]


def _build_and_run(tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return lines."""
    builder = _ghc()
    if builder is None:
        raise unittest.SkipTest("no ghc on PATH")
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = (
        [builder, "--make", "-O1", *STRICT_FLAGS, "-outputdir", str(tmp)]
        + _include_dirs()
        + [str(probe), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (
                name,
                run.returncode,
                run.stderr.decode("utf-8", errors="replace")[-2000:],
            )
        )
    return run.stdout.decode("utf-8", errors="replace").splitlines()


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (LSP_MOD, "LspServer"),
            (PARSER_MOD, "PureThParser"),
            (BOOTRUN_MOD, "BootValidatorRun"),
            (SRCJAR_MOD, "SourceToJar"),
            (STAK_MOD, "StackageBuilder"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_strict_fold_spelling_present(self) -> None:
        text = PARSER_MOD.read_text(encoding="utf-8")
        self.assertIn(
            QUALIFIED_IMPORT, text, "qualified foldl' import missing"
        )
        self.assertIn(DECIMAL_ANCHOR, text, "strict decimal fold missing")
        self.assertIn(TUPLE_ANCHOR, text, "strict tuple AppT fold missing")
        lsp = LSP_MOD.read_text(encoding="utf-8")
        self.assertIn(
            QUALIFIED_IMPORT, lsp, "LspServer qualified foldl' import missing"
        )

    def test_zero_partial_uses(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                _bare_folds(clean), [], "bare fold in " + path.name
            )

    def test_detectors_fire_on_fixtures(self) -> None:
        # Fixtures run through the same strip_noise the slice scan
        # uses, so string-literal decoys ("init") are stripped first.
        for fixture in PARTIAL_FIXTURES:
            self.assertNotEqual(
                PARTIAL.findall(strip_noise(fixture)), [],
                "detector silent on partial fixture: " + fixture,
            )
        for fixture in BARE_FOLD_FIXTURES:
            self.assertNotEqual(
                _bare_folds(strip_noise(fixture)), [],
                "detector silent on bare-fold fixture: " + fixture,
            )

    def test_detectors_silent_on_clean_spellings(self) -> None:
        for fixture in CLEAN_FIXTURES:
            clean = strip_noise(fixture)
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "detector false-positive on: " + fixture,
            )
            self.assertEqual(
                _bare_folds(clean), [],
                "fold detector false-positive on: " + fixture,
            )


DOUBLE_EAT_OLD = '(xs, p2) <- pCommaTypes p1\n        (_, p3) <- eatSym ")" p2'
SPEC_NEW = "tryTupleCxt q = case spec q of"
SPEC_OLD = "tryTupleCxt q = do"


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: pre-change sources carry the defects the new
    spellings repair. The pre-change revision is the parent of the
    introducing commit, so the proof holds after landing."""

    def test_decimal_fold_was_bare(self) -> None:
        rel = str(PARSER_MOD.relative_to(ROOT))
        old = _pre_change_text(DECIMAL_ANCHOR, rel)
        self.assertIn(
            BARE_DECIMAL, old, "pre-change revision lacks the bare-fold defect"
        )
        self.assertNotIn(
            DECIMAL_ANCHOR, old, "not a new spelling: " + DECIMAL_ANCHOR
        )

    def test_tuple_fold_was_bare(self) -> None:
        rel = str(PARSER_MOD.relative_to(ROOT))
        old = _pre_change_text(TUPLE_ANCHOR, rel)
        self.assertIn(
            BARE_TUPLE, old, "pre-change revision lacks the bare-fold defect"
        )
        self.assertNotIn(
            TUPLE_ANCHOR, old, "not a new spelling: " + TUPLE_ANCHOR
        )

    def test_qualified_import_is_new(self) -> None:
        rel = str(PARSER_MOD.relative_to(ROOT))
        old = _pre_change_text(QUALIFIED_IMPORT, rel)
        self.assertNotIn(
            QUALIFIED_IMPORT, old, "not a new import in PureThParser"
        )

    def test_paren_ate_close_paren_twice(self) -> None:
        # 'pCommaTypes' already consumes the trailing ')', so the old
        # 'eatSym' in 'pParenType' rejected every tuple type and left
        # the strict spine fold unreachable.
        rel = str(PARSER_MOD.relative_to(ROOT))
        old = _pre_change_text_newest(DOUBLE_EAT_OLD, rel)
        self.assertIn(
            DOUBLE_EAT_OLD, old, "pre-change revision lacks the double-eat"
        )
        self.assertNotIn(
            DOUBLE_EAT_OLD,
            PARSER_MOD.read_text(encoding="utf-8"),
            "double-eat still present",
        )

    def test_constraint_speculation_backtracked(self) -> None:
        # A failed tuple-constraint speculation used to propagate its
        # inner failure, so '()' never reached its 'TupleT 0' branch.
        rel = str(PARSER_MOD.relative_to(ROOT))
        old = _pre_change_text(SPEC_NEW, rel)
        self.assertIn(
            SPEC_OLD, old, "pre-change revision lacks the committing speculation"
        )
        self.assertNotIn(SPEC_OLD, PARSER_MOD.read_text(encoding="utf-8"),
                         "committing speculation still present")
        self.assertIn(
            SPEC_NEW, PARSER_MOD.read_text(encoding="utf-8"),
            "backtracking speculation missing",
        )


class StrictCompile(unittest.TestCase):
    def test_all_owned_modules_build_strict_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no ghc on PATH")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w214-strict-") as tmp:
            cmd = (
                [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                 "-outputdir", tmp]
                + _include_dirs()
                + [str(p) for p in SLICE_FILES]
            )
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict compile failed:\n"
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )


class LiveProbes(unittest.TestCase):
    def test_parser_goldens_and_refusals(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w214-probe-") as tmp:
            lines = _build_and_run(Path(tmp), "ProbeParser", PROBE_HS)
        self.assertEqual(lines, EXPECTED_PROBE_LINES, "probe output drift")


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
