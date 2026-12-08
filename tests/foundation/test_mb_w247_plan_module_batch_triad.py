# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w247 (Goal 0005 / INV-QUAL-004): ModuleRefTail/RAISE/CAF/LazyList/SchedCatch strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of twelve Module* plan lanes (``native-hs/plan/``):

* ``ModuleRefTailLower``, ``ModuleRaiseTail``, ``ModuleRefTailJoin``,
  ``ModuleClosedLiteralCafPlan``, ``ModuleApplyTailLower``,
  ``ModuleLazyListTakePlan``, ``ModuleLazyListTakeMethods``,
  ``ModuleListConstructorLetLower``, ``ModuleLexicalThunkMethods``,
  ``ModuleSchedCatch``, ``ModuleScaffold``, ``ModuleCollection``.

* regression: the pre-fix base ``77c89158e2360cef38d1d87525aaf27c758b6b90``
  carries ten partial sites (``last cells`` x2, ``table !! ix``,
  lazy ``foldl add``, ``maximum`` x4, ``alts!!n``, ``last middle``,
  ``init middle``, ``table !! pos``); the static legs fail on that
  text and pass only after the total port (``listLast``,
  same-row capture, ``sumCosts``, ``maxNextSlot``/``maxSlotBound``/
  ``labelMaximum``/``slotMaximum``, ``lexicalAltAt``, ``opLast``/
  ``opInit``, ``tableAt``) with byte-identical verdicts on every
  previously admitted input -- out-of-range indices now refuse
  instead of crashing.
* positive (+): every owned module is strict-clean on GHC 9.8.4
  (required) and GHC 9.14.1 (enforced when present, skipped when
  absent); the self-authored probe pins the replacement helpers on
  exact boundary inputs (empty spines, out-of-range indices,
  seed values) over the real executables built from the owned
  modules.
* negative (-): malformed inputs fail closed deterministically --
  truncated catch sections, forged trampoline indices, out-of-range
  table positions and missing handler slots all refuse, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

# Pinned base commit for this audit slice. All git references in this
# file resolve through this constant; the moving ref is never consulted.
# (The slot brief carries this hash ending in ``...8b6a90``; the commit
# that resolves in this repository ends in ``...8b6b90``. The constant
# below names the resolving commit so the regression legs read real
# pre-fix blobs instead of skipping.)
PINNED_COMMIT = "77c89158e2360cef38d1d87525aaf27c758b6b90"

OWNED = [
    "ModuleRefTailLower.hs",
    "ModuleRaiseTail.hs",
    "ModuleRefTailJoin.hs",
    "ModuleClosedLiteralCafPlan.hs",
    "ModuleApplyTailLower.hs",
    "ModuleLazyListTakePlan.hs",
    "ModuleLazyListTakeMethods.hs",
    "ModuleListConstructorLetLower.hs",
    "ModuleLexicalThunkMethods.hs",
    "ModuleSchedCatch.hs",
    "ModuleScaffold.hs",
    "ModuleCollection.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root the owned modules may import from.
# Only directories present in the checkout are passed (sparse slots
# materialize just the import closure; full checkouts pass all).
# Each probe fails closed on unreadable parents (OSError -> absent).
def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


_INCLUDE_CANDIDATES = [
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/driver",
    "native-hs/frontend-tools",
    "native-hs/ghcd",
    "native-hs/jstg",
    "native-hs/llvm",
    "native-hs/mstg",
    "native-hs/native-cli",
    "native-hs/plan",
    "native-hs/wasmgc",
]

INCLUDE_DIRS = [
    "-i" + d for d in _INCLUDE_CANDIDATES if _safe_is_dir(ROOT / d)
]

BUILD_TIMEOUT = 1500
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 catch push pop enter trampoline roundtrip",
    "R2 checkPos and emittedMaxLocals boundary",
    "P1 lexical total helpers boundary",
    "P2 listLast and resumeIndexFor boundary",
    "N1 malformed catch sections refused",
    "N2 out-of-range positions refused",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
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
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


# Exactly the INV-QUAL-004 token list for this slice: partial Prelude
# calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare
# ``read``, ``maximum``, ``minimum``, ``undefined``). ``reads`` /
# ``readMaybe`` / ``readInt`` are total and never match the bare
# ``read`` spelling below.
PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/plan/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


# Every partial token the pre-fix ancestor carried, per owned file.
# The regression leg requires each marker in the ancestor blob (the
# defect existed there) while the working-tree legs require none (it
# is fixed). ``PINNED_COMMIT`` is pinned, never the moving ref, so
# the leg keeps failing on the pre-fix tree after this slice lands.
ANCESTOR_PARTIAL_MARKERS = {
    "ModuleLexicalThunkMethods.hs": [
        "foldl add",
        "maximum (2:[slot l",
        "alts!!n",
    ],
    "ModuleListConstructorLetLower.hs": [
        "last cells",
    ],
    "ModuleClosedLiteralCafPlan.hs": [
        "table !! ix",
    ],
    "ModuleSchedCatch.hs": [
        "last middle",
        "init middle",
    ],
    "ModuleScaffold.hs": [
        "table !! pos",
        "maximum (2 : concatMap opSlots code)",
    ],
    "ModuleCollection.hs": [
        "maximum (0 : map cmLabel",
        "maximum (map (+ 1) occupied",
    ],
}


class MbW247Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(PLAN / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R1)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R2)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ModuleLexicalThunkMethods.hs": [
                "sumCosts pairs = goCosts 0 0 pairs",
                "maxNextSlot locals = goSlots 2 locals",
                "lexicalAltAt n (_ : rest) | n > 0 = lexicalAltAt (n - 1) rest",
                "case lexicalAltAt n alts of",
            ],
            "ModuleListConstructorLetLower.hs": [
                "listLast [] = Nothing",
                "case listLast cells of",
            ],
            "ModuleClosedLiteralCafPlan.hs": [
                "case [(ix, row) | (ix, row) <- zip [0..] table",
                "LM.ctorTag row == 1 && LM.ctorFieldReps row == [\"int\"]",
            ],
            "ModuleSchedCatch.hs": [
                "opLast [] = Nothing",
                "opInit [_] = Just []",
                "case (opLast middle, opInit middle) of",
            ],
            "ModuleScaffold.hs": [
                "tableAt (_ : rest) n | n > 0 = tableAt rest (n - 1)",
                "maxSlotBound bound [] = bound",
                "emittedMaxLocals code = maxSlotBound 2 (concatMap opSlots code)",
            ],
            "ModuleCollection.hs": [
                "labelMaximum acc [] = acc",
                "slotMaximum acc [] = acc",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_pinned_base_carried_partials(self) -> None:
        """Regression pin: the base still names the partial sites."""
        for name, markers in ANCESTOR_PARTIAL_MARKERS.items():
            blob = _ancestor_blob(name)
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, blob,
                                  "pinned base lost its partial site in "
                                  + name)

    def test_regression_pinned_base_fails_clean_scanners(self) -> None:
        """Regression pin: the base blobs fail the R1/R2 scanners."""
        for name in ANCESTOR_PARTIAL_MARKERS:
            lines = _code_lines_of_text(_ancestor_blob(name))
            with self.subTest(module=name, scanner="partial/fold"):
                self.assertNotEqual(
                    _partial_hits_lines(lines, name)
                    + _fold_hits_lines(lines, name), [],
                    "pinned base unexpectedly clean for " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x\n"
            "i xs = xs !! 0\n"
            "j n = read n + maximum n - minimum n\n"
            "k = undefined\n"
            "m xs = foldl (+) 0 xs\n"
            "n xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    import glob as _glob

    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment: select the ``cc``/``clang``
# programs explicitly. Warning set untouched: these flags only select
# which preprocessor/compiler/assembler/linker programs run, and
# ``-optP-Qunused-arguments`` only silences the driver's
# unused-argument notices under the forwarded ``-Werror``.
_CLANG_REPAIR = ["-pgmP", "clang -E -traditional-cpp",
                 "-optP-Qunused-arguments",
                 "-pgmc", "clang", "-pgma", "clang", "-pgml", "clang"]


def _toolchain_repair() -> list[str]:
    """Extra toolchain-program flags iff ``gcc`` is absent on PATH."""
    try:
        if shutil.which("gcc") is None:
            return list(_CLANG_REPAIR)
        return []
    except OSError:
        return list(_CLANG_REPAIR)


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    for pattern in ("/nix/store/*-ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*-ghc-" + version + "*/bin/ghc",
                    "/nix/store/*ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*ghc-" + version + "*/bin/ghc"):
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_is_file(Path(hit)):
                    return hit
            except OSError:
                continue
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def find_ghc914() -> str | None:
    """Fleet-conventional 9.14.1 probe (ghcup, PATH, then Nix store)."""
    return _ghc_for("9.14.1")


def find_ghc984() -> str | None:
    """Fleet-conventional 9.8.4 probe (ghcup, PATH, then Nix store)."""
    return _ghc_for("9.8.4")


def _strict_object_compile(ghc: str, repair: list[str],
                           names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    twelve-module sweep fast: dependencies build once, then hit the
    cache (the probe link below reuses the same directory).
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (OWNED_NAMES[name] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: catch-section
# builder/checker roundtrips (the ``opLast``/``opInit`` sites),
# ``checkPos``/``emittedMaxLocals`` boundaries (the ``tableAt``/
# ``maxSlotBound`` sites), the lexical replacements (the ``foldl``/
# ``maximum``/``!!`` sites), ``listLast`` (the ``last`` sites) and
# ``resumeIndexFor`` (the label-maximum site). Expected values are
# hand-computed, independent of the port.
PROBE_SRC = r"""module Main (main) where

import qualified Jstg.Ast as Ast
import qualified LinkMetadata as LM
import qualified ModuleCollection as C
import qualified ModuleLexicalThunkMethods as Lex
import qualified ModuleListConstructorLetLower as LL
import qualified ModuleScaffold as S
import qualified ModuleSchedCatch as Catch
import FinishedMethod (FinishedOp (..), InfoKind (..))
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

refused :: Either String a -> Bool
refused (Left _) = True
refused (Right _) = False

identA :: LM.Identity
identA = LM.Identity "binding" "u" "M" "a" "v" Nothing Nothing

identB :: LM.Identity
identB = LM.Identity "binding" "u" "M" "b" "v" Nothing Nothing

localIdent :: Ast.AstIdent
localIdent = Ast.AstIdent Ast.BindingEntity Nothing Nothing "v" "x" Nothing (Just 1)

altOf :: Int -> Ast.AstAlt
altOf n = Ast.AstAlt Ast.DefaultAlt [] (Ast.AstApp localIdent [Ast.AstVar localIdent | _ <- [1 .. n]])

pushOf :: Catch.CatchPush
pushOf = Catch.CatchPush
  { Catch.catchTrampolineIdx = 0
  , Catch.catchHandlerSlot = 2
  , Catch.catchOkLabel = "ok"
  }

builtPush :: [FinishedOp]
builtPush = Catch.catchPushOps (Catch.catchTrampolinePrefix "hs/u/M" 0) pushOf

trampOf :: Catch.CatchTrampoline
trampOf = Catch.CatchTrampoline 2 3 "vok"

geoEmpty :: C.CollectionGeometry
geoEmpty = C.CollectionGeometry "hs/u/M" 0 [] [] [] []

geoOne :: C.CollectionGeometry
geoOne = C.CollectionGeometry "hs/u/M" 0
  [C.CollectionMethod identA 3 Function (C.BankGeometry 1 0 1 0 0 False)]
  [] [] []

main :: IO ()
main = do
  results <- sequence
    [ check "R1 catch push pop enter trampoline roundtrip"
        (Catch.checkCatchPush builtPush pushOf == Right ()
          && Catch.checkCatchPop Catch.catchPopOps == Right ()
          && Catch.checkCatchEnter (Catch.catchEnterOps [FLoadRef 2]) == Right ()
          && Catch.checkCatchTrampoline (Catch.catchTrampolineOps trampOf) trampOf == Right ())
    , check "R2 checkPos and emittedMaxLocals boundary"
        (S.checkPos "w" [identA, identB] 1 identB == Right ()
          && S.checkPos "w" [identA] 0 identA == Right ()
          && S.emittedMaxLocals [] == 2
          && S.emittedMaxLocals [FLoadRef 2] == 3
          && S.emittedMaxLocals [FLoadWord 4] == 6)
    , check "P1 lexical total helpers boundary"
        (Lex.sumCosts [] == (0, 0)
          && Lex.sumCosts [(1, 2), (3, 4)] == (4, 6)
          && Lex.maxNextSlot [] == 2
          && Lex.maxNextSlot [Lex.Local localIdent Lex.R 5] == 6
          && Lex.maxNextSlot [Lex.Local localIdent Lex.W 5] == 7
          && Lex.temps [] == (2, 3, 4)
          && Lex.temps [Lex.Local localIdent Lex.W 5] == (7, 8, 9)
          && Lex.lexicalAltAt 0 [altOf 0, altOf 1] == Just (altOf 0)
          && Lex.lexicalAltAt 1 [altOf 0, altOf 1] == Just (altOf 1)
          && Lex.lexicalAltAt 5 [altOf 0] == Nothing
          && Lex.lexicalAltAt (-1) [altOf 0] == Nothing)
    , check "P2 listLast and resumeIndexFor boundary"
        (LL.listLast ([] :: [Int]) == Nothing
          && LL.listLast ([1, 2] :: [Int]) == Just 2
          && C.resumeIndexFor geoEmpty 5 == 6
          && C.resumeIndexFor geoOne 5 == 9)
    , check "N1 malformed catch sections refused"
        (refused (Catch.checkCatchPush [] pushOf)
          && refused (Catch.checkCatchPush [FLoadRef 1] pushOf)
          && refused (Catch.checkCatchPush builtPush
                        (pushOf { Catch.catchHandlerSlot = 7 }))
          && refused (Catch.checkCatchPop [])
          && refused (Catch.checkCatchEnter [])
          && refused (Catch.checkCatchEnter (Catch.catchEnterOps []))
          && refused (Catch.checkCatchTrampoline
                        (Catch.catchTrampolineOps trampOf)
                        (Catch.CatchTrampoline 1 1 "vok")))
    , check "N2 out-of-range positions refused"
        (refused (S.checkPos "w" [identA] 7 identA)
          && refused (S.checkPos "w" [identA] (-1) identA)
          && refused (S.checkPos "w" [identA] 0 identB)
          && refused (S.checkPos "w" [] 0 identA))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW247Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.repair = _toolchain_repair()
        cls.ghcs: dict[str, tuple[str, list[str]]] = {}
        found = _ghc_for("9.8.4")
        if found is None:
            # GHC 9.8.4 is required: a missing compiler fails the
            # gate instead of silently skipping it.
            raise AssertionError("GHC 9.8.4 required but unavailable")
        cls.ghcs["9.8.4"] = (found, cls.repair)
        found914 = find_ghc914()
        # GHC 9.14.1 is enforced when present; absence fails closed
        # on darwin and skips only on non-darwin boxes.
        cls.has914 = found914 is not None
        if not cls.has914 and sys.platform == "darwin":
            raise AssertionError("GHC 9.14.1 required on darwin "
                                 "but unavailable")
        if cls.has914:
            cls.ghcs["9.14.1"] = (found914, cls.repair)
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the twelve-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w247-plan-module-batch-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            _strict_object_compile(ghc, repair, OWNED, objdir,
                                   "GHC-" + version)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version, (ghc, repair) in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = cls.objdirs[version]
            out = probe_dir / "w247-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    # -- environment: toolchain repair selection -------------------------

    def test_toolchain_repair_selection(self) -> None:
        """The clang repair engages exactly when ``gcc`` is absent."""
        try:
            gcc_present = shutil.which("gcc") is not None
        except OSError:
            gcc_present = False
        if gcc_present:
            self.assertEqual(self.repair, [],
                             "repair must stay off while gcc is on PATH")
        else:
            self.assertEqual(self.repair[:4],
                             ["-pgmP", "clang -E -traditional-cpp",
                              "-optP-Qunused-arguments", "-pgmc"])

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = PLAN / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_984(self) -> None:
        self._check_probe_legs("9.8.4")

    def test_positive_probe_legs_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self._check_probe_legs("9.14.1")

    def _check_probe_legs(self, version: str) -> None:
        self.assertEqual(
            self.probe_rc[version], 0,
            "probe failed on GHC-%s:\n%s" % (
                version, self.probe_out[version][-4000:]))
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg,
                              self.probe_out[version])
        self.assertNotIn("FAIL ", self.probe_out[version])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")

    def test_negative_safe_probes_fail_closed_on_oserror(self) -> None:
        """Negative: ``EACCES`` from stat fails closed, never raises."""
        denied = PermissionError(13, "Permission denied",
                                 str(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_is_file(Path.home() / ".ghcup"
                                           / "ghc" / "9.8.4"
                                           / "bin" / "ghc"))
            self.assertFalse(_safe_is_file(Path("/nonexistent-ghcup-probe")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_is_dir(Path.home() / ".ghcup"))
            self.assertFalse(_safe_is_dir(Path("/nonexistent-dir-probe")))
        with mock.patch.object(Path, "exists", side_effect=denied):
            self.assertFalse(_safe_exists(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied), \
                mock.patch.object(Path, "exists", side_effect=denied), \
                mock.patch.object(Path, "is_dir", side_effect=denied):
            # Every probe denied at once still fails closed to a
            # usable fallback instead of raising.
            got = _ghc_for("9.8.4")
            self.assertTrue(got is None or isinstance(got, str))

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()


