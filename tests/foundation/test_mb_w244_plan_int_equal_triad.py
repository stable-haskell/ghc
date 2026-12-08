# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w244 (Goal 0005 / INV-QUAL-004): ByteArray, Char, Equal and
Int16/32/64 family strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 17 ByteArray/Char/Equal/Int16/Int32/Int64 projector
modules (``native-hs/plan/``):

* ``ByteArrayLifecycleChain``, ``ByteArrayLifecycleEmit``,
  ``CharChr``, ``CharOrd``, ``EncoderMain``, ``EqualEncoderMain``,
  ``EqualProject``, ``Int1632Arithmetic``, ``Int1632Predicate``,
  ``Int64Arithmetic``, ``Int64ArithmeticLiteral``, ``Int64CaseTree``,
  ``Int64Chain``, ``Int64EqualityCase``, ``Int64Negate``,
  ``Int64OrderCase``, ``Int64Predicate``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler, and the source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``), zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion instead), and zero unsafe
  catch-alls (``catch`` / ``SomeException``; the only ``catch``-named
  survivor is the total ``catchIOError`` file reader in the two
  ``Main`` CLIs, which the token scanner tolerates exactly like the
  prior codegen totality gate and which fails closed with rc 1).
  ``reads`` is deliberately unscanned: ``Prelude.reads`` never throws
  (it returns ``[]`` on failure) and both lifecycle sites case it
  completely with a fail-closed ``Left`` refusal, so those uses are
  total. Every remaining whole-pattern ``_ ->`` in the slice fails
  closed with ``Left`` (or is a structurally total recursion step),
  matching the certified plan-slice standard of the w242 fp and w236
  int-chain gates.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins the lifecycle chain table
  goldens (128 levels, 12 admitted primops), the word-fragment and
  emission goldens (mask-255 zero-extension, identity bits, heap
  triples), and the Int64-family total helpers (``hasNoDupsOn``,
  ``namesMatchSet``, ``assemblePlan``, ``emitTree``,
  ``isReentrantCcs``, eight admitted triples).
* negative (-): malformed inputs fail closed deterministically --
  all 12 ``JVal`` projectors refuse a malformed document, the
  case-tree projector refuses a bad ``AstDoc``, unknown primops and
  word masks refuse, bad method names and banks refuse, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

# Pinned commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

OWNED = [
    "ByteArrayLifecycleChain.hs",
    "ByteArrayLifecycleEmit.hs",
    "CharChr.hs",
    "CharOrd.hs",
    "EncoderMain.hs",
    "EqualEncoderMain.hs",
    "EqualProject.hs",
    "Int1632Arithmetic.hs",
    "Int1632Predicate.hs",
    "Int64Arithmetic.hs",
    "Int64ArithmeticLiteral.hs",
    "Int64CaseTree.hs",
    "Int64Chain.hs",
    "Int64EqualityCase.hs",
    "Int64Negate.hs",
    "Int64OrderCase.hs",
    "Int64Predicate.hs",
]

OWNED_NAMES = {
    "ByteArrayLifecycleChain.hs": "ByteArrayLifecycleChain",
    "ByteArrayLifecycleEmit.hs": "ByteArrayLifecycleEmit",
    "CharChr.hs": "CharChr",
    "CharOrd.hs": "CharOrd",
    "EncoderMain.hs": "Main",
    "EqualEncoderMain.hs": "Main",
    "EqualProject.hs": "EqualProject",
    "Int1632Arithmetic.hs": "Int1632Arithmetic",
    "Int1632Predicate.hs": "Int1632Predicate",
    "Int64Arithmetic.hs": "Int64Arithmetic",
    "Int64ArithmeticLiteral.hs": "Int64ArithmeticLiteral",
    "Int64CaseTree.hs": "Int64CaseTree",
    "Int64Chain.hs": "Int64Chain",
    "Int64EqualityCase.hs": "Int64EqualityCase",
    "Int64Negate.hs": "Int64Negate",
    "Int64OrderCase.hs": "Int64OrderCase",
    "Int64Predicate.hs": "Int64Predicate",
}

# Library modules carry explicit export lists; the two CLI entry
# points are intentionally bare ``module Main where`` mains.
MAIN_MODULES = {"EncoderMain.hs", "EqualEncoderMain.hs"}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (PlanModel/PlanLower/PlanAdmission in plan/, JSTG
# carriers in jstg/).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 lifecycle chain table goldens",
    "R2 word-fragment and emission goldens",
    "P1 int64-family total helpers",
    "P2 fingerprint terminal and join refusal shapes",
    "N1 all JVal projectors refuse malformed input",
    "N2 case-tree and method-config refusals",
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


# Every banned token uses the codegen-gate word-boundary shape: the
# ``.``/digit lookbehind admits qualified spellings (``Data.List``)
# and host identifiers (``readIdent``, ``readBank``, ``catchIOError``),
# so only a bare partial-Prelude use or a bare exception-catching
# combinator is a hit.
FORBIDDEN_TOKENS = [
    "head",
    "tail",
    "init",
    "last",
    "fromJust",
    "maximum",
    "minimum",
    "undefined",
    "read",
    "catch",
    "SomeException",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
# ``reads`` is total (returns ``[]`` on failure); both lifecycle uses
# case it completely with a fail-closed ``Left``.
_READ_OK_RE = re.compile(r"(?<![A-Za-z0-9_.'])reads(?![A-Za-z0-9_'])")
_BANG_RE = re.compile(r"!!")
# Bare (unqualified) strict fold: the ``.`` lookbehind admits qualified
# ``Data.List.foldl'``; the bare spelling has no such prefix and breaks
# GHC 9.8.4 (whose ``Prelude`` exports no ``foldl'`` at all), so the
# slice uses explicit strict tail recursion instead.
_FOLDLP_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl'(?![A-Za-z0-9_'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
_LAZY_FOLDL_RE = re.compile(r"(?<![A-Za-z0-9_.:])foldl(?![A-Za-z0-9_'])")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for tok, rx in _TOKEN_RES.items():
            if tok == "read" and _READ_OK_RE.search(code):
                # A line whose only ``read``-shaped token is the total
                # ``reads`` parser is not a bare-``read`` hit; any other
                # banned token on the same line still reports below.
                stripped = _READ_OK_RE.sub("", code)
                if rx.search(stripped):
                    hits.append("%s:%d: %s" % (label, lineno, code.strip()))
                continue
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if _BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports stay allowed; only a
            # fold-naming import is a survivor.
            if _FOLDLP_RE.search(code) or _LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if _FOLDLP_RE.search(code) or _LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _pinned_blob(name: str) -> str:
    """File text at the pinned commit (fails loudly, never empty)."""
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


class MbW244Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 17 audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(PLAN / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Library modules carry explicit export lists; Mains are bare."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            if name in MAIN_MODULES:
                self.assertRegex(text, r"module\s+Main\s+where",
                                 "CLI entry drift in " + name)
            else:
                self.assertRegex(text,
                                 r"module\s+" + re.escape(OWNED_NAMES[name])
                                 + r"\s*\(",
                                 "missing export list in " + name)

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls and zero unsafe catches."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial tokens: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero lazy ``foldl`` / bare ``foldl'`` tokens."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_pinned_tree_matches_worktree(self) -> None:
        """Regression pin: the worktree audit covers the pinned tree.

        This slice is audit-only: no owned ``.hs`` content changed, so
        every pinned blob must equal the worktree file byte for byte.
        """
        for name in OWNED:
            with self.subTest(module=name):
                self.assertEqual(
                    (PLAN / name).read_text(encoding="utf-8"),
                    _pinned_blob(name),
                    "worktree drift vs pinned commit in " + name)

    def test_regression_pinned_blobs_pass_scanners(self) -> None:
        """Regression pin: the pinned blobs pass the R1/R2 scanners."""
        for name in OWNED:
            with self.subTest(module=name):
                lines = _code_lines_of_text(_pinned_blob(name))
                self.assertEqual(_partial_hits_lines(lines, name), [],
                                 "pinned blob fails partial scan: " + name)
                self.assertEqual(_fold_hits_lines(lines, name), [],
                                 "pinned blob fails fold scan: " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "k = catch boom (\\(_ :: IOError) -> return 0)\n"
            "l = throw (toException SomeException)\n"
            "m xs = foldl (+) 0 xs\n"
            "n xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        self.assertNotEqual(_partial_hits_lines(lines, "evil"), [],
                            "partial scanner found nothing")
        self.assertNotEqual(_fold_hits_lines(lines, "evil"), [],
                            "fold scanner found nothing")
        for tok in FORBIDDEN_TOKENS:
            with self.subTest(token=tok):
                self.assertTrue(any(_TOKEN_RES[tok].search(code)
                                    for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(_BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(_LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(_FOLDLP_RE.search(code) for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """Path probe that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """Dir probe that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """Existence probe that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """Store-layout glob that fails closed on unreadable entries."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        try:
            if _safe_is_file(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_is_file(Path(hit)):
                    cands.append(hit)
            except OSError:
                continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment. Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run, and ``-optP-Qunused-arguments`` only silences the
# driver's unused-argument notices under the forwarded ``-Werror``.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w244-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           repair: list[str], names: list[str],
                           objdir: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    17-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        # ``--make`` names each object by its module, ignoring ``-o``:
        # the two CLI mains (both ``module Main``) share ``Main.o``,
        # which each compile in turn simply overwrites.
        out = objdir / (OWNED_NAMES[name] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s object compile failed for %s:\n%s" % (tag, name,
                                                           proc.stderr[-4000:]))
        testcase.assertTrue(_safe_is_file(out),
                            "missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: lifecycle chain
# table goldens, word-fragment/emission goldens, Int64-family helper
# goldens, and every projector's malformed-input refusal. Expected
# values are hand-computed from the owned sources, independent of
# the port.
PROBE_SRC = r"""module Main (main) where

import qualified ByteArrayLifecycleChain as C
import qualified ByteArrayLifecycleEmit as E
import qualified CharChr as Chr
import qualified CharOrd as COrd
import qualified EqualProject as EqP
import FinishedMethod (FinishedOp (..))
import qualified Int1632Arithmetic as A16
import qualified Int1632Predicate as P16
import qualified Int64Arithmetic as A64
import qualified Int64ArithmeticLiteral as ALit
import qualified Int64CaseTree as Tree
import qualified Int64Chain as Chain
import qualified Int64EqualityCase as EqCase
import qualified Int64Negate as Neg
import qualified Int64OrderCase as OrdCase
import qualified Int64Predicate as Pred
import qualified Jstg.Ast as Ast
import qualified Jstg.Json as J
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel (MethodRef (..), Op (..))
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

want :: WantedWorker
want = WantedWorker "u" "M" "w" "v"

spec :: MethodSpec
spec = MethodSpec "o" "b0" 0 1

ref :: MethodRef
ref = MethodRef "o" "b0"

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

badJ :: J.JVal
badJ = J.JStr "nope"

badAst :: Ast.AstDoc
badAst = Ast.AstDoc "bogus" "u" "M" [] [] [] [] []

dummyIdent :: Ast.AstIdent
dummyIdent =
  Ast.AstIdent Ast.BindingEntity Nothing Nothing "v" "x" Nothing (Just 3)

heapCall :: C.LevelEmission
heapCall = C.EmitHeapCall (C.HeapCall "o" "n" "d")

main :: IO ()
main = do
  results <- sequence
    [ check "R1 lifecycle chain table goldens"
        (C.maxChainLevels == 128
          && length C.admittedChainPrimops == 12
          && elem "touch#" C.admittedChainPrimops
          && elem "word2Int#" C.admittedChainPrimops
          && maybe False (const True) (C.primSigOf "writeWord8Array#")
          && maybe True (const False) (C.primSigOf "plusInt64#"))
    , check "R2 word-fragment and emission goldens"
        (E.emissionOps
           (C.EmitWordFragment
             (C.WordFragment "word8ToWord#" "word8" "word" (Just 255)))
           == Right [FLdcLong 255, FLAnd]
          && E.emissionOps
               (C.EmitWordFragment
                 (C.WordFragment "word2Int#" "word" "int" Nothing))
               == Right []
          && isLeft (E.emissionOps
               (C.EmitWordFragment
                 (C.WordFragment "word8ToWord#" "word8" "word" (Just 7))))
          && E.emissionOps C.EmitKeepAlive == Right []
          && E.emissionOps heapCall == Right [FInvokeStatic "o" "n" "d"]
          && C.levelBlocked heapCall
          && not (C.levelBlocked C.EmitKeepAlive)
          && C.lifecycleWordFragment "word8ToWord#"
               == Just (C.WordFragment "word8ToWord#" "word8" "word" (Just 255))
          && C.lifecycleWordFragment "plusInt64#" == Nothing
          && E.maxFingerprintLevels == 64
          && length E.lifecycleAdmittedTriples == 8)
    , check "P1 int64-family total helpers"
        (A64.hasNoDupsOn (["a", "b"] :: [String])
          && not (A64.hasNoDupsOn (["a", "a"] :: [String]))
          && A64.namesMatchSet ["a", "b"] ["b", "a"]
          && not (A64.namesMatchSet ["a"] ["b"])
          && A64.assemblePlan [[OLdcLong 1], [OLAnd]]
               == [OLdcLong 1, OLAnd]
          && Pred.assemblePlan [[OLdcLong 2]] == [OLdcLong 2]
          && P16.assemblePlan [] == []
          && A16.assemblePlan [] == []
          && Tree.isReentrantCcs "current"
          && Tree.isReentrantCcs "dont-care"
          && Tree.isReentrantCcs "caf"
          && Tree.isReentrantCcs "singleton"
          && not (Tree.isReentrantCcs "reentrant")
          && Tree.emitTree (Tree.Leaf [OLdcLong 1]) == [OLdcLong 1])
    , check "P2 fingerprint terminal and join refusal shapes"
        (isLeft (E.fingerprintTerminalOp (Ast.AstApp dummyIdent []))
          && C.classifyLifecycleTerminal (Ast.AstApp dummyIdent [])
               == C.UnexpectedTerminal)
    , check "N1 all JVal projectors refuse malformed input"
        (isLeft (Chr.projectChrPlan want spec docHash srcHash badJ)
          && isLeft (COrd.projectCharOrdPlan want ref docHash srcHash badJ)
          && isLeft (EqP.projectEqualWorker want spec docHash srcHash badJ)
          && isLeft (A16.projectInt1632ArithmeticPlan want spec docHash srcHash badJ)
          && isLeft (P16.projectInt1632PredicatePlan want spec docHash srcHash badJ)
          && isLeft (A64.projectInt64ArithmeticPlan want spec docHash srcHash badJ)
          && isLeft (ALit.projectInt64ArithmeticLiteralPlan want ref docHash srcHash badJ)
          && isLeft (Chain.projectChainInt64Plan want spec docHash srcHash badJ)
          && isLeft (EqCase.projectInt64EqualityCasePlan want spec docHash srcHash badJ)
          && isLeft (Neg.projectInt64NegatePlan want spec docHash srcHash badJ)
          && isLeft (OrdCase.projectInt64OrderCasePlan want spec docHash srcHash badJ)
          && isLeft (Pred.projectInt64PredicatePlan want spec docHash srcHash badJ))
    , check "N2 case-tree and method-config refusals"
        (isLeft (Tree.projectInt64CaseTreePlan want spec docHash srcHash badAst)
          && isLeft (Pred.projectInt64PredicatePlan
                       want (MethodSpec "o" "xx" 0 1) docHash srcHash badJ)
          && isLeft (A64.projectInt64ArithmeticPlan
                       want (MethodSpec "o" "b0" 2 1) docHash srcHash badJ))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW244Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w244-plan-int-equal-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w244-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (family, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all 17 modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all 17 modules compile strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_probe_legs_green_both_ghcs(self) -> None:
        """Positive/negative: the probe pins R/P/N legs on both GHCs."""
        for family in ("9.8", "9.14"):
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
