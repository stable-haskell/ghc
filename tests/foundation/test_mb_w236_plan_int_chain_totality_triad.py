# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 236 plan int-chain totality audit (Goal 0005).

Owned scope (exactly these nine modules, nothing else)::

    native-hs/plan/ByteArrayLifecycleEmit.hs
    native-hs/plan/FpCompareEmit.hs
    native-hs/plan/Int64ChainCheck.hs
    native-hs/plan/IntChainCheck.hs
    native-hs/plan/IntChainThreeCheck.hs
    native-hs/plan/IntJoin.hs
    native-hs/plan/IntJoinCheck.hs
    native-hs/plan/IntNonTailCallCodecRegressionCheck.hs
    native-hs/plan/IntNonTailCallFrame.hs
    tests/foundation/test_mb_w236_plan_int_chain_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl'``/``foldl``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``)
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, bare ``read``) across all nine owned
modules. The pre-fix tree (ancestor ``9d51e9bd6``) carried the
partial ``last``/``init`` pair in ``FpCompareEmit`` (cascade default
split) plus one bare ``read`` in ``IntNonTailCallFrame``
(``decodeInfoCount``); each now uses a total explicit strict
recursion (``splitFinalArm`` / ``parseInfoInteger`` + ``parseNat``)
with byte-identical verdicts. ``reads`` is deliberately unscanned:
``Prelude.reads`` never throws (it returns ``[]`` on failure) and
both ``ByteArrayLifecycleEmit`` sites case it completely with a
fail-closed ``Left`` refusal, so those uses are total.

* regression: the pre-fix ancestor ``9d51e9bd6`` names ``last
  leading`` / ``init leading`` (``FpCompareEmit``) and
  ``read raw :: Integer`` (``IntNonTailCallFrame``); the static legs
  below fail on that text and pin the byte-level consequence: all
  nine modules compile to object code under the exact strict set on
  both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``splitFinalArm`` goldens,
  the ``decodeInfoDescriptor`` count verdicts of the old ``read``
  (``0``/``-0``/``64`` accepted, ``65``/``-1``/``00``/``12x``
  refused), one valid ``emitFpComparePlan`` acceptance driving the
  replaced cascade walk end to end, and the pre-existing total
  helpers (``hasNoDupsOn``, ``hasNoDupsOnShow``,
  ``isReentrantCcs``).
* negative (-): malformed inputs fail closed deterministically --
  the empty cascade, bad operand slots, non-canonical method names,
  duplicate/missing descriptor keys and out-of-range counts are all
  refused, and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment transparently gets toolchain-program repair
(``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` plus
``-optP-Qunused-arguments``); the strict warning set itself is
identical everywhere, and a compiler that stays red even repaired is
skipped as unusable.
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

# Pre-fix ancestor pinned by the task statement (NOT HEAD): the last
# tree that still carried the partial ``last``/``init`` pair and the
# bare ``read`` this slice removes.
ANCESTOR = "9d51e9bd6"

OWNED = [
    "ByteArrayLifecycleEmit.hs",
    "FpCompareEmit.hs",
    "Int64ChainCheck.hs",
    "IntChainCheck.hs",
    "IntChainThreeCheck.hs",
    "IntJoin.hs",
    "IntJoinCheck.hs",
    "IntNonTailCallCodecRegressionCheck.hs",
    "IntNonTailCallFrame.hs",
]

OWNED_NAMES = {
    "ByteArrayLifecycleEmit.hs": "ByteArrayLifecycleEmit",
    "FpCompareEmit.hs": "FpCompareEmit",
    "Int64ChainCheck.hs": "Main",
    "IntChainCheck.hs": "Main",
    "IntChainThreeCheck.hs": "Main",
    "IntJoin.hs": "IntJoin",
    "IntJoinCheck.hs": "Main",
    "IntNonTailCallCodecRegressionCheck.hs": "IntNonTailCallCodecRegressionCheck",
    "IntNonTailCallFrame.hs": "IntNonTailCallFrame",
}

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
# carriers in jstg/, link metadata in driver/).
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
    "R3 splitFinalArm matches old last/init goldens",
    "R3 descriptor counts match old read goldens",
    "P1 emitFpComparePlan accepts a valid spec",
    "P2 total helpers accept valid inputs",
    "N2 malformed cascade and spec refused",
    "N2 malformed descriptor counts refused",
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


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    # NOTE: ``reads`` is deliberately absent: ``Prelude.reads`` never
    # throws (it returns ``[]`` on failure) and both owned uses (in
    # ``ByteArrayLifecycleEmit``) case it completely with a
    # fail-closed ``Left`` refusal, so those uses are total. Bare
    # ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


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
            # Total Data.List imports (isPrefixOf/isInfixOf/findIndex)
            # are fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned pre-fix ancestor (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", ANCESTOR + ":native-hs/plan/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "ancestor %s unreachable: %s" % (ANCESTOR, proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("ancestor blob empty for " + name)
    return proc.stdout


class MbW236Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All nine audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((PLAN / name).is_file(), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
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

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        Neither the pre-fix ancestor nor the fixed tree names a fold
        in this slice; this leg pins that the audit introduces none.
        Total ``Data.List`` imports (``isPrefixOf``/``isInfixOf``/
        ``findIndex``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old partial sites."""
        markers = {
            "FpCompareEmit.hs": [
                "splitFinalArm :: [Arm] -> Maybe ([Arm], Arm)",
                "splitFinalArm [] = Nothing",
                "splitFinalArm [final] = Just ([], final)",
                "Just (nonDefault, Arm Nothing value)",
                "prefix' `seq` Just (prefix', final)",
                "module FpCompareEmit (emitFpComparePlan, splitFinalArm) where",
            ],
            "IntNonTailCallFrame.hs": [
                "parseInfoInteger :: String -> Maybe Integer",
                "parseNat :: String -> Maybe Integer",
                "parseNat \"0\" = Just 0",
                "acc' `seq` go acc' ds",
                "case parseInfoInteger raw of",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_ancestor_carried_partials(self) -> None:
        """Regression pin: ancestor 9d51e9bd6 still names the partials.

        The pinned pre-fix tree must contain the ``last``/``init``
        cascade split in ``FpCompareEmit`` and the bare ``read`` in
        ``IntNonTailCallFrame`` (and neither total replacement),
        proving the R1/R2/R3 legs above fail pre-fix and pass only
        post-fix. ``9d51e9bd6`` is the task-pinned ancestor, not HEAD.
        """
        emit = _ancestor_blob("FpCompareEmit.hs")
        self.assertIn("case last leading of",
                      emit, "ancestor lost its partial last")
        self.assertIn("mapM testArm (init leading)",
                      emit, "ancestor lost its partial init")
        self.assertNotIn("splitFinalArm", emit,
                         "ancestor already carries the fix")
        frame = _ancestor_blob("IntNonTailCallFrame.hs")
        self.assertIn("let n = read raw :: Integer",
                      frame, "ancestor lost its bare read")
        self.assertNotIn("parseInfoInteger", frame,
                         "ancestor already carries the fix")

    def test_regression_ancestor_fails_clean_scanners(self) -> None:
        """Regression pin: the ancestor blobs fail the R1/R2 scanners."""
        for name in ("FpCompareEmit.hs", "IntNonTailCallFrame.hs"):
            with self.subTest(module=name):
                lines = _code_lines_of_text(_ancestor_blob(name))
                self.assertNotEqual(
                    _partial_hits_lines(lines, name), [],
                    "ancestor unexpectedly clean under partial scanner: " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup/nix fallbacks."""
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
        # .ghcup parents may be unreadable here; fail closed per candidate.
        try:
            if _safe_is_file(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
        # /nix/store entries may be unreadable; each probe fails closed.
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
# broken in the current environment (ghcup bindists inside ``nix
# develop``, where the C toolchain is ``cc``/``cpp`` wrappers and GHC
# forwards ``-Werror`` to the preprocessor, turning the wrapper's
# ``-L`` notices into hard errors). Warning set untouched: these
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
    workdir = Path(tempfile.mkdtemp(prefix="w236-ghc-canary-"))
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
    under ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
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


# Self-contained probe over the REAL repaired helpers: the total
# cascade splitter that replaced ``last``/``init`` plus the guarded
# descriptor-count parse that replaced bare ``read``. Goldens are
# hand-computed, independent of the partial implementations the
# helpers replaced. One valid ``emitFpComparePlan`` call drives the
# replaced cascade walk end to end.
PROBE_SRC = r"""module Main (main) where

import FpCompare
  ( Arm (..), CmpTest (..), FpCompareSpec (..), FpLane (..)
  , FpRel (..), cmpOpFor )
import qualified FpCompareEmit as E
import qualified IntJoin as J
import qualified IntNonTailCallFrame as F
import qualified Jstg.Json as Json
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel (validatePlan)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

wanted :: WantedWorker
wanted = WantedWorker "main" ":Main" "rawCompare" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash :: String
docHash = replicate 64 'a'

sourceHash :: String
sourceHash = replicate 64 'b'

validSpec :: FpCompareSpec
validSpec = FpCompareSpec FpFloat FpEq (cmpOpFor FpFloat FpEq) 2 4

emitValid :: Either String Bool
emitValid =
  case E.emitFpComparePlan wanted method docHash sourceHash validSpec of
    Right plan -> Right (validatePlan plan == Right ())
    Left err -> Left err

descPairs :: String -> [(String, Json.JVal)]
descPairs arity =
  [ ("arity", Json.JNum arity)
  , ("kind", Json.JStr "FUNCTION")
  , ("refs", Json.JNum "0")
  , ("saved_refs", Json.JNum "0")
  , ("saved_words", Json.JNum "0")
  , ("words", Json.JNum "2")
  ]

decodeArity :: String -> Either String F.InfoDescriptor
decodeArity arity = F.decodeInfoDescriptor "probe" (Json.JObj (descPairs arity))

main :: IO ()
main = do
  results <- sequence
    [ check "R3 splitFinalArm matches old last/init goldens"
        (E.splitFinalArm [] == Nothing
          && E.splitFinalArm [Arm Nothing 0] == Just ([], Arm Nothing 0)
          && E.splitFinalArm [Arm (Just IsNegative) 1, Arm Nothing 0]
               == Just ([Arm (Just IsNegative) 1], Arm Nothing 0)
          && E.splitFinalArm
               [ Arm (Just IsNegative) 1
               , Arm (Just IsZero) 1
               , Arm Nothing 0
               ]
               == Just
                    ( [ Arm (Just IsNegative) 1
                      , Arm (Just IsZero) 1
                      ]
                    , Arm Nothing 0
                    ))
    , check "R3 descriptor counts match old read goldens"
        (decodeArity "2" == Right F.entryInfoDescriptor
          && decodeArity "0" == Right (F.InfoDescriptor "FUNCTION" 0 2 0 0 0)
          && decodeArity "-0" == Right (F.InfoDescriptor "FUNCTION" 0 2 0 0 0)
          && decodeArity "64" == Right (F.InfoDescriptor "FUNCTION" 64 2 0 0 0)
          && isLeft (decodeArity "65")
          && isLeft (decodeArity "-1")
          && isLeft (decodeArity "00")
          && isLeft (decodeArity "12x"))
    , check "P1 emitFpComparePlan accepts a valid spec"
        (emitValid == Right True)
    , check "P2 total helpers accept valid inputs"
        (J.hasNoDupsOnShow (["a", "b"] :: [String])
          && not (J.hasNoDupsOnShow (["a", "a"] :: [String]))
          && J.isReentrantCcs "current"
          && J.isReentrantCcs "dont-care"
          && not (J.isReentrantCcs "reentrant")
          && F.hasNoDupsOn ([1, 2, 3] :: [Int])
          && not (F.hasNoDupsOn ([1, 1] :: [Int]))
          && F.frameKind == "non-tail-call-frame-v1")
    , check "N2 malformed cascade and spec refused"
        (E.splitFinalArm [] == Nothing
          && isLeft (E.emitFpComparePlan wanted method docHash sourceHash
                       (validSpec { specLeftSlot = 3 }))
          && isLeft (E.emitFpComparePlan wanted (method { msName = "b00" })
                       docHash sourceHash validSpec)
          && isLeft (E.emitFpComparePlan wanted method "short" sourceHash
                       validSpec))
    , check "N2 malformed descriptor counts refused"
        (isLeft (F.decodeInfoDescriptor "probe"
                  (Json.JObj (descPairs "2" ++ descPairs "3")))
          && isLeft (F.decodeInfoDescriptor "probe"
                       (Json.JObj (take 5 (descPairs "2"))))
          && isLeft (decodeArity "65")
          && isLeft (decodeArity "abc"))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW236Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w236-plan-int-chain-total-"))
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
            out = probe_dir / "w236-probe"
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
        """Positive: all nine modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all nine modules compile strict-clean on GHC 9.14."""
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
