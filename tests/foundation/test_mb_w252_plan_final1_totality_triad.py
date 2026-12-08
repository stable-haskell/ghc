# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 252 plan final-1 totality audit (Goal 0005).

Owned scope (exactly these eight modules, nothing else)::

    native-hs/plan/ModuleAlgebraicBranchContextCheck.hs
    native-hs/plan/ModuleBoxedWordCallCheck.hs
    native-hs/plan/ModuleCollectionMutantCheck.hs
    native-hs/plan/ModuleConstructorWorkerPlan.hs
    native-hs/plan/ModuleConstructorWorkerPlanCheck.hs
    native-hs/plan/ModuleDoubleFmaCallLowerCheck.hs
    native-hs/plan/ModuleEnvelopeCheck.hs
    native-hs/plan/ModuleIntConstructorLetLower.hs
    tests/foundation/test_mb_w252_plan_final1_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl``/``foldl'``/
``Data.List.foldl'``/``foldl1``/``foldr1``/``maximum``/``minimum`` tokens
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``/``reads``,
``undefined``) in non-comment, non-string code across all eight owned
modules. Every removed site now uses a total pattern-matched strict
tail-recursion helper (``go`` with an evaluated step) or an explicit
total helper:

* ``distinctSourceTags`` (BranchContextCheck),
* ``endsWithReturn`` (BoxedWordCallCheck, ConstructorWorkerPlanCheck),
* ``indexTotal`` (CollectionMutantCheck),
* ``atConstructor`` (ConstructorWorkerPlan),
* ``staticEntries`` (DoubleFmaCallLowerCheck),
* ``rowAt``/``checkRowAt`` (EnvelopeCheck),
* ``atTable`` (IntConstructorLetLower).

* regression: the pre-fix tree named ``head arms`` plus ``arms!!1``
  (BranchContextCheck), ``last (fmCode resumeMethod)``
  (BoxedWordCallCheck), ``methods !! 1``/``methods !! j``/
  ``context !! 3`` (CollectionMutantCheck),
  ``requestConstructors !! index`` (ConstructorWorkerPlan),
  ``last ops`` (ConstructorWorkerPlanCheck), ``refs !! 1``/
  ``refs !! 2`` (DoubleFmaCallLowerCheck), ``bindings !! N``
  (EnvelopeCheck) and ``table !! index`` (IntConstructorLetLower).
  The static legs below fail on those exact pre-fix lines (fed
  inline) and pin the consequence: all eight modules compile to
  object code under the exact strict set on both GHC 9.8.4 and
  GHC 9.14.1.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins real repaired-helper
  goldens (``workerConstructorRows`` projection of the source I#
  row, empty-inventory boundary) on exact inputs.
* negative (-): malformed inputs fail closed deterministically --
  every owned module carries ``Left``/refusal evidence, the probe
  pins table-disagreement and missing-entry refusals, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/`` or
  ``tests/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker.

Environment note: GHC 9.8 is always required; GHC 9.14 is required
on darwin and skipped cleanly elsewhere when no 9.14.1 binary is
usable. A compiler whose bundled ``gcc`` lookup is broken in the
current environment transparently gets toolchain-program repair
(``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` plus
``-optP-Qunused-arguments``); the strict warning set itself is
identical everywhere, and a compiler that stays red even repaired
is skipped as unusable. ``-optl-lcrypto`` is passed off-darwin if
and only if the probe links ``MstgCasHasher`` or OpenSSL ``SHA256``
(it links neither, so no extra link flag is passed).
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

OWNED = [
    "ModuleAlgebraicBranchContextCheck.hs",
    "ModuleBoxedWordCallCheck.hs",
    "ModuleCollectionMutantCheck.hs",
    "ModuleConstructorWorkerPlan.hs",
    "ModuleConstructorWorkerPlanCheck.hs",
    "ModuleDoubleFmaCallLowerCheck.hs",
    "ModuleEnvelopeCheck.hs",
    "ModuleIntConstructorLetLower.hs",
]

OWNED_NAMES = {
    "ModuleAlgebraicBranchContextCheck.hs": "Main",
    "ModuleBoxedWordCallCheck.hs": "Main",
    "ModuleCollectionMutantCheck.hs": "Main",
    "ModuleConstructorWorkerPlan.hs": "ModuleConstructorWorkerPlan",
    "ModuleConstructorWorkerPlanCheck.hs": "Main",
    "ModuleDoubleFmaCallLowerCheck.hs": "Main",
    "ModuleEnvelopeCheck.hs": "Main",
    "ModuleIntConstructorLetLower.hs": "ModuleIntConstructorLetLower",
}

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
    "-Wmissing-export-lists",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (LinkMetadata in driver/, carriers in jstg/,
# fast-path methods in codegen/, lanes in plan/).
INCLUDE_DIRS = [
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/jstg",
]

PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 worker rows project the source IHash row",
    "P1 empty inventory has no rows",
    "P2 empty document refuses both lanes",
    "N2 table disagreement refuses",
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
    re.compile(r"(?<![\w'.])reads(?![\w'])"),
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
# Totality forbids the partial list folds in either direction.
FOLD1_RE = re.compile(r"(?<![\w'.])fold[lr]1(?![\w'])")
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
            # Total Data.List imports (findIndex/isInfixOf) are
            # fine; only a fold-naming import is a survivor.
            if (FOLDL_PRIME_RE.search(code)
                    or LAZY_FOLDL_RE.search(code)
                    or FOLD1_RE.search(code)):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if (FOLDL_PRIME_RE.search(code)
                or LAZY_FOLDL_RE.search(code)
                or FOLD1_RE.search(code)):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


# Exact pre-fix lines removed by this audit, one per owned module.
# The regression legs feed these inline: every line must fail the
# R1/R2 scanners, proving the scanners detect the removed defect.
PREFIX_VIOLATIONS: list[tuple[str, str]] = [
    ("ModuleAlgebraicBranchContextCheck.hs",
     "     && treeAlternativeTag (head arms)/=treeAlternativeTag (arms!!1))"),
    ("ModuleBoxedWordCallCheck.hs",
     "    (last (fmCode resumeMethod) == FIReturn"),
    ("ModuleCollectionMutantCheck.hs",
     "  withMethod i (\\m -> m { fmInfos = fmInfos (methods !! j) })"),
    ("ModuleCollectionMutantCheck.hs",
     "  let sixth = methods ++ [methods !! 1]"),
    ("ModuleCollectionMutantCheck.hs",
     "      (isLeft (validateFinishedMethod (provided doc) (labelMap doc) context (context !! 3)))"),
    ("ModuleConstructorWorkerPlan.hs",
     "  let row = requestConstructors !! index"),
    ("ModuleConstructorWorkerPlanCheck.hs",
     "        && last ops == FIReturn)"),
    ("ModuleDoubleFmaCallLowerCheck.hs",
     "        , mrStatics = [LM.StaticEntry (refs !! 1) \"closure\", LM.StaticEntry (refs !! 2) \"static\"]"),
    ("ModuleEnvelopeCheck.hs",
     "  checkKeysAt \"envelope string row\" [\"bytes\", \"id\", \"kind\", \"refs\"] (bindings !! 0)"),
    ("ModuleEnvelopeCheck.hs",
     "  checkKeysAt \"library cell row\" [\"id\", \"kind\", \"label\", \"refs\"] (bindings !! 1)"),
    ("ModuleIntConstructorLetLower.hs",
     "      let row = table !! index"),
]


class MbW252Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_isfile(PLAN / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1)."""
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
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ModuleAlgebraicBranchContextCheck.hs": [
                "distinctSourceTags",
                "distinctSourceTags (first:second:_)",
                "distinctSourceTags _=False",
            ],
            "ModuleBoxedWordCallCheck.hs": [
                "endsWithReturn",
                "endsWithReturn = go False",
                "endsWithReturn (fmCode resumeMethod)",
            ],
            "ModuleCollectionMutantCheck.hs": [
                "indexTotal",
                "indexTotal n xs",
                "indexTotal j methods",
                "indexTotal 1 methods",
                "indexTotal 3 context",
            ],
            "ModuleConstructorWorkerPlan.hs": [
                "atConstructor",
                "row <- atConstructor index requestConstructors",
                "go 0 (row : _) = Right row",
            ],
            "ModuleConstructorWorkerPlanCheck.hs": [
                "endsWithReturn",
                "endsWithReturn = go False",
                "endsWithReturn ops",
            ],
            "ModuleDoubleFmaCallLowerCheck.hs": [
                "staticEntries",
                "staticEntries refs",
                "staticEntries (_ : second : third : _)",
            ],
            "ModuleEnvelopeCheck.hs": [
                "rowAt",
                "checkRowAt",
                "checkRowAt \"envelope string row\"",
                "checkRowAt \"library cell row\"",
                "go 0 (row : _) = Just row",
            ],
            "ModuleIntConstructorLetLower.hs": [
                "atTable",
                "row <- atTable index table",
                "go 0 (row : _) = Right row",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_prefix_violations_fail_scanners(self) -> None:
        """Regression pin: each removed pre-fix line fails R1/R2.

        The exact pre-fix lines (failing-first reproducers) must be
        flagged by the fold/partial scanners above, proving the
        scanners detect the removed defects and pass only post-fix.
        """
        for name, line in PREFIX_VIOLATIONS:
            with self.subTest(module=name, line=line.strip()[:40]):
                lines = _code_lines_of_text(line)
                hits = (_fold_hits_lines(lines, name)
                        + _partial_hits_lines(lines, name))
                self.assertNotEqual(
                    hits, [],
                    "scanner misses the pre-fix violation in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern, recursive=True))
    except OSError:
        return []


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_isfile(Path(pinned)):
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
            if _safe_isfile(probe):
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
                if _safe_isfile(Path(hit)):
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
    workdir = Path(tempfile.mkdtemp(prefix="w252-ghc-canary-"))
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


def _link_flags_for(probe_src: str) -> list[str]:
    """``-optl-lcrypto`` off-darwin iff the probe links a crypto hasher.

    The w252 probe links neither ``MstgCasHasher`` nor OpenSSL
    ``SHA256``, so this stays empty; the conditional keeps the
    contract explicit if a later probe ever does.
    """
    if sys.platform == "darwin":
        return []
    if "MstgCasHasher" in probe_src or "SHA256" in probe_src:
        return ["-optl-lcrypto"]
    return []


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           repair: list[str], link: list[str], names: list[str],
                           objdir: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/`` or ``tests/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        # Check modules are `module Main`, so their object lands at
        # Main.o; library modules land at <Module>.o. Either way the
        # `-o` spelling is ignored under `--make -c`.
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *link,
               *PACKAGES, *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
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
        testcase.assertTrue(_safe_isfile(out),
                            "missing object output for " + name)


def _stray_objects() -> set[str]:
    """Stray ``.hi``/``.o`` artifacts under exactly ``native-hs/``/``tests/``."""
    found = set()
    for base in ("native-hs", "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for hit in _safe_glob(str(ROOT / base / "**" / ("*" + suffix))):
                found.add(hit)
    return found


# Self-contained probe over the REAL repaired helpers: the worker-plan
# constructor projection plus both lanes' refusal gates on exact
# boundary inputs. Goldens are hand-computed, independent of the
# partial index/tag operations the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleConstructorWorkerPlan
import ModuleIntConstructorLetLower
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

emptyDoc :: AstDoc
emptyDoc = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "main"
  , astModule = "Main"
  , astHeader = []
  , astItems = []
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

iHashIdent :: AstIdent
iHashIdent = AstIdent ConstructorEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

intTyconIdent :: AstIdent
intTyconIdent = AstIdent TyconEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

iHashId :: LM.Identity
iHashId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

oneCtorDoc :: AstDoc
oneCtorDoc = emptyDoc
  { astConstructors = [AstConstructor iHashIdent intTyconIdent 1 1 (FieldReps [AstRep "int"])]
  , astTycons = [AstTycon intTyconIdent [(iHashIdent, 1)]]
  }

probeEntry :: LM.Identity
probeEntry = LM.Identity "binding" "main" "Main" "w" "v" Nothing Nothing

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 worker rows project the source IHash row"
        (workerConstructorRows oneCtorDoc == Right [LM.Constructor iHashId 1 ["int"]])
    , check "P1 empty inventory has no rows"
        (workerConstructorRows emptyDoc == Right [])
    , check "P2 empty document refuses both lanes"
        (isLeft (lowerConstructorWorkerPlan emptyDoc [] probeEntry)
          && isLeft (lowerValueSensitiveIntConstructorLet emptyDoc []))
    , check "N2 table disagreement refuses"
        (isLeft (lowerConstructorWorkerPlan oneCtorDoc [] probeEntry)
          && isLeft (lowerValueSensitiveIntConstructorLet oneCtorDoc []))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW252Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        # GHC 9.8 is required everywhere; GHC 9.14 is required on
        # darwin and best-effort elsewhere.
        required = ["9.8"] + (["9.14"] if sys.platform == "darwin" else [])
        for family in required:
            if family not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % family)
        cls.link = _link_flags_for(PROBE_SRC)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w252-plan-final1-total-"))
        cls.before = _stray_objects()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            if family not in cls.families:
                continue
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w252-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair, *cls.link,
                   *PACKAGES, *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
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
        """Positive: all eight modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, self.link, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all eight modules compile strict-clean on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: strict leg deferred")
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, self.link, OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_probe_legs_green_available_ghcs(self) -> None:
        """Positive/negative: the probe pins R/P/N legs on each GHC."""
        self.assertTrue(self.probe_rc, "no GHC family built the probe")
        for family, rc in sorted(self.probe_rc.items()):
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    rc, 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_no_stray_objects_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files leak under owned trees."""
        self.assertEqual(_stray_objects() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
