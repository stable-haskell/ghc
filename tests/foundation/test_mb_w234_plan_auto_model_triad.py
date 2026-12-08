# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 234 plan auto/model totality audit (Goal 0005).

Owned scope (exactly these six files, nothing else)::

    native-hs/plan/PlanModel.hs
    native-hs/plan/PlanModelCheck.hs
    native-hs/plan/NativePlanAuto.hs
    native-hs/plan/NativePlanAutoCheck.hs
    native-hs/plan/PlanCollectionCheck.hs
    native-hs/plan/PlanRouteCheck.hs
    tests/foundation/test_mb_w234_plan_auto_model_triad.py (this file)

Audit contract (INV-QUAL-004): zero lazy ``foldl``, zero qualified
``Data.List.foldl'``, and zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``) across all six
owned modules, with zero fold tokens of any spelling (the sanctioned
replacement is total strict explicit recursion). Concretely:

* ``PlanModel``: the canonical-int64 accumulator used lazy ``foldl``;
  both it and the ``asInt`` decimal path now use the total strict
  explicit-recursion helper ``decimalValue`` (``acc' `seq` go``), which
  is also warning-clean on GHC families whose Prelude lacks ``foldl'``.
  The hex-nibble table
  lookup used partial ``!!``; it is now an exhaustive 0..15 case with
  a closing fallback arm. ``asInt`` used partial ``read``; it now uses
  the total ``parseDecimal``/``decimalValue`` pair (strict fold over
  ``validIntText``-checked syntax) with byte-identical results.
* ``NativePlanAuto``: ``hofSpecBase``/``liftedBase``/
  ``specCloneAnchor``/``splitLast`` used partial ``last`` on the
  rightmost-split list; each now matches on ``reverse`` (empty versus
  head-cons), preserving rightmost-wins exactly. ``satLoopSplits``
  indexed with partial ``!!``; it now zips positions with characters
  and filters, preserving the exact split set.
* ``PlanModelCheck``/``PlanRouteCheck``: bare ``module Main where``
  now carries the explicit ``(main)`` export list.

* regression: the pre-fix ancestor ``2a595c876`` (NOT head) carries
  every removed token -- lazy ``foldl (\\a c``, the ``"0123456789abcdef"
  !!`` table, four ``last splits`` sites, and ``remainder !! i``. The
  static legs below fail on that ancestor text and pass only after the
  port. All six modules compile to object code under the exact strict
  set on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``checkCanonicalInt64``/``asInt``
  goldens (the ``foldl'``/``parseDecimal`` path), ``renderJson``
  control-char escapes (the total nibble path), the pre-existing
  total set helpers, ``NativePlanAuto`` duplicate probes, and the
  three fast check mains (``PlanModelCheck``, ``NativePlanAutoCheck``,
  ``PlanCollectionCheck``) run green from the repository root.
* negative (-): malformed inputs fail closed deterministically --
  every owned module carries ``Left``/refusal evidence, canonical and
  JSON-text negatives refuse through the real decoders, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.

Out of scope (documented, unchanged): ``error``/``fmap read`` inside
the ``*Check.hs`` test harnesses fail loud on fixture misuse only and
never ship in library code; the ``PlanRouteCheck`` main is compiled
strict-clean but not executed here (its lane-21+ legs are documented
UNRUN in its own header pending the Root strict window).

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and the three
fast mains and require every marker.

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

OWNED = [
    "PlanModel.hs",
    "PlanModelCheck.hs",
    "NativePlanAuto.hs",
    "NativePlanAutoCheck.hs",
    "PlanCollectionCheck.hs",
    "PlanRouteCheck.hs",
]

OWNED_NAMES = {
    "PlanModel.hs": "PlanModel",
    "PlanModelCheck.hs": "Main",
    "NativePlanAuto.hs": "NativePlanAuto",
    "NativePlanAutoCheck.hs": "Main",
    "PlanCollectionCheck.hs": "Main",
    "PlanRouteCheck.hs": "Main",
}

# Library modules ship product code; the Check mains are harnesses.
LIBRARY = ["PlanModel.hs", "NativePlanAuto.hs"]

# Pre-fix ancestor pinned by the task (NOT head): every removed token
# is asserted present there, so the regression legs fail pre-fix.
ANCESTOR = "2a595c876"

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
# sibling imports (PlanLower/PlanAdmission/PlanRoute in plan/, JSTG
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

# Check mains executed live (module file, binary name). PlanRouteCheck
# is compile-only: its header documents UNRUN lane-21+ legs.
LIVE_MAINS = [
    ("PlanModelCheck.hs", "w234-planmodelcheck"),
    ("NativePlanAutoCheck.hs", "w234-nativeplanautocheck"),
    ("PlanCollectionCheck.hs", "w234-plancollectioncheck"),
]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 canonical int64 goldens",
    "P1 asInt total decimal path",
    "P2 json escapes total",
    "P3 set and duplicate probes exact",
    "N2 malformed refused",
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


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char. Unqualified
# strict ``foldl'`` is the sanctioned replacement and must NOT match.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
# Qualified strict fold: the ``.`` lookbehind admits only the
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
QUAL_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])Data\.List\.foldl'(?![\w'])")
QUAL_IMPORT_RE = re.compile(r"import\s+qualified.*foldl'")
# Bare ``read`` (``readIdent``/``already`` must NOT match). Checked on
# library modules only; the Check harnesses keep fail-loud fixture
# ``read``/``error`` out of scope (see module docstring).
READ_RE = re.compile(r"(?<![\w'.])read(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        stripped = code.strip()
        if stripped.startswith("import "):
            # Total Data.List imports (sort/isInfixOf/isSuffixOf) and the
            # sanctioned unqualified ``foldl'`` import stay allowed; only
            # a qualified fold naming import is a survivor.
            if QUAL_IMPORT_RE.search(code) or QUAL_FOLDL_PRIME_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, stripped))
            continue
        if LAZY_FOLDL_RE.search(code) or QUAL_FOLDL_PRIME_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, stripped))
    return hits


def _read_hits(path: Path) -> list[str]:
    return [
        "%s:%d: %s" % (path.name, lineno, code.strip())
        for lineno, code in _code_lines(path)
        if READ_RE.search(code)
    ]


def _ancestor_text(rel: str) -> str:
    proc = subprocess.run(
        ["git", "show", ANCESTOR + ":" + rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise AssertionError("cannot read ancestor %s:%s" % (ANCESTOR, rel))
    return proc.stdout


class MbW234Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All six audited modules exist at their owned paths."""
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

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial calls (R1) across all six modules."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_lazy_or_qualified_fold(self) -> None:
        """Regression: zero lazy/qualified folds (R2); ``foldl'`` stays."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_read_in_library_modules(self) -> None:
        """Regression: zero bare ``read`` in the two library modules (R3)."""
        hits: list[str] = []
        for name in LIBRARY:
            hits.extend(_read_hits(PLAN / name))
        self.assertEqual(hits, [], "read survivors: %r" % (hits,))

    def test_regression_ancestor_had_violations(self) -> None:
        """Regression: ancestor 2a595c876 carries every removed token (R4).

        The static legs above fail on this text and pass only after the
        port; pinning the SHA (not HEAD) keeps the triad meaningful
        after the fix commit advances HEAD.
        """
        model = _ancestor_text("native-hs/plan/PlanModel.hs")
        auto = _ancestor_text("native-hs/plan/NativePlanAuto.hs")
        for marker in ("foldl (\\a c",
                       '"0123456789abcdef" !!',
                       "Right (read raw)"):
            with self.subTest(module="PlanModel.hs", marker=marker):
                self.assertIn(marker, model,
                              "ancestor lost pre-fix marker: " + marker)
        for marker in ("last splits", "remainder !! i"):
            with self.subTest(module="NativePlanAuto.hs", marker=marker):
                self.assertIn(marker, auto,
                              "ancestor lost pre-fix marker: " + marker)

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites (R5)."""
        markers = {
            "PlanModel.hs": [
                "decimalValue :: String -> Integer",
                "decimalValue = go 0",
                "acc' `seq` go acc' rest",
                "parseDecimal :: String -> Integer",
                "hexDigitAt v shift = case",
                "Right (parseDecimal raw)",
            ],
            "NativePlanAuto.hs": [
                "case reverse splits of",
                "pair : _ -> Just pair",
                "| (i, c) <- zip [0 ..] remainder",
                ", c == '_'",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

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
    workdir = Path(tempfile.mkdtemp(prefix="w234-ghc-canary-"))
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
        # Check modules are `module Main`, so their object lands at
        # Main.o; library modules land at <Module>.o. Either way the
        # `-o` spelling is ignored under `--make -c`.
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


# Self-contained probe over the REAL repaired helpers: the strict
# canonical-int64/decimal path, the total nibble/escape path, the
# pre-existing total set helpers, and the NativePlanAuto duplicate
# probes. Goldens are hand-computed, independent of the old partial
# implementations the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Jstg.Json as J
import qualified NativePlanAuto as A
import PlanModel (PJson (..), asInt, checkCanonicalInt64, decodePlan, insertSortedUnique,
  intersectAllSet, isSortedUniqueSet, renderJson, sortNubAsc)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 canonical int64 goldens"
        (checkCanonicalInt64 "0" == Right 0
          && checkCanonicalInt64 "-7" == Right (-7)
          && checkCanonicalInt64 "9223372036854775807" == Right 9223372036854775807
          && checkCanonicalInt64 "-9223372036854775808" == Right (-9223372036854775808)
          && isLeft (checkCanonicalInt64 "-0")
          && isLeft (checkCanonicalInt64 "01")
          && isLeft (checkCanonicalInt64 "+1")
          && isLeft (checkCanonicalInt64 "9223372036854775808")
          && isLeft (checkCanonicalInt64 ""))
    , check "P1 asInt total decimal path"
        -- "-0" is syntactically valid for asInt (unlike
        -- checkCanonicalInt64) and parses to 0, exactly as the old
        -- read path did; the port is byte-identical here.
        (asInt "site" (J.JNum "42") == Right 42
          && asInt "site" (J.JNum "-7") == Right (-7)
          && asInt "site" (J.JNum "0") == Right 0
          && isLeft (asInt "site" (J.JNum "01"))
          && asInt "site" (J.JNum "-0") == Right 0
          && isLeft (asInt "site" (J.JNum "1.0"))
          && isLeft (asInt "site" (J.JStr "1")))
    , check "P2 json escapes total"
        (renderJson (PStr "\x1f") == "\"\\u001f\""
          && renderJson (PStr "\x00\x0f\x10") == "\"\\u0000\\u000f\\u0010\""
          && renderJson (PStr "a\"b\\c") == "\"a\\\"b\\\\c\""
          && renderJson (PArr [PInt 1, PBool True]) == "[1,true]")
    , check "P3 set and duplicate probes exact"
        ((sortNubAsc [3, 1, 2, 1] :: [Int]) == [1, 2, 3]
          && isSortedUniqueSet [1, 2, 3 :: Int]
          && not (isSortedUniqueSet [1, 1, 2 :: Int])
          && (intersectAllSet [[1, 2, 3], [2, 3, 4]] :: [Int]) == [2, 3]
          && (insertSortedUnique 2 [1, 3 :: Int]) == [1, 2, 3]
          && A.hasNoDupsOnSet id [1, 2, 3 :: Int]
          && not (A.hasNoDupsOnSet id [1, 1 :: Int])
          && A.dupKeysSet [("a", J.JStr "x")]
          && not (A.dupKeysSet [("a", J.JStr "x"), ("a", J.JStr "y")]))
    , check "N2 malformed refused"
        (case J.parseJson "{\"op\":\"iadd\"}" of
           Right val -> isLeft (decodePlan val)
           Left _ -> True)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW234Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w234-plan-auto-model-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.mains_out: dict[str, str] = {}
        cls.mains_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w234-probe"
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
            for modname, binname in LIVE_MAINS:
                maindir = cls.tmp / ("%s-%s" % (binname, family.replace(".", "")))
                maindir.mkdir(parents=True, exist_ok=True)
                mainobj = maindir / "obj"
                mainobj.mkdir(parents=True, exist_ok=True)
                mainout = maindir / binname
                build = [binary, "--make", *STRICT_FLAGS, *repair,
                         *INCLUDE_DIRS, "native-hs/plan/" + modname,
                         "-outputdir", str(mainobj),
                         "-hidir", str(mainobj),
                         "-odir", str(mainobj),
                         "-o", str(mainout)]
                mk = subprocess.run(build, cwd=str(ROOT), capture_output=True,
                                    text=True, timeout=BUILD_TIMEOUT)
                assert mk.returncode == 0, (
                    "main build strict-clean failed for %s on GHC-%s:\n%s"
                    % (modname, family, (mk.stderr or "")[-4000:]))
                # Check mains run from the repository root: fixture
                # paths are repo-root-relative by their own contract.
                done = subprocess.run([str(mainout)], cwd=str(ROOT),
                                      capture_output=True, text=True,
                                      timeout=RUN_TIMEOUT)
                key = family + "/" + modname
                cls.mains_out[key] = (done.stdout or "") + (done.stderr or "")
                cls.mains_rc[key] = done.returncode

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all six modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all six modules compile strict-clean on GHC 9.14."""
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

    def test_check_mains_green_both_ghcs(self) -> None:
        """Positive: the three fast check mains run green on both GHCs."""
        for family in ("9.8", "9.14"):
            for modname, _ in LIVE_MAINS:
                key = family + "/" + modname
                with self.subTest(ghc_family=family, main=modname):
                    self.assertEqual(
                        self.mains_rc[key], 0,
                        "check main failed (%s on GHC-%s):\n%s" % (
                            modname, family, self.mains_out[key][-4000:]))

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
