# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 236 JSTG totality audit (Goal 0005).

Owned scope (exactly these twelve files, nothing else)::

    native-hs/jstg/BinderValidate.hs
    native-hs/jstg/BoundedInputCheck.hs
    native-hs/jstg/CaseValidate.hs
    native-hs/jstg/ExprValidate.hs
    native-hs/jstg/FreeValidate.hs
    native-hs/jstg/LetValidate.hs
    native-hs/jstg/LiteralValidate.hs
    native-hs/jstg/SchemaValidate.hs
    native-hs/jstg/ScopeValidate.hs
    native-hs/jstg/TableValidate.hs
    native-hs/jstg/Validate.hs
    native-hs/jstg/MstgCasHasher.hs
    tests/foundation/test_unified_w236_jstg_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``)
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``/``reads``) across all
twelve owned modules. The eleven library modules previously used the
qualified strict fold (one site each in the ten validators, 29 sites
in ``MstgCasHasher``); they now use the total strict explicit-recursion
helper ``strictLeft`` with identical values on every input.
``BoundedInputCheck`` carried no fold before or after and stays clean.

* regression: the pre-fix ancestor ``9d51e9bd6`` named
  ``Data.List.foldl'`` (one import plus one use site in each of the
  ten validators, one import plus 29 use sites in ``MstgCasHasher``,
  zero ``strictLeft`` anywhere). The static legs below fail on that
  text (qualified-fold tokens present, ``strictLeft`` absent) and pin
  the byte-level consequence: all twelve modules compile to object
  code under the exact strict set on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``strictLeft`` goldens
  (``0``/``42``/``007``/maxWord, sums, products), cross-lane
  agreement of all eleven ``strictLeft`` lanes, and the pre-existing
  total helpers (``hasDuplicateKeys``, ``validateDoc``/``validateJson``,
  ``validateAltCon``/``validateLit``/``validateIdentity``,
  SHA-256 ``abc`` golden) on exact boundary inputs.
* negative (-): malformed inputs fail closed deterministically --
  every owned module carries ``Left``/refusal evidence, malformed
  JSON and non-object validator inputs are refused by the real
  helpers, and zero ``.hi``/``.o`` artifacts remain under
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
identical everywhere, and a compiler that stays red even repaired
is skipped as unusable.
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
JSTG = ROOT / "native-hs" / "jstg"

# Pre-fix ancestor pinned by the task: the last tree that still
# carried the qualified-fold violation in all eleven library modules.
ANCESTOR = "9d51e9bd6"
# Ancestor use-site counts per module (Data.List.foldl' occurrences).
ANCESTOR_FOLD_USES = {
    "BinderValidate.hs": 1,
    "CaseValidate.hs": 1,
    "ExprValidate.hs": 1,
    "FreeValidate.hs": 1,
    "LetValidate.hs": 1,
    "LiteralValidate.hs": 1,
    "SchemaValidate.hs": 1,
    "ScopeValidate.hs": 1,
    "TableValidate.hs": 1,
    "Validate.hs": 1,
    "MstgCasHasher.hs": 29,
}
# Owned modules that export the total strictLeft helper post-fix
# (BoundedInputCheck is a Main check program and carries none).
STRICT_LEFT_MODULES = [
    "BinderValidate.hs",
    "CaseValidate.hs",
    "ExprValidate.hs",
    "FreeValidate.hs",
    "LetValidate.hs",
    "LiteralValidate.hs",
    "SchemaValidate.hs",
    "ScopeValidate.hs",
    "TableValidate.hs",
    "Validate.hs",
    "MstgCasHasher.hs",
]

OWNED = [
    "BinderValidate.hs",
    "BoundedInputCheck.hs",
    "CaseValidate.hs",
    "ExprValidate.hs",
    "FreeValidate.hs",
    "LetValidate.hs",
    "LiteralValidate.hs",
    "SchemaValidate.hs",
    "ScopeValidate.hs",
    "TableValidate.hs",
    "Validate.hs",
    "MstgCasHasher.hs",
]

OWNED_NAMES = {
    "BinderValidate.hs": "BinderValidate",
    "BoundedInputCheck.hs": "Main",
    "CaseValidate.hs": "CaseValidate",
    "ExprValidate.hs": "ExprValidate",
    "FreeValidate.hs": "FreeValidate",
    "LetValidate.hs": "LetValidate",
    "LiteralValidate.hs": "LiteralValidate",
    "SchemaValidate.hs": "SchemaValidate",
    "ScopeValidate.hs": "ScopeValidate",
    "TableValidate.hs": "TableValidate",
    "Validate.hs": "Validate",
    "MstgCasHasher.hs": "MstgCasHasher",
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

# Every owned module resolves its sibling imports from the jstg root
# (Jstg.Json plus the in-slice Validate vocabulary); the hasher needs
# only boot libraries (base/bytestring/containers) beyond that.
INCLUDE_DIRS = [
    "-inative-hs/jstg",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 strictLeft matches old fold goldens",
    "R2 all strictLeft lanes agree",
    "P1 duplicate keys and validators exact",
    "P2 hasher sha256 golden and strict sums",
    "N1 malformed inputs refused fail-closed",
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
            # Total Data.List imports (sort/sortOn/isPrefixOf) are
            # fine; only a fold-naming import is a survivor.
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
        ["git", "show", ANCESTOR + ":native-hs/jstg/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "ancestor %s unreachable: %s" % (ANCESTOR, proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("ancestor blob empty for " + name)
    return proc.stdout


class MbW236Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((JSTG / name).is_file(), "missing owned module: " + name)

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
            text = (JSTG / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix tree carried ``import qualified Data.List
        (foldl')`` plus ``Data.List.foldl'`` use sites in all eleven
        library modules; this leg fails there and passes only after
        the ``strictLeft`` port. Total ``Data.List`` imports
        (``sort``/``sortOn``/``isPrefixOf``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(JSTG / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(JSTG / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        for name in STRICT_LEFT_MODULES:
            text = (JSTG / name).read_text(encoding="utf-8")
            for marker in ("strictLeft :: (b -> a -> b) -> b -> [a] -> b",
                           "strictLeft f = go",
                           "go acc [] = acc",
                           "acc' `seq` go acc' rest",
                           "strictLeft"):
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_ancestor_carried_fold(self) -> None:
        """Regression pin: ancestor 9d51e9bd6 still names the fold.

        The pinned pre-fix tree must contain the qualified-fold
        import plus the exact use-site count (and no ``strictLeft``)
        in all eleven library modules, proving the R1/R3 legs below
        fail pre-fix and pass only post-fix.
        """
        for name, uses in ANCESTOR_FOLD_USES.items():
            with self.subTest(module=name):
                blob = _ancestor_blob(name)
                self.assertIn("import qualified Data.List (foldl')", blob,
                              "ancestor lost its fold import in " + name)
                self.assertEqual(blob.count("Data.List.foldl'"), uses,
                                 "ancestor fold use-site drift in " + name)
                self.assertNotIn("strictLeft", blob,
                                 "ancestor already carries the fix in " + name)

    def test_regression_ancestor_clean_check_stays_clean(self) -> None:
        """Regression pin: BoundedInputCheck is fold-free on both trees."""
        for label, text in (("ancestor", _ancestor_blob("BoundedInputCheck.hs")),
                            ("working",
                             (JSTG / "BoundedInputCheck.hs").read_text(
                                 encoding="utf-8"))):
            with self.subTest(tree=label):
                lines = _code_lines_of_text(text)
                self.assertEqual(_fold_hits_lines(lines, label), [],
                                 label + " unexpectedly carries a fold")
                self.assertNotIn("strictLeft", text,
                                 label + " unexpectedly carries the helper")

    def test_regression_ancestor_fails_clean_scanners(self) -> None:
        """Regression pin: the ancestor blob fails the R1 fold scanner."""
        for name in ANCESTOR_FOLD_USES:
            with self.subTest(module=name):
                lines = _code_lines_of_text(_ancestor_blob(name))
                self.assertNotEqual(
                    _fold_hits_lines(lines, name), [],
                    "ancestor unexpectedly clean under the fold scanner: " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (JSTG / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (job-1646)."""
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
        # Check programs are `module Main`, so their object lands at
        # Main.o; library modules land at <Module>.o. Either way the
        # `-o` spelling is ignored under `--make -c`.
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/jstg/" + name,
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


# Self-contained probe over the REAL repaired helpers: every
# ``strictLeft`` lane plus the pre-existing total validators. Goldens
# are hand-computed, independent of the fold implementation the
# helpers replaced (decimal 18446744073709551615, sums 5050/1275,
# product 3628800, SHA-256 of "abc").
PROBE_SRC = r"""module Main (main) where

import qualified BinderValidate as BI
import qualified CaseValidate as C
import qualified Data.ByteString as B
import qualified ExprValidate as E
import qualified FreeValidate as F
import qualified Jstg.Json as J
import qualified LetValidate as L
import qualified LiteralValidate as LI
import qualified MstgCasHasher as H
import qualified SchemaValidate as S
import qualified ScopeValidate as SC
import qualified TableValidate as T
import qualified Validate as V
import System.Exit (exitFailure, exitSuccess)

decStep :: Integer -> Char -> Integer
decStep acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')

isFail :: V.Verdict -> Bool
isFail (V.Fail _) = True
isFail _ = False

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  results <- sequence
    [ check "R1 strictLeft matches old fold goldens"
        (V.strictLeft decStep 0 "18446744073709551615" == 18446744073709551615
          && C.strictLeft decStep 0 "42" == 42
          && E.strictLeft decStep 0 "10" == 10
          && L.strictLeft decStep 0 "5" == 5
          && BI.strictLeft decStep 0 "0" == 0
          && LI.strictLeft decStep 0 "007" == 7
          && V.strictLeft (+) 0 ([1 .. 100] :: [Integer]) == 5050
          && H.strictLeft (*) 1 ([1 .. 10] :: [Integer]) == 3628800)
    , check "R2 all strictLeft lanes agree"
        (all (== 12345)
          [ BI.strictLeft decStep 0 "12345"
          , C.strictLeft decStep 0 "12345"
          , E.strictLeft decStep 0 "12345"
          , F.strictLeft decStep 0 "12345"
          , L.strictLeft decStep 0 "12345"
          , LI.strictLeft decStep 0 "12345"
          , S.strictLeft decStep 0 "12345"
          , SC.strictLeft decStep 0 "12345"
          , T.strictLeft decStep 0 "12345"
          , V.strictLeft decStep 0 "12345"
          , H.strictLeft decStep 0 "12345"
          ]
          && all (== 1275)
          [ BI.strictLeft (+) 0 [1 .. 50 :: Int]
          , C.strictLeft (+) 0 [1 .. 50 :: Int]
          , E.strictLeft (+) 0 [1 .. 50 :: Int]
          , F.strictLeft (+) 0 [1 .. 50 :: Int]
          , L.strictLeft (+) 0 [1 .. 50 :: Int]
          , LI.strictLeft (+) 0 [1 .. 50 :: Int]
          , S.strictLeft (+) 0 [1 .. 50 :: Int]
          , SC.strictLeft (+) 0 [1 .. 50 :: Int]
          , T.strictLeft (+) 0 [1 .. 50 :: Int]
          , V.strictLeft (+) 0 [1 .. 50 :: Int]
          , H.strictLeft (+) 0 [1 .. 50 :: Int]
          ])
    , check "P1 duplicate keys and validators exact"
        (V.hasDuplicateKeys ["a", "a"]
          && V.hasDuplicateKeys ["b", "a", "b"]
          && not (V.hasDuplicateKeys ["a", "b"])
          && not (V.hasDuplicateKeys ["a"])
          && not (V.hasDuplicateKeys ([] :: [String]))
          && isFail (V.validateJson "{}")
          && isFail (V.validateDoc (J.JObj []))
          && isFail (C.validateAltCon (J.JStr "x"))
          && isFail (E.validateLit (J.JNum "1"))
          && isFail (E.validateIdentity (J.JBool True)))
    , check "P2 hasher sha256 golden and strict sums"
        (H.hashToHex (H.hashRaw (B.pack [97, 98, 99]))
          == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
          && H.strictLeft (+) 0 [1 .. 100 :: Int] == 5050
          && S.strictLeft (+) 0 [1 .. 50 :: Int] == 1275
          && T.strictLeft (+) (0 :: Int) [] == 0
          && SC.strictLeft (+) (0 :: Int) [] == 0
          && F.strictLeft (+) (0 :: Int) [] == 0)
    , check "N1 malformed inputs refused fail-closed"
        (isFail (V.validateJson "{")
          && isFail (V.validateJson "")
          && isFail (V.validateJson "[1,2")
          && isFail (V.validateJson "null")
          && isFail (V.validateDoc (J.JStr "x"))
          && isFail (V.validateDoc (J.JNum "1"))
          && isFail (C.validateAltCon (J.JNum "1"))
          && isFail (E.validateExpr (J.JStr "nope"))
          && isFail (E.validateOp (J.JBool False)))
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w236-jstg-totality-"))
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
        """Positive: all twelve modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all twelve modules compile strict-clean on GHC 9.14."""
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


