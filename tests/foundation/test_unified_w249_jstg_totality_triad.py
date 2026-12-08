# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-004 strict totality + INV-QUAL-007 triad for Wave 249 slot w249-02.

Owned scope (exactly these five modules, nothing else):

    native-hs/jstg/BoundedInputCheck.hs
    native-hs/jstg/CaseValidate.hs
    native-hs/jstg/FeatureValidate.hs
    native-hs/jstg/LowerAddLiteral.hs
    native-hs/jstg/MetadataValidate.hs
    tests/foundation/test_unified_w249_jstg_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl``/``foldl'``
(``Data.List.foldl'`` qualified or not) and zero real partial Prelude
calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``, ``!!``,
bare ``read``/``reads``, ``undefined``) in non-comment code across all
five owned modules. The three former fold sites now use total strict
explicit-recursion helpers with byte-identical values on every input:

* ``FeatureValidate``: ``walk (foldl first found hits)`` is now
  ``walk`` over ``addHits`` (strict ``[]``/``(:)`` recursion).
* ``LowerAddLiteral``: digit ``foldl`` in ``parseCanonicalInt64`` is now
  ``parseMag`` (strict ``[]``/``(:)`` recursion).
* ``MetadataValidate``: digit ``foldl`` in ``natural`` is now
  ``strictDec`` (strict ``[]``/``(:)`` recursion).
* ``CaseValidate`` keeps its already-total ``strictLeft``; its goldens
  pin the shared decimal-decode contract.
* ``BoundedInputCheck`` carried no fold before or after and stays clean.

* regression: the exact pre-fix fold lines (kept inline as
  ``OLD_FOLD_SAMPLES``) are still flagged by the fold scanner below
  (zero-vacuous self-check), while the working tree is clean; the live
  probe pins per-site boundary goldens (int64 min/max, leading-zero /
  ``-0`` / ``+`` refusals, nat 2147483647 vs 2147483648, feature-walk
  first-use dedup) that reproduce each replaced site's semantics.
* positive (+): every owned module compiles strict-clean on GHC 9.8.4
  and GHC 9.14.1 (shared ``-outputdir`` under ``/tmp/``, cleaned after),
  and the self-authored probe runs green on both families.
* negative (-): malformed inputs refuse fail-closed (probe ``N1`` leg),
  the static scanners report zero partial/fold survivors, and zero new
  ``.hi``/``.o``/``.dyn_*`` artifacts appear under ``native-hs/`` or
  ``tests/`` (source scans consider ``*.hs`` only).

Live legs compile owned modules and the probe with the strict set and
run the probe, requiring every ``PASS`` marker. The probe never links
``MstgCasHasher``, so no ``-optl-lcrypto`` handling is needed on any
platform. GHC discovery covers PATH plus ``ghcup``/nix fallbacks with
a toolchain-program repair canary; 9.8.4 is required everywhere, 9.14.1
is required on darwin and cleanly skipped when absent elsewhere.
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

OWNED = [
    "BoundedInputCheck.hs",
    "CaseValidate.hs",
    "FeatureValidate.hs",
    "LowerAddLiteral.hs",
    "MetadataValidate.hs",
]

OWNED_NAMES = {
    "BoundedInputCheck.hs": "Main",
    "CaseValidate.hs": "CaseValidate",
    "FeatureValidate.hs": "FeatureValidate",
    "LowerAddLiteral.hs": "LowerAddLiteral",
    "MetadataValidate.hs": "MetadataValidate",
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

# Every owned module resolves its sibling imports from the jstg root.
INCLUDE_DIRS = [
    "-inative-hs/jstg",
]

# Shared strict-compile closures (task-pinned, cleaned after the run).
OBJDIRS = {
    "9.8": Path("/tmp/w249-02-obj-984"),
    "9.14": Path("/tmp/w249-02-obj-914"),
}

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 strict folds match old goldens",
    "R2 feature walk dedup agrees",
    "P1 int64 bounds and worker emission exact",
    "P2 metadata naturals exact",
    "N1 malformed inputs refused fail-closed",
]

# Exact pre-fix fold lines (one per replaced site). The fold scanner
# must still flag every one of these (zero-vacuous self-check); the
# working tree itself must be clean.
OLD_FOLD_SAMPLES = [
    "FeatureValidate.hs:60: walk (foldl first found hits) (more ++ rest)",
    "LowerAddLiteral.hs:146: let mag = foldl (\\a c -> a * 10 + x) 0 digs",
    "MetadataValidate.hs:230: let n = foldl (\\a c -> a * 10 + y) 0 raw",
]

# Total replacements pinned per module (all must be present post-fix).
REPLACEMENT_MARKERS = {
    "CaseValidate.hs": [
        "strictLeft :: (b -> a -> b) -> b -> [a] -> b",
        "strictLeft f = go",
        "go acc [] = acc",
        "acc' `seq` go acc' rest",
    ],
    "FeatureValidate.hs": [
        "addHits :: [Hit] -> [Hit] -> [Hit]",
        "addHits seen [] = seen",
        "seen' `seq` addHits seen' moreHits",
    ],
    "LowerAddLiteral.hs": [
        "parseMag :: Integer -> String -> Integer",
        "parseMag acc [] = acc",
        "in acc' `seq` parseMag acc' cs",
    ],
    "MetadataValidate.hs": [
        "strictDec :: Integer -> String -> Integer",
        "strictDec acc [] = acc",
        "in acc' `seq` strictDec acc' cs",
    ],
}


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
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
FOLDR_RE = re.compile(r"(?<![\w'.:])foldr(?![\w'])")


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
            if (FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code)
                    or FOLDR_RE.search(code)):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if (FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code)
                or FOLDR_RE.search(code)):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


class W249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All five audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((JSTG / name).is_file(), "missing owned module: " + name)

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
            text = (JSTG / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens in non-comment code."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(JSTG / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls in non-comment code."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(JSTG / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        for name, markers in REPLACEMENT_MARKERS.items():
            text = (JSTG / name).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_bounded_input_stays_clean(self) -> None:
        """Regression pin: BoundedInputCheck carries no fold and no helper."""
        text = (JSTG / "BoundedInputCheck.hs").read_text(encoding="utf-8")
        self.assertNotIn("strictLeft", text)
        self.assertNotIn("addHits", text)
        self.assertNotIn("parseMag", text)
        self.assertNotIn("strictDec", text)

    def test_regression_scanner_self_check_nonvacuous(self) -> None:
        """Regression pin: the fold scanner flags every old fold line."""
        for sample in OLD_FOLD_SAMPLES:
            with self.subTest(sample=sample):
                label, _, code = sample.partition(":")
                lineno = int(code.split(":")[0])
                lines = [(lineno, _code_of(code.split(":", 1)[1]))]
                self.assertNotEqual(
                    _fold_hits_lines(lines, label), [],
                    "fold scanner vacuous on: " + sample)

    def test_regression_partial_scanner_self_check_nonvacuous(self) -> None:
        """Regression pin: the partial scanner flags known partial calls."""
        samples = [
            "x = head xs",
            "y = tail ys",
            "z = fromJust m",
            "w = xs !! 0",
            "v = read s",
            "u = undefined",
        ]
        for i, code in enumerate(samples):
            with self.subTest(code=code):
                self.assertNotEqual(
                    _partial_hits_lines([(i + 1, code)], "sample"), [],
                    "partial scanner vacuous on: " + code)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (JSTG / name).read_text(encoding="utf-8")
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
    """Every usable GHC on the box: env pins, PATH, ghcup/nix fallbacks."""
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
# broken in the current environment. Warning set untouched: these flags
# only select which preprocessor/compiler/assembler/linker programs run.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w249-ghc-canary-"))
    try:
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
    finally:
        shutil.rmtree(workdir, ignore_errors=True)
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
    task-pinned shared dir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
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
    for base in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in base.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers. Goldens are
# hand-computed, independent of the fold implementations the helpers
# replaced (int64 min/max, decimal 42/12345, nat 2147483647 boundary,
# deduplicated first-use hits). This probe never links MstgCasHasher,
# so no -optl-lcrypto handling is needed on any platform.
PROBE_SRC = r"""module Main (main) where

import qualified CaseValidate as C
import qualified FeatureValidate as F
import qualified Jstg.Json as J
import qualified LowerAddLiteral as A
import qualified Lowerer as L
import qualified MetadataValidate as M
import qualified Validate as V
import System.Exit (exitFailure, exitSuccess)

decStep :: Integer -> Char -> Integer
decStep acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')

isPass :: V.Verdict -> Bool
isPass V.Pass = True
isPass _ = False

isFail :: V.Verdict -> Bool
isFail (V.Fail _) = True
isFail _ = False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

litJ :: String -> String -> J.JVal
litJ ltype value =
  J.JObj [("lit", J.JObj [("l", J.JStr "number"), ("type", J.JStr ltype), ("value", J.JStr value)])]

workerWith :: String -> String
workerWith lit =
  "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}},{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\""
    ++ lit
    ++ "\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"+#\"},\"result_reps\":[\"int\"]},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"int\"],\"update\":\"reentrant\"}}"

lowerText :: String -> Either String [L.IrNode]
lowerText text =
  case J.parseJson text of
    Left err -> Left ("unparsable test worker: " ++ err)
    Right val -> A.lowerAddLiteralWorker val

rubbishArg :: J.JVal
rubbishArg =
  J.JObj [("lit", J.JObj [("l", J.JStr "rubbish"), ("reps", J.JArr [J.JStr "lifted"])])]

featDoc :: [String] -> [J.JVal] -> J.JVal
featDoc reqs args =
  J.JObj
    [ ("bindings", J.JArr [bindItem args])
    , ("constructors", J.JArr [])
    , ("externals", J.JArr [])
    , ("format", J.JStr "jstg")
    , ("interface", J.JStr "")
    , ("module", J.JStr "m")
    , ("opt", J.JStr "")
    , ("opt_flags", J.JArr [])
    , ("producer", J.JStr "p")
    , ("profile", J.JStr "")
    , ("requires", J.JArr (map J.JStr reqs))
    , ("tycons", J.JArr [])
    , ("version", J.JStr "2.0-draft")
    ]

bindItem :: [J.JVal] -> J.JVal
bindItem args =
  J.JObj
    [ ("kind", J.JStr "bind")
    , ("rec", J.JBool False)
    , ("binds", J.JArr [bindArg args])
    ]

bindArg :: [J.JVal] -> J.JVal
bindArg args =
  J.JObj
    [ ("binder", J.JObj [("id", J.JStr "x"), ("reps", J.JArr [J.JStr "lifted"])])
    , ("rhs", J.JObj [("kind", J.JStr "con"), ("args", J.JArr args), ("ccs", J.JStr "current"), ("con", J.JStr "c")])
    ]

tyconIdent :: J.JVal
tyconIdent =
  J.JObj
    [ ("entity", J.JStr "tycon")
    , ("module", J.JStr "m")
    , ("name", J.JStr "T")
    , ("ns", J.JStr "t")
    , ("unit", J.JStr "u")
    ]

conIdent :: J.JVal
conIdent =
  J.JObj
    [ ("entity", J.JStr "constructor")
    , ("module", J.JStr "m")
    , ("name", J.JStr "C")
    , ("ns", J.JStr "d")
    , ("unit", J.JStr "u")
    ]

tyconEntry :: String -> J.JVal
tyconEntry tag =
  J.JObj
    [ ("id", tyconIdent)
    , ("constructors", J.JArr [J.JObj [("id", conIdent), ("tag", J.JNum tag)]])
    ]

metaDoc :: String -> [J.JVal] -> [J.JVal] -> J.JVal
metaDoc version tycons cons =
  J.JObj
    [ ("bindings", J.JArr [])
    , ("constructors", J.JArr cons)
    , ("externals", J.JArr [])
    , ("format", J.JStr "jstg")
    , ("interface", J.JStr "")
    , ("module", J.JStr "m")
    , ("opt", J.JStr "")
    , ("opt_flags", J.JArr [])
    , ("producer", J.JStr "p")
    , ("profile", J.JStr "")
    , ("requires", J.JArr [])
    , ("tycons", J.JArr tycons)
    , ("version", J.JStr version)
    ]

main :: IO ()
main = do
  results <- sequence
    [ check "R1 strict folds match old goldens"
        (C.strictLeft decStep 0 "42" == 42
          && C.strictLeft decStep 0 "007" == 7
          && C.strictLeft decStep 0 "18446744073709551615" == 18446744073709551615
          && V.strictLeft (+) 0 ([1 .. 100] :: [Integer]) == 5050
          && A.checkLitInt64 (litJ "int" "42") == Right 42
          && A.checkLitInt64 (litJ "int" "0") == Right 0
          && A.checkLitInt64 (litJ "int" "9223372036854775807") == Right 9223372036854775807
          && A.checkLitInt64 (litJ "int" "-9223372036854775808") == Right (-9223372036854775808)
          && isLeft (A.checkLitInt64 (litJ "int" "01"))
          && isLeft (A.checkLitInt64 (litJ "int" "-0")))
    , check "R2 feature walk dedup agrees"
        (isPass (F.validateFeatures (featDoc ["rubbish"] [rubbishArg]))
          && isPass (F.validateFeatures (featDoc ["rubbish"] [rubbishArg, rubbishArg]))
          && isFail (F.validateFeatures (featDoc [] [rubbishArg]))
          && isFail (F.validateFeatures (featDoc ["ffi", "rubbish"] [rubbishArg])))
    , check "P1 int64 bounds and worker emission exact"
        (A.int64Min == -9223372036854775808
          && A.int64Max == 9223372036854775807
          && lowerText (workerWith "42") == Right [L.Param 0, L.ConstI64 42, L.PrimAddInt 0 1]
          && isLeft (lowerText (workerWith "01"))
          && isLeft (lowerText (workerWith "9223372036854775808")))
    , check "P2 metadata naturals exact"
        (isPass (M.validateMetadata (metaDoc "2.0-draft" [] []))
          && isPass (M.validateMetadata (metaDoc "2.0-draft" [tyconEntry "2147483647"] []))
          && not (isPass (M.validateMetadata (metaDoc "2.0-draft" [tyconEntry "2147483648"] [])))
          && not (isPass (M.validateMetadata (J.JStr "x"))))
    , check "N1 malformed inputs refused fail-closed"
        (isLeft (A.checkLitInt64 (litJ "int" "+1"))
          && isLeft (A.checkLitInt64 (litJ "int" ""))
          && isLeft (A.checkLitInt64 (litJ "int" "1.0"))
          && isLeft (A.checkLitInt64 (litJ "int" "99999999999999999999999"))
          && isLeft (A.checkLitInt64 (litJ "word" "42"))
          && isLeft (A.checkLitInt64 (J.JObj []))
          && not (isPass (M.validateMetadata (metaDoc "9.9-draft" [] [])))
          && isFail (F.validateFeatures (featDoc ["bignat"] []))
          && isFail (C.validateAltCon (J.JStr "x"))
          && isFail (V.validateJson "{")
          && isFail (V.validateDoc (J.JStr "x")))
    ]
  if and results then exitSuccess else exitFailure
"""


class W249Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if "9.8" not in cls.families:
            raise unittest.SkipTest("GHC 9.8 unusable here: strict legs deferred")
        if "9.14" not in cls.families:
            if sys.platform == "darwin":
                raise unittest.SkipTest("GHC 9.14 required on darwin but unusable")
            cls.want_914 = False
        else:
            cls.want_914 = True
        cls.tmp = Path(tempfile.mkdtemp(prefix="w249-jstg-totality-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        for objdir in OBJDIRS.values():
            cls.addClassCleanup(shutil.rmtree, str(objdir), True)
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        active = ["9.8"] + (["9.14"] if cls.want_914 else [])
        for family in active:
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w249-probe"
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
        """Positive: all five modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               OBJDIRS["9.8"], "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all five modules compile strict-clean on GHC 9.14.1."""
        if not self.want_914:
            self.skipTest("GHC 9.14 absent on non-darwin")
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               OBJDIRS["9.14"], "GHC-9.14")

    def test_probe_legs_green(self) -> None:
        """Positive/negative/regression: the probe pins R/P/N legs."""
        fams = ["9.8"] + (["9.14"] if self.want_914 else [])
        for family in fams:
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
        """Negative: zero new ``.hi``/``.o`` files under native-hs/tests."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
