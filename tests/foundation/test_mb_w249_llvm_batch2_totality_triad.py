# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w249-06 (Goal 0005 / INV-QUAL-004): LLVM batch-2 strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of eight LLVM-lane modules (``native-hs/llvm/``):

* ``LlvmProtoCheck``, ``MbLlvmTier3B3Check``,
  ``MstgToLlvmBitcodeCheck`` (already total: strict-compile legs only,
  zero fold/partial sites before and after),
* ``MstgLlvmBenchSuite`` (4 ``Data.List.foldl'`` sites),
* ``MstgLlvmMultiLink`` (``Data.List.foldl'`` + ``Map.foldlWithKey'``),
* ``MstgLlvmNofibHarness`` (8 ``Data.List.foldl'`` sites),
* ``MstgToLlvmBitcode`` (2 ``Data.List.foldl'`` + 2 ``foldr`` sites),
* ``PerfLlvmEmitB3Check`` (``BS.foldl'`` + partial ``minimum``).

Every replaced site becomes total pattern-matched strict tail
recursion (``go !acc ...``) or an explicit total helper with a
bounded default (``bestPairB3``), with byte-identical results on
every previously admitted input -- out-of-range indices refuse
instead of crashing and empty inputs take the documented seed.

* regression: the pre-fix base ``5d4954f050117373625fbb212a780cb52b8a377e``
  carries all 19 replaced sites (``kernelCountB3 = Data.List.foldl'``,
  ``unionAgreeing what = Data.List.foldl'``, ``Map.foldlWithKey'``,
  ``appendB3 chunks = Data.List.foldl'``, ``triage known items =
  foldr (collect known)``, ``retarget done = foldr step ...``,
  ``checksum = BS.foldl'``, ``minimum (map fst pairs)``, ...); the
  static legs fail on that text and pass only after the total port,
  while strict ``-O1 -Wall -Werror`` builds stay green on both
  compilers and the live probes pin agreement on exact boundary
  inputs (empty spines, unknown keys, conflicting unions,
  singletons, the ``(0, 0)`` best-pair seed).
* positive (+): every owned module is strict-clean on GHC 9.8.4
  (required everywhere) and GHC 9.14.1 (required on darwin,
  ``skipTest`` elsewhere); the self-authored probes pin the
  replacement helpers on exact boundary inputs over the real
  compiled modules (``import Main`` + ``-main-is`` for the five
  ``module Main`` units, direct imports for the two library
  modules).
* negative (-): malformed inputs fail closed deterministically --
  conflicting unions, unknown layouts/keys and empty best-pair
  lists all refuse, ``.hi``/``.o``/``.dyn_*`` artifacts stay at
  zero under ``native-hs/`` and ``tests/``, and the ``MstgCasHasher``
  ``-optl-lcrypto`` wiring stays provably inactive (no probe links
  it) on every platform.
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
LLVM = ROOT / "native-hs" / "llvm"

# Pinned pre-fix base for this audit slice. All git references in
# this file resolve through this constant; the moving ref is never
# consulted, so the legs keep failing on the pre-fix tree after
# this slice lands.
PINNED_COMMIT = "5d4954f050117373625fbb212a780cb52b8a377e"

# Owned files and their module names.
OWNED = [
    ("LlvmProtoCheck.hs", "Main"),
    ("MbLlvmTier3B3Check.hs", "Main"),
    ("MstgLlvmBenchSuite.hs", "Main"),
    ("MstgLlvmMultiLink.hs", "MstgLlvmMultiLink"),
    ("MstgLlvmNofibHarness.hs", "Main"),
    ("MstgToLlvmBitcode.hs", "MstgToLlvmBitcode"),
    ("MstgToLlvmBitcodeCheck.hs", "Main"),
    ("PerfLlvmEmitB3Check.hs", "Main"),
]

# The exact strict set the audit certifies (mirrors the task
# statement and the live legs below).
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

# Shared per-compiler object dirs (mandated): closures compile
# once per compiler, then every probe build hits the cache.
OBJDIR_984 = Path("/tmp/w249-06-obj-984")
OBJDIR_914 = Path("/tmp/w249-06-obj-914")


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
# ``readMaybe`` / ``readFile`` / ``readProcessWithExitCode`` are total
# and never match the bare ``read`` spelling below.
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
# Any strict-fold token: the ``.``/``:`` lookbehind admits the
# qualified ``Data.List.foldl'`` / ``BS.foldl'`` spellings; the bare
# spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
# Right fold (``foldr step`` sites in the lowering fixpoint).
FOLDR_RE = re.compile(r"(?<![\w'.:])foldr(?![\w'])")
# Keyed strict fold (``Map.foldlWithKey'`` in the link-unit union).
FOLDLWITHKEY_RE = re.compile(r"foldlWithKey")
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
            if (FOLDL_PRIME_RE.search(code)
                    or LAZY_FOLDL_RE.search(code)
                    or FOLDR_RE.search(code)
                    or FOLDLWITHKEY_RE.search(code)):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if (FOLDL_PRIME_RE.search(code)
                or LAZY_FOLDL_RE.search(code)
                or FOLDR_RE.search(code)
                or FOLDLWITHKEY_RE.search(code)):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned pre-fix commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/llvm/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


# Every replaced site the pre-fix ancestor carried, per owned file.
# The regression leg requires each marker in the ancestor blob (the
# defect existed there) while the working-tree legs require the
# total replacement (it is fixed). ``PINNED_COMMIT`` is pinned,
# never the moving ref, so the leg keeps failing on the pre-fix
# tree after this slice lands.
ANCESTOR_PARTIAL_MARKERS = {
    "MstgLlvmBenchSuite.hs": [
        "kernelCountB3 = Data.List.foldl'",
        "Data.List.foldl' (\\m k -> Map.insert",
        "meanOf xs = case Data.List.foldl'",
        "castCounts ll = Data.List.foldl'",
    ],
    "MstgLlvmMultiLink.hs": [
        "unionAgreeing what = Data.List.foldl'",
        "Map.foldlWithKey' insertOne",
    ],
    "MstgLlvmNofibHarness.hs": [
        "countCasts ll = Data.List.foldl'",
        "progCountB3 = Data.List.foldl'",
        "Data.List.foldl' (\\s p -> Set.insert",
        "appendB3 chunks = Data.List.foldl'",
        "meanB3 xs = case Data.List.foldl'",
        "geoMeanB3 rs = case Data.List.foldl'",
        "Data.List.foldl' addTotal (0, 0, 0) counts",
    ],
    "MstgToLlvmBitcode.hs": [
        "retarget done = foldr step ([], False) done",
        "Data.List.foldl' step (Set.empty, []) roots",
        "triage known items = foldr (collect known)",
    ],
    "PerfLlvmEmitB3Check.hs": [
        "BS.foldl' (\\acc w -> acc * 31",
        "minimum (map fst pairs)",
    ],
}

# The three already-total check binaries: no fold/partial site
# existed, so the ancestor carries none either (asserted below).
ALREADY_TOTAL = [
    "LlvmProtoCheck.hs",
    "MbLlvmTier3B3Check.hs",
    "MstgToLlvmBitcodeCheck.hs",
]


class MbW249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name, _ in OWNED:
            self.assertTrue(_safe_is_file(LLVM / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints",
                     "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name, mod in OWNED:
            text = (LLVM / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(mod) + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R1)."""
        hits: list[str] = []
        for name, _ in OWNED:
            hits.extend(_partial_hits(LLVM / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R2)."""
        bad: list[str] = []
        for name, _ in OWNED:
            bad.extend(_fold_hits(LLVM / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "MstgLlvmBenchSuite.hs": [
                "kernelCountB3 = goCount 0 kernels",
                "goIndex Map.empty kernels",
                "goMean (0, 0 :: Int) xs",
                "goCasts (0, 0, 0) (lines ll)",
            ],
            "MstgLlvmMultiLink.hs": [
                "unionAgreeing what members = goMembers",
                "goKeys (Right union) (Map.toList member)",
            ],
            "MstgLlvmNofibHarness.hs": [
                "progCountB3 = goCount 0 allPrograms",
                "goSet Set.empty allPrograms",
                "goIndex Map.empty allPrograms",
                "appendB3 chunks = goAppend id chunks",
                "case goMean (0, 0 :: Int) xs of",
                "case goGeo (0, 0 :: Int) rs of",
                "sumCastTriplesB3 acc [] = acc",
                "sumCastTriplesB3 (0, 0, 0) counts",
            ],
            "MstgToLlvmBitcode.hs": [
                "retarget done = goRetarget done [] False",
                "expandRecFree roots = reverse (snd (goVisit",
                "triage known items = goTriage items [] [] []",
            ],
            "PerfLlvmEmitB3Check.hs": [
                "checksumBytesB3 bytes = goChecksum 0 (BS.unpack bytes)",
                "bestPairB3 (p : rest) = goBest p rest",
                "pure (bestPairB3 pairs)",
            ],
        }
        for name, wanted in markers.items():
            text = (LLVM / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_pinned_base_carried_partials(self) -> None:
        """Regression pin: the base still names the replaced sites."""
        for name, markers in ANCESTOR_PARTIAL_MARKERS.items():
            blob = _ancestor_blob(name)
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, blob,
                                  "pinned base lost its fold site in "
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

    def test_regression_already_total_never_had_sites(self) -> None:
        """The three check binaries were already total, still are."""
        for name in ALREADY_TOTAL:
            lines = _code_lines(LLVM / name)
            with self.subTest(module=name):
                self.assertEqual(
                    _partial_hits_lines(lines, name)
                    + _fold_hits_lines(lines, name), [],
                    "unexpected fold/partial in " + name)
            base_lines = _code_lines_of_text(_ancestor_blob(name))
            with self.subTest(module=name, blob="ancestor"):
                self.assertEqual(
                    _partial_hits_lines(base_lines, name)
                    + _fold_hits_lines(base_lines, name), [],
                    "ancestor unexpectedly dirty for " + name)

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
            "o xs = Data.List.foldl' (+) 0 xs\n"
            "p xs = foldr (+) 0 xs\n"
            "q m = Map.foldlWithKey' f z m\n"
            "r bs = BS.foldl' (+) 0 bs\n"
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
        with self.subTest(token="foldr"):
            self.assertTrue(any(FOLDR_RE.search(code) for code in codes),
                            "scanner missed foldr")
        with self.subTest(token="foldlWithKey"):
            self.assertTrue(any(FOLDLWITHKEY_RE.search(code)
                                for code in codes),
                            "scanner missed foldlWithKey")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name, _ in OWNED:
            text = (LLVM / name).read_text(encoding="utf-8")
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


def _needs_lcrypto(modules: list[str]) -> bool:
    """True iff the link closure names ``MstgCasHasher``.

    The non-darwin ``-optl-lcrypto`` receipt exists only for probe
    binaries that actually link the CAS hasher; every other probe
    links without it.
    """
    return any("MstgCasHasher" in mod for mod in modules)


def _link_extra(modules: list[str], platform: str) -> list[str]:
    """Extra link flags for a probe link on ``platform``.

    ``-optl-lcrypto`` is appended if and only if the link runs off
    darwin and the module closure links ``MstgCasHasher``; every
    other combination links bare.
    """
    if platform != "darwin" and _needs_lcrypto(modules):
        return ["-optl-lcrypto"]
    return []


def _strict_object_compile(ghc: str, repair: list[str],
                           owned: list[tuple[str, str]], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir`` all stay inside the
    caller-owned shared objdir, so zero ``.hi``/``.o`` artifacts can
    land under ``native-hs/``. One shared ``objdir`` per compiler
    keeps the eight-module sweep fast: dependencies build once,
    then hit the cache (the probe links below reuse the same
    directory). Object files are named by module (``--make`` maps
    ``module Main`` to ``Main.o`` regardless of file stem), so the
    receipt checks the module object, not the file stem.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name, mod in owned:
        out = objdir / (mod + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/llvm/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir)]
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
    for base in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in base.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probes over the REAL total helpers. Each probe
# imports the owned module it exercises (the five ``module Main``
# units via ``import Main`` plus ``-main-is``; the two library
# modules directly) and pins byte-identical boundary behavior:
# census/index agreement, lookups, means, cast counts, checksum
# and best-pair goldens, plus fail-closed misses and seeds.
# Expected values are hand-computed, independent of the port.
PROBE_LIB_SRC = r"""module ProbeLib (main) where

import qualified Data.Map.Strict as Map
import MstgLlvmMultiLink (unionAgreeing)
import MstgToLlvmBitcode (InfoLayout (..), parseInfoLayout)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

refused :: Either String a -> Bool
refused (Left _) = True
refused (Right _) = False

main :: IO ()
main = do
  results <- sequence
    [ check "R1 unionAgreeing empty agree conflict"
        ( unionAgreeing "t" ([] :: [Map.Map String Int])
            == Right Map.empty
          && unionAgreeing "t" [ Map.fromList [("a", 1)]
                               , Map.fromList [("b", 2)] ]
            == Right (Map.fromList [("a", 1 :: Int), ("b", 2)])
          && unionAgreeing "t" [ Map.fromList [("a", 1)]
                               , Map.fromList [("a", 1)] ]
            == Right (Map.fromList [("a", 1 :: Int)]) )
    , check "P1 parseInfoLayout smoke"
        ( parseInfoLayout "fat-slot" == Right InfoFatSlot
          && parseInfoLayout "fat_slot" == Right InfoFatSlot
          && parseInfoLayout "got" == Right InfoGot )
    , check "N1 conflicts and layouts refused"
        ( refused (unionAgreeing "t" [ Map.fromList [("a", 1 :: Int)]
                                    , Map.fromList [("a", 2)] ])
          && refused (parseInfoLayout "tntc-free")
          && refused (parseInfoLayout "") )
    ]
  if and results then exitSuccess else exitFailure
"""

PROBE_BENCH_SRC = r"""module ProbeBench (main) where

import Main
  ( Kernel (..)
  , castCounts
  , kernelCountB3
  , kernelIndexB3
  , kernels
  , lookupKernelB3
  , meanOf
  )

import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  let stems = [kStem k | k <- kernels]
  results <- sequence
    [ check "R1 census and index agree"
        ( kernelCountB3 == 8
          && length kernels == kernelCountB3
          && Map.size kernelIndexB3 == length kernels )
    , check "P1 lookups and means"
        ( case lookupKernelB3 "fib" of
            Just k -> kBench k == "fib" && kVariant k == "default"
            Nothing -> False
          && all resolves stems
          && meanOf [1.0, 2.0, 3.0] == 2.0
          && castCounts "define i64 @f() {\n  %x = ptrtoint ptr %p to i64\n}\n"
            == (1, 0, 0) )
    , check "N1 misses and empties fail closed"
        ( case lookupKernelB3 "no-such-kernel" of
            Nothing -> True
            Just _ -> False
          && isNaN (meanOf [])
          && castCounts "" == (0, 0, 0)
          && castCounts "  %x = add i64 1, 2\n" == (0, 0, 0) )
    ]
  if and results then exitSuccess else exitFailure
  where
    resolves stem = case lookupKernelB3 stem of
      Just k -> kStem k == stem
      Nothing -> False
"""

PROBE_NOFIB_SRC = r"""module ProbeNofib (main) where

import Main
  ( allPrograms
  , appendB3
  , countCasts
  , geoMeanB3
  , lookupProgB3
  , meanB3
  , memberProgB3
  , pBench
  , progCountB3
  , progIndexB3
  , progNameSetB3
  , sumCastTriplesB3
  )

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

fixtureDis :: String
fixtureDis = unlines
  [ "define i64 @f() {"
  , "  %x = ptrtoint ptr %p to i64"
  , "  %y = inttoptr i64 %x to ptr"
  , "  %z = bitcast ptr %p to ptr"
  , "  ret i64 0"
  , "}"
  ]

main :: IO ()
main = do
  let names = [pBench p | p <- allPrograms]
  results <- sequence
    [ check "R1 census names append agree"
        ( progCountB3 == 12
          && length allPrograms == progCountB3
          && Set.size progNameSetB3 == 12
          && Map.size progIndexB3 == length allPrograms
          && appendB3 [[1], [2, 3]] == ([1, 2, 3] :: [Int])
          && appendB3 ([] :: [[Int]]) == [] )
    , check "P1 lookups means triples"
        ( case lookupProgB3 "rfib" of
            Just p -> pBench p == "rfib"
            Nothing -> False
          && all resolves names
          && memberProgB3 "rfib"
          && meanB3 [2.0, 4.0] == 3.0
          && geoMeanB3 [1.0, 4.0] == 2.0
          && sumCastTriplesB3 (0, 0, 0) [(1, 0, 1), (0, 2, 0)]
            == (1, 2, 1)
          && countCasts fixtureDis == (1, 1, 1) )
    , check "N1 misses empties fail closed"
        ( case lookupProgB3 "no-such-prog" of
            Nothing -> True
            Just _ -> False
          && not (memberProgB3 "no-such-prog")
          && isNaN (meanB3 [])
          && geoMeanB3 [] == 0
          && countCasts "" == (0, 0, 0) )
    ]
  if and results then exitSuccess else exitFailure
  where
    resolves name = case lookupProgB3 name of
      Just p -> pBench p == name
      Nothing -> False
"""

PROBE_PERF_SRC = r"""module ProbePerf (main) where

import Main (bestPairB3, checksumBytesB3)

import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  results <- sequence
    [ check "R1 checksum and best-pair goldens"
        ( checksumBytesB3 (BSC.pack "abc") == 96354
          && checksumBytesB3 (BSC.pack "") == 0
          && bestPairB3 [(3.0, 30.0), (1.0, 10.0), (2.0, 20.0)]
            == (1.0, 10.0) )
    , check "P1 best-pair orders and singletons"
        ( bestPairB3 [(1.0, 10.0), (2.0, 20.0), (3.0, 30.0)]
            == (1.0, 10.0)
          && bestPairB3 [(5.0, 6.0)] == (5.0, 6.0)
          && bestPairB3 [(2.0, 2.0), (1.0, 1.0)] == (1.0, 1.0) )
    , check "N1 empty best-pair takes bounded seed"
        ( bestPairB3 [] == (0, 0) )
    ]
  if and results then exitSuccess else exitFailure
"""

# (probe module, owned Main source | Nothing, probe source, legs)
PROBES = [
    ("ProbeLib", None, PROBE_LIB_SRC,
     ["R1 unionAgreeing empty agree conflict",
      "P1 parseInfoLayout smoke",
      "N1 conflicts and layouts refused"]),
    ("ProbeBench", "MstgLlvmBenchSuite.hs", PROBE_BENCH_SRC,
     ["R1 census and index agree",
      "P1 lookups and means",
      "N1 misses and empties fail closed"]),
    ("ProbeNofib", "MstgLlvmNofibHarness.hs", PROBE_NOFIB_SRC,
     ["R1 census names append agree",
      "P1 lookups means triples",
      "N1 misses empties fail closed"]),
    ("ProbePerf", "PerfLlvmEmitB3Check.hs", PROBE_PERF_SRC,
     ["R1 checksum and best-pair goldens",
      "P1 best-pair orders and singletons",
      "N1 empty best-pair takes bounded seed"]),
]


class MbW249Strict(unittest.TestCase):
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
        # One scratch dir for probe sources plus the two mandated
        # shared ``-outputdir`` closures (one per compiler).
        cls.tmp = Path(tempfile.mkdtemp(prefix="w249-06-llvm-batch2-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {
            "9.8.4": OBJDIR_984,
        }
        if cls.has914:
            cls.objdirs["9.14.1"] = OBJDIR_914
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = cls.objdirs[version]
            _strict_object_compile(ghc, repair, OWNED,
                                   objdir, "GHC-" + version)
        cls.probe_out: dict[str, dict[str, str]] = {}
        cls.probe_rc: dict[str, dict[str, int]] = {}
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = cls.objdirs[version]
            cls.probe_out[version] = {}
            cls.probe_rc[version] = {}
            for probe_mod, main_src, probe_src, _legs in PROBES:
                probe_dir = cls.tmp / (probe_mod.lower()
                                       + "-" + version.replace(".", ""))
                probe_dir.mkdir(parents=True, exist_ok=True)
                (probe_dir / (probe_mod + ".hs")).write_text(
                    probe_src, encoding="utf-8")
                targets = [str(probe_dir / (probe_mod + ".hs"))]
                modules = [probe_mod]
                if main_src is not None:
                    targets.append("native-hs/llvm/" + main_src)
                    modules.append("Main")
                out = probe_dir / (probe_mod.lower() + "-probe")
                cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                       *INCLUDE_DIRS, *targets,
                       "-outputdir", str(objdir),
                       "-hidir", str(objdir),
                       "-odir", str(objdir),
                       "-main-is", probe_mod + ".main",
                       *_link_extra(modules, sys.platform),
                       "-o", str(out)]
                proc = subprocess.run(cmd, cwd=str(ROOT),
                                      capture_output=True, text=True,
                                      timeout=BUILD_TIMEOUT)
                assert proc.returncode == 0, (
                    "probe build strict-clean failed for %s on GHC-%s:\n%s"
                    % (probe_mod, version, (proc.stderr or "")[-4000:]))
                run = subprocess.run([str(out)], cwd=str(ROOT),
                                     capture_output=True, text=True,
                                     timeout=RUN_TIMEOUT)
                cls.probe_out[version][probe_mod] = run.stdout or ""
                cls.probe_rc[version][probe_mod] = run.returncode
        cls.addClassCleanup(cls._cleanup)

    @classmethod
    def _cleanup(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)
        for objdir in cls.objdirs.values():
            shutil.rmtree(objdir, ignore_errors=True)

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
        self.assertTrue(_safe_is_dir(self.objdirs["9.8.4"]))

    def test_regression_strict_build_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self.assertIn("9.14.1", self.ghcs)
        self.assertTrue(_safe_is_dir(self.objdirs["9.14.1"]))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name, _ in OWNED:
            src = LLVM / name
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
        for probe_mod, _main_src, _probe_src, legs in PROBES:
            with self.subTest(probe=probe_mod, version=version):
                self.assertEqual(
                    self.probe_rc[version][probe_mod], 0,
                    "probe %s failed on GHC-%s:\n%s" % (
                        probe_mod, version,
                        self.probe_out[version][probe_mod][-4000:]))
                for leg in legs:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version][probe_mod])
                self.assertNotIn("FAIL ",
                                 self.probe_out[version][probe_mod])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")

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

    def test_negative_lcrypto_wiring(self) -> None:
        """Negative: ``-optl-lcrypto`` fires iff CAS links off darwin."""
        own = [mod for _, mod in OWNED]
        self.assertFalse(_needs_lcrypto(own),
                         "no owned probe links MstgCasHasher")
        self.assertTrue(_needs_lcrypto(["MstgCasHasher", "Foo"]))
        self.assertFalse(_needs_lcrypto([]))
        # Our probes link bare on every platform ...
        self.assertEqual(_link_extra(own, sys.platform), [])
        self.assertEqual(_link_extra(own, "darwin"), [])
        self.assertEqual(_link_extra(own, "linux"), [])
        # ... while a CAS-linking probe off darwin takes the receipt.
        self.assertEqual(_link_extra(["MstgCasHasher"], "linux"),
                         ["-optl-lcrypto"])
        self.assertEqual(_link_extra(["MstgCasHasher"], "darwin"), [])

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

