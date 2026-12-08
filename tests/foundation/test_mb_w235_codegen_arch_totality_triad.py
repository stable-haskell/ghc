# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 235 arch-codegen totality audit (Goal 0005).

Owned scope (exactly these seven modules, nothing else)::

    native-hs/codegen/Arm64MstgCodegen.hs
    native-hs/codegen/MstgToArm64Atoms.hs
    native-hs/codegen/MstgToX86_64Atoms.hs
    native-hs/codegen/Ppc64BinaryEncode.hs
    native-hs/codegen/Ppc64Elf64Writer.hs
    native-hs/codegen/S390xBinaryEncode.hs
    native-hs/codegen/S390xNcgCheck.hs
    tests/foundation/test_mb_w235_codegen_arch_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``)
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``) across all seven
owned modules. The pre-fix tree (ancestor ``6a30cb2fc``) carried 27
qualified strict-fold use sites (5 in ``MstgToArm64Atoms``, 9 in
``MstgToX86_64Atoms``, 1 in ``Ppc64BinaryEncode``, 12 in
``Ppc64Elf64Writer``) plus 4 qualified imports; every site now uses a
total explicit strict recursion (complete ``[]`` / ``(:)`` patterns
with a ``seq``-forced accumulator) with byte-identical outputs.
``Arm64MstgCodegen``, ``S390xBinaryEncode`` and ``S390xNcgCheck``
needed no edit (audit verdict: zero real partial/fold tokens; the
remaining hits are comments, string literals and oracle names such as
``regression-fib-head``).

* regression: the pre-fix ancestor ``6a30cb2fc`` names
  ``Data.List.foldl'`` (27 use sites, verified live via
  ``git show``); the static legs below fail on that text and pin the
  byte-level consequence: all seven modules compile to object code
  under the exact strict set on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``bpermdRef`` /
  ``strTabIndexB3`` goldens, the sibcall/table refusal-table
  acceptances and one ``emitPpc64Obj`` / ``verifyPpc64Obj`` round
  trip driving the replaced writer walks end to end.
* negative (-): malformed inputs fail closed deterministically --
  ``checkSibcallRange`` refuses misaligned and out-of-range
  displacements, ``checkSibcallToc`` refuses cross-domain edges
  without a stub, ``checkTailFrameEmpty`` refuses a live frame, and
  zero ``.hi``/``.o`` artifacts remain under ``native-hs/``.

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
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "Arm64MstgCodegen.hs",
    "MstgToArm64Atoms.hs",
    "MstgToX86_64Atoms.hs",
    "Ppc64BinaryEncode.hs",
    "Ppc64Elf64Writer.hs",
    "S390xBinaryEncode.hs",
    "S390xNcgCheck.hs",
]

OWNED_NAMES = {
    "Arm64MstgCodegen.hs": "Arm64MstgCodegen",
    "MstgToArm64Atoms.hs": "MstgToArm64Atoms",
    "MstgToX86_64Atoms.hs": "MstgToX86_64Atoms",
    "Ppc64BinaryEncode.hs": "Ppc64BinaryEncode",
    "Ppc64Elf64Writer.hs": "Ppc64Elf64Writer",
    "S390xBinaryEncode.hs": "S390xBinaryEncode",
    "S390xNcgCheck.hs": "Main",
}

# Pre-fix ancestor pinned by the task statement. The regression leg
# asserts it carries the 27 qualified-fold use sites this slice
# removes (5 + 9 + 1 + 12 across the four edited writer/atom
# modules).
ANCESTOR = "6a30cb2fc"
ANCESTOR_FOLD_SITES = {
    "native-hs/codegen/MstgToArm64Atoms.hs": 5,
    "native-hs/codegen/MstgToX86_64Atoms.hs": 9,
    "native-hs/codegen/Ppc64BinaryEncode.hs": 1,
    "native-hs/codegen/Ppc64Elf64Writer.hs": 12,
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
# sibling imports (MstgAst/MstgBridge/MstgOpt in mstg/, JSTG carriers
# in jstg/, encoders in codegen/).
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
    "R3 bpermdRef matches old fold goldens",
    "R3 strTabIndexB3 matches old fold goldens",
    "P1 sibcall and frame checks accept valid inputs",
    "P2 writer round trip emits and verifies",
    "N2 sibcall range and TOC refused",
    "N2 live frame refused",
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
    # NOTE: ``reads`` is deliberately absent: ``Numeric.reads`` never
    # throws (it returns ``[]`` on failure) and both owned uses case
    # it completely with a fail-closed ``refuse`` fallback, so it is
    # total. Bare ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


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
        if code.strip().startswith("import "):
            # Total Data.List imports (sortBy/elemIndex) are
            # fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW235Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All seven audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((CODEGEN / name).is_file(), "missing owned module: " + name)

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
            text = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``6a30cb2fc`` carried ``import qualified
        Data.List (foldl')`` plus 27 ``Data.List.foldl'`` use sites
        across the four edited modules; this leg fails there and
        passes only after the strict-recursion port. Total
        ``Data.List`` imports (``sortBy``/``elemIndex``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(CODEGEN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CODEGEN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``6a30cb2fc`` as the pre-fix tree: 27 qualified
        ``Data.List.foldl'`` use sites across the four edited modules.
        Fails if the pin drifts or the ancestor is unreachable.
        """
        for rel, want in ANCESTOR_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "Data.List.foldl'" in line)
            self.assertEqual(got, want,
                             "ancestor fold drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "MstgToArm64Atoms.hs": [
                "emitWordList a [] = a",
                "storeAll a (pr : rest)",
                "loadAll a (pr : rest)",
                "spillAll a (pr : rest)",
                "storeFields :: Asm -> Int -> Asm",
                "a' `seq` storeAll a' rest",
            ],
            "MstgToX86_64Atoms.hs": [
                "loadAllRegs a (pr : rest)",
                "storeAllStack :: AsmX -> Int -> AsmX",
                "loadAllA a (pr : rest)",
                "storeAllS :: AsmX -> Int -> AsmX",
                "loadLanes a ((i, r) : rest)",
                "storeAll a (pr : rest)",
                "loadAll a (pr : rest)",
                "spillAll a (pr : rest)",
                "storeFields :: AsmX -> Int -> AsmX",
            ],
            "Ppc64BinaryEncode.hs": [
                "goBits acc k",
                "| k > 63 = acc",
                "acc' `seq` goBits acc' (k + 1)",
            ],
            "Ppc64Elf64Writer.hs": [
                "goInsert acc (n : rest)",
                "goEnc fname start acc (e : rest)",
                "goSteps acc (r : rest)",
                "goPatch acc (s : rest)",
                "goApply acc (r : rest)",
            ],
        }
        for name, wanted in markers.items():
            text = (CODEGEN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
        if _code_of(raw).strip()
    ]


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
    workdir = Path(tempfile.mkdtemp(prefix="w235-ghc-canary-"))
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
               *INCLUDE_DIRS, "-c", "native-hs/codegen/" + name,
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


# Self-contained probe over the REAL repaired helpers: the executable
# bit-permute reference and the .strtab index both previously folded
# with the bare qualified spelling, plus the sibcall/table refusal
# gates and one emit/verify writer round trip driving the replaced
# link walks end to end. Goldens are hand-computed, independent of
# the fold implementation the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Ppc64BinaryEncode as E
import qualified Ppc64Elf64Writer as W
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight _ = False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 bpermdRef matches old fold goldens"
        (E.bpermdRef 0xFFFFFFFFFFFFFFFF 0 == 0xFFFFFFFFFFFFFFFF
          && E.bpermdRef 0 0 == 0
          && E.bpermdRef 1 0 == 0xFFFFFFFFFFFFFFFF
          && E.bpermdRef 0xAAAAAAAAAAAAAAAA 0 == 0
          && E.bpermdRef 0x8000000000000000 0x3F3F3F3F3F3F3F3F
               == 0xFFFFFFFFFFFFFFFF
          && E.bpermdRef 0x7FFFFFFFFFFFFFFF 0x3F3F3F3F3F3F3F3F == 0)
    , check "R3 strTabIndexB3 matches old fold goldens"
        (W.strTabIndexB3 [] == Map.empty
          && W.strTabIndexB3 ["a", "b", "a"]
               == Map.fromList [("a", 1), ("b", 3)]
          && W.strTabIndexB3 ["aa", "b"]
               == Map.fromList [("aa", 1), ("b", 4)])
    , check "P1 sibcall and frame checks accept valid inputs"
        (isRight (E.checkSibcallRange 0 0)
          && isRight (E.checkSibcallRange 0 4)
          && isRight (E.checkSibcallToc 0 0 True False)
          && isRight (E.checkSibcallToc 0 8 False True)
          && isRight (E.checkTailFrameEmpty 16 16))
    , check "P2 writer round trip emits and verifies"
        (case W.emitPpc64Obj [("f", [E.POR E.r3 E.r3 E.r3])] [] [] of
           Left _ -> False
           Right bytes ->
             B.length bytes >= 64 && isRight (W.verifyPpc64Obj bytes))
    , check "N2 sibcall range and TOC refused"
        (isLeft (E.checkSibcallRange 0 1)
          && isLeft (E.checkSibcallRange 0 33554432)
          && isLeft (E.checkSibcallToc 0 0 False False)
          && isLeft (E.checkSibcallToc 0 8 False False)
          && isLeft (E.checkSibcallToc 99 0 True False))
    , check "N2 live frame refused"
        (isLeft (E.checkTailFrameEmpty 16 24)
          && isLeft (W.verifyPpc64Obj (B.pack [0, 1, 2])))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW235Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w235-codegen-arch-total-"))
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
            out = probe_dir / "w235-probe"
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
        """Positive: all seven modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.14."""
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
