# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 220 ARM32 totality audit (Goal 0037).

Owned scope (exactly these six files, nothing else)::

    native-hs/codegen/Arm32CmmAst.hs
    native-hs/codegen/Arm32CodeGen.hs
    native-hs/codegen/Arm32CodeGenCall.hs
    native-hs/codegen/Arm32DirectCodegenCheck.hs
    native-hs/codegen/Arm32ElfRelocLoader.hs
    native-hs/codegen/Arm32ElfSimRunner.hs

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) and
zero bare/lazy ``foldl`` across all six modules. Every strict left
fold uses the version-compatible spelling
``import qualified Data.List (foldl')`` plus ``Data.List.foldl'`` at
the use site (GHC 9.8.4 has no Prelude ``foldl'``; GHC 9.14 does, so
the qualified spelling is the only one that typechecks ``-Werror``
clean on both).

* regression: the pre-fix text carried five lazy ``foldl`` sites
  (``Arm32DirectCodegenCheck`` x1, ``Arm32ElfSimRunner`` x4).
  The static legs below fail on that text (lazy ``foldl`` present,
  qualified ``foldl'`` counts wrong) and pin the consequence:
  all six modules typecheck ``-fno-code`` under the exact strict set
  on both GHC 9.8 and GHC 9.14, with zero ``.hi``/``.o`` artefacts
  under ``native-hs/``.
* positive (+): valid boundary inputs across the repaired path --
  ``widthBytes`` for every ``Width``, AAPCS ``assignArgs`` layouts
  (int pair, 64-bit pair, hard/soft float), the ``R_ARM_ABS32``
  link patch golden, ``parseDynB3`` tag/value decoding, the
  chunk-accumulator round-trip, and the ``findSegB3`` in-range hit.
* negative (-): malformed inputs fail closed deterministically --
  truncated/bad-magic objects refuse in ``parseElf32Object``,
  unsupported relocation numbers and out-of-range symbol indexes
  refuse in ``linkObject``, empty images and non-positive heaps
  refuse in ``loadAndRun``, and out-of-range ``findSegB3`` probes
  refuse. Exit code 0, zero exceptions.

Live legs compile probes (written to a tempdir, never committed)
with the strict set and ``-outputdir`` inside the tempdir, then run
them and require every marker. Zero ``.hi``/``.o`` files may remain
under ``native-hs/``.

Environment note: every GHC family present is exercised. A compiler
whose bundled ``gcc`` lookup is broken in the current environment
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable.
"""

from __future__ import annotations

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
    CODEGEN / "Arm32CmmAst.hs",
    CODEGEN / "Arm32CodeGen.hs",
    CODEGEN / "Arm32CodeGenCall.hs",
    CODEGEN / "Arm32DirectCodegenCheck.hs",
    CODEGEN / "Arm32ElfRelocLoader.hs",
    CODEGEN / "Arm32ElfSimRunner.hs",
]

OWNED_NAMES = {
    "Arm32CmmAst.hs": "Arm32CmmAst",
    "Arm32CodeGen.hs": "Arm32CodeGen",
    "Arm32CodeGenCall.hs": "Arm32CodeGenCall",
    "Arm32DirectCodegenCheck.hs": "Main",
    "Arm32ElfRelocLoader.hs": "Arm32ElfRelocLoader",
    "Arm32ElfSimRunner.hs": "Arm32ElfSimRunner",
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
# sibling imports (MSTG carriers in mstg/, JSTG carriers in jstg/,
# ELF writers in codegen/).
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

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

# Expected qualified strict-fold use sites per module after the fix.
EXPECTED_QUALIFIED_FOLDS = {
    "Arm32CmmAst.hs": 0,
    "Arm32CodeGen.hs": 0,
    "Arm32CodeGenCall.hs": 0,
    "Arm32DirectCodegenCheck.hs": 1,
    "Arm32ElfRelocLoader.hs": 0,
    "Arm32ElfSimRunner.hs": 4,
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
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Unqualified strict fold (import lines excluded by callers). The
# ``.``/``:`` lookbehind admits ``Data.List.foldl'``.
BARE_FOLDL_PRIME_RE = re.compile(r"(?<![\w'.:])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or word char, and not
# preceded by ``.``/``:``/word char (admits ``Data.List.foldl'``).
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
QUALIFIED_FOLDL_RE = re.compile(r"Data\.List\.foldl'")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class UnifiedW220Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All six audited modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[path.name])
                             + r"\s*\(")

    def test_regression_no_lazy_foldl(self) -> None:
        """Regression: zero lazy ``foldl`` across the six modules.

        The pre-fix text carried five lazy sites (one in
        ``Arm32DirectCodegenCheck``, four in ``Arm32ElfSimRunner``);
        this leg fails there and passes only after the strict port.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: lazy foldl: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "lazy foldl survivors: %r" % (bad,))

    def test_regression_qualified_foldl_spelling(self) -> None:
        """Regression: strict folds use the 9.8/9.14-compatible spelling.

        Every ``foldl'`` use is ``Data.List.foldl'`` with
        ``import qualified Data.List (foldl')`` in the same module;
        no bare ``foldl'`` token remains. Modules without folds carry
        no fold tokens at all (so no unused-import ``-Werror`` risk).
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            uses = len(QUALIFIED_FOLDL_RE.findall(text))
            self.assertEqual(
                uses, EXPECTED_QUALIFIED_FOLDS[path.name],
                "qualified fold count drift in %s: want %d, have %d"
                % (path.name, EXPECTED_QUALIFIED_FOLDS[path.name], uses))
            if uses:
                self.assertIn("import qualified Data.List (foldl')", text,
                              "qualified foldl' import missing in " + path.name)
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if BARE_FOLDL_PRIME_RE.search(code):
                    bad.append("%s:%d: bare foldl': %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "bare foldl' survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls across the six modules."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every fallible module carries refusal evidence.

        ``Arm32CmmAst`` is the deliberate exception: a pure total ADT
        with no failure channel by construction (no ``Either``/``Maybe``
        anywhere), so totality there is proved by exhaustive matches
        instead -- pinned by the ``-Wincomplete-uni-patterns``
        strict-typecheck legs -- plus the total predicates below.
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            if path.name == "Arm32CmmAst.hs":
                self.assertNotIn("Either", text,
                                 "pure ADT grew a failure channel")
                self.assertNotIn("Maybe", text,
                                 "pure ADT grew a failure channel")
                for predicate in ("widthBytes", "isFloatWidth", "isIntWidth"):
                    self.assertIn(predicate, text,
                                  "total predicate missing: " + predicate)
                continue
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + path.name)


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    # job-1646: exists() raises PermissionError when a candidate's parent
    # dir is unreadable; fail closed to the next candidate.
    try:
        if pinned and Path(pinned).exists():
            cands.append(pinned)
    except OSError:
        pass
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    pinned984 = os.environ.get("PINNED_GHC_984")
    try:
        if pinned984 and Path(pinned984).exists():
            cands.append(pinned984)
    except OSError:
        pass
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if probe.is_file():
                cands.append(str(probe))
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
    workdir = Path(tempfile.mkdtemp(prefix="w220-ghc-canary-"))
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


def _crypto_ld() -> list[str]:
    # Mirrors the CAS link rule (empty on Darwin, -optl-lcrypto on Linux):
    # harmless under -fno-code, required when a probe links.
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


class UnifiedW220Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w220-codegen-total-"))
        cls.before = _native_artifacts()

    def test_positive_strict_typecheck_all_families(self) -> None:
        """Positive: all six modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The pre-fix lazy-``foldl`` text is gone, so the module that
        GHC 9.8 is strictest about (no Prelude ``foldl'`` there)
        compiles under the strict set on GHC 9.8."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, OWNED,
                          self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same spelling compiles under
        the strict set on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, OWNED,
                          self.tmp / "strict914-obj", "GHC-9.14")

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Repo-import probe over the real repaired modules. ``Arm32CmmAst``,
# ``Arm32CodeGenCall``, ``Arm32ElfRelocLoader`` and ``Arm32ElfSimRunner``
# depend on boot packages only, so the probe links them directly and
# pins total behaviour: valid inputs hit hand-computed goldens
# (positive), corrupt inputs refuse as ``Left`` with exit code 0
# (negative). (``Arm32CodeGen`` and ``Arm32DirectCodegenCheck`` are
# covered by the strict-typecheck legs above; the latter is itself a
# ``Main`` module and cannot be linked into a probe binary.)
PROBE_REPO_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.Word (Word8, Word32)

import Arm32CmmAst
import Arm32CodeGenCall
import Arm32Config (FloatMode (..))
import Arm32ElfRelocLoader
import Arm32ElfSimRunner
import Arm32Regs (DReg (..), Gpr (..), SReg (..))

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

-- Minimal one-section object: 4 zero bytes, no symbols, one
-- @R_ARM_ABS32@ relocation at offset 0 against the undefined symbol
-- (value 0). Loaded at 0x1000 the site word patches to exactly 0.
tinyAbs32 :: ParsedObject
tinyAbs32 =
  ParsedObject
    [ElfSection 0 "" 1 0 0 ([0, 0, 0, 0] :: [Word8]) 0 0]
    []
    [ElfRel 0 0 0 2]

tinyBadReloc :: ParsedObject
tinyBadReloc =
  ParsedObject
    [ElfSection 0 "" 1 0 0 ([0, 0, 0, 0] :: [Word8]) 0 0]
    []
    [ElfRel 0 0 0 1]

tinyBadSym :: ParsedObject
tinyBadSym =
  ParsedObject
    [ElfSection 0 "" 1 0 0 ([0, 0, 0, 0] :: [Word8]) 0 0]
    []
    [ElfRel 0 0 5 2]

noExt :: String -> Maybe Word32
noExt = const Nothing

dynBytes :: B.ByteString
dynBytes = B.pack [17, 0, 0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

main :: IO ()
main = do
  check "width-w8" (widthBytes W8 == 1)
  check "width-w16" (widthBytes W16 == 2)
  check "width-w32" (widthBytes W32 == 4)
  check "width-w64" (widthBytes W64 == 8)
  check "width-f32" (widthBytes F32 == 4)
  check "width-f64" (widthBytes F64 == 8)
  check "assign-intpair"
    (assignArgs FPHard [AInt, AInt] == [InGpr (Gpr 0), InGpr (Gpr 1)])
  check "assign-longpair"
    (assignArgs FPHard [ALong] == [InGprPair (Gpr 0) (Gpr 1)])
  check "assign-hardfloat"
    (assignArgs FPHard [AFloat] == [InS (SReg 0)])
  check "assign-harddouble"
    (assignArgs FPHard [ADouble] == [InD (DReg 0)])
  check "assign-softfloat"
    (assignArgs FPSoft [AFloat] == [InGpr (Gpr 0)])
  check "assign-tailjump-shape"
    (length (genTailJump True "tgt") == 1
      && length (genTailJump False "tgt") == 3
      && genTailJump True "tgt" /= genTailJump False "tgt")
  check "link-abs32"
    (linkObject tinyAbs32 [(0, 0x1000)] noExt noExt
      == Right ([AppliedPatch 0 0 0], []))
  check "dyn-parse"
    (parseDynB3 dynBytes 0 16 == Right [(17, 4096)])
  check "chunks-roundtrip"
    (concatChunksB3 (snocChunkB3 (snocChunkB3 emptyChunksB3 (B.pack [1, 2])) (B.pack [3]))
      == B.pack [1, 2, 3])
  check "findsegb3-hit"
    (findSegB3 (segIndexB3 [Seg 0x1000 0x2000 True False True]) segR 0x1000 4
      == Right ())
  check "refuse-elf-truncated" (isLeft (parseElf32Object ([0] :: [Word8])))
  check "refuse-elf-magic" (isLeft (parseElf32Object (replicate 52 0)))
  check "refuse-reloc-type" (isLeft (linkObject tinyBadReloc [(0, 0x1000)] noExt noExt))
  check "refuse-unresolved-sym" (isLeft (linkObject tinyBadSym [(0, 0x1000)] noExt noExt))
  check "refuse-sim-empty" (isLeft (loadAndRun B.empty 0x10000 1024))
  check "refuse-sim-heap0" (isLeft (loadAndRun B.empty 0x10000 0))
  check "refuse-segw"
    (isLeft (findSegB3 (segIndexB3 [Seg 0x1000 0x2000 True False True]) segW 0x1000 4))
"""

EXPECTED_POSITIVE_LINES = [
    "width-w8=OK",
    "width-w16=OK",
    "width-w32=OK",
    "width-w64=OK",
    "width-f32=OK",
    "width-f64=OK",
    "assign-intpair=OK",
    "assign-longpair=OK",
    "assign-hardfloat=OK",
    "assign-harddouble=OK",
    "assign-softfloat=OK",
    "assign-tailjump-shape=OK",
    "link-abs32=OK",
    "dyn-parse=OK",
    "chunks-roundtrip=OK",
    "findsegb3-hit=OK",
]

EXPECTED_NEGATIVE_LINES = [
    "refuse-elf-truncated=OK",
    "refuse-elf-magic=OK",
    "refuse-reloc-type=OK",
    "refuse-unresolved-sym=OK",
    "refuse-sim-empty=OK",
    "refuse-sim-heap0=OK",
    "refuse-segw=OK",
]


def _build_and_run(testcase: unittest.TestCase, ghc: str, repair: list[str],
                   tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    objdir = tmp / ("obj-" + name)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = ([ghc, "--make", *STRICT_FLAGS, *repair,
            "-outputdir", str(objdir)]
           + INCLUDE_DIRS + STRICT_PACKAGES + _crypto_ld()
           + [str(probe), "-o", str(binary)])
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=590, cwd=str(ROOT))
    testcase.assertEqual(
        proc.returncode, 0,
        "probe %s failed to build strict-clean:\n%s"
        % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:]))
    run = subprocess.run([str(binary)], stdout=subprocess.PIPE,
                         stderr=subprocess.PIPE, timeout=120)
    testcase.assertEqual(
        run.returncode, 0,
        "probe %s exited %d (exception, not a refusal):\n%s"
        % (name, run.returncode,
           run.stderr.decode("utf-8", errors="replace")[-2000:]))
    return run.stdout.decode("utf-8", errors="replace").splitlines()


class UnifiedW220Probes(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe legs deferred")
        if "9.14" in cls.families:
            cls.ghc, cls.repair = cls.families["9.14"]
        else:
            family = sorted(cls.families)[0]
            cls.ghc, cls.repair = cls.families[family]
        cls.tmp = Path(tempfile.mkdtemp(prefix="w220-codegen-probe-"))
        cls.before = _native_artifacts()

    def test_positive_repo_goldens(self) -> None:
        """Positive: the real repaired modules hit every hand-computed
        golden (widths, AAPCS layouts, ABS32 patch, dyn parse, chunks,
        segment hit)."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W220Repo", PROBE_REPO_HS)
        for want in EXPECTED_POSITIVE_LINES:
            self.assertIn(want, lines, "missing golden: " + want)

    def test_negative_repo_refusals(self) -> None:
        """Negative: corrupt inputs refuse as ``Left`` with exit code 0
        -- no exceptions, no silent miscompilation."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W220Refuse", PROBE_REPO_HS)
        for want in EXPECTED_NEGATIVE_LINES:
            self.assertIn(want, lines, "missing refusal golden: " + want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    unittest.main()
