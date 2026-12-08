# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 224 AArch64 checks totality audit (Goal 0037).

Owned scope (exactly these ten files, nothing else)::

    native-hs/codegen/AArch64NcgAbiCheck.hs
    native-hs/codegen/AArch64NcgFrameCheck.hs
    native-hs/codegen/AArch64NcgMovOpt.hs
    native-hs/codegen/AArch64NcgPeephole.hs
    native-hs/codegen/AArch64NcgSlice4Check.hs
    native-hs/codegen/AArch64NcgSlice5Check.hs
    native-hs/codegen/AArch64NcgSlice6Check.hs
    native-hs/codegen/AArch64NcgSlice8Check.hs
    native-hs/codegen/AArch64NcgSlice10Check.hs
    native-hs/codegen/AArch64NcgSlice11Check.hs

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) and
zero ``foldl``/``foldl'`` tokens of any spelling across all ten
modules. The pre-fix ``AArch64NcgMovOpt`` carried
``import qualified Data.List (foldl')`` plus one ``Data.List.foldl'``
use site in ``decodeMovU64``; the fix replaces it with a total
accumulator-passing recursion (``goStrict``) that forces the
accumulator at every step, so the strictness guarantee (no thunk
build-up on attacker-fed word runs) is preserved without any
``Data.List`` dependency. Every other owned module already used only
total recursion, pattern matching, and bounded ``ByteString`` indexing.

* regression: the pre-fix text carried the qualified ``foldl'``
  import plus its use site. The static legs below fail on that text
  (``foldl'``/``Data.List`` present) and pin the consequence: all ten
  modules typecheck ``-fno-code`` under the exact strict set on both
  GHC 9.8 and GHC 9.14, with zero ``.hi``/``.o`` artefacts under
  ``native-hs/``.
* positive (+): valid boundary inputs across the repaired path --
  ``movU64Words``/``movU64WordCount`` goldens and agreement,
  ``decodeMovU64`` round-trips, the peephole mixed-stream fusion and
  ``peepholeSavings``, plus full execution of all eight owned
  ``*Check`` suites (each prints ``P/T checks passed`` and exits 0).
* negative (-): malformed inputs fail closed deterministically --
  empty/leading-``MOVK``/second-``MOVZ``/register-change decodes
  refuse, non-fusable peephole pairs refuse, and every owned
  ``*Check`` suite's own ``neg-`` refusal vectors hold (a green suite
  run proves them). Exit code 0, zero exceptions.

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
    CODEGEN / "AArch64NcgAbiCheck.hs",
    CODEGEN / "AArch64NcgFrameCheck.hs",
    CODEGEN / "AArch64NcgMovOpt.hs",
    CODEGEN / "AArch64NcgPeephole.hs",
    CODEGEN / "AArch64NcgSlice4Check.hs",
    CODEGEN / "AArch64NcgSlice5Check.hs",
    CODEGEN / "AArch64NcgSlice6Check.hs",
    CODEGEN / "AArch64NcgSlice8Check.hs",
    CODEGEN / "AArch64NcgSlice10Check.hs",
    CODEGEN / "AArch64NcgSlice11Check.hs",
]

OWNED_NAMES = {
    "AArch64NcgAbiCheck.hs": "Main",
    "AArch64NcgFrameCheck.hs": "Main",
    "AArch64NcgMovOpt.hs": "AArch64NcgMovOpt",
    "AArch64NcgPeephole.hs": "AArch64NcgPeephole",
    "AArch64NcgSlice4Check.hs": "Main",
    "AArch64NcgSlice5Check.hs": "Main",
    "AArch64NcgSlice6Check.hs": "Main",
    "AArch64NcgSlice8Check.hs": "Main",
    "AArch64NcgSlice10Check.hs": "Main",
    "AArch64NcgSlice11Check.hs": "Main",
}

# Check mains executed live by the positive leg (module stem -> argv).
CHECK_MAINS = [
    "AArch64NcgAbiCheck",
    "AArch64NcgFrameCheck",
    "AArch64NcgSlice4Check",
    "AArch64NcgSlice5Check",
    "AArch64NcgSlice6Check",
    "AArch64NcgSlice8Check",
    "AArch64NcgSlice10Check",
    "AArch64NcgSlice11Check",
]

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
# sibling imports (codegen carriers only for this slice).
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
# Any strict-fold token, bare or qualified: post-fix text carries none
# (the decoder uses total explicit recursion instead).
FOLDL_PRIME_RE = re.compile(r"foldl'")
# Lazy fold: ``foldl`` not followed by ``'`` or word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
# Any Data.List dependency (the fix removes the only one).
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


class UnifiedW224Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All ten audited modules exist at their owned paths."""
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

    def test_regression_no_foldl_family(self) -> None:
        """Regression: zero ``foldl``/``foldl'`` tokens of any spelling.

        The pre-fix ``AArch64NcgMovOpt`` carried one qualified
        ``Data.List.foldl'`` use site; this leg fails there and passes
        only after the total-recursion port.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: fold survivor: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_data_list_dependency(self) -> None:
        """Regression: no owned module depends on ``Data.List``.

        The pre-fix ``import qualified Data.List (foldl')`` fails this
        leg; the repaired text needs no list utility imports at all.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if DATA_LIST_RE.search(code):
                    bad.append("%s:%d: Data.List survivor: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "Data.List survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls across the ten modules."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_total_decoder_shape(self) -> None:
        """Regression: the strict decoder keeps its total recursive shape.

        Pins the replacement behind the ``foldl'`` removal: a forced
        accumulator recursion (``goStrict``) with the same refusal
        strings, so a future edit cannot silently reintroduce a lazy
        fold or drop a refusal arm.
        """
        text = (CODEGEN / "AArch64NcgMovOpt.hs").read_text(encoding="utf-8")
        for marker in ("goStrict", "`seq` goStrict",
                       "movopt: sequence must start with MOVZ",
                       "movopt: destination register changed mid-sequence",
                       "movopt: second MOVZ would clobber earlier half-words"):
            self.assertIn(marker, text, "decoder shape marker missing: " + marker)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every owned module carries refusal evidence."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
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
    workdir = Path(tempfile.mkdtemp(prefix="w224-ghc-canary-"))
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
        cmd = [ghc, "--make", "-fno-code", "-v0", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


class UnifiedW224Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w224-checks-total-"))
        cls.before = _native_artifacts()

    def test_positive_strict_typecheck_all_families(self) -> None:
        """Positive: all ten modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The pre-fix ``Data.List.foldl'`` text is gone, so the module
        GHC 9.8 is strictest about compiles under the strict set on
        GHC 9.8."""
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


# Repo-import probe over the real repaired modules. ``AArch64NcgMovOpt``
# and ``AArch64NcgPeephole`` depend on boot packages only, so the probe
# links them directly and pins total behaviour: valid inputs hit
# hand-computed goldens (positive), corrupt inputs refuse as ``Left``
# with exit code 0 (negative). (The eight ``*Check`` mains are covered
# by the strict-typecheck legs above plus live full-suite execution in
# ``UnifiedW224Suites`` below; they are ``Main`` modules and cannot be
# linked into a probe binary.)
PROBE_REPO_HS = r"""module Main (main) where

import Data.Either (isLeft)
import Data.Word (Word64)

import AArch64NcgMovOpt
import AArch64NcgPeephole

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

sweepVals :: [Word64]
sweepVals =
  [ 0x0
  , 0x1
  , 0xFF
  , 0xFFFF
  , 0x10000
  , 0xFFFFFF
  , 0xFFFFFFFF
  , 0x100000000
  , 0x100000001
  , 0x0100000000000001
  , 0x123456789ABCDEF0
  , 0xFFFFFFFFFFFFFFFF
  ]

main :: IO ()
main = do
  check "mov-movz-zero" (movU64Words 0 0x0 == [0xD2800000])
  check "mov-movz-one" (movU64Words 0 0x1 == [0xD2800020])
  check "mov-twohalf" (movU64Words 0 0xFFFFFFFF == [0xD29FFFE0, 0xF2BFFFE0])
  check "mov-dense"
    (movU64Words 0 0x123456789ABCDEF0
      == [0xD29BDE00, 0xF2B35780, 0xF2CACF00, 0xF2E24680])
  check "mov-count-agrees"
    (all (\v -> movU64WordCount v == length (movU64Words 3 v)) sweepVals)
  check "mov-strict-improvement"
    (length (movU64Words 0 0x1) < length (legacyMovU64Words 0 0x1))
  check "mov-decode-new"
    (all (\v -> decodeMovU64 (movU64Words 7 v) == Right v) sweepVals)
  check "mov-decode-legacy"
    (all (\v -> decodeMovU64 (legacyMovU64Words 7 v) == Right v)
      [0x0, 0x1, 0xFFFFFFFF, 0x123456789ABCDEF0, 0xFFFFFFFFFFFFFFFF])
  check "peephole-mixed"
    (peepholeWords [0xF9000BE0, 0xF9000FE1, 0xAA0003E0, 0xF100013F, 0x54000000, 0xF94013E2, 0xF94017E3]
      == [0xA90107E0, 0xB4000009, 0xA9420FE2])
  check "peephole-savings"
    (peepholeSavings [0xF9000BE0, 0xF9000FE1, 0xAA0003E0, 0xF100013F, 0x54000000, 0xF94013E2, 0xF94017E3] == 4)
  check "peephole-idempotent"
    (peepholeWords (peepholeWords [0xF9000BE0, 0xF9000FE1]) == peepholeWords [0xF9000BE0, 0xF9000FE1])
  check "refuse-decode-empty" (isLeft (decodeMovU64 []))
  check "refuse-leading-movk" (isLeft (decodeMovU64 [0xF2A00020]))
  check "refuse-second-movz" (isLeft (decodeMovU64 [0xD2800020, 0xD2A00020]))
  check "refuse-rd-change" (isLeft (decodeMovU64 [0xD2800020, 0xF2A00021]))
  check "refuse-fuse-linked"
    (isLeft (fuseCmpZeroBranch 0xF100013F 0x54000180))
  check "refuse-fuse-nonzero-imm"
    (isLeft (fuseCmpZeroBranch 0xF100053F 0x54000000))
  check "refuse-fuse-base-mismatch"
    (isLeft (fuseStpPair 0xF9000BE0 0xF9000C41))
  check "refuse-decode-stp-of-nop" (isLeft (decodeStpOff 0xD503201F))
"""

EXPECTED_POSITIVE_LINES = [
    "mov-movz-zero=OK",
    "mov-movz-one=OK",
    "mov-twohalf=OK",
    "mov-dense=OK",
    "mov-count-agrees=OK",
    "mov-strict-improvement=OK",
    "mov-decode-new=OK",
    "mov-decode-legacy=OK",
    "peephole-mixed=OK",
    "peephole-savings=OK",
    "peephole-idempotent=OK",
]

EXPECTED_NEGATIVE_LINES = [
    "refuse-decode-empty=OK",
    "refuse-leading-movk=OK",
    "refuse-second-movz=OK",
    "refuse-rd-change=OK",
    "refuse-fuse-linked=OK",
    "refuse-fuse-nonzero-imm=OK",
    "refuse-fuse-base-mismatch=OK",
    "refuse-decode-stp-of-nop=OK",
]


def _build_and_run(testcase: unittest.TestCase, ghc: str, repair: list[str],
                   tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    objdir = tmp / ("obj-" + name)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = ([ghc, "--make", "-v0", *STRICT_FLAGS, *repair,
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


class UnifiedW224Probes(unittest.TestCase):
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w224-checks-probe-"))
        cls.before = _native_artifacts()

    def test_positive_repo_goldens(self) -> None:
        """Positive: the real repaired modules hit every hand-computed
        golden (MOVZ/MOVK words, count agreement, decode round-trips,
        peephole fusion and savings)."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W224Repo", PROBE_REPO_HS)
        for want in EXPECTED_POSITIVE_LINES:
            self.assertIn(want, lines, "missing golden: " + want)

    def test_negative_repo_refusals(self) -> None:
        """Negative: corrupt inputs refuse as ``Left`` with exit code 0
        -- no exceptions, no silent miscompilation."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W224Refuse", PROBE_REPO_HS)
        for want in EXPECTED_NEGATIVE_LINES:
            self.assertIn(want, lines, "missing refusal golden: " + want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


def _build_and_run_suite(testcase: unittest.TestCase, ghc: str,
                         repair: list[str], tmp: Path,
                         stem: str) -> str:
    """Build one owned ``*Check`` suite strict-clean and run it."""
    objdir = tmp / "obj-suites"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / stem
    cmd = ([ghc, "--make", "-v0", *STRICT_FLAGS, *repair,
            "-outputdir", str(objdir)]
           + INCLUDE_DIRS + STRICT_PACKAGES + _crypto_ld()
           + ["native-hs/codegen/" + stem + ".hs", "-o", str(binary)])
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=590, cwd=str(ROOT))
    testcase.assertEqual(
        proc.returncode, 0,
        "suite %s failed to build strict-clean:\n%s"
        % (stem, proc.stderr.decode("utf-8", errors="replace")[-4000:]))
    run = subprocess.run([str(binary)], stdout=subprocess.PIPE,
                         stderr=subprocess.PIPE, timeout=300)
    out = (run.stdout.decode("utf-8", errors="replace")
           + run.stderr.decode("utf-8", errors="replace"))
    testcase.assertEqual(
        run.returncode, 0,
        "suite %s exited %d:\n%s" % (stem, run.returncode, out[-2000:]))
    return out


class UnifiedW224Suites(unittest.TestCase):
    """Positive (execution): every owned ``*Check`` suite runs green.

    Each suite already contains its own ``reg-``/``pos-``/``neg-``
    triad; a zero exit plus the ``P/T checks passed`` line proves the
    real module semantics -- including every negative refusal vector
    -- hold on the repaired tree.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: suite legs deferred")
        if "9.14" in cls.families:
            cls.ghc, cls.repair = cls.families["9.14"]
        else:
            family = sorted(cls.families)[0]
            cls.ghc, cls.repair = cls.families[family]
        cls.tmp = Path(tempfile.mkdtemp(prefix="w224-checks-suites-"))
        cls.before = _native_artifacts()

    def test_positive_all_check_suites_run_green(self) -> None:
        for stem in CHECK_MAINS:
            with self.subTest(suite=stem):
                out = _build_and_run_suite(self, self.ghc, self.repair,
                                           self.tmp, stem)
                self.assertRegex(out, r"\d+/\d+ checks passed",
                                 "suite printed no verdict: " + stem)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    unittest.main()
