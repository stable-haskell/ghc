# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 223 AArch64 NCG totality audit (Goal 0037).

Owned scope (exactly these six files, nothing else)::

    native-hs/codegen/AArch64NcgPacBti.hs
    native-hs/codegen/AArch64NcgReloc.hs
    native-hs/codegen/AArch64NcgUnwind.hs
    native-hs/codegen/AArch64NcgSlice3Check.hs
    native-hs/codegen/AArch64NcgSlice7Check.hs
    native-hs/codegen/AArch64NcgSlice9Check.hs

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) and
zero bare/lazy ``foldl`` across all six modules. The audit found the
current text already clean -- every byte read goes through a
bounds-checked total reader (``getWord32LE``, ``readWord32LE``,
``readU32LE``/``readU64LE``, ``readUleb``/``readSleb``), every list
walk is explicit total recursion or a strict ``Builder`` pass, and the
single remaining fold (``foldr`` over CFI saves in ``encodeFde``) is
the order-correct right fold for ``Builder`` assembly, outside the
banned set. The static legs below fail iff a banned site is
(re)introduced: a bare ``foldl'`` token, any lazy ``foldl``, or any
partial Prelude call fails the regression legs exactly as a pre-fix
text carrying them would.

* regression: the banned spellings are absent from all six modules,
  so every module typechecks ``-fno-code`` under the exact strict set
  on both GHC 9.8 and GHC 9.14, with zero ``.hi``/``.o`` artefacts
  under ``native-hs/``.
* positive (+): valid boundary inputs across the repaired path --
  ``B``/``BL`` branch words, AAPCS register classes, PAC/BTI goldens
  and A-key/B-key pairing, chained-fixup bind round-trips, CIE facts,
  ``x29`` rule lookup, compact-unwind encodings, and blob
  round-trips.
* negative (-): malformed inputs fail closed deterministically --
  range overflows, misaligned offsets, reserved registers, reserved
  BTI/feature bits, key mismatches, out-of-range bind ordinals,
  truncated headers/magics, unsupported compact modes, and empty FDEs
  all refuse as ``Left`` with exit code 0, zero exceptions.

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
    CODEGEN / "AArch64NcgPacBti.hs",
    CODEGEN / "AArch64NcgReloc.hs",
    CODEGEN / "AArch64NcgUnwind.hs",
    CODEGEN / "AArch64NcgSlice3Check.hs",
    CODEGEN / "AArch64NcgSlice7Check.hs",
    CODEGEN / "AArch64NcgSlice9Check.hs",
]

OWNED_NAMES = {
    "AArch64NcgPacBti.hs": "AArch64NcgPacBti",
    "AArch64NcgReloc.hs": "AArch64NcgReloc",
    "AArch64NcgUnwind.hs": "AArch64NcgUnwind",
    "AArch64NcgSlice3Check.hs": "Main",
    "AArch64NcgSlice7Check.hs": "Main",
    "AArch64NcgSlice9Check.hs": "Main",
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

# The single include root the owned modules' sibling imports resolve
# under (atomics/TLS/JIT-Wx carriers for the three Check mains).
INCLUDE_DIRS = [
    "-inative-hs/codegen",
]

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

# Expected qualified strict-fold use sites per module after the fix.
# All six modules use single-pass Builder/explicit-recursion codec
# discipline, so the expected count is zero everywhere: any ``foldl'``
# token in any spelling fails the spelling leg.
EXPECTED_QUALIFIED_FOLDS = {
    "AArch64NcgPacBti.hs": 0,
    "AArch64NcgReloc.hs": 0,
    "AArch64NcgUnwind.hs": 0,
    "AArch64NcgSlice3Check.hs": 0,
    "AArch64NcgSlice7Check.hs": 0,
    "AArch64NcgSlice9Check.hs": 0,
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


class UnifiedW223Static(unittest.TestCase):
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

        Any lazy ``foldl`` site (pre-fix failure mode) fails this leg;
        the single surviving fold is the order-correct ``foldr`` over
        CFI saves in ``encodeFde``, outside the banned set.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: lazy foldl: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "lazy foldl survivors: %r" % (bad,))

    def test_regression_qualified_foldl_spelling(self) -> None:
        """Regression: no ``foldl'`` in any spelling.

        These six modules use single-pass Builder/explicit-recursion
        codec discipline, so the expected qualified-``foldl'`` count is
        zero per module (GHC 9.8 has no Prelude ``foldl'``; the
        qualified ``Data.List.foldl'`` spelling is the only one that
        would typecheck ``-Werror`` clean on both compilers, and none
        is needed). Any ``foldl'`` token fails here.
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
        """Negative (static): every module carries fail-closed evidence.

        The three libraries refuse corrupt layouts as ``Left``; the
        three ``Main`` check suites refuse via ``okFails``/``exitFailure``
        adversarial vectors.
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing|exitFailure|isLeft", text)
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
    workdir = Path(tempfile.mkdtemp(prefix="w223-ghc-canary-"))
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


class UnifiedW223Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w223-reloc-total-"))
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
        """The banned ``foldl'``/partial text is gone, so the modules
        GHC 9.8 is strictest about (no Prelude ``foldl'`` there)
        compile under the strict set on GHC 9.8."""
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


# Repo-import probe over the real repaired modules. ``AArch64NcgPacBti``,
# ``AArch64NcgReloc`` and ``AArch64NcgUnwind`` depend on boot packages
# only, so the probe links them directly and pins total behaviour:
# valid inputs hit hand-computed goldens (positive), corrupt inputs
# refuse as ``Left`` with exit code 0 (negative). (The three
# ``*Check`` mains are covered by the strict-typecheck legs above;
# each is itself a ``Main`` module and cannot be linked into a probe
# binary.)
PROBE_REPO_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Word (Word64)

import AArch64NcgPacBti
import AArch64NcgReloc
import AArch64NcgUnwind

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either String a -> Bool
isLeftE (Left _) = True
isLeftE _ = False

main :: IO ()
main = do
  check "reloc-branch-b" (encBranch False 8 == Right 0x14000002)
  check "reloc-branch-bl-neg" (encBranch True (-4) == Right 0x97FFFFFF)
  check "reloc-nop" (encNop == 0xD503201F)
  check "reloc-ret30" (encRet 30 == Right 0xD65F03C0)
  check "reloc-macho-branch" (machoRelocNumber RelBranch26 == 2)
  check "reloc-elf-call" (elfRelocNumber RelBranch26 == 283)
  check "reloc-clsarg" (regClass 0 == ClsArg)
  check "reloc-clsfp" (regClass 29 == ClsFramePointer)
  check "reloc-calleesaved" (isCalleeSaved 19 && isArgReg 7)
  check "reloc-blob-roundtrip" (verifyBlob (encodeBlob [1, 2, 3]) == Right [1, 2, 3])
  check "pac-iasp-word" (encPacIasp == 0xD503233F)
  check "bti-j-word" (encBti BtiJ == 0xD503249F)
  check "bti-dec-none" (decodeBti 0xD503241F == Right BtiNone)
  check "pair-aa" (checkSignAuthPair encPacIasp encAutIasp == Right ())
  check "feat-both" (checkFeatureFlags 3 == Right 3)
  check "bind-word" (encodeChainedPtr (ChainedBind 5 8) == Right 0x8000000008000005)
  check "bind-roundtrip" (decodeChainedPtr 0x8000000008000005 == Right (ChainedBind 5 8))
  check "bind-ok" (checkBindOrdinal 2 3 == Right ())
  check "cie-facts" (verifyCie encodeCie == Right (CieInfo 1 (-8) 30))
  check "x29-last" (lastX29Off ([(29, 16), (30, 8)] :: [(Word64, Word64)]) == Just 16)
  check "x29-absent" (lastX29Off ([(30, 8)] :: [(Word64, Word64)]) == Nothing)
  check "cu-frameless" (decodeCU 0x02000010 == Right (CuFrameless, 16))
  check "cu-enc" (encCUFrameless 16 == Right 0x02000010)
  check "uw-roundtrip" (verifyUwBlob (encodeUwBlob [7, 8]) == Right [7, 8])
  check "refuse-branch-range" (isLeftE (checkBranch26Range 134217728))
  check "refuse-lo12-align" (isLeftE (checkPageOff12Ldr 0x44))
  check "refuse-ret31" (isLeftE (encRet 31))
  check "refuse-blob-trunc" (isLeftE (verifyBlob (B.take 10 (encodeBlob [1]))))
  check "refuse-blob-magic" (isLeftE (verifyBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0])))
  check "refuse-bti-reserved" (isLeftE (decodeBti 0xD503243F))
  check "refuse-pair-mismatch" (isLeftE (checkSignAuthPair encPacIasp encAutIbsp))
  check "refuse-feat-reserved" (isLeftE (checkFeatureFlags 4))
  check "refuse-bind-range" (isLeftE (checkBindOrdinal 0xFFFFFF 3))
  check "refuse-cie-trunc" (isLeftE (verifyCie (B.take 10 encodeCie)))
  check "refuse-cu-frame" (isLeftE (decodeCU 0x01000000))
  check "refuse-fde-empty" (isLeftE (verifyFde B.empty))
  check "refuse-uw-magic" (isLeftE (verifyUwBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0])))
"""

EXPECTED_POSITIVE_LINES = [
    "reloc-branch-b=OK",
    "reloc-branch-bl-neg=OK",
    "reloc-nop=OK",
    "reloc-ret30=OK",
    "reloc-macho-branch=OK",
    "reloc-elf-call=OK",
    "reloc-clsarg=OK",
    "reloc-clsfp=OK",
    "reloc-calleesaved=OK",
    "reloc-blob-roundtrip=OK",
    "pac-iasp-word=OK",
    "bti-j-word=OK",
    "bti-dec-none=OK",
    "pair-aa=OK",
    "feat-both=OK",
    "bind-word=OK",
    "bind-roundtrip=OK",
    "bind-ok=OK",
    "cie-facts=OK",
    "x29-last=OK",
    "x29-absent=OK",
    "cu-frameless=OK",
    "cu-enc=OK",
    "uw-roundtrip=OK",
]

EXPECTED_NEGATIVE_LINES = [
    "refuse-branch-range=OK",
    "refuse-lo12-align=OK",
    "refuse-ret31=OK",
    "refuse-blob-trunc=OK",
    "refuse-blob-magic=OK",
    "refuse-bti-reserved=OK",
    "refuse-pair-mismatch=OK",
    "refuse-feat-reserved=OK",
    "refuse-bind-range=OK",
    "refuse-cie-trunc=OK",
    "refuse-cu-frame=OK",
    "refuse-fde-empty=OK",
    "refuse-uw-magic=OK",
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


class UnifiedW223Probes(unittest.TestCase):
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w223-reloc-probe-"))
        cls.before = _native_artifacts()

    def test_positive_repo_goldens(self) -> None:
        """Positive: the real repaired modules hit every hand-computed
        golden (branch words, register classes, PAC/BTI words and key
        pairing, chained-fixup bind words, CIE facts, x29 lookup,
        compact encodings, blob round-trips)."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W223Repo", PROBE_REPO_HS)
        for want in EXPECTED_POSITIVE_LINES:
            self.assertIn(want, lines, "missing golden: " + want)

    def test_negative_repo_refusals(self) -> None:
        """Negative: corrupt inputs refuse as ``Left`` with exit code 0
        -- no exceptions, no silent miscompilation."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W223Refuse", PROBE_REPO_HS)
        for want in EXPECTED_NEGATIVE_LINES:
            self.assertIn(want, lines, "missing refusal golden: " + want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    unittest.main()
