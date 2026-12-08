# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 218 totality/strictness audit (Goal 0037).

Owned scope (exactly these six files, nothing else)::

    native-hs/codegen/PureCompilerMain.hs
    native-hs/codegen/EnvelopePackager.hs
    native-hs/codegen/MstgToArm32Atoms.hs
    native-hs/codegen/MstgToBcoV2.hs
    native-hs/codegen/Ppc64BinaryEncode.hs
    native-hs/codegen/S390xBinaryEncode.hs

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) and
zero bare/lazy ``foldl`` across all six modules. Every strict left
fold uses the version-compatible spelling
``import qualified Data.List (foldl')`` plus ``Data.List.foldl'`` at
the use site (GHC 9.8.4 has no Prelude ``foldl'``; GHC 9.14 does, so
the qualified spelling is the only one that typechecks ``-Werror``
clean on both). ``PureCompilerMain.ensureNewline`` previously used
the partial ``BS.last`` (guarded, but still a partial call); it now
matches on the total ``BS.unsnoc``.

* regression: the pre-fix text carried five lazy ``foldl`` sites
  (``EnvelopePackager`` x1, ``MstgToBcoV2`` x3,
  ``Ppc64BinaryEncode`` x1) plus the guarded ``BS.last`` in
  ``PureCompilerMain``. The static legs below fail on that text
  (lazy ``foldl`` present, qualified ``foldl'`` counts wrong,
  ``BS.last`` present) and pin the byte-level consequence: all six
  modules typecheck ``-fno-code`` under the exact strict set on both
  GHC 9.8.4 and GHC 9.14.
* positive (+): valid boundary inputs across the repaired path --
  strict-fold goldens (empty/singleton/max shape, hex ``ff10`` =
  65296, ``FFFFFFFFFFFFFFFF`` = maxBound, ``bpermdRef`` all-ones and
  zero rows), ``ensureNewline`` empty/terminated/unterminated
  boundaries, and the real ``Ppc64BinaryEncode``/``S390xBinaryEncode``
  validators accepting every in-range register.
* negative (-): malformed inputs fail closed deterministically --
  out-of-range ``mkReg``/``mkFReg``/``mkVReg`` yield ``Nothing`` on
  both encoders, ``bpermdRef`` with a zero source yields zero, and the
  static legs pin zero partial-operator text plus ``Left``/``refuse``/
  ``Nothing`` refusal evidence in every owned module. Exit code 0,
  zero exceptions.

Live legs compile probes (written to a tempdir, never committed)
with the strict set, ``-outputdir`` inside the tempdir, and
``-optl-lcrypto`` on Linux, then run them and require every marker.
Zero ``.hi``/``.o`` files may remain under ``native-hs/``.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment (ghcup bindists inside ``nix develop``)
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
    CODEGEN / "PureCompilerMain.hs",
    CODEGEN / "EnvelopePackager.hs",
    CODEGEN / "MstgToArm32Atoms.hs",
    CODEGEN / "MstgToBcoV2.hs",
    CODEGEN / "Ppc64BinaryEncode.hs",
    CODEGEN / "S390xBinaryEncode.hs",
]

OWNED_NAMES = {
    "PureCompilerMain.hs": "Main",
    "EnvelopePackager.hs": "EnvelopePackager",
    "MstgToArm32Atoms.hs": "MstgToArm32Atoms",
    "MstgToBcoV2.hs": "MstgToBcoV2",
    "Ppc64BinaryEncode.hs": "Ppc64BinaryEncode",
    "S390xBinaryEncode.hs": "S390xBinaryEncode",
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
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (FinishedMethod lives in plan/, runners in driver/,
# JSTG carriers in jstg/, MSTG carriers in mstg/).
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

# Expected qualified strict-fold use sites per module after the fix.
EXPECTED_QUALIFIED_FOLDS = {
    "PureCompilerMain.hs": 0,
    "EnvelopePackager.hs": 1,
    "MstgToArm32Atoms.hs": 0,
    "MstgToBcoV2.hs": 3,
    "Ppc64BinaryEncode.hs": 1,
    "S390xBinaryEncode.hs": 0,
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
# ``.``/``:`` lookbehind admits ``Data.List.foldl'`` and ``:.foldl'``.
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


class UnifiedW218Static(unittest.TestCase):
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

        The pre-fix text carried five lazy sites; this leg fails
        there and passes only after the strict port.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: lazy foldl: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "lazy foldl survivors: %r" % (bad,))

    def test_regression_qualified_foldl_spelling(self) -> None:
        """Regression: strict folds use the 9.8.4/9.14-compatible spelling.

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

    def test_regression_bs_last_removed(self) -> None:
        """Regression: the partial ``BS.last`` is gone from the slice.

        ``PureCompilerMain.ensureNewline`` now matches on the total
        ``BS.unsnoc``; no owned module may name ``BS.last``.
        """
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if "BS.last" in code:
                    bad.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        self.assertEqual(bad, [], "BS.last survivors: %r" % (bad,))
        main = (CODEGEN / "PureCompilerMain.hs").read_text(encoding="utf-8")
        self.assertIn("BS.unsnoc", main,
                      "ensureNewline lost its total unsnoc match")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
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
    workdir = Path(tempfile.mkdtemp(prefix="w218-ghc-canary-"))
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


class UnifiedW218Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w218-codegen-total-"))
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
        GHC 9.8.4 is strictest about (no Prelude ``foldl'`` there)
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


# Self-contained strict-fold probe: mirrors the repaired expressions
# (max window, hex nibbles, bpermd bit loop, unsnoc newline) against
# hand-computed goldens independent of the fold implementation.
PROBE_STRICT_HS = r"""module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (digitToInt, isHexDigit)
import Data.Word (Word64)
import qualified Data.ByteString as BS
import qualified Data.List (foldl')

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

hexVal :: String -> Maybe Word64
hexVal hex
  | not (null hex) && length hex <= 16 && all isHexDigit hex =
      Just (Data.List.foldl' (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 hex)
  | otherwise = Nothing

bpermdLocal :: Word64 -> Word64 -> Word64
bpermdLocal rs rb = Data.List.foldl' setIf 0 [0 .. 63]
  where
    setIf :: Word64 -> Int -> Word64
    setIf acc k =
      let n = fromIntegral ((rb `shiftR` (8 * (k `div` 8))) .&. 0xFF) :: Int
      in if n < 64 && ((rs `shiftR` n) .&. 1) == 1
         then acc .|. (1 `shiftL` k)
         else acc

ensureNewlineLocal :: BS.ByteString -> BS.ByteString
ensureNewlineLocal bs = case BS.unsnoc bs of
  Nothing -> bs
  Just (_, 10) -> bs
  Just _ -> BS.snoc bs 10

main :: IO ()
main = do
  check "maxfold-shape" (Data.List.foldl' max 0 [1, 3, 6 :: Int] == 6)
  check "maxfold-empty" (Data.List.foldl' max 0 ([] :: [Int]) == 0)
  check "maxfold-single" (Data.List.foldl' max 0 [41 :: Int] == 41)
  check "hex-ff10" (hexVal "ff10" == Just 65296)
  check "hex-zero" (hexVal "0" == Just 0)
  check "hex-max" (hexVal "FFFFFFFFFFFFFFFF" == Just maxBound)
  check "hex-bad" (hexVal "zz" == Nothing)
  check "hex-empty" (hexVal "" == Nothing)
  check "hex-long" (hexVal "123456789ABCDEF01" == Nothing)
  check "bpermd-allones" (bpermdLocal 1 0 == maxBound)
  check "bpermd-zero" (bpermdLocal 0 0x0102030405060708 == 0)
  check "newline-empty" (ensureNewlineLocal BS.empty == BS.empty)
  check "newline-kept" (ensureNewlineLocal (BS.pack [97, 10]) == BS.pack [97, 10])
  check "newline-added" (ensureNewlineLocal (BS.pack [97]) == BS.pack [97, 10])
"""

EXPECTED_STRICT_LINES = [
    "maxfold-shape=OK",
    "maxfold-empty=OK",
    "maxfold-single=OK",
    "hex-ff10=OK",
    "hex-zero=OK",
    "hex-max=OK",
    "hex-bad=OK",
    "hex-empty=OK",
    "hex-long=OK",
    "bpermd-allones=OK",
    "bpermd-zero=OK",
    "newline-empty=OK",
    "newline-kept=OK",
    "newline-added=OK",
]

# Repo-import probe: the real repaired encoders. ``Ppc64BinaryEncode``
# and ``S390xBinaryEncode`` depend on boot packages only, so the probe
# links them directly and pins total validator behaviour: every
# in-range register is accepted (positive), every out-of-range index
# is ``Nothing`` (negative), and the repaired ``bpermdRef`` strict
# fold reproduces the hand-computed rows.
PROBE_REPO_HS = r"""module Main (main) where

import qualified Ppc64BinaryEncode as P
import qualified S390xBinaryEncode as S

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing = False

isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing _ = False

main :: IO ()
main = do
  check "ppc-bpermd-allones" (P.bpermdRef 1 0 == maxBound)
  check "ppc-bpermd-zero" (P.bpermdRef 0 0x0102030405060708 == 0)
  check "ppc-bpermd-row" (P.bpermdRef 0x8000000000000001 0 == maxBound)
  check "ppc-reg-valid" (isJust (P.mkReg 31) && isJust (P.mkFReg 0) && isJust (P.mkVReg 63))
  check "ppc-reg-low" (isJust (P.mkReg 0) && isJust (P.mkFReg 31) && isJust (P.mkVReg 0))
  check "ppc-reg-refused" (isNothing (P.mkReg 32) && isNothing (P.mkFReg 32) && isNothing (P.mkVReg 64))
  check "ppc-reg-neg" (isNothing (P.mkReg (-1)) && isNothing (P.mkFReg (-1)) && isNothing (P.mkVReg (-1)))
  check "s390-reg-valid" (isJust (S.mkReg 15) && isJust (S.mkFReg 0) && isJust (S.mkVReg 31))
  check "s390-reg-low" (isJust (S.mkReg 0) && isJust (S.mkFReg 15) && isJust (S.mkVReg 0))
  check "s390-reg-refused" (isNothing (S.mkReg 16) && isNothing (S.mkFReg 16) && isNothing (S.mkVReg 32))
  check "s390-reg-neg" (isNothing (S.mkReg (-1)) && isNothing (S.mkFReg (-1)) && isNothing (S.mkVReg (-1)))
  check "s390-sp-link" (S.regNum S.regSP == 15 && S.regNum S.regLink == 14)
"""

EXPECTED_REPO_LINES = [
    "ppc-bpermd-allones=OK",
    "ppc-bpermd-zero=OK",
    "ppc-bpermd-row=OK",
    "ppc-reg-valid=OK",
    "ppc-reg-low=OK",
    "ppc-reg-refused=OK",
    "ppc-reg-neg=OK",
    "s390-reg-valid=OK",
    "s390-reg-low=OK",
    "s390-reg-refused=OK",
    "s390-reg-neg=OK",
    "s390-sp-link=OK",
]


def _build_and_run(testcase: unittest.TestCase, ghc: str, repair: list[str],
                   tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = ([ghc, "--make", *STRICT_FLAGS, *repair, "-outputdir", str(tmp)]
           + INCLUDE_DIRS + _crypto_ld()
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


class UnifiedW218Probes(unittest.TestCase):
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w218-codegen-probe-"))
        cls.before = _native_artifacts()

    def test_positive_strict_fold_goldens(self) -> None:
        """Positive: strict-fold and newline boundaries hit every golden."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W218Strict", PROBE_STRICT_HS)
        for want in EXPECTED_STRICT_LINES:
            self.assertIn(want, lines, "missing golden: " + want)

    def test_positive_repo_encoder_goldens(self) -> None:
        """Positive: the real repaired encoders accept valid inputs and
        reproduce the hand-computed ``bpermd`` rows."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W218Repo",
                               PROBE_REPO_HS)
        for want in EXPECTED_REPO_LINES:
            if want.startswith(("ppc-reg-refused", "ppc-reg-neg",
                                "s390-reg-refused", "s390-reg-neg")):
                continue
            self.assertIn(want, lines, "missing golden: " + want)

    def test_negative_repo_encoder_refusals(self) -> None:
        """Negative: out-of-range registers refuse as ``Nothing`` with
        exit code 0 -- no exceptions, no silent miscompilation."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W218Refuse",
                               PROBE_REPO_HS)
        for want in ("ppc-reg-refused=OK", "ppc-reg-neg=OK",
                     "s390-reg-refused=OK", "s390-reg-neg=OK"):
            self.assertIn(want, lines, "missing refusal golden: " + want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    unittest.main()
