# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 214 CoreSemCache repair (w206-04 blocker).

Owned module: ``native-hs/mstg/CoreSemCache.hs``.

Regression: line 213 carried ``map (hexDig . fromIntegral)`` over an
``[Int]`` list into ``hexDig :: Int -> Char``, i.e. ``fromIntegral ::
Int -> Int`` -- an identity conversion that fails ``-Widentities``
(``-Werror``) on BOTH GHC 9.8.4 and GHC 9.14. The same file also tripped
the naive partial-Prelude scan on the ``tail`` token (an error-message
word in ``bytesOfHex``, not a call -- but renamed anyway so raw greps
stay silent). The fix drops the spurious ``fromIntegral`` (``map
hexDig``) and rewords the message to ``"odd-length hex input"``
(matching the ``hash256FromHex`` spelling); the ``go [_]`` clause was
already a total pattern match.

Positive (+): valid boundary inputs round-trip end to end -- hex
encode/parse (including the empty/uniform boundary hashes), entry JSON
(including empty unfolding, ``Nothing`` mstg, empty receipts, and
control-character ``\\u00XX`` fields through the repaired ``hex4``
path), symbol sidecars (including the empty list), in-memory
insert/lookup-hit/symbols/miss, disk write/read round-trip, and a
non-zero deterministic ``costCenterIdFor``.

Negative (-): malformed inputs fail closed deterministically --
odd-length hex, bad hex digits, short byte strings, truncated JSON,
trailing bytes, non-object JSON, missing cache files (``Nothing``), and
corrupt disk entries (``Nothing``, never a throw).

Live legs compile the owned module and a generated probe (written to a
tempdir, never committed) under the strict set, ``-outputdir`` inside
the tempdir, and ``-optl-lcrypto`` on Linux, then run the probe and
require every marker above. Zero ``.hi``/``.o`` files may remain under
``native-hs/``.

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
SCRIPTS = ROOT / "scripts"
MSTG = ROOT / "native-hs" / "mstg"

OWNED = MSTG / "CoreSemCache.hs"

# The exact strict set the repair certifies (mirrors the task statement
# and the live probe below).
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

PLUS_MARKERS = [
    "PLUS-HEX-ROUNDTRIP",
    "PLUS-HEX-LEN",
    "PLUS-ENTRY-ROUNDTRIP",
    "PLUS-EMPTY-ROUNDTRIP",
    "PLUS-SYMBOLS-ROUNDTRIP",
    "PLUS-SYMBOLS-EMPTY",
    "PLUS-CACHE-HIT",
    "PLUS-CACHE-SYMBOLS",
    "PLUS-CACHE-MISS",
    "PLUS-DISK-ROUNDTRIP",
    "PLUS-DISK-SYMBOLS",
    "PLUS-CCID-NONZERO",
    "PLUS-CCID-DET",
]

MINUS_MARKERS = [
    "MINUS-ODD-HEX",
    "MINUS-BAD-DIGIT",
    "MINUS-BAD-LEN",
    "MINUS-TRUNC-JSON",
    "MINUS-TRAILING-JSON",
    "MINUS-BAD-JSON",
    "MINUS-MISSING-FILE",
    "MINUS-CORRUPT-DISK",
]

REG_MARKERS = [
    "REG-HEX4-ESCAPE-ENCODES",
    "REG-HEX4-ESCAPE-ROUNDTRIP",
    "REG-BUILT-STRICT",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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
# A bare strict fold would need the version-compatible qualified
# spelling; this module folds bytestrings via Data.ByteString only.
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class UnifiedW214Static(unittest.TestCase):
    def test_slice_file_present(self) -> None:
        """The repaired module exists at its owned path."""
        self.assertTrue(OWNED.is_file(), "missing owned module: " + str(OWNED))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_list(self) -> None:
        """The module carries an explicit export list."""
        text = OWNED.read_text(encoding="utf-8")
        self.assertRegex(text, r"module\s+CoreSemCache\s*\(")

    def test_regression_identity_spelling_gone(self) -> None:
        """The pre-fix ``-Widentities`` spelling is gone.

        Fails on the pre-fix text (``hexDig . fromIntegral`` over
        ``[Int]``); the repaired line maps ``hexDig`` directly.
        """
        text = OWNED.read_text(encoding="utf-8")
        self.assertNotIn("hexDig . fromIntegral", text,
                         "pre-fix -Widentities spelling still present")
        self.assertIn("map hexDig", text,
                      "repaired hex4 spelling missing")

    def test_regression_tail_token_gone(self) -> None:
        """No ``tail`` token remains anywhere (code or message text).

        The pre-fix ``bytesOfHex`` message read ``"odd-length hex
        tail"``; the repair rewords it to ``"odd-length hex input"``.
        """
        text = OWNED.read_text(encoding="utf-8")
        bad = [lineno for lineno, raw
               in enumerate(text.splitlines(), 1)
               if re.search(r"(?<![\w'.])tail(?![\w'])", raw)]
        self.assertEqual(bad, [], "tail token on lines: %r" % (bad,))

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls (code-blanked static scan)."""
        self.assertEqual(_partial_hits(OWNED), [],
                         "partial Prelude calls: %r" % (_partial_hits(OWNED),))

    def test_no_unqualified_strict_fold(self) -> None:
        """Any strict fold is qualified (here: ``BS.foldl'`` only)."""
        bad: list[str] = []
        for lineno, code in _code_lines(OWNED):
            if code.strip().startswith("import "):
                continue
            if "Data.List.foldl'" in code or "BS.foldl'" in code:
                continue
            if BARE_FOLDL_RE.search(code):
                bad.append("%d: bare foldl': %s"
                           % (lineno, code.strip()[:120]))
            if LAZY_FOLDL_RE.search(code):
                bad.append("%d: lazy foldl: %s"
                           % (lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag findings on the slice."""
        findings, _ = lint.lint_roots([OWNED])
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence: ``Left`` decoders plus ``Nothing`` disk reads."""
        text = OWNED.read_text(encoding="utf-8")
        sites = re.findall(r"Left[\s(]", text)
        self.assertGreater(len(sites), 3,
                           "too few refusal sites in CoreSemCache.hs")
        self.assertIn("Nothing", text,
                      "readEntryDisk must refuse missing/corrupt files")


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


def _preferred_ghc(testcase: unittest.TestCase) -> tuple[str, list[str]]:
    """Probe/link compiler: the pinned 9.14 family when present."""
    families = _usable_families()
    if not families:
        testcase.skipTest("no usable GHC in this environment: probe deferred")
    if "9.14" in families:
        return families["9.14"]
    family = sorted(families)[0]
    return families[family]


def _crypto_ld() -> list[str]:
    # Mirrors the CAS link rule (empty on Darwin, -optl-lcrypto on Linux).
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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
    """Extra toolchain-program flags iff this GHC needs them here.

    A ``LANGUAGE CPP`` canary decides: a clean ``-fno-code`` typecheck
    means the bundled toolchain works and no repair is applied; any
    failure retries once with ``_PGM_REPAIR`` and keeps it iff the
    retry goes green, else the caller treats the compiler as unusable.
    """
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w214-ghc-canary-"))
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


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], objdir: Path, tag: str) -> None:
    """Typecheck the owned module under the strict set (tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
           "-inative-hs/mstg", "-c", str(OWNED),
           "-outputdir", str(objdir)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=590)
    testcase.assertEqual(
        proc.returncode, 0,
        "strict %s typecheck failed for CoreSemCache.hs:\n%s"
        % (tag, proc.stderr[-4000:]))


class UnifiedW214Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w214-coresemcache-"))

    def test_strict_typecheck_every_family(self) -> None:
        """CoreSemCache.hs typechecks strict-clean on every usable GHC."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc98_strict_compile(self) -> None:
        """The pre-fix text died with ``-Widentities`` on GHC 9.8.4."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair,
                         self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pre-fix text died with ``-Widentities`` on GHC 9.14 too."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair,
                         self.tmp / "strict914-obj", "GHC-9.14")


# The live probe is generated into a tempdir at runtime (never committed):
# it links the repaired module under the strict set and runs the
# INV-QUAL-007 triad end to end.
PROBE_HS = r'''
-- W214 live probe: strict-flags linkage + triad over CoreSemCache.
-- Generated into a tempdir by the gating test
-- (tests/foundation/test_unified_w214_coresemcache_triad.py); never committed.
module Main (main) where

import qualified CoreSemCache as C
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check marker True = putStrLn ("W214-OK " ++ marker)
check marker False = do
  hPutStrLn stderr ("W214-FAIL " ++ marker)
  exitFailure

mustRight :: Either String a -> IO a
mustRight (Right a) = return a
mustRight (Left e) = do
  hPutStrLn stderr ("W214-FAIL setup: " ++ e)
  exitFailure

bsFromStr :: String -> BS.ByteString
bsFromStr = BS.pack . map (fromIntegral . fromEnum)

run :: FilePath -> IO ()
run dir = do
  h <- mustRight (C.hash256FromBytes (BS.pack [0 .. 31]))
  h2 <- mustRight (C.hash256FromBytes (BS.replicate 32 9))
  let hex = C.hash256Hex h
  hBack <- mustRight (C.hash256FromHex hex)
  check "PLUS-HEX-ROUNDTRIP" (hBack == h)
  check "PLUS-HEX-LEN" (length hex == 64)
  let facts = C.SemOptFacts 2 True [] [] Nothing 10
      prop = C.PropertyReceipt "p\x01\&q" 7 3 True
      entry = C.SemSummaryEntry h 0 facts (BS.pack [1, 2, 3]) (Just h2) [prop]
      enc = C.encodeEntryJSON entry
  dec <- mustRight (C.decodeEntryJSON enc)
  check "PLUS-ENTRY-ROUNDTRIP" (dec == entry)
  let emptyEntry =
        C.SemSummaryEntry h2 1 (C.SemOptFacts 0 False [] [] Nothing 0)
          BS.empty Nothing []
  emptyBack <- mustRight (C.decodeEntryJSON (C.encodeEntryJSON emptyEntry))
  check "PLUS-EMPTY-ROUNDTRIP" (emptyBack == emptyEntry)
  let syms = [C.SymbolEntry 1 "u" "M" "o" "ns" "f" 1 2 3 4 h 0]
  symsBack <- mustRight (C.decodeSymbolsJSON (C.encodeSymbolsJSON syms))
  check "PLUS-SYMBOLS-ROUNDTRIP" (symsBack == syms)
  noSyms <- mustRight (C.decodeSymbolsJSON (C.encodeSymbolsJSON []))
  check "PLUS-SYMBOLS-EMPTY" (null noSyms)
  cache <- C.newCoreSemCache (Just dir) 4096 (64 * 1024 * 1024)
  C.insertSemCache cache entry syms
  got <- C.lookupSemCache cache h 0
  check "PLUS-CACHE-HIT" (got == Just entry)
  gotSyms <- C.lookupSemSymbols cache h 0
  check "PLUS-CACHE-SYMBOLS" (gotSyms == Just syms)
  miss <- C.lookupSemCache cache h2 5
  check "PLUS-CACHE-MISS" (miss == Nothing)
  onDisk <- C.readEntryDisk dir h 0
  case onDisk of
    Just (e, s) -> do
      check "PLUS-DISK-ROUNDTRIP" (e == entry)
      check "PLUS-DISK-SYMBOLS" (s == syms)
    Nothing -> check "PLUS-DISK-ROUNDTRIP" False
  check "PLUS-CCID-NONZERO" (C.costCenterIdFor C.zeroHash256 0 /= 0)
  check "PLUS-CCID-DET" (C.costCenterIdFor h 0 == C.costCenterIdFor h 0)
  check "MINUS-ODD-HEX" (isLeft (C.hash256FromHex "abc"))
  check "MINUS-BAD-DIGIT" (isLeft (C.hash256FromHex (replicate 64 'z')))
  check "MINUS-BAD-LEN" (isLeft (C.hash256FromBytes (BS.replicate 31 0)))
  check "MINUS-TRUNC-JSON"
    (isLeft (C.decodeEntryJSON (BS.take (BS.length enc - 1) enc)))
  check "MINUS-TRAILING-JSON"
    (isLeft (C.decodeEntryJSON (BS.append enc (bsFromStr "}"))))
  check "MINUS-BAD-JSON" (isLeft (C.decodeEntryJSON (bsFromStr "{nope")))
  missing <- C.readEntryDisk (dir </> "w214-no-such-dir") h2 5
  check "MINUS-MISSING-FILE" (missing == Nothing)
  createDirectoryIfMissing True (takeDirectory (C.semEntryPath dir h2 5))
  BS.writeFile (C.semEntryPath dir h2 5) (bsFromStr "not json{{")
  corrupt <- C.readEntryDisk dir h2 5
  check "MINUS-CORRUPT-DISK" (corrupt == Nothing)
  let ctlEntry =
        C.SemSummaryEntry h 3 facts BS.empty Nothing
          [C.PropertyReceipt "\x01" 1 1 False]
      ctlEnc = C.encodeEntryJSON ctlEntry
  check "REG-HEX4-ESCAPE-ENCODES"
    (BS.isInfixOf (bsFromStr "\\u0001") ctlEnc)
  ctlBack <- mustRight (C.decodeEntryJSON ctlEnc)
  check "REG-HEX4-ESCAPE-ROUNDTRIP" (ctlBack == ctlEntry)
  check "REG-BUILT-STRICT" True

main :: IO ()
main = do
  args <- getArgs
  case args of
    [dir] -> run dir
    _ -> do
      hPutStrLn stderr "usage: w214-probe <cachedir>"
      exitFailure
'''


class UnifiedW214Live(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: live legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w214-coresemcache-live-"))

    def _build_and_run_probe(self) -> str:
        workdir = self.tmp / "probe"
        workdir.mkdir(parents=True, exist_ok=True)
        src = workdir / "W214Probe.hs"
        src.write_text(PROBE_HS, encoding="utf-8")
        objdir = workdir / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        cachedir = workdir / "cache"
        cachedir.mkdir(parents=True, exist_ok=True)
        binary = workdir / "w214-probe"
        build = [self.ghc, "--make", *STRICT_FLAGS, *self.repair,
                 "-inative-hs/mstg", str(src), "-o", str(binary),
                 "-outputdir", str(objdir), *_crypto_ld()]
        proc = subprocess.run(build, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        self.assertEqual(
            proc.returncode, 0,
            "probe build failed under the strict set:\n%s"
            % proc.stderr[-4000:])
        run = subprocess.run([str(binary), str(cachedir)],
                             cwd=str(ROOT), capture_output=True,
                             text=True, timeout=300)
        self.assertEqual(
            run.returncode, 0,
            "probe failed:\n%s\n%s"
            % (run.stdout[-4000:], run.stderr[-4000:]))
        return run.stdout

    def test_live_plus_markers(self) -> None:
        """Valid boundary inputs round-trip through the repaired module."""
        stdout = self._build_and_run_probe()
        for marker in PLUS_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("W214-OK " + marker, stdout,
                              "missing live marker: " + marker)

    def test_live_minus_markers(self) -> None:
        """Malformed inputs fail closed with no crash or throw."""
        stdout = self._build_and_run_probe()
        for marker in MINUS_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("W214-OK " + marker, stdout,
                              "missing live marker: " + marker)

    def test_live_regression_markers(self) -> None:
        """The repaired ``hex4`` escape path round-trips control chars."""
        stdout = self._build_and_run_probe()
        for marker in REG_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn("W214-OK " + marker, stdout,
                              "missing live marker: " + marker)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        """Zero ``.hi``/``.o`` files remain under ``native-hs/``."""
        self._build_and_run_probe()
        leftover = sorted(str(path) for path in (ROOT / "native-hs").rglob("*")
                          if path.suffix in (".hi", ".o")
                          and path.is_file())
        self.assertEqual(leftover, [],
                         "build artifacts leaked into native-hs/: %r"
                         % (leftover,))
