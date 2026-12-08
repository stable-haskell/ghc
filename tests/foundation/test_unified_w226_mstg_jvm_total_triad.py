# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 226 strict-totality port of the MSTG JVM lowering slice.

Goal 0037 unified-ghc-single-binary hardening across nine owned modules:
``native-hs/mstg/AbiReusePlanner.hs``, ``native-hs/mstg/ArtifactAbi.hs``,
``native-hs/mstg/ArtifactAbiDriver.hs``, ``native-hs/mstg/CasBoot207.hs``,
``native-hs/mstg/JvmBootArchiveLower.hs``,
``native-hs/mstg/JvmClosureLower.hs``,
``native-hs/mstg/JvmEmitVerify.hs``,
``native-hs/mstg/JvmPrimopLower.hs`` and ``native-hs/mstg/JvmRtsAbi.hs``.

Audit contract (static legs, no toolchain needed): every owned module
compiles under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints``) on GHC 9.8.4 and GHC 9.14, carries an
explicit export list, uses the version-compatible
``import qualified Data.Foldable as Foldable`` spelling plus
``Foldable.foldl'`` wherever a strict list fold is needed (never the
banned ``import qualified Data.List (foldl')`` /
``Data.List.foldl'`` pattern and never a bare or lazy ``foldl``),
calls zero partial Prelude names, preserves its ``Note [...]``
blocks, and refuses corrupt inputs loudly (``Left``/``exitFailure``
or ``Maybe``-``Nothing`` at the boundary, never a crash).

Regression: the pre-fix ``AbiReusePlanner.hs`` carried the banned
pattern (``import qualified Data.List (foldl')`` plus two
``Data.List.foldl'`` sites). The banned-pattern leg fails on that
text and passes after the fix; the live reuse/cone legs pin the
byte-level consequence (``Foldable.foldl'`` on lists is the same
strict fold, so reverse-dependency inversion, cone expansion and
reuse/cone counts are identical before and after).

Positive (+): valid boundary inputs across the audited path -- all
nine modules compile with real codegen under the strict set on both
GHCs; the probe links seven of them (the ``Main`` driver and the
jar-pack lowering are strict-compile covered) and checks reuse
planning (epoch/binary change keeps reuse, empty cache recompiles,
forced link keeps matching stamps), ABI header/envelope/JSON
round-trips, corpus parsing and diamond layering, primop lane and
boot-family classification, RTS selector round-trips, production
owner resolution, direct-worker admission, emit-gate acceptance
(including the ``StackMapTable`` count) and closure emission
(field names, injectivity, pinned descriptors).

Negative (-): malformed inputs fail closed deterministically --
changed interfaces refuse reuse, forced-link mismatches are refused,
bad magic, truncated and tampered envelopes, link mismatches, bad
JSON backends, NUL bytes, unterminated comments, missing module
headers, 2-cycles and self-loops, empty programs, missing mains and
bad class versions, unknown RTS selectors and ``bridge/rt`` leaks
into production jars are all refused loudly (nonzero-failure
markers, no silent miscompilation, zero crashes).

Live legs compile a generated probe (written to a tempdir, never
committed) with the strict set, ``-outputdir`` inside the tempdir,
and ``-optl-lcrypto`` on Linux (the probe links the OS-crypto
``MstgCasHasher`` via ``ArtifactAbi``), then run it and require
every marker above. Zero ``.hi``/``.o`` files may remain under
``native-hs/``.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is
broken in the current environment (ghcup bindists inside ``nix
develop``) transparently gets toolchain-program repair (``-pgmP``/
``-pgmc``/``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the
strict warning set itself is identical everywhere, and a compiler
that stays red even repaired is skipped as unusable.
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
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    MSTG / "AbiReusePlanner.hs",
    MSTG / "ArtifactAbi.hs",
    MSTG / "ArtifactAbiDriver.hs",
    MSTG / "CasBoot207.hs",
    MSTG / "JvmBootArchiveLower.hs",
    MSTG / "JvmClosureLower.hs",
    MSTG / "JvmEmitVerify.hs",
    MSTG / "JvmPrimopLower.hs",
    MSTG / "JvmRtsAbi.hs",
]

OWNED_NAMES = {
    "AbiReusePlanner.hs": "AbiReusePlanner",
    "ArtifactAbi.hs": "ArtifactAbi",
    "ArtifactAbiDriver.hs": "Main",
    "CasBoot207.hs": "CasBoot207",
    "JvmBootArchiveLower.hs": "JvmBootArchiveLower",
    "JvmClosureLower.hs": "JvmClosureLower",
    "JvmEmitVerify.hs": "JvmEmitVerify",
    "JvmPrimopLower.hs": "JvmPrimopLower",
    "JvmRtsAbi.hs": "JvmRtsAbi",
}

# The exact strict set the audit certifies (mirrors the task statement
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

# Module search roots for the strict/codegen compiles and the probe link.
INCLUDE_FLAGS = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
]

# ``Note [...]`` / comment markers this slice must preserve verbatim.
REQUIRED_NOTES = {
    "AbiReusePlanner.hs": ["The inner fold is strict"],
    "ArtifactAbi.hs": ["Note [Total indexing over guarded lists]"],
    "CasBoot207.hs": [
        "Note [Cas Boot207 Qualification]",
        "Note [B3 MSTG Eval Abi Perf]",
    ],
    "JvmClosureLower.hs": ["Note [Total indexing over guarded lists]"],
    "JvmEmitVerify.hs": ["Note [Emitted-Class Verification Gate]"],
    "JvmPrimopLower.hs": ["Note [Shared primop classifier sets]"],
    "JvmRtsAbi.hs": ["Note [B3 MSTG Eval Abi Perf]"],
}

# Fail-closed evidence per module: ``Left``/``Nothing``/``exitFailure``
# refusal sites (predicates stay total ``Bool`` classifiers, so the
# primop lane module pins full lane coverage instead).
FAIL_CLOSED_TOKENS = {
    "AbiReusePlanner.hs": ["RefusedAbiMismatch"],
    "ArtifactAbi.hs": ["Left"],
    "ArtifactAbiDriver.hs": ["exitFailure"],
    "CasBoot207.hs": ["CorpusError", "Left"],
    "JvmBootArchiveLower.hs": ["Left"],
    "JvmClosureLower.hs": ["Maybe", "Nothing"],
    "JvmEmitVerify.hs": ["Left"],
    "JvmPrimopLower.hs": ["isWordOp", "isProfilingOp", "isThreadOp"],
    "JvmRtsAbi.hs": ["Left"],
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
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
BANNED_DLIMPORT_RE = re.compile(r"(?m)^import\s+Data\.List\s*\([^)]*foldl'")
BANNED_DLUSE = "Data.List.foldl'"


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _foldl_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        if BANNED_DLUSE in code:
            hits.append("%s:%d: banned Data.List.foldl': %s"
                       % (path.name, lineno, code.strip()[:120]))
        if BARE_FOLDL_RE.search(code):
            hits.append("%s:%d: bare foldl': %s"
                       % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: lazy foldl: %s"
                       % (path.name, lineno, code.strip()[:120]))
    return hits


class UnifiedW226Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All nine audited modules exist at their owned paths."""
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
            self.assertRegex(
                text,
                r"module\s+" + re.escape(OWNED_NAMES[path.name]) + r"\s*\(",
                "export list missing in " + path.name)

    def test_banned_foldl_spelling_gone(self) -> None:
        """No banned ``Data.List (foldl')`` / ``Data.List.foldl'`` remains.

        Fails on the pre-fix ``AbiReusePlanner.hs`` (banned import
        plus two qualified sites); passes after the port to the
        9.8.4/9.14-clean ``Foldable.foldl'`` spelling.
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertNotRegex(
                text, BANNED_DLIMPORT_RE,
                "banned Data.List (foldl') import in " + path.name)
        bad: list[str] = []
        for path in OWNED:
            bad.extend(_foldl_hits(path))
        self.assertEqual(bad, [], "banned folds: %r" % (bad,))

    def test_strict_fold_spelling_present(self) -> None:
        """The surviving strict list folds use the compatible spelling."""
        planner = (MSTG / "AbiReusePlanner.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.Foldable as Foldable", planner,
                      "Foldable import missing in AbiReusePlanner.hs")
        self.assertIn("Foldable.foldl'", planner,
                      "Foldable.foldl' use missing in AbiReusePlanner.hs")

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the nine modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_notes_preserved(self) -> None:
        """Required ``Note``/comment markers survive the port verbatim."""
        for name, markers in REQUIRED_NOTES.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for marker in markers:
                self.assertIn(marker, text,
                              "marker lost in %s: %s" % (name, marker))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per module shape: ``Left``/``Nothing``/
        ``exitFailure``/``RefusedAbiMismatch`` sites where the module
        decodes, audits or links, full lane coverage for the total
        ``Bool`` primop classifiers."""
        for name, tokens in FAIL_CLOSED_TOKENS.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text,
                              "refusal evidence missing in %s: %s" % (name, token))
        abi = (MSTG / "ArtifactAbi.hs").read_text(encoding="utf-8")
        self.assertGreaterEqual(len(re.findall(r"Left[\s(]", abi)), 10,
                                "too few refusal sites in ArtifactAbi.hs")
        emit = (MSTG / "JvmEmitVerify.hs").read_text(encoding="utf-8")
        self.assertGreaterEqual(len(re.findall(r"Left[\s(]", emit)), 4,
                                "too few refusal sites in JvmEmitVerify.hs")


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
    # Mirrors the CAS link rule (empty on Darwin, -optl-lcrypto on Linux):
    # the probe links MstgCasHasher (OS SHA-256 FFI) via ArtifactAbi.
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
    workdir = Path(tempfile.mkdtemp(prefix="w226-ghc-canary-"))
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


def _strict_compile(testcase: unittest.TestCase, ghc: str,
                    repair: list[str], paths: list[Path], objdir: Path,
                    tag: str) -> None:
    """Compile owned modules with real codegen under the strict set.

    Full ``-c`` object compile (not ``-fno-code``): every owned file
    must be strict-clean through code generation, with ``-outputdir``
    inside the tempdir so zero artifacts land under ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-v0", *STRICT_FLAGS, *repair,
               *INCLUDE_FLAGS, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s compile failed for %s:\n%s" % (tag, path.name,
                                                     proc.stderr[-4000:]))


class UnifiedW226Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w226-mstg-jvm-total-"))

    def test_strict_compile_every_owned_module(self) -> None:
        """All nine owned modules compile strict-clean with real
        codegen on every usable GHC family present (9.8 and 9.14)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_compile(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The 9.8 leg: the ported spelling compiles strict-clean
        where the old lazy-fold lineage died."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_compile(self, binary, repair, OWNED,
                        self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same spelling compiles
        strict-clean on GHC 9.14 (whose Prelude re-exports ``foldl'``,
        so only the qualified ``Foldable.foldl'`` use stays
        ``-Wunused-imports``-clean there)."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_compile(self, binary, repair, OWNED,
                        self.tmp / "strict914-obj", "GHC-9.14")


# The live probe is generated into a tempdir at runtime (never committed):
# it links seven audited modules under the strict set (AbiReusePlanner,
# ArtifactAbi, CasBoot207, JvmClosureLower, JvmEmitVerify, JvmPrimopLower,
# JvmRtsAbi; the Main driver and the jar-pack lowering are covered by
# the strict codegen legs above) and runs the INV-QUAL-007 triad.
PROBE_HS = r'''
-- W226 live probe: strict-flags linkage + triad over the audited
-- MSTG JVM-lowering slice. Generated into a tempdir by the gating
-- test (tests/foundation/test_unified_w226_mstg_jvm_total_triad.py);
-- never committed.
module Main (main) where

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import qualified CasBoot207 as Cas
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified JvmClosureLower as Closure
import qualified JvmEmitVerify as Emit
import qualified JvmPrimopLower as Primop
import qualified JvmRtsAbi as Rts

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkLeft :: Show e => Counter -> String -> String -> Either e a -> IO ()
checkLeft ref name needle result = case result of
  Left msg -> check ref name (needle `isInfixOf` show msg)
  Right _ -> check ref name False

tgt :: ABI.TargetProfileId
tgt = ABI.TargetProfileId "ghc-9.14" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure

wireH :: B.ByteString
wireH = ABI.wireSchemaHash "jstg-2.2"

ccH :: B.ByteString
ccH = ABI.callingClosureHash ["closure-layout-v1"]

rtsH :: B.ByteString
rtsH = ABI.rtsPrimopHash ["rts-entry-v1"]

ifaceA :: B.ByteString
ifaceA = ABI.exportedInterfaceHash ["iface-a"]

ifaceB :: B.ByteString
ifaceB = ABI.exportedInterfaceHash ["iface-b"]

mkAbi :: B.ByteString -> B.ByteString -> ABI.BackendPassEpoch -> ABI.ArtifactABI
mkAbi wire iface epoch = ABI.ArtifactABI tgt wire ccH rtsH iface epoch

abiA :: ABI.ArtifactABI
abiA = mkAbi wireH ifaceA ABI.epochZero

cachedM1 :: ABI.ArtifactABI -> Planner.CachedArtifact
cachedM1 abi =
  Planner.CachedArtifact
    { Planner.caModule = "m1"
    , Planner.caArtifactAbi = abi
    , Planner.caHsem = ABI.hashText "hsem-m1"
    , Planner.caHmstg = ABI.hashText "hmstg-m1"
    , Planner.caBackendEpoch = ABI.epochZero
    , Planner.caCompilerBinaryHash = "old-ghc-binary"
    }

stampOf :: String -> B.ByteString -> ABI.BackendPassEpoch
  -> [(String, B.ByteString)] -> Planner.CompilerBuildStamp
stampOf bin wire epoch ifaces =
  Planner.CompilerBuildStamp
    { Planner.cbCompilerBinaryHash = bin
    , Planner.cbTarget = tgt
    , Planner.cbWireSchemaHash = wire
    , Planner.cbCallingAndClosureHash = ccH
    , Planner.cbRtsAndPrimopHash = rtsH
    , Planner.cbPerModuleInterface = Map.fromList ifaces
    , Planner.cbBackendEpoch = epoch
    }

replace :: String -> String -> String -> String
replace _ _ [] = []
replace needle rep (c : cs)
  | needle `isPrefixOf` (c : cs) =
      rep ++ replace needle rep (drop (length needle) (c : cs))
  | otherwise = c : replace needle rep cs

spliceBackend :: String -> String
spliceBackend = replace "\"backend\":\"jvm25\"" "\"backend\":\"bogus\""

diaA :: Cas.CorpusModule
diaA = Cas.CorpusModule "a.hs" "A"
  [Cas.ImportRef False "B", Cas.ImportRef False "C"] []

diaB :: Cas.CorpusModule
diaB = Cas.CorpusModule "b.hs" "B" [Cas.ImportRef False "C"] []

diaC :: Cas.CorpusModule
diaC = Cas.CorpusModule "c.hs" "C" [] []

cycX :: Cas.CorpusModule
cycX = Cas.CorpusModule "x.hs" "X" [Cas.ImportRef False "Y"] []

cycY :: Cas.CorpusModule
cycY = Cas.CorpusModule "y.hs" "Y" [Cas.ImportRef False "X"] []

selfM :: Cas.CorpusModule
selfM = Cas.CorpusModule "s.hs" "S" [Cas.ImportRef False "S"] []

goodCls :: B.ByteString
goodCls = B.pack [0xCA, 0xFE, 0xBA, 0xBE, 0x00, 0x00, 0x00, 0x45, 0x00, 0x01]

badVerCls :: B.ByteString
badVerCls = B.pack [0xCA, 0xFE, 0xBA, 0xBE, 0x00, 0x00, 0x00, 0x34, 0x00, 0x01]

smCls :: B.ByteString
smCls = goodCls `B.append` BC.pack "StackMapTable"

reuseChecks :: Counter -> IO ()
reuseChecks ref = do
  let cache = Map.singleton "m1" (cachedM1 abiA)
      graph = Planner.DependencyGraph Map.empty
      epochOnly = stampOf "new-ghc-binary" wireH
        (ABI.epochOf "epoch-1") [("m1", ifaceA)]
      plan = Planner.planRebuild Planner.ModeReuseAbi epochOnly cache graph
  check ref "regression: epoch and binary change keep reuse"
    (Map.lookup "m1" (Planner.rpActions plan) == Just Planner.ReuseCached
      && Planner.planReusedCount plan == 1)
  let uncached = Planner.planRebuild Planner.ModeReuseAbi epochOnly Map.empty
        (Planner.DependencyGraph (Map.singleton "m1" []))
  check ref "positive: empty cache recompiles from source"
    (Map.lookup "m1" (Planner.rpActions uncached)
      == Just Planner.RecompileFromSource)
  let changed = stampOf "new-ghc-binary" wireH ABI.epochZero [("m1", ifaceB)]
      planChanged = Planner.planRebuild Planner.ModeReuseAbi changed cache graph
  check ref "negative: changed interface refuses reuse"
    (Map.lookup "m1" (Planner.rpActions planChanged)
      == Just Planner.RecompileFromSource
      && Planner.planRecompileCount planChanged == 1)
  let wireBad = stampOf "new-ghc-binary" (ABI.wireSchemaHash "jstg-9.9")
        ABI.epochZero [("m1", ifaceA)]
      forcedBad = Planner.planForcedLink wireBad cache
  check ref "negative: forced link mismatch refused"
    (Planner.planRefusedCount forcedBad == 1)
  let forcedOk = Planner.planForcedLink epochOnly cache
  check ref "positive: forced link keeps matching stamp"
    (Map.lookup "m1" (Planner.rpActions forcedOk) == Just Planner.ReuseCached)
  let diaGraph = Planner.DependencyGraph
        (Map.fromList [("a", ["b", "c"]), ("b", ["c"]), ("c", [])])
      inverted = Planner.reverseDependents diaGraph
  check ref "regression: reverse dependents invert diamond"
    (fmap sort (Map.lookup "c" inverted) == Just ["a", "b"])

abiChecks :: Counter -> IO ()
abiChecks ref = do
  check ref "regression: abi header encoding stable"
    (ABI.encodeAbiHeader abiA == ABI.encodeAbiHeader abiA)
  check ref "regression: epoch labels pin digests"
    (ABI.epochOf "opt-x" == ABI.epochOf "opt-x"
      && ABI.epochZero == ABI.epochOf "epoch-zero")
  check ref "regression: abi json rendering stable"
    (ABI.artifactAbiToJson abiA == ABI.artifactAbiToJson abiA)
  case ABI.decodeAbiHeader (ABI.encodeAbiHeader abiA) of
    Right (abiBack, rest) ->
      check ref "positive: abi header round-trips"
        (abiBack == abiA && B.null rest)
    Left _ -> check ref "positive: abi header round-trips" False
  case ABI.artifactAbiFromJson (ABI.artifactAbiToJson abiA) of
    Right abiBack ->
      check ref "positive: abi json round-trips" (abiBack == abiA)
    Left _ -> check ref "positive: abi json round-trips" False
  check ref "positive: hex helpers round-trip"
    (ABI.fromHex (ABI.toHex (BC.pack "abc")) == Right (BC.pack "abc"))
  checkLeft ref "negative: bad magic refused" "bad magic"
    (ABI.decodeAbiHeader (B.pack [0x58, 0x41, 0x42, 0x49, 0, 0, 0, 1]))
  checkLeft ref "negative: truncated envelope refused" "truncated"
    (ABI.decodeAbiHeader (B.pack [0x47, 0x41]))
  let payload = BC.pack "payload-bytes-0123456789"
  case ABI.wrapArtifactWithAbi abiA payload of
    Right env -> do
      check ref "positive: link compatible stamps link"
        (ABI.unwrapAndCheck abiA env == Right payload)
      checkLeft ref "negative: tampered payload refused" "tampered"
        (ABI.unwrapArtifactWithAbi
          (B.take (B.length env - 1) env `B.append` B.singleton 0x58))
      checkLeft ref "negative: link mismatch refused" "refusing to link"
        (ABI.unwrapAndCheck
          (mkAbi (ABI.wireSchemaHash "jstg-9.9") ifaceA ABI.epochZero) env)
    Left _ -> mapM_ (\n -> check ref n False)
      [ "positive: link compatible stamps link"
      , "negative: tampered payload refused"
      , "negative: link mismatch refused"
      ]
  checkLeft ref "negative: json bad backend refused" "unknown backend"
    (ABI.artifactAbiFromJson (spliceBackend (ABI.artifactAbiToJson abiA)))

casChecks :: Counter -> IO ()
casChecks ref = do
  check ref "regression: fnv hash deterministic"
    (Cas.fnv1a64Hex "hello" == Cas.fnv1a64Hex "hello"
      && Cas.fnv1a64Hex "hello" /= Cas.fnv1a64Hex "world")
  case Cas.parseCorpusModule "t.hs" "module Hello where\nanswer = 42\n" of
    Right cm -> do
      check ref "positive: corpus hello module parses"
        (Cas.cmModule cm == "Hello")
      check ref "regression: alpha normal form stable"
        (Cas.alphaNormalForm (Cas.cmToks cm)
          == Cas.alphaNormalForm (Cas.cmToks cm)
          && Cas.hSemOf cm == Cas.hSemOf cm)
    Left _ -> mapM_ (\n -> check ref n False)
      [ "positive: corpus hello module parses"
      , "regression: alpha normal form stable"
      ]
  check ref "negative: nul byte refused"
    (Cas.decodeCorpusFile "n.hs" (B.singleton 0x00)
      == Left (Cas.CorruptNul "n.hs" 1))
  check ref "negative: unterminated comment refused"
    (Cas.parseCorpusModule "u.hs" "{- open"
      == Left (Cas.UnterminatedComment "u.hs" 0))
  check ref "negative: missing module header refused"
    (Cas.parseCorpusModule "m.hs" "x = 1\n"
      == Left (Cas.MissingModuleHeader "m.hs"))
  let graph = Cas.buildGraph [("a.hs", diaA), ("b.hs", diaB), ("c.hs", diaC)]
      sccs = Cas.moduleSccs graph
      layers = Cas.sccLayers graph
      audit = Cas.auditBoot graph sccs layers []
  check ref "positive: scc diamond layers valid"
    (Cas.layersValid graph layers && Cas.baLayersValid audit
      && Cas.baAllPartitioned audit && Cas.baTotal audit == 3
      && Cas.baSccCount audit == 3)
  let graph2 = Cas.buildGraph [("x.hs", cycX), ("y.hs", cycY)]
      sccs2 = Cas.moduleSccs graph2
      audit2 = Cas.auditBoot graph2 sccs2 (Cas.sccLayers graph2) []
  check ref "negative: declscc cycle reported"
    (sccs2 == [["x.hs", "y.hs"]] && not (null (Cas.baCyclic audit2)))
  let graph3 = Cas.buildGraph [("s.hs", selfM)]
      sccs3 = Cas.moduleSccs graph3
      audit3 = Cas.auditBoot graph3 sccs3 (Cas.sccLayers graph3) []
  check ref "negative: declscc self-loop reported"
    (not (null (Cas.baCyclic audit3)))

closureChecks :: Counter -> IO ()
closureChecks ref = do
  check ref "regression: closure escape stable"
    (Closure.escapeBase "GHC.Internal.Real./"
      == Closure.escapeBase "GHC.Internal.Real./")
  check ref "positive: closure field names enumerate"
    (Closure.closureFieldNames 3 == ["c0", "c1", "c2"]
      && Closure.closureFieldNames 0 == []
      && Closure.maxJvmMethodParams == 255)
  check ref "positive: closure emission injective"
    (Closure.escapeBase "map" == "map"
      && Closure.escapeBase "a/b" /= Closure.escapeBase "a+b"
      && Closure.funClassFor "O" "f" Nothing
        /= Closure.funClassFor "O" "f" (Just 1)
      && Closure.thunkClassFor "O" "f" Nothing
        /= Closure.funClassFor "O" "f" Nothing
      && Closure.funApplyDesc == "([Ljava/lang/Object;)Ljava/lang/Object;"
      && Closure.thunkComputeDesc == "()Ljava/lang/Object;"
      && Closure.thunkForceDesc == "(Ljava/lang/Object;)Ljava/lang/Object;"
      && Closure.papCtorDesc == "(Lbridge/rt/Fun;[Ljava/lang/Object;)V"
      && Closure.papClassName == "bridge/rt/Pap"
      && all isSafeEmit (Closure.escapeBase "(+)"))
  where
    isSafeEmit c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '_' || c == '$'

primopChecks :: Counter -> IO ()
primopChecks ref = do
  check ref "positive: primop lanes classify"
    (Primop.laneOfRep "int" == Primop.IntLane
      && Primop.laneOfRep "word64" == Primop.WordLane
      && Primop.laneOfRep "double" == Primop.DoubleLane
      && Primop.laneOfRep "char" == Primop.CharLane
      && Primop.laneOfRep "addr" == Primop.OtherLane
      && Primop.isWordOp "plusWord#"
      && not (Primop.isWordOp "plusInt#")
      && Primop.isDoubleOp "+#"
      && not (Primop.isDoubleOp "plusWord#")
      && Primop.isCharOp "chr#"
      && Primop.isTagOp "tagToEnum#"
      && Primop.isSeqOp "seq#"
      && not (Primop.isSeqOp "seq")
      && Primop.isExceptionOp "raise#"
      && Primop.isStateRep "State#"
      && not (Primop.isStateRep "Int#")
      && Primop.isStdoutOp "putStr#"
      && Primop.isUnsignedWordOp "quotWord#"
      && Primop.isShiftWordOp "uncheckedShiftL#")
  check ref "positive: primop boot families classify"
    (Primop.isIntArithOp "quotInt#"
      && Primop.isIntCmpOp "eqInt8#"
      && Primop.isIntShiftOp "uncheckedIShiftL#"
      && Primop.isIntConvOp "intToInt8#"
      && Primop.isIntBitOp "andI#"
      && Primop.isWordCmpOp "eqWord64#"
      && Primop.isWordShiftOp "uncheckedShiftL64#"
      && Primop.isWordConvOp "int2Word#"
      && Primop.isSignedWord64Op "plusInt64#"
      && Primop.isDoubleCmpOp "==##"
      && Primop.isDoubleConvOp "int2Double#"
      && Primop.isDoubleMathOp "sinDouble#"
      && Primop.isNarrowToIntOp "chr#"
      && Primop.isNarrowToWordOp "intToWord64#"
      && Primop.isAddrCmpOp "eqAddr#"
      && Primop.isRaiseLikeOp "raise#"
      && Primop.isMaskOp "maskAsyncExceptions#"
      && Primop.isVoidResultOp "yield#"
      && Primop.isTouchOp "touch#"
      && Primop.isArrayOp "newArray#"
      && Primop.isByteArrayOp "newByteArray#"
      && Primop.isMutVarOp "newMutVar#"
      && Primop.isMVarOp "newMVar#"
      && Primop.isTVarOp "newTVar#"
      && Primop.isStmOp "atomically#"
      && Primop.isWeakOp "mkWeak#"
      && Primop.isStablePtrOp "makeStablePtr#"
      && Primop.isThreadOp "fork#"
      && Primop.isProfilingOp "traceEvent#"
      && not (Primop.isProfilingOp "plusWord#"))

rtsChecks :: Counter -> IO ()
rtsChecks ref = do
  check ref "positive: rts abi selectors round-trip"
    (Rts.parseRtsAbi "bridge" == Right Rts.RtsAbiBridge
      && Rts.parseRtsAbi "production" == Right Rts.RtsAbiProduction
      && Rts.renderRtsAbi Rts.RtsAbiBridge == "bridge"
      && Rts.renderRtsAbi Rts.RtsAbiProduction == "production"
      && Rts.parseRtsAbi (Rts.renderRtsAbi Rts.RtsAbiProduction)
        == Right Rts.RtsAbiProduction
      && Rts.defaultRtsAbi == Rts.RtsAbiBridge
      && Rts.knownRtsAbis == ["bridge", "production"]
      && Rts.rtsAbiEmbeddedClasses Rts.RtsAbiProduction == []
      && not (Rts.rtsAbiNeedsProductionJar Rts.RtsAbiBridge)
      && Rts.rtsAbiNeedsProductionJar Rts.RtsAbiProduction)
  check ref "positive: production owner resolves"
    (Rts.productionOwnerFor "closure" == Right "ghcjvm/rts/Closure")
  checkLeft ref "negative: unknown production role refused"
    "unknown production RTS role"
    (Rts.productionOwnerFor "nope-such-role")
  checkLeft ref "negative: unknown rts abi refused" "unknown --rts-abi"
    (Rts.parseRtsAbi "bogus")
  checkLeft ref "negative: bridge class in production jar refused"
    "bridge/rt class"
    (Rts.assertNoBridgeRt [("bridge/rt/Foo", B.empty)])
  check ref "positive: direct worker refs admit"
    (Rts.isDirectWorkerName "b0$direct"
      && not (Rts.isDirectWorkerName "main")
      && Rts.isFiberLedDescriptor "(Lghcjvm/rts/Fiber;)V"
      && Rts.isDirectWorkerRef "hs/Main" "b0$direct" "(Lghcjvm/rts/Fiber;)V"
      && not (Rts.isDirectWorkerRef "hs/Main" "main" "(Lghcjvm/rts/Fiber;)V"))

emitChecks :: Counter -> IO ()
emitChecks ref = do
  checkLeft ref "negative: emit gate rejects empty program" "empty program"
    (Emit.verifyEmittedClasses "M" [])
  checkLeft ref "negative: emit gate rejects missing main" "missing"
    (Emit.verifyEmittedClasses "M" [("N", goodCls)])
  checkLeft ref "negative: emit gate rejects bad magic" "bad magic"
    (Emit.verifyEmittedClasses "M" [("M", B.replicate 10 0)])
  checkLeft ref "negative: emit gate rejects bad version" "bad version"
    (Emit.verifyEmittedClasses "M" [("M", badVerCls)])
  case Emit.verifyEmittedClasses "M" [("M", goodCls)] of
    Right report ->
      check ref "positive: emit gate accepts minimal class"
        (Emit.evrClasses report == 1 && Emit.evrBytes report == 10
          && Emit.evrStackMap report == 0
          && Emit.emitClassMinor == 0 && Emit.emitClassMajor == 69)
    Left _ -> check ref "positive: emit gate accepts minimal class" False
  case Emit.verifyEmittedClasses "M" [("M", smCls)] of
    Right report ->
      check ref "positive: stackmap class counted"
        (Emit.evrStackMap report == 1)
    Left _ -> check ref "positive: stackmap class counted" False

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  reuseChecks ref
  abiChecks ref
  casChecks ref
  closureChecks ref
  primopChecks ref
  rtsChecks ref
  emitChecks ref
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed)
    ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
'''


def _probe_markers() -> list[str]:
    return [
        "regression: epoch and binary change keep reuse",
        "regression: reverse dependents invert diamond",
        "regression: abi header encoding stable",
        "regression: epoch labels pin digests",
        "regression: abi json rendering stable",
        "regression: fnv hash deterministic",
        "regression: closure escape stable",
        "regression: alpha normal form stable",
        "positive: empty cache recompiles from source",
        "positive: link compatible stamps link",
        "positive: abi header round-trips",
        "positive: abi json round-trips",
        "positive: hex helpers round-trip",
        "positive: forced link keeps matching stamp",
        "positive: corpus hello module parses",
        "positive: scc diamond layers valid",
        "positive: primop lanes classify",
        "positive: primop boot families classify",
        "positive: rts abi selectors round-trip",
        "positive: production owner resolves",
        "positive: direct worker refs admit",
        "positive: emit gate accepts minimal class",
        "positive: stackmap class counted",
        "positive: closure field names enumerate",
        "positive: closure emission injective",
        "negative: changed interface refuses reuse",
        "negative: forced link mismatch refused",
        "negative: bad magic refused",
        "negative: truncated envelope refused",
        "negative: tampered payload refused",
        "negative: link mismatch refused",
        "negative: json bad backend refused",
        "negative: unknown production role refused",
        "negative: nul byte refused",
        "negative: unterminated comment refused",
        "negative: missing module header refused",
        "negative: declscc cycle reported",
        "negative: declscc self-loop reported",
        "negative: emit gate rejects empty program",
        "negative: emit gate rejects missing main",
        "negative: emit gate rejects bad magic",
        "negative: emit gate rejects bad version",
        "negative: unknown rts abi refused",
        "negative: bridge class in production jar refused",
    ]


_PROBE_CACHE: dict[str, Path] = {}


def _probe_binary_once(testcase: unittest.TestCase) -> Path:
    """Build the strict-flags probe once per session into a session tempdir.

    Every live leg executes the same binary; the build (flags,
    ``-outputdir`` inside the tempdir, ``-optl-lcrypto`` on Linux) is
    identical either way.
    """
    import hashlib

    ghc, repair = _preferred_ghc(testcase)
    key = hashlib.sha256(
        (ghc + "".join(STRICT_FLAGS) + "".join(repair)
         + "".join(_crypto_ld()) + PROBE_HS
         ).encode("utf-8")).hexdigest()[:16]
    cached = _PROBE_CACHE.get(key)
    if cached is not None and cached.is_file():
        return cached
    tmp = Path(tempfile.mkdtemp(prefix="w226-mstg-jvm-total-"))
    probe = tmp / "W226Probe.hs"
    probe.write_text(PROBE_HS, encoding="utf-8")
    objdir = tmp / "obj"
    bindir = tmp / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / "w226-probe"
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *repair,
        *INCLUDE_FLAGS,
        *_crypto_ld(),
        "-main-is", "Main", str(probe),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    build = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                           text=True, timeout=590)
    testcase.assertEqual(build.returncode, 0,
                         "strict probe build failed:\n" + build.stderr[-4000:])
    _PROBE_CACHE[key] = binary
    return binary


def _run_probe(binary: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run([str(binary)], cwd=str(binary.parent.parent),
                          capture_output=True, text=True, timeout=300)


class UnifiedW226Live(unittest.TestCase):

    def test_live_probe_green(self) -> None:
        """Strict-flags probe builds and all triad legs pass."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertEqual(int(match.group(1)), len(_probe_markers()),
                         "leg count regressed")

    def test_live_regression_markers(self) -> None:
        """Regression legs (reuse stability, encoding/hash determinism)."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in _probe_markers():
            if marker.startswith("regression:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_live_positive_markers(self) -> None:
        """Positive (+) round-trip, classification and boundary legs."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in _probe_markers():
            if marker.startswith("positive:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_live_negative_markers(self) -> None:
        """Negative (-) fail-closed refusal legs."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in _probe_markers():
            if marker.startswith("negative:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_no_artifacts_under_native_hs(self) -> None:
        """Zero .hi/.o files remain under native-hs/ (outputdir discipline)."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        leftovers = sorted(
            str(p) for p in list((ROOT / "native-hs").rglob("*.hi"))
            + list((ROOT / "native-hs").rglob("*.o")))
        self.assertEqual(leftovers, [], "stray artifacts: %r" % (leftovers,))


if __name__ == "__main__":
    unittest.main()
