# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 206 bare-foldl' port across mstg coresem/wire/cas.

Goal 0037 unified-GHC-single-binary hardening across six owned modules:
``native-hs/mstg/CoreSemDriver.hs``, ``native-hs/mstg/CoreSemHasher.hs``,
``native-hs/mstg/DualWireCodec.hs``,
``native-hs/mstg/GHC/Driver/DeclScc.hs``,
``native-hs/mstg/LegacyHiProjector.hs`` and
``native-hs/mstg/PkgCasSlice17.hs``.

Audit contract (static legs, no toolchain needed): every owned module
compiles under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints``) on GHC 9.8.4 and GHC 9.14, uses the
version-compatible ``import qualified Data.List (foldl')`` spelling
wherever a strict left fold is needed, carries an explicit export
list, calls zero partial Prelude names, and refuses corrupt wire
bytes, dictionary mismatches and dependency cycles with ``Left``
(``Maybe``-``Nothing`` for the DeclScc layer index), fail closed,
never a crash.

Regression: every owned module used bare ``foldl'`` with no
``Data.List`` import at all. GHC 9.14 accepts it (its Prelude
re-exports ``foldl'``) but GHC 9.8.4 rejects it with ``Variable not
in scope: foldl'`` under the strict gate. The fix uses the sibling
spelling -- ``import qualified Data.List (foldl')`` plus
``Data.List.foldl'`` at all 24 use sites -- which typechecks
``-Werror``-clean on both compilers. These legs fail on the pre-fix
text (missing qualified import, bare ``foldl'`` tokens present) and
pin the byte-level consequence (the GHC 9.8.4 strict typecheck that
died before the fix, and the 27/27 live probe below).

Positive (+): valid boundary inputs across the audited path -- all
four portable modules typecheck ``-fno-code`` under strict flags on
both GHCs; STree binary/text projections round-trip (including the
empty-atom boundary); the legacy-HI projector round-trips records
(including the empty-list boundary); Slice 17 trains deterministically,
re-encodes byte-identically, round-trips, and keys the CAS object by
SHA-256 of the uncompressed payload; DeclScc layers the acyclic
diamond validly with full partition coverage and resolves every file
through the strict layer index.

Negative (-): malformed inputs fail closed deterministically -- bad
magic, truncated headers, trailing bytes, legacy-HI magic/truncation/
checksum corruption, empty Slice 17 corpora and payloads, corrupt
frames, wrong-dictionary decodes, and DeclScc 2-cycles and self-loops
are all refused loudly (nonzero-failure markers, no silent
miscompilation, zero crashes).

Scope note: ``CoreSemHasher``/``CoreSemDriver`` are pinned to the
GHC 9.14 GHC API by their module headers (INV-COMP-001), so their
live strict/probe legs are scoped to the four portable modules;
both GHC-API modules carry the same qualified spelling plus static
legs. Two out-of-scope blockers are pinned by
``test_external_blockers_scope_ghc_api_legs`` and must stay failing
until their owners fix them: the pre-existing ``-Widentities``
failure in unowned ``CoreSemCache.hs`` (both GHCs) and the GHC 9.8.4
GHC-API gap (``Language.Haskell.Syntax.Specificity``,
``BreakpointId``).

Live legs compile a generated probe (written to a tempdir, never
committed) with the strict set, ``-outputdir`` inside the tempdir,
and ``-optl-lcrypto`` on Linux, then run it and require every marker
above. Zero ``.hi``/``.o`` files may remain under ``native-hs/``.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment (ghcup bindists inside ``nix develop``)
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable.
"""

from __future__ import annotations

import hashlib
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

OWNED = [
    MSTG / "CoreSemDriver.hs",
    MSTG / "CoreSemHasher.hs",
    MSTG / "DualWireCodec.hs",
    MSTG / "GHC" / "Driver" / "DeclScc.hs",
    MSTG / "LegacyHiProjector.hs",
    MSTG / "PkgCasSlice17.hs",
]

OWNED_NAMES = {
    "CoreSemDriver.hs": "CoreSemDriver",
    "CoreSemHasher.hs": "CoreSemHasher",
    "DualWireCodec.hs": "DualWireCodec",
    "DeclScc.hs": "GHC.Driver.DeclScc",
    "LegacyHiProjector.hs": "LegacyHiProjector",
    "PkgCasSlice17.hs": "PkgCasSlice17",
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

# Portable modules with a dependency closure that is strict-clean on
# both GHCs: these carry the live -fno-code and probe legs. The two
# GHC-API modules are scoped by test_external_blockers_scope_ghc_api_legs.
PURE_STRICT = [
    MSTG / "DualWireCodec.hs",
    MSTG / "LegacyHiProjector.hs",
    MSTG / "PkgCasSlice17.hs",
    MSTG / "GHC" / "Driver" / "DeclScc.hs",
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
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
UNQUAL_FOLDL_IMPORT_RE = re.compile(r"(?m)^import\s+Data\.List\s*\([^)]*foldl'")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class UnifiedW206Static(unittest.TestCase):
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

    def test_foldl_compat_spelling(self) -> None:
        """Strict left folds use the 9.8.4/9.14-compatible qualified spelling."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", text,
                              "qualified foldl' import missing in " + path.name)
            self.assertNotRegex(
                text, UNQUAL_FOLDL_IMPORT_RE,
                "unqualified foldl' import in " + path.name)
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if "Data.List.foldl'" in code:
                    continue
                if BARE_FOLDL_RE.search(code):
                    bad.append("%s:%d: bare foldl': %s"
                               % (path.name, lineno, code.strip()[:120]))
                if LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: lazy foldl: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the six modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag/synthetic findings on slice.

        ``note-duplicate`` is out of scope: ``PkgCasSlice17`` carries a
        pre-existing duplicate ``Note [B3 PkgCas Slices Perf]`` (defs at
        the canonical-dictionary and bit-codec sections, zero
        cross-references) that this foldl' port does not touch.
        """
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per module shape: ``Either``-``Left`` sites
        where the module decodes or audits, ``Maybe``-``Nothing`` plus
        audit delegation for the thin DeclScc re-export wrapper (its
        ``Either`` legs live in ``CasBoot207`` and are pinned live by
        the cycle/self-loop probe markers)."""
        either_owned = [path for path in OWNED
                        if path.name != "DeclScc.hs"]
        for path in either_owned:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 3,
                               "too few refusal sites in " + path.name)
        decl = (MSTG / "GHC" / "Driver" / "DeclScc.hs").read_text(
            encoding="utf-8")
        self.assertIn("Nothing", decl,
                      "layerIndexOf must refuse double-claimed files")
        for token in ("partitionUnits", "auditBoot", "layersValid"):
            self.assertIn(token, decl,
                          "audit delegation missing in DeclScc.hs: " + token)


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
    # the probe links PkgCasHash (SHA-256 FFI) via PkgCasSlice17.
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
    workdir = Path(tempfile.mkdtemp(prefix="w206-ghc-canary-"))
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
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               "-inative-hs/mstg", "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


class UnifiedW206Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w206-mstg-foldl-"))

    def test_strict_typecheck_pure_modules(self) -> None:
        """The four portable modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, PURE_STRICT,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The pre-fix text died with ``Variable not in scope: foldl'``
        on GHC 9.8.4; the qualified spelling compiles there."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, PURE_STRICT,
                         self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same spelling compiles under
        the strict set on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, PURE_STRICT,
                         self.tmp / "strict914-obj", "GHC-9.14")

    def test_external_blockers_scope_ghc_api_legs(self) -> None:
        """Pin the two out-of-scope blockers that keep the GHC-API
        modules out of the live strict legs (unowned
        ``CoreSemCache.hs`` ``-Widentities`` failure on both GHCs;
        GHC 9.8.4 GHC-API gap in ``CoreSemHasher``). If this test
        fails, the blockers are gone: promote ``CoreSemHasher`` and
        ``CoreSemDriver`` into the live strict and probe legs."""
        cache = MSTG / "CoreSemCache.hs"
        self.assertIn("hexDig . fromIntegral", cache.read_text(encoding="utf-8"),
                      "blocker moved: re-audit CoreSemCache -Widentities")
        hasher = (MSTG / "CoreSemHasher.hs").read_text(encoding="utf-8")
        self.assertIn(
            "import qualified Language.Haskell.Syntax.Specificity as Spec",
            hasher, "blocker moved: re-audit 9.8.4 Specificity gap")
        self.assertIn("BreakpointId", hasher,
                      "blocker moved: re-audit 9.8.4 BreakpointId gap")
        objdir = self.tmp / "blocker-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        cmd = [self.ghc, "--make", "-fno-code", *STRICT_FLAGS, *self.repair,
               "-package", "ghc", "-inative-hs/mstg",
               "-c", str(MSTG / "CoreSemHasher.hs"),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        self.assertNotEqual(
            proc.returncode, 0,
            "blocker gone: promote CoreSemHasher/CoreSemDriver to live legs")
        self.assertIn("CoreSemCache.hs", proc.stderr,
                      "blocker changed shape: re-audit:\n"
                      + proc.stderr[-2000:])
        owned_errs = [line for line in proc.stderr.splitlines()
                      if re.search(r"CoreSem(Driver|Hasher)\.hs.*(error|warning)",
                                   line)]
        self.assertEqual(owned_errs, [],
                         "owned-module diagnostic leaked: %r" % (owned_errs,))


# The live probe is generated into a tempdir at runtime (never committed):
# it links the four portable audited modules under the strict set and runs
# the INV-QUAL-007 triad end to end.
PROBE_HS = r'''
-- W206 live probe: strict-flags linkage + triad over the four portable
-- audited modules (DualWireCodec, LegacyHiProjector, PkgCasSlice17,
-- GHC.Driver.DeclScc). Generated into a tempdir by the gating test
-- (tests/foundation/test_unified_w206_mstg_foldl_triad.py); never committed.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DualWireCodec
  ( IsResumableIr (..)
  , STree (..)
  , decodeBinary
  , encodeBinary
  , freezeBin
  , freezeTxt
  , thawBin
  , thawTxt
  )
import GHC.Driver.DeclScc
  ( BootAudit (..)
  , CorpusModule (..)
  , ImportRef (..)
  , auditBoot
  , countLayerMembers
  , layerIndexOf
  , layersValid
  , partitionUnits
  , sccMemberSet
  )
import LegacyHiProjector
  ( Assoc (..)
  , FixitySpec (..)
  , IfaceRecord (..)
  , LegacyHiBlob (..)
  , Role (..)
  , decodeLegacyHi
  , projectLegacyHi
  )
import PkgCasHash (sha256)
import PkgCasSlice17
  ( casObjectKey17
  , decodeCompressedCas
  , dictDigest17
  , encodeCompressedCas
  , trainCanonicalDict
  )

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkLeft :: Show a => Counter -> String -> String -> Either a b -> IO ()
checkLeft ref name needle result = case result of
  Left msg -> check ref name (needle `isInfixOf` show msg)
  Right _ -> check ref name False

data ProbeIr = ProbeIr STree deriving (Eq, Show)

instance IsResumableIr ProbeIr where
  irMagic _ = "PRB1"
  irPhase _ = "probe"
  toTree (ProbeIr t) = t
  fromTree t = Right (ProbeIr t)

sampleTree :: STree
sampleTree =
  SList [SAtom "probe", SList [SAtom "nested", SAtom "uni-λ"], SAtom ""]

recA :: IfaceRecord
recA = IfaceRecord
  { irModule = "Main"
  , irOccName = "answer"
  , irNameSpace = "v"
  , irTypeRepr = "Int"
  , irRoles = [RoleNominal, RoleRepresentational, RolePhantom]
  , irStrictness = "strict"
  , irDemand = "demand"
  , irFixity = FixitySpec AssocLeft 3
  , irHSig = BSC.pack "sig-bytes-aaaaaaaaaaaaaaaa"
  , irHSem = BSC.pack "sem-bytes-bbbbbbbbbbbbbbbb"
  }

recB :: IfaceRecord
recB = IfaceRecord
  { irModule = "Lib"
  , irOccName = "uni-λ-op"
  , irNameSpace = "v"
  , irTypeRepr = "String -> String"
  , irRoles = []
  , irStrictness = ""
  , irDemand = ""
  , irFixity = NoFixity
  , irHSig = B.empty
  , irHSem = BSC.pack "x"
  }

trainBlobs :: [B.ByteString]
trainBlobs =
  [ BSC.pack ("slice17-training-blob-" ++ show i ++ "-0123456789abcdef")
  | i <- ([1 .. 8] :: [Int])
  ]

altBlobs :: [B.ByteString]
altBlobs =
  [ BSC.pack ("slice17-foreign-blob-" ++ show i ++ "-fedcba9876543210")
  | i <- ([1 .. 8] :: [Int])
  ]

payload :: B.ByteString
payload = BSC.pack (concat (replicate 16 "hello-world-payload-0123456789;"))

diaA, diaB, diaC, cycX, cycY, selfM :: CorpusModule
diaA = CorpusModule "a.hs" "A" [ImportRef False "B", ImportRef False "C"] []
diaB = CorpusModule "b.hs" "B" [ImportRef False "C"] []
diaC = CorpusModule "c.hs" "C" [] []
cycX = CorpusModule "x.hs" "X" [ImportRef False "Y"] []
cycY = CorpusModule "y.hs" "Y" [ImportRef False "X"] []
selfM = CorpusModule "s.hs" "S" [ImportRef False "S"] []

runSlices :: Counter -> IO ()
runSlices ref =
  case (trainCanonicalDict trainBlobs, trainCanonicalDict trainBlobs) of
    (Right d1, Right d2) -> do
      check ref "regression: retrain pins identical digest"
        (dictDigest17 d1 == dictDigest17 d2)
      case (encodeCompressedCas d1 payload, encodeCompressedCas d1 payload) of
        (Right f1, Right f2) -> do
          check ref "regression: repeated encode byte-identical" (f1 == f2)
          check ref "positive: cas key is sha256 of payload"
            (casObjectKey17 payload == sha256 payload)
          check ref "positive: slice17 round-trip"
            (decodeCompressedCas d1 f1 == Right payload)
          checkLeft ref "negative: slice17 corrupt frame refused" "s17-magic"
            (decodeCompressedCas d1 (B.cons 0x58 (B.drop 1 f1)))
          case trainCanonicalDict altBlobs of
            Right dBad -> checkLeft ref "negative: slice17 wrong-dict refused"
              "s17-dict" (decodeCompressedCas dBad f1)
            Left _ -> check ref "negative: slice17 wrong-dict refused" False
        _ -> mapM_ (\n -> check ref n False)
          [ "regression: repeated encode byte-identical"
          , "positive: cas key is sha256 of payload"
          , "positive: slice17 round-trip"
          , "negative: slice17 corrupt frame refused"
          , "negative: slice17 wrong-dict refused"
          ]
    _ -> mapM_ (\n -> check ref n False)
      [ "regression: retrain pins identical digest"
      , "regression: repeated encode byte-identical"
      , "positive: cas key is sha256 of payload"
      , "positive: slice17 round-trip"
      , "negative: slice17 corrupt frame refused"
      , "negative: slice17 wrong-dict refused"
      ]

wireChecks :: Counter -> IO ()
wireChecks ref = do
  let enc = encodeBinary "PRB1" sampleTree
  check ref "regression: stree binary encoding stable"
    (enc == encodeBinary "PRB1" sampleTree)
  check ref "positive: stree binary round-trip"
    (decodeBinary "PRB1" enc == Right sampleTree)
  checkLeft ref "negative: bad magic refused" "bad magic"
    (decodeBinary "PRB1" (B.cons 0x58 (B.drop 1 enc)))
  checkLeft ref "negative: truncated binary refused" "decodeBinary"
    (decodeBinary "PRB1" (B.take 5 enc))
  checkLeft ref "negative: trailing bytes refused" "trailing bytes"
    (decodeBinary "PRB1" (B.append enc (B.singleton 0x00)))
  check ref "regression: stree text rendering stable"
    (freezeTxt (ProbeIr sampleTree) == freezeTxt (ProbeIr sampleTree))
  check ref "positive: stree text round-trip"
    (thawTxt (ProbeIr sampleTree) (freezeTxt (ProbeIr sampleTree))
      == Right (ProbeIr sampleTree))
  check ref "positive: stree freeze-bin round-trip"
    (thawBin (ProbeIr sampleTree) (freezeBin (ProbeIr sampleTree))
      == Right (ProbeIr sampleTree))

legacyChecks :: Counter -> IO ()
legacyChecks ref = do
  let blob = projectLegacyHi [recB, recA]
  check ref "positive: legacy-hi round-trip"
    (decodeLegacyHi blob == Right (LegacyHiBlob 1 [recB, recA]))
  check ref "positive: legacy-hi empty round-trip"
    (decodeLegacyHi (projectLegacyHi []) == Right (LegacyHiBlob 1 []))
  checkLeft ref "negative: legacy-hi bad magic refused" "bad magic"
    (decodeLegacyHi (B.cons 0x00 (B.drop 1 blob)))
  checkLeft ref "negative: legacy-hi truncated refused" "LegacyHi"
    (decodeLegacyHi (B.take 3 blob))
  case B.unsnoc blob of
    Just (front, lastB) ->
      checkLeft ref "negative: legacy-hi checksum mismatch refused"
        "checksum mismatch"
        (decodeLegacyHi (B.append front (B.singleton (lastB `xor` 0xFF))))
    Nothing -> check ref "negative: legacy-hi checksum mismatch refused" False

declChecks :: Counter -> IO ()
declChecks ref = do
  let (graph, sccs, layers) =
        partitionUnits [("a.hs", diaA), ("b.hs", diaB), ("c.hs", diaC)]
      audit = auditBoot graph sccs layers []
  check ref "positive: declscc acyclic layers valid"
    (layersValid graph layers && baLayersValid audit)
  check ref "positive: declscc partition covers all nodes"
    (baAllPartitioned audit && baTotal audit == 3)
  check ref "regression: layer helpers agree with naive counts"
    (countLayerMembers layers == sum (map length (concat layers))
      && sccMemberSet sccs == Set.fromList (concat sccs))
  case layerIndexOf layers of
    Just m -> check ref "regression: layer index resolves every file once"
      (Map.size m == 3
        && Map.lookup "c.hs" m == Just 0
        && Map.lookup "a.hs" m == Just 2)
    Nothing -> check ref "regression: layer index resolves every file once" False
  let (graph2, sccs2, layers2) = partitionUnits [("x.hs", cycX), ("y.hs", cycY)]
      audit2 = auditBoot graph2 sccs2 layers2 []
  check ref "negative: declscc cycle reported"
    (not (null (baCyclic audit2)) && sccs2 == [["x.hs", "y.hs"]])
  let (graph3, sccs3, layers3) = partitionUnits [("s.hs", selfM)]
      audit3 = auditBoot graph3 sccs3 layers3 []
  check ref "negative: declscc self-loop reported"
    (not (null (baCyclic audit3)))

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  runSlices ref
  wireChecks ref
  legacyChecks ref
  declChecks ref
  checkLeft ref "negative: slice17 empty corpus refused" "s17-corpus"
    (trainCanonicalDict [])
  case trainCanonicalDict trainBlobs of
    Right d -> checkLeft ref "negative: slice17 empty payload refused"
      "s17-payload" (encodeCompressedCas d B.empty)
    Left _ -> check ref "negative: slice17 empty payload refused" False
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed)
    ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
'''


def _probe_markers() -> list[str]:
    return [
        "regression: retrain pins identical digest",
        "regression: repeated encode byte-identical",
        "regression: stree binary encoding stable",
        "regression: stree text rendering stable",
        "regression: layer helpers agree with naive counts",
        "regression: layer index resolves every file once",
        "positive: cas key is sha256 of payload",
        "positive: slice17 round-trip",
        "positive: stree binary round-trip",
        "positive: stree text round-trip",
        "positive: stree freeze-bin round-trip",
        "positive: legacy-hi round-trip",
        "positive: legacy-hi empty round-trip",
        "positive: declscc acyclic layers valid",
        "positive: declscc partition covers all nodes",
        "negative: slice17 corrupt frame refused",
        "negative: slice17 wrong-dict refused",
        "negative: bad magic refused",
        "negative: truncated binary refused",
        "negative: trailing bytes refused",
        "negative: legacy-hi bad magic refused",
        "negative: legacy-hi truncated refused",
        "negative: legacy-hi checksum mismatch refused",
        "negative: declscc cycle reported",
        "negative: declscc self-loop reported",
        "negative: slice17 empty corpus refused",
        "negative: slice17 empty payload refused",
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
    tmp = Path(tempfile.mkdtemp(prefix="w206-mstg-foldl-"))
    probe = tmp / "W206Probe.hs"
    probe.write_text(PROBE_HS, encoding="utf-8")
    objdir = tmp / "obj"
    bindir = tmp / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / "w206-probe"
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *repair,
        "-inative-hs/mstg",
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


class UnifiedW206Live(unittest.TestCase):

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
        """Regression legs (retrain/encode determinism, helper agreement)."""
        binary = _probe_binary_once(self)
        proc = _run_probe(binary)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in _probe_markers():
            if marker.startswith("regression:"):
                self.assertIn(marker, output, "missing: " + marker)

    def test_live_positive_markers(self) -> None:
        """Positive (+) corpus, round-trip, key-identity and boundary legs."""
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
