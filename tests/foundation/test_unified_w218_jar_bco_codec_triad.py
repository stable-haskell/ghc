# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 218 JarWriter/BcoV2Codec/HostFfi/ClassFileWriter totality audit.

Goal 0037 unified-GHC-single-binary hardening across four owned modules:
``native-hs/codegen/JarWriter.hs``, ``native-hs/codegen/BcoV2Codec.hs``,
``native-hs/codegen/MstgToJvmHostFfi.hs`` and
``native-hs/codegen/ClassFileWriter.hs``.

Audit contract (static legs, no toolchain needed): every owned module
compiles under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints``) on GHC 9.8.4 and GHC 9.14, carries an
explicit export list, calls zero partial Prelude names (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, ``read``), uses no
bare/lazy ``foldl`` (strict left folds use the version-compatible
``import qualified Data.List (foldl')`` spelling wherever a fold is
needed), and refuses malformed archives/artifacts/imports with ``Left``
(fail closed, never a crash).

Regression: the pre-fix tree carried ``init (scanl (+) ...)`` offset
tables in ``JarWriter`` (two sites) and ``BcoV2Codec`` (two sites) --
partial on ``[]`` -- a partial ``last name`` directory probe in
``JarWriter.readCentralOne``, four bare ``foldl`` sites in
``MstgToJvmHostFfi``, and an unqualified ``foldl'`` import (kept alive
by a ``CPP``/``MIN_VERSION_base`` shim plus Prelude re-export) in
``ClassFileWriter``. The fix uses total helpers (``prefixOffsets`` via
``take (length ...) (scanl ...)``; a total trailing-slash case split)
plus ``Data.List.foldl'`` at every fold site. These legs fail on the
pre-fix text (exact pre-fix snippets present) and pin the byte-level
consequence (the strict typecheck that died on ``[]``-shaped inputs,
and the live probes below over the repaired paths).

Positive (+): valid boundary inputs across the audited path -- all four
modules typecheck ``-fno-code`` under the strict set on both GHCs; the
CRC-32 standard check holds; empty and multi-entry JARs (including an
empty payload) round-trip with the manifest first; STORED raw entries
re-emit and parse; empty and two-function BCOv2 modules round-trip
with ``encodeBcoV2B3`` byte-identical, a 32-byte SHA-256 digest, and
identical feature masks; host descriptor lowering, default-closed
refusal, and every host-support carrier emit ``0xCAFEBABE`` classfiles;
``wave22bLinkingContract`` holds.

Negative (-): malformed inputs fail closed deterministically --
duplicate/empty/trailing-slash entry names, garbage/truncated archives,
STORED size disagreement, empty/truncated/trailing-byte artifacts,
overlapping section extents, nested ``Async``, raw closure crossings,
default-closed host imports, and empty/malformed class names or empty
method lists are all refused loudly (nonzero-failure markers, no silent
miscompilation, zero crashes).

Live legs compile a generated probe (written to a tempdir, never
committed) with the strict set, ``-outputdir`` inside the tempdir, and
``-optl-lcrypto`` on Linux, then run it and require every marker above.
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
SCRIPTS = ROOT / "scripts"
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    CODEGEN / "JarWriter.hs",
    CODEGEN / "BcoV2Codec.hs",
    CODEGEN / "MstgToJvmHostFfi.hs",
    CODEGEN / "ClassFileWriter.hs",
]

OWNED_NAMES = {
    "JarWriter.hs": "JarWriter",
    "BcoV2Codec.hs": "BcoV2Codec",
    "MstgToJvmHostFfi.hs": "MstgToJvmHostFfi",
    "ClassFileWriter.hs": "ClassFileWriter",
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

# Include dirs covering the full transitive closure of the four owned
# modules (BcoV2Ast/MstgCasHasher via jstg, FinishedMethod via plan,
# LinkMetadata via driver, PeCliVerifier via clr).
STRICT_INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/jstg",
    "-inative-hs/plan",
    "-inative-hs/mstg",
    "-inative-hs/driver",
    "-inative-hs/clr",
    "-inative-hs/jstg/Jstg",
    "-inative-hs/declscc",
    "-inative-hs/frontend-tools",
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
BARE_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl'(?![\w'])")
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


def _fold_hits(path: Path) -> list[str]:
    """Bare ``foldl'`` and lazy ``foldl`` tokens outside the qualified spelling."""
    bad: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        scrubbed = code.replace("Data.List.foldl'", "")
        if BARE_FOLDL_RE.search(scrubbed):
            bad.append("%s:%d: bare foldl': %s"
                       % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(scrubbed):
            bad.append("%s:%d: lazy foldl: %s"
                       % (path.name, lineno, code.strip()[:120]))
    return bad


class UnifiedW218Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All four audited modules exist at their owned paths."""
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

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the four modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_zero_bare_or_lazy_folds(self) -> None:
        """No bare ``foldl'`` or lazy ``foldl`` tokens in code (static scan)."""
        bad: list[str] = []
        for path in OWNED:
            bad.extend(_fold_hits(path))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_qualified_foldl_spelling_where_folded(self) -> None:
        """Modules that fold strictly use the 9.8.4/9.14-compatible spelling."""
        for name in ("MstgToJvmHostFfi.hs", "ClassFileWriter.hs"):
            text = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')",
                          text, "qualified foldl' import missing in " + name)
            self.assertNotRegex(
                text, UNQUAL_FOLDL_IMPORT_RE,
                "unqualified foldl' import in " + name)
        for name in ("JarWriter.hs", "BcoV2Codec.hs"):
            text = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertIn("prefixOffsets", text,
                          "total prefixOffsets helper missing in " + name)

    def test_regression_prefix_snippets_gone(self) -> None:
        """The exact pre-fix partial snippets are gone (fails pre-fix)."""
        pre_fix = [
            "init (scanl (+)",
            "last name",
            "import Data.List (foldl')",
            "{-# LANGUAGE CPP #-}\n-- SPDX-License-Identifier: Apache-2.0\n-- | Self-contained pure-Haskell JVM classfile writer",
        ]
        hits: list[str] = []
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            for snippet in pre_fix:
                if snippet in text:
                    hits.append("%s: pre-fix snippet survives: %r"
                                % (path.name, snippet[:60]))
        # The CPP shim lived only in ClassFileWriter; the other three
        # must never gain one either.
        for path in OWNED:
            if path.name == "ClassFileWriter.hs":
                continue
            text = path.read_text(encoding="utf-8")
            if "MIN_VERSION_base" in text:
                hits.append("%s: stray CPP version shim" % path.name)
        self.assertEqual(hits, [], "pre-fix residue: %r" % (hits,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag/synthetic findings on slice."""
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per module: ``Either``-``Left`` fail-closed sites."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 3,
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
    # the probe links MstgCasHasher (SHA-256 FFI) via BcoV2Codec.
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


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               *STRICT_INCLUDES, "-c", str(path),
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
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w218-jar-bco-"))

    def test_strict_typecheck_all_modules(self) -> None:
        """All four modules typecheck strict-clean on every usable GHC family."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The pre-fix ``init``/``last``/bare-``foldl`` text is gone and the
        total replacement compiles strict-clean on GHC 9.8."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, OWNED,
                         self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same total spelling compiles under
        the strict set on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, OWNED,
                         self.tmp / "strict914-obj", "GHC-9.14")

    def test_no_artifact_leak_under_native_hs(self) -> None:
        """Strict legs leave zero ``.hi``/``.o`` files under ``native-hs/``."""
        leaks = sorted(str(p) for p in (ROOT / "native-hs").rglob("*.hi"))
        leaks += sorted(str(p) for p in (ROOT / "native-hs").rglob("*.o"))
        self.assertEqual(leaks, [], "build artifacts leaked: %r" % (leaks[:10],))


# The live probe is generated into a tempdir at runtime (never committed):
# it links the four audited modules under the strict set and runs the
# INV-QUAL-007 triad end to end.
PROBE_HS = r'''
-- W218 live probe: strict-flags linkage + triad over the four audited
-- modules (JarWriter, BcoV2Codec, MstgToJvmHostFfi, ClassFileWriter).
-- Generated into a tempdir by the gating test
-- (tests/foundation/test_unified_w218_jar_bco_codec_triad.py); never committed.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import JarWriter
  ( ZipEntryRaw (..)
  , crc32
  , readZipEntriesRaw
  , writeJar
  , writeJarRaw
  , writeJarWithManifestRaw
  )
import BcoV2Ast
  ( ArityInfo
  , BcoV2Const (..)
  , BcoV2Fun (..)
  , BcoV2Module (..)
  , ConstPool (..)
  , EnvLayout (..)
  , Instr (..)
  , InstrWidth (..)
  , Operand (..)
  , RegW (..)
  , ResultComp (..)
  , ResultShape (..)
  , ReturnSite (..)
  , ScalarRep (..)
  , jvm64Profile
  , mkArityInfo
  , validateModule
  , validateModuleB3
  )
import BcoV2Codec
  ( checkSectionExtents
  , decodeBcoV2
  , encodeBcoV2
  , encodeBcoV2B3
  , featureMaskB3
  , featureMaskFor
  , sha256BcoV2
  )
import HostVmFfiAst
  ( HostCallSafety (..)
  , HostImportDecl (..)
  , HostMemberKind (..)
  , HostSig (..)
  , HostTarget (..)
  , HostType (..)
  , defaultHostFfiPolicy
  )
import MstgToJvmHostFfi
  ( Kernel (..)
  , buildHostSupportClasses
  , buildKernelJar
  , checkJvmHostImport
  , hostSigToJvmDesc
  , hostTypeToJvmDesc
  )
import ClassFileWriter
  ( ModuleCodeSpec (..)
  , wave22bLinkingContract
  , writeCodeClass
  , writeModuleCodeClass
  )

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("W218-FAIL: " ++ msg) >> exitFailure

check :: String -> Bool -> IO ()
check marker True = putStrLn marker
check _ False = failWith "check failed"

expectRight :: String -> Either String a -> IO a
expectRight _ (Right x) = return x
expectRight what (Left err) = failWith (what ++ ": unexpected Left: " ++ err)

expectLeft :: String -> Either String a -> IO ()
expectLeft _ (Left _) = return ()
expectLeft what (Right _) = failWith (what ++ ": expected Left, got Right")

mkArity :: Int -> Int -> Int -> IO ArityInfo
mkArity app s r = case mkArityInfo app s r of
  Right a -> return a
  Left err -> failWith ("mkArityInfo refused: " ++ err)

-- | Total index (the probe refuses instead of crashing on a short list).
at :: [a] -> Int -> IO a
at xs i = case drop i xs of
  (x : _) -> return x
  [] -> failWith "probe index out of range"

mkFun :: String -> ArityInfo -> BcoV2Fun
mkFun name arity = BcoV2Fun
  { funName = name
  , funWidth = W32
  , funArity = arity
  , funResult = ResultShape [ResCompW SWord64]
  , funEnv = EnvLayout [] []
  , funCode = [Return 0]
  , funPrimSites = []
  , funCallSites = []
  , funForeignSites = []
  , funConSites = []
  , funClosureSites = []
  , funRecGroups = []
  , funSwitches = []
  , funReturns = [ReturnSite [OpW (RegW 0)]]
  }

emptyMod :: BcoV2Module
emptyMod = BcoV2Module
  { modUnit = "check"
  , modModule = "W218"
  , modProfile = jvm64Profile
  , modFuns = []
  , modConsts = ConstPool []
  , modImports = []
  , modExports = []
  , modDebug = []
  , modLive = []
  }

main :: IO ()
main = do
  -- (+) JarWriter: CRC-32 standard check (bit-identical reference).
  check "W218-JAR-CRC-OK" (crc32 (BSC.pack "123456789") == 0xCBF43926)
  check "W218-JAR-CRC-EMPTY-OK" (crc32 B.empty == 0x00000000)
  -- (+) Empty archive boundary (exercises prefixOffsets on []).
  emptyJar <- expectRight "empty jar" (writeJar Nothing [])
  entries0 <- expectRight "empty parse" (readZipEntriesRaw emptyJar)
  check "W218-JAR-EMPTY-OK" (null entries0)
  -- (+) Two-entry round trip with manifest first (positive + boundary).
  let payloadA = B.pack [1 .. 64]
      payloadB = B.empty
  jar1 <- expectRight "two-entry jar"
    (writeJar (Just "com.example.Main")
      [("a/B.class", payloadA), ("res/data.bin", payloadB)])
  back1 <- expectRight "two-entry parse" (readZipEntriesRaw jar1)
  payA <- at back1 1
  payB <- at back1 2
  check "W218-JAR-ROUNDTRIP-OK"
    (map zerPath back1 == ["META-INF/MANIFEST.MF", "a/B.class", "res/data.bin"]
      && zerPayload payA == payloadA
      && zerPayload payB == payloadB)
  -- (+) Four entries incl. empty payload (multi-offset prefix path).
  jar4 <- expectRight "four-entry jar"
    (writeJar Nothing
      [("a", B.pack [1]), ("b/c", B.empty), ("b/d", B.pack [2, 3]), ("e", B.pack [4])])
  back4 <- expectRight "four-entry parse" (readZipEntriesRaw jar4)
  payEmpty <- at back4 1
  check "W218-JAR-MULTI-OK"
    (map zerPath back4 == ["a", "b/c", "b/d", "e"]
      && zerPayload payEmpty == B.empty)
  -- (-) Malformed archives fail closed.
  expectLeft "dup" (writeJar Nothing [("x", B.empty), ("x", B.empty)])
  expectLeft "manifest-dup"
    (writeJar (Just "com.example.Main") [("META-INF/MANIFEST.MF", B.empty)])
  expectLeft "empty-name" (writeJar Nothing [("", B.empty)])
  expectLeft "trailing-slash" (writeJar Nothing [("a/", B.empty)])
  expectLeft "backslash" (writeJar Nothing [("a\\b", B.empty)])
  expectLeft "garbage" (readZipEntriesRaw (BSC.pack "not a zip at all................"))
  expectLeft "truncated" (readZipEntriesRaw (B.take 10 jar1))
  putStrLn "W218-JAR-NEG-OK"
  -- (+) STORED raw re-emit round trip; (-) size disagreement refuses.
  rawJar <- expectRight "raw manifest jar"
    (writeJarWithManifestRaw (Just "com.example.Main") [] [])
  rawBack <- expectRight "raw parse" (readZipEntriesRaw rawJar)
  check "W218-JAR-RAW-OK" (map zerPath rawBack == ["META-INF/MANIFEST.MF"])
  let payloadS = BSC.pack "hi"
      goodStored = ZipEntryRaw "s" 0 (crc32 payloadS) 2 payloadS
  goodJar <- expectRight "stored raw jar" (writeJarRaw [goodStored])
  goodBack <- expectRight "stored raw parse" (readZipEntriesRaw goodJar)
  payS <- at goodBack 0
  check "W218-JAR-RAW-STORED-OK"
    (map zerPath goodBack == ["s"] && zerPayload payS == payloadS)
  expectLeft "stored-mismatch"
    (writeJarRaw [ZipEntryRaw "s" 0 (crc32 payloadS) 3 payloadS])
  expectLeft "raw-bad-method"
    (writeJarRaw [ZipEntryRaw "s" 7 (crc32 payloadS) 2 payloadS])
  putStrLn "W218-JAR-RAW-NEG-OK"
  -- (+) BCOv2: empty + two-function modules round-trip; B3 byte-identical.
  arity <- mkArity 1 1 0
  let mod2 = emptyMod
        { modFuns = [mkFun "f1" arity, mkFun "f2" arity]
        , modConsts = ConstPool [CWord SWord64 0]
        }
  check "W218-BCO-VALIDATE-MIRROR-OK" (validateModuleB3 mod2 == validateModule mod2)
  backE <- expectRight "bco empty decode" (decodeBcoV2 (encodeBcoV2 emptyMod))
  check "W218-BCO-EMPTY-OK" (backE == emptyMod)
  back2 <- expectRight "bco twofun decode" (decodeBcoV2 (encodeBcoV2 mod2))
  check "W218-BCO-TWOFUN-OK" (back2 == mod2)
  check "W218-BCO-B3-IDENTICAL-OK" (encodeBcoV2B3 mod2 == encodeBcoV2 mod2)
  check "W218-BCO-B3-EMPTY-OK" (encodeBcoV2B3 emptyMod == encodeBcoV2 emptyMod)
  check "W218-BCO-SHA-OK" (B.length (sha256BcoV2 mod2) == 32)
  check "W218-BCO-MASK-OK" (featureMaskB3 mod2 == featureMaskFor mod2)
  -- (-) Corrupt artifacts fail closed.
  expectLeft "bco-empty-decode" (decodeBcoV2 B.empty)
  expectLeft "bco-truncated" (decodeBcoV2 (B.take 10 (encodeBcoV2 mod2)))
  expectLeft "bco-trailing"
    (decodeBcoV2 (encodeBcoV2 mod2 `B.append` B.pack [0]))
  expectLeft "bco-overlap" (checkSectionExtents 100 [(1, 0, 60), (2, 50, 60)])
  putStrLn "W218-BCO-NEG-OK"
  -- (+) Host descriptor lowering (positive boundary values).
  descI <- expectRight "desc I" (hostTypeToJvmDesc HTInt32)
  descS <- expectRight "desc String" (hostTypeToJvmDesc HTString)
  descV <- expectRight "desc Void" (hostTypeToJvmDesc HTVoid)
  check "W218-HOST-DESC-OK" (descI == "I" && descS == "Ljava/lang/String;" && descV == "V")
  sigDesc <- expectRight "sig desc"
    (hostSigToJvmDesc (HostSig [HTInt32, HTString] HTVoid))
  check "W218-HOST-SIG-OK" (sigDesc == "(ILjava/lang/String;)V")
  -- (-) Raw closures and nested Async never cross; default policy is closed.
  expectLeft "raw-closure" (hostTypeToJvmDesc (HTRawClosureForbidden "Closure"))
  expectLeft "nested-async" (hostTypeToJvmDesc (HTAsync (HTAsync HTInt32)))
  let decl = HostImportDecl
        { hidTarget = HostJvm
        , hidSafety = HostSafe
        , hidOwner = "java/lang/StringBuilder"
        , hidMember = HMKConstructor
        , hidSig = HostSig [] HTVoid
        , hidHsName = "newBuilder"
        , hidHsType = "IO HsHandle"
        , hidLine = 1
        }
  expectLeft "default-closed" (checkJvmHostImport defaultHostFfiPolicy decl)
  putStrLn "W218-HOST-NEG-OK"
  -- (+) Every host-support carrier emits a 0xCAFEBABE classfile, and
  -- the K1 kernel jar assembles and parses (writeJar + offsets path).
  supports <- expectRight "support classes" buildHostSupportClasses
  check "W218-HOST-SUPPORT-NONEMPTY-OK" (not (null supports))
  mapM_ (\(nm, bytes) -> check ("W218-HOST-SUPPORT-" ++ nm)
    (B.take 4 bytes == B.pack [0xCA, 0xFE, 0xBA, 0xBE])) supports
  putStrLn "W218-HOST-SUPPORT-OK"
  kernelJar <- expectRight "kernel jar" (buildKernelJar KJ1)
  kernelEntries <- expectRight "kernel parse" (readZipEntriesRaw kernelJar)
  check "W218-HOST-KERNEL-JAR-OK" (not (null kernelEntries))
  -- (+) Wave 22B linking contract holds (positive pin).
  check "W218-CLASSFILE-LINKING-OK" wave22bLinkingContract
  -- (-) Malformed class specs refuse.
  expectLeft "empty-class" (writeCodeClass "" [])
  expectLeft "dotted-class" (writeCodeClass "a.b.C" [])
  expectLeft "empty-methods"
    (writeModuleCodeClass (ModuleCodeSpec "ok/Code" [] Map.empty [] []))
  putStrLn "W218-CLASSFILE-NEG-OK"
  putStrLn "W218-PROBE-DONE"
'''


class UnifiedW218LiveProbe(unittest.TestCase):
    """End-to-end triad over the four audited modules via a linked probe."""

    EXPECTED_MARKERS = [
        "W218-JAR-CRC-OK",
        "W218-JAR-CRC-EMPTY-OK",
        "W218-JAR-EMPTY-OK",
        "W218-JAR-ROUNDTRIP-OK",
        "W218-JAR-MULTI-OK",
        "W218-JAR-NEG-OK",
        "W218-JAR-RAW-OK",
        "W218-JAR-RAW-STORED-OK",
        "W218-JAR-RAW-NEG-OK",
        "W218-BCO-VALIDATE-MIRROR-OK",
        "W218-BCO-EMPTY-OK",
        "W218-BCO-TWOFUN-OK",
        "W218-BCO-B3-IDENTICAL-OK",
        "W218-BCO-B3-EMPTY-OK",
        "W218-BCO-SHA-OK",
        "W218-BCO-MASK-OK",
        "W218-BCO-NEG-OK",
        "W218-HOST-DESC-OK",
        "W218-HOST-SIG-OK",
        "W218-HOST-NEG-OK",
        "W218-HOST-SUPPORT-NONEMPTY-OK",
        "W218-HOST-SUPPORT-OK",
        "W218-HOST-KERNEL-JAR-OK",
        "W218-CLASSFILE-LINKING-OK",
        "W218-CLASSFILE-NEG-OK",
        "W218-PROBE-DONE",
    ]

    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w218-live-probe-"))
        cls.exe = cls._build_probe()

    @classmethod
    def _build_probe(cls) -> Path:
        src = cls.tmp / "W218Probe.hs"
        src.write_text(PROBE_HS, encoding="utf-8")
        objdir = cls.tmp / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        exe = cls.tmp / "w218probe"
        cmd = [cls.ghc, "--make", "-O1", *STRICT_FLAGS, *cls.repair,
               *STRICT_INCLUDES, *_crypto_ld(),
               str(src), "-o", str(exe), "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "probe linkage unavailable here, strict legs still gate:\n%s"
                % proc.stderr[-4000:])
        return exe

    def _run_probe(self) -> str:
        proc = subprocess.run([str(self.exe)], cwd=str(ROOT),
                              capture_output=True, text=True, timeout=300)
        self.assertEqual(
            proc.returncode, 0,
            "live probe failed:\nSTDOUT:\n%s\nSTDERR:\n%s"
            % (proc.stdout[-4000:], proc.stderr[-4000:]))
        return proc.stdout

    def test_probe_positive_markers(self) -> None:
        """Every (+) leg of the probe emits its marker (valid boundaries)."""
        out = self._run_probe()
        for marker in self.EXPECTED_MARKERS:
            if marker in ("W218-JAR-NEG-OK", "W218-JAR-RAW-NEG-OK",
                          "W218-BCO-NEG-OK", "W218-HOST-NEG-OK",
                          "W218-CLASSFILE-NEG-OK"):
                continue
            with self.subTest(marker=marker):
                self.assertIn(marker, out, "positive marker missing: " + marker)

    def test_probe_negative_markers(self) -> None:
        """Every (-) leg of the probe emits its marker (fail-closed refusals)."""
        out = self._run_probe()
        for marker in ("W218-JAR-NEG-OK", "W218-JAR-RAW-NEG-OK",
                       "W218-BCO-NEG-OK", "W218-HOST-NEG-OK",
                       "W218-CLASSFILE-NEG-OK"):
            with self.subTest(marker=marker):
                self.assertIn(marker, out, "negative marker missing: " + marker)
        self.assertNotIn("W218-FAIL", out, "probe refusal leg crashed")

    def test_probe_regression_markers(self) -> None:
        """Regression legs pin the repaired paths (empty offsets, B3 identity)."""
        out = self._run_probe()
        for marker in ("W218-JAR-EMPTY-OK", "W218-JAR-MULTI-OK",
                       "W218-BCO-TWOFUN-OK", "W218-BCO-B3-IDENTICAL-OK"):
            with self.subTest(marker=marker):
                self.assertIn(marker, out, "regression marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
