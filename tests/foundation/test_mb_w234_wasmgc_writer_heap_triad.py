# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 234 WasmGC writer/heap totality audit (Goal 0005).

Owned scope (exactly these six modules, nothing else)::

    native-hs/wasmgc/WasmGcBinaryWriter.hs
    native-hs/wasmgc/WasmGcWriterCheck.hs
    native-hs/wasmgc/WasmGcVerifier.hs
    native-hs/wasmgc/WasmGcPipeline.hs
    native-hs/wasmgc/WasmGcHeapLowering.hs
    native-hs/wasmgc/WasmGcHeapCheck.hs
    tests/foundation/test_mb_w234_wasmgc_writer_heap_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl'``/lazy-``foldl`` tokens
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``,
bare ``foldl``) and zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``)
across all six owned modules. The two writer B11 compaction passes,
the pipeline B3 tail-call census, and the verifier B11 import
indexer now use total strict explicit-recursion drivers with
byte-identical outputs; the writer check pins the ``f64 -0.0``
sign byte through the total ``lastByte`` projection. The heap
lowering/check pair was already fold-free (``foldr`` only) and is
pinned unchanged.

* regression: the pre-fix tree at ancestor ``2a595c876`` named
  ``Data.List.foldl'`` (import plus two use sites in
  ``WasmGcBinaryWriter``, import plus one use site in
  ``WasmGcPipeline``), a bare lazy ``foldl`` (``importTypeIdxsB11``
  in ``WasmGcVerifier``), and partial ``last`` (the ``f64 -0.0``
  sign-byte assertion in ``WasmGcWriterCheck``). The static legs
  below fail on that ancestor text (pinned via ``git show``) and
  the probe pins the byte-level consequence: B11 twins agree with
  the stock paths on every sampled input and the probe emission
  verifies end to end.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins B11/stock agreement
  (dedupe, import assignment, verifier index, tail-call census),
  the ``f64 -0.0`` byte vector, deterministic re-emission, and the
  ``emitProbeBytes`` end-to-end verification; ``make
  check-wasmgc-writer`` passes with ``PINNED_GHC`` wired to the
  discovered GHC 9.14.
* negative (-): out-of-range ``i32``/``i64`` consts are refused
  with the ``writer:`` prefix, bad remap indices with
  ``b3-writer:``, empty ``rec`` groups with ``heap-lowering:``;
  every owned module carries ``Left``/refusal evidence, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.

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
WASMGC = ROOT / "native-hs" / "wasmgc"

# Pre-fix ancestor carrying the fold/partial sites (NOT HEAD: the
# regression legs pin this exact tree via ``git show``).
ANCESTOR = "2a595c876"
ANCESTOR_FULL = "2a595c8761d43fb1d3dbfdb3c0f2368ec0f1dc21"

OWNED = [
    "WasmGcBinaryWriter.hs",
    "WasmGcWriterCheck.hs",
    "WasmGcVerifier.hs",
    "WasmGcPipeline.hs",
    "WasmGcHeapLowering.hs",
    "WasmGcHeapCheck.hs",
]

OWNED_NAMES = {
    "WasmGcBinaryWriter.hs": "WasmGcBinaryWriter",
    "WasmGcWriterCheck.hs": "Main",
    "WasmGcVerifier.hs": "WasmGcVerifier",
    "WasmGcPipeline.hs": "WasmGcPipeline",
    "WasmGcHeapLowering.hs": "WasmGcHeapLowering",
    "WasmGcHeapCheck.hs": "Main",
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
# sibling imports (Mstg* in mstg/, JSTG carriers in jstg/).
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
MAKE_TIMEOUT = 1500

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 b11 twins agree with stock paths",
    "R2 f64 neg-zero bytes pinned total",
    "P1 probe emission verifies end to end",
    "P2 writer emission deterministic",
    "N1 out-of-range consts refused fail-closed",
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
    re.compile(r"(?<![\w'.])reads(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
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


def _fold_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            # Total Data.List imports (find/sortBy/nub/sort/isInfixOf)
            # are fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _git_show(rev: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", "%s:%s" % (rev, rel)],
        capture_output=True, text=True, timeout=120)
    assert proc.returncode == 0, "git show failed for %s:%s" % (rev, rel)
    return proc.stdout


class MbW234Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All six audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((WASMGC / name).is_file(), "missing owned module: " + name)

    def test_ancestor_is_pinned_not_head(self) -> None:
        """The regression ancestor is exactly ``2a595c876``, not HEAD."""
        rev = subprocess.run(
            ["git", "-C", str(ROOT), "rev-parse", "--verify", ANCESTOR],
            capture_output=True, text=True, timeout=60)
        self.assertEqual(rev.returncode, 0)
        self.assertEqual(rev.stdout.strip(), ANCESTOR_FULL,
                         "ancestor pin drifted off 2a595c876")
        head = subprocess.run(
            ["git", "-C", str(ROOT), "rev-parse", "HEAD"],
            capture_output=True, text=True, timeout=60)
        self.assertEqual(head.returncode, 0)
        # The fixed ancestor is the regression oracle; HEAD moves on
        # with the fix, so the pin must never resolve to HEAD.
        self.assertNotEqual(head.stdout.strip(), ANCESTOR_FULL,
                            "regression must pin the ancestor, never HEAD")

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
            text = (WASMGC / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix tree at ``2a595c876`` carried ``import qualified
        Data.List (foldl')`` plus two ``Data.List.foldl'`` use sites in
        ``WasmGcBinaryWriter`` (``dedupeFuncTypesB11``,
        ``assignImportTypesB11``), the same import plus one use site in
        ``WasmGcPipeline`` (``censusTailCallsB3``), and a bare lazy
        ``foldl`` in ``WasmGcVerifier`` (``importTypeIdxsB11``); this leg
        fails there and passes only after the explicit-recursion port.
        Total ``Data.List`` imports (``find``/``sortBy``/``nub``/
        ``sort``/``isPrefixOf``/``isInfixOf``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(WASMGC / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2).

        The pre-fix ``WasmGcWriterCheck`` asserted the ``f64 -0.0``
        sign byte with partial ``last``; this leg fails there and
        passes only after the ``lastByte`` port.
        """
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(WASMGC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_carries_fold_sites(self) -> None:
        """Regression failing-first: ancestor ``2a595c876`` has the folds."""
        writer = _git_show(ANCESTOR, "native-hs/wasmgc/WasmGcBinaryWriter.hs")
        self.assertIn("import qualified Data.List (foldl')", writer)
        self.assertEqual(writer.count("Data.List.foldl'"), 2)
        pipe = _git_show(ANCESTOR, "native-hs/wasmgc/WasmGcPipeline.hs")
        self.assertIn("import qualified Data.List (foldl')", pipe)
        self.assertIn("Data.List.foldl' combine", pipe)
        ver = _git_show(ANCESTOR, "native-hs/wasmgc/WasmGcVerifier.hs")
        self.assertIn("foldl advance (seed, flatLen, [])", ver)

    def test_regression_ancestor_carries_partial_last(self) -> None:
        """Regression failing-first: ancestor ``2a595c876`` has ``last``."""
        check = _git_show(ANCESTOR, "native-hs/wasmgc/WasmGcWriterCheck.hs")
        self.assertIn("last (L.encodeF64 (-0.0))", check)
        self.assertNotIn("lastByte", check)

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "WasmGcBinaryWriter.hs": [
                "Total strict linear compaction replacing the former",
                "Total strict import resolution replacing the former",
                "go (Map.empty, 0, [], []) sigs",
                "go (seed, flatLen, [], []) (map wiType imps)",
            ],
            "WasmGcPipeline.hs": [
                "Total strict census replacing the former",
                "censusTailCallsB3 wmod =",
                "go (0, 0) (map censusInstrs (map wfBody (wmFuncs wmod)))",
            ],
            "WasmGcVerifier.hs": [
                "Total strict import indexing replacing the former lazy",
                "go (seed, flatLen, []) (map wiType imps)",
            ],
            "WasmGcWriterCheck.hs": [
                "lastByte :: [Word8] -> Maybe Word8",
                "lastByte [] = Nothing",
                "lastByte (L.encodeF64 (-0.0))",
            ],
        }
        for name, wanted in markers.items():
            text = (WASMGC / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (WASMGC / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (job-1646)."""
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
        try:
            if _safe_is_file(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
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
    workdir = Path(tempfile.mkdtemp(prefix="w234-ghc-canary-"))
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
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/wasmgc/" + name,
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


# Self-contained probe over the REAL repaired helpers: B11/stock
# agreement for every replaced fold site, the pinned ``f64 -0.0``
# bytes, deterministic emission, end-to-end probe verification, and
# fail-closed const/bound refusals. Byte expectations are
# hand-computed, independent of the helpers the folds replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.List (isPrefixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

import WasmGcAst
  ( FuncType (..)
  , Instr (..)
  , RecGroup (..)
  , ValType (..)
  , WasmFunc (..)
  , flattenTypes
  , sumFuncCount
  , sumTypeCount
  , wmFuncs
  , wmImports
  , wmTypes
  )
import WasmGcBinaryWriter
  ( assignImportTypes
  , assignImportTypesB11
  , checkConstBounds
  , dedupeFuncTypes
  , dedupeFuncTypesB11
  , remapFuncTypeIdxB11
  , writeWasm
  , writeWasmEither
  )
import WasmGcHeapLowering
  ( checkRecContractive
  , emitProbeBytes
  , probeHeapModule
  )
import WasmGcPipeline (censusTailCalls, censusTailCallsB3)
import qualified WasmGcLeb128 as L
import WasmGcVerifier
  ( importTypeIdxs
  , importTypeIdxsB11
  , verifyWasmGcBytes
  , verifyWasmModule
  )

isRef :: String -> Either String a -> Bool
isRef prefix (Left err) = prefix `isPrefixOf` err
isRef _ (Right _) = False

sampleSigs :: [FuncType]
sampleSigs =
  [ FuncType [VT_I32] [VT_I32]
  , FuncType [VT_I32] [VT_I32]
  , FuncType [] [VT_I64]
  , FuncType [VT_I32] [VT_I32]
  ]

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  let flat = flattenTypes (wmTypes probeHeapModule)
      imps = wmImports probeHeapModule
      badI32 = probeHeapModule
        { wmFuncs = WasmFunc 0 [] [I_I32Const 2147483648] "bad" : wmFuncs probeHeapModule }
      badI64 = probeHeapModule
        { wmFuncs = WasmFunc 0 [] [I_I64Const 9223372036854775808] "bad" : wmFuncs probeHeapModule }
  results <- sequence
    [ check "R1 b11 twins agree with stock paths"
        (dedupeFuncTypesB11 sampleSigs == dedupeFuncTypes sampleSigs
          && assignImportTypesB11 flat imps == assignImportTypes flat imps
          && importTypeIdxsB11 flat imps == importTypeIdxs flat imps
          && censusTailCallsB3 probeHeapModule == censusTailCalls probeHeapModule)
    , check "R2 f64 neg-zero bytes pinned total"
        (L.encodeF64 (-0.0) == [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80 :: Word8]
          && L.encodeF64 0.0 /= L.encodeF64 (-0.0))
    , check "P1 probe emission verifies end to end"
        (case emitProbeBytes probeHeapModule of
           Left _ -> False
           Right (bytes, summary) ->
             not (B.null bytes)
               && case (verifyWasmModule probeHeapModule, verifyWasmGcBytes bytes) of
                    (Right summA, Right summB) ->
                      sumTypeCount summA == sumTypeCount summB
                        && sumFuncCount summA == sumFuncCount summB
                        && summary == summB
                    _ -> False)
    , check "P2 writer emission deterministic"
        (writeWasm probeHeapModule == writeWasm probeHeapModule
          && writeWasmEither probeHeapModule == Right (writeWasm probeHeapModule))
    , check "N1 out-of-range consts refused fail-closed"
        (checkConstBounds probeHeapModule == Right ()
          && isRef "writer:" (checkConstBounds badI32)
          && isRef "writer:" (checkConstBounds badI64)
          && isRef "b3-writer:" (remapFuncTypeIdxB11 [] 0)
          && isRef "heap-lowering:" (checkRecContractive [RecGroup []]))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW234Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w234-wasmgc-writer-heap-total-"))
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
            out = probe_dir / "w234-probe"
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
        """Positive: all six modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all six modules compile strict-clean on GHC 9.14."""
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

    def test_make_check_wasmgc_writer(self) -> None:
        """Positive: ``make check-wasmgc-writer`` passes (wired gate)."""
        if shutil.which("make") is None:
            raise unittest.SkipTest("make unavailable here")
        binary, _repair = self.families["9.14"]
        proc = subprocess.run(
            ["make", "check-wasmgc-writer", "PINNED_GHC=" + binary],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=MAKE_TIMEOUT)
        tail = ((proc.stdout or "") + (proc.stderr or ""))[-4000:]
        self.assertEqual(proc.returncode, 0,
                         "make check-wasmgc-writer failed:\n" + tail)

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
