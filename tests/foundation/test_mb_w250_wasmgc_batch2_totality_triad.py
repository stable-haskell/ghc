# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 250 Slot w250-03 WasmGC batch-2 totality audit (Goal 0005).

Owned scope (exactly these seventeen modules, nothing else)::

    native-hs/wasmgc/WasmGcLeb128.hs
    native-hs/wasmgc/WasmGcLiveCheck.hs
    native-hs/wasmgc/WasmGcLiveJson.hs
    native-hs/wasmgc/WasmGcLiveNofibCorpus.hs
    native-hs/wasmgc/WasmGcLiveRunner.hs
    native-hs/wasmgc/WasmGcLiveWasiEmitter.hs
    native-hs/wasmgc/WasmGcPhase2Check.hs
    native-hs/wasmgc/WasmGcPhase2Sim.hs
    native-hs/wasmgc/WasmGcPhase2Verifier.hs
    native-hs/wasmgc/WasmGcPipeline.hs
    native-hs/wasmgc/WasmGcSimOracle.hs
    native-hs/wasmgc/WasmGcSimdTables.hs
    native-hs/wasmgc/WasmGcSimdTablesCheck.hs
    native-hs/wasmgc/WasmGcTailAndWasiAst.hs
    native-hs/wasmgc/WasmGcVerifier.hs
    native-hs/wasmgc/WasmGcWasiDriver.hs
    native-hs/wasmgc/WasmGcWriterCheck.hs
    tests/foundation/test_mb_w250_wasmgc_batch2_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl``/``foldl'`` tokens and
zero partial Prelude calls (``head``, ``tail``, ``init``, ``last``,
``fromJust``, ``!!``, bare ``read``, ``undefined``) in real code
across all seventeen owned modules. Embedded oracle source strings
(kernel ``.hs`` payload strings compiled separately as ``module
Main`` programs) are blanked before scanning, so their
intentionally strict-or-sibling-match bodies (``!!``, ``foldl'``,
``foldl`` inside the generated programs) never count as
module-level partials. Every ``_ ->`` wildcard in the owned
interpreters fails closed (``Left``/``simErr``/refusal arms on
exhaustive matches), never silently dropping a variant.

The eight survivors were all strict ``foldl'`` folds; each is now a
total pattern-matched strict tail recursion (``go !acc``)::

* ``leBytesToWord64`` (``WasmGcLeb128.hs``): ``goOr``
* ``renderNofibPayloadB3`` geomean (``WasmGcLiveJson.hs``): ``goGeo``
* ``meanDoubleB3`` (``WasmGcLiveRunner.hs``): ``goMean``
* ``countTailCallsB3`` (``WasmGcPhase2Verifier.hs``): ``goAdd``
* ``countInstrs`` / ``countInstrsB3``
  (``WasmGcTailAndWasiAst.hs``): ``goCount``
* ``orderedNubB3`` / ``addSigsB3`` (``WasmGcWasiDriver.hs``):
  ``goNub`` / ``goSig``

plus two missing export lists (``WasmGcLiveCheck.hs`` and
``WasmGcPhase2Check.hs`` were bare ``module Main where`` and are now
``module Main (main) where``). Values are unchanged: strict
recursion with a WHNF-forced accumulator agrees with ``foldl'`` on
every finite input, so all goldens stay byte-identical.

* regression: the pre-fix tree at ancestor ``c2ac2817`` carries all
  eight ``foldl'`` sites and both bare ``module Main where``
  headers. The static legs below fail on that text and pin the
  byte-level consequence: all seventeen modules compile to object
  code under the exact strict set on both GHC 9.8.4 and GHC
  9.14.1. The ancestor pin names ``c2ac2817``, never HEAD.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins strict boundary goldens
  (``f64`` lane roundtrip through the rewritten merge, extracted
  geomean ``1.0``/``0.0`` goldens plus B3-against-stock identity,
  ``meanDoubleB3`` means, hand-computed tail-census ``(2, 1)``,
  ``orderedNubB3 == nub`` goldens, ``addSigsB3`` dedup goldens) and
  exact boundary values on both compilers.
* negative (-): truncated ``f64`` lanes, negative offsets,
  malformed live stdout and empty inputs are refused
  deterministically (``Left``/``Nothing``, never a crash), and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/`` or
  ``tests/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is
broken in the current environment transparently gets toolchain-program repair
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

# Pre-fix ancestor: carries all eight ``foldl'`` sites plus both bare
# ``module Main where`` headers. Pinned literally; never HEAD.
ANCESTOR = "c2ac2817fa86d5e5bffed8b999c39384d3d31bdd"

OWNED = [
    "WasmGcLeb128.hs",
    "WasmGcLiveCheck.hs",
    "WasmGcLiveJson.hs",
    "WasmGcLiveNofibCorpus.hs",
    "WasmGcLiveRunner.hs",
    "WasmGcLiveWasiEmitter.hs",
    "WasmGcPhase2Check.hs",
    "WasmGcPhase2Sim.hs",
    "WasmGcPhase2Verifier.hs",
    "WasmGcPipeline.hs",
    "WasmGcSimOracle.hs",
    "WasmGcSimdTables.hs",
    "WasmGcSimdTablesCheck.hs",
    "WasmGcTailAndWasiAst.hs",
    "WasmGcVerifier.hs",
    "WasmGcWasiDriver.hs",
    "WasmGcWriterCheck.hs",
]

OWNED_NAMES = {
    "WasmGcLiveCheck.hs": "Main",
    "WasmGcPhase2Check.hs": "Main",
    "WasmGcSimdTablesCheck.hs": "Main",
    "WasmGcWriterCheck.hs": "Main",
}

# The exact strict set the audit certifies (mirrors the task statement).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (MstgAst in mstg/, carriers in jstg/, the wasmgc
# pipeline itself).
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
    "R1 leb128 f64 roundtrip",
    "R2 geomean total goldens",
    "R3 meanDoubleB3 goldens",
    "R4 tail census goldens",
    "R5 nub and sig dedup goldens",
    "P1 boundary goldens",
    "N2 malformed inputs refused",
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
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    # Bare ``read`` only: ``reads``/``readInt``/``readCreateProcess*``
    # never match (the next char is a word char).
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any ``foldl`` token in code: the audit removed the lazy fold AND the
# strict ``foldl'`` (bare or qualified); ``go !acc`` replaced both.
FOLDL_RE = re.compile(r"(?<![\w'])foldl")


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
        if FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW250Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All seventeen audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((WASMGC / name).is_file(), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_regression_no_foldl(self) -> None:
        """Regression: zero ``foldl``/``foldl'`` tokens in code (R1).

        The pre-fix tree carried eight strict ``foldl'`` sites across
        six modules; this leg fails there and passes only after the
        total ``go !acc`` port. Comments and oracle payload strings
        are blanked first, so historical prose never counts.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_foldl_hits(WASMGC / name))
        self.assertEqual(bad, [], "foldl survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls in code (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(WASMGC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pins_defect(self) -> None:
        """Regression: ancestor c2ac2817 (never HEAD) carries the bug."""
        markers = {
            "WasmGcLeb128.hs": "foldl' (.|.) 0",
            "WasmGcLiveJson.hs": "Data.List.foldl'",
            "WasmGcLiveRunner.hs": "Data.List.foldl' step",
            "WasmGcPhase2Verifier.hs": "List.foldl' add",
            "WasmGcTailAndWasiAst.hs": "countInstrs = foldl' add (0, 0)",
            "WasmGcWasiDriver.hs": "Data.List.foldl' step",
            "WasmGcLiveCheck.hs": "module Main where",
            "WasmGcPhase2Check.hs": "module Main where",
        }
        for name, marker in markers.items():
            with self.subTest(module=name):
                proc = subprocess.run(
                    ["git", "show", ANCESTOR + ":native-hs/wasmgc/" + name],
                    cwd=str(ROOT), capture_output=True,
                    text=True, timeout=60)
                self.assertEqual(proc.returncode, 0,
                                 "ancestor SHA missing from history")
                self.assertIn(marker, proc.stdout,
                              "ancestor must carry the defect: " + name)

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total ``go !acc`` replacements sit at the old sites."""
        markers = {
            "WasmGcLeb128.hs": [
                "goOr !acc [] = acc",
                "goOr !acc (w : rest) = goOr (acc .|. w) rest",
            ],
            "WasmGcLiveJson.hs": [
                "goGeo !acc [] = acc",
                "goGeo !(s, n) (r : rest)",
            ],
            "WasmGcLiveRunner.hs": [
                "goMean !acc [] = acc",
                "goMean !(s, n) (x : rest) = goMean (s + x, n + 1) rest",
            ],
            "WasmGcPhase2Verifier.hs": [
                "goAdd !acc [] = acc",
                "goAdd !acc (pair : rest) = goAdd (add acc pair) rest",
            ],
            "WasmGcTailAndWasiAst.hs": [
                "goCount !acc [] = acc",
                "goCount !acc (instr : rest) = goCount (add acc instr) rest",
            ],
            "WasmGcWasiDriver.hs": [
                "goNub !acc [] = acc",
                "goNub !acc (x : rest) = goNub (step acc x) rest",
                "goSig !acc [] = acc",
                "goSig !acc (sig : rest) = goSig (step acc sig) rest",
            ],
            "WasmGcLiveCheck.hs": [
                "module Main (main) where",
            ],
            "WasmGcPhase2Check.hs": [
                "module Main (main) where",
            ],
        }
        for name, wants in markers.items():
            text = (WASMGC / name).read_text(encoding="utf-8")
            for marker in wants:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text, "total helper drift")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal/total evidence."""
        for name in OWNED:
            if name == "WasmGcLiveJson.hs":
                continue  # pure renderer: checked via non-finite guards below
            text = (WASMGC / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing|Maybe|Either|simErr", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)
        # The pure renderer has no Maybe/Either plumbing by design;
        # its fail-closed evidence is the documented non-finite rule
        # (NaN/Infinity render as 0, never as tokens).
        text = (WASMGC / "WasmGcLiveJson.hs").read_text(encoding="utf-8")
        for marker in ("isNaN", "isInfinite"):
            with self.subTest(marker=marker):
                self.assertIn(marker, text,
                              "non-finite guard drift in WasmGcLiveJson.hs")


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
    workdir = Path(tempfile.mkdtemp(prefix="w250-ghc-canary-"))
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
    under ``native-hs/`` or ``tests/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        # Check modules are `module Main`, so their object lands at
        # Main.o; library modules land at <Module>.o. Either way the
        # `-o` spelling is ignored under `--make -c`.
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
    for root in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in root.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers: the ``R``
# legs pin the pre-fix fold values (``f64`` lane roundtrip through
# the rewritten merge, extracted geomean goldens, means, the
# hand-computed ``(2, 1)`` census, ``orderedNubB3 == nub``,
# ``addSigsB3`` dedup), the ``P`` leg pins strict boundary goldens
# shared by both compilers, and the ``N`` leg pins fail-closed
# refusals. Goldens are hand-computed from the documented contracts,
# independent of the recursion the patch introduced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.List as List
import Data.Either (isLeft)
import System.Exit (exitFailure, exitSuccess)
import WasmGcAst
  ( BlockType (..)
  , FuncType (..)
  , Instr (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmGlobal (..)
  , WasmModule (..)
  )
import WasmGcLeb128 (decodeF64, encodeF64)
import WasmGcLiveJson
  ( escapeJson
  , escapeJsonB3
  , renderNofibPayload
  , renderNofibPayloadB3
  )
import WasmGcLiveRunner (firstLineOfB3, meanDoubleB3, parseLiveStdoutB3)
import WasmGcPhase2Verifier (countTailCallsB3)
import WasmGcTailAndWasiAst (countInstrs, countInstrsB3)
import WasmGcWasiDriver (addSigsB3, orderedNubB3)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

nan :: Double
nan = 0 / 0

inf :: Double
inf = 1 / 0

tricky :: String
tricky = "a\"b\\c\n\r\t" ++ ['\SOH'] ++ "d"

-- | Extract the rendered geomean out of a NoFib payload.
geoOfPayload :: String -> Maybe Double
geoOfPayload s =
  case [ t | t <- List.tails s, "\"geomean_ratio\":" `List.isPrefixOf` t ] of
    (t : _) ->
      case reads (drop (length "\"geomean_ratio\":") t) of
        ((d, _) : _) -> Just d
        _ -> Nothing
    _ -> Nothing

demoBody :: [Instr]
demoBody = [I_ReturnCall 0, I_Nop, I_Block BT_Empty [I_ReturnCallRef 1]]

demoMod :: WasmModule
demoMod = WasmModule
  { wmTypes = []
  , wmImports = []
  , wmFuncs = [WasmFunc 0 [] demoBody "f"]
  , wmGlobals = [WasmGlobal False VT_I32 [I_ReturnCall 2]]
  , wmExports = []
  , wmStart = Nothing
  , wmElems = []
  , wmMems = []
  }

f64Roundtrip :: Double -> Bool
f64Roundtrip d = decodeF64 (BS.pack (encodeF64 d)) 0 == Right (d, 8)

main :: IO ()
main = do
  results <- sequence
    [ check "R1 leb128 f64 roundtrip"
        (all f64Roundtrip [0.0, 1.5, -2.5, 1e300, 5e-324, 1.7976931348623157e308]
          && case decodeF64 (BS.pack (encodeF64 nan)) 0 of
            Right (d, 8) -> isNaN d
            _ -> False)
    , check "R2 geomean total goldens"
        (geoOfPayload (renderNofibPayloadB3 "h" ["{}","{}"] [1.0, 1.0]) == Just 1.0
          && geoOfPayload (renderNofibPayloadB3 "h" ["{}"] []) == Just 0.0
          && geoOfPayload (renderNofibPayloadB3 "h" ["{}"] [nan, inf, -3.0]) == Just 0.0
          && renderNofibPayloadB3 "h" ["{}"] [2.0, 8.0]
               == renderNofibPayload "h" ["{}"] [2.0, 8.0]
          && renderNofibPayloadB3 "h" ["{}"] [nan, 2.0]
               == renderNofibPayload "h" ["{}"] [nan, 2.0]
          && renderNofibPayloadB3 "h" [] []
               == renderNofibPayload "h" [] [])
    , check "R3 meanDoubleB3 goldens"
        (meanDoubleB3 [] == 0.0
          && meanDoubleB3 [2.0, 4.0] == 3.0
          && meanDoubleB3 [1.0, 2.0, 3.0] == 2.0
          && meanDoubleB3 [5.0] == 5.0)
    , check "R4 tail census goldens"
        (countTailCallsB3 demoMod == (2, 1)
          && countInstrs demoBody == (1, 1)
          && countInstrsB3 demoBody == (1, 1)
          && countInstrs [I_ReturnCall 2] == countInstrsB3 [I_ReturnCall 2]
          && countInstrs [I_ReturnCall 2] == (1, 0))
    , check "R5 nub and sig dedup goldens"
        (orderedNubB3 ([] :: [Int]) == List.nub ([] :: [Int])
          && orderedNubB3 ([1, 2, 1, 3, 2] :: [Int]) == [1, 2, 3]
          && orderedNubB3 ([3, 1, 2, 1, 3] :: [Int]) == [3, 1, 2]
          && orderedNubB3 ([1, 1, 1] :: [Int]) == [1]
          && orderedNubB3 ("abac" :: String) == "abc"
          && let s1 = FuncType [] []
                 s2 = FuncType [VT_I32] [VT_I64]
                 (groups1, idxs1) = addSigsB3 [] [s1, s1]
                 (groups2, idxs2) = addSigsB3 [] [s1, s2]
             in idxs1 == [0, 0] && length groups1 == 1
                  && idxs2 == [0, 1] && length groups2 == 2)
    , check "P1 boundary goldens"
        (meanDoubleB3 [] == 0.0
          && escapeJson tricky == escapeJsonB3 tricky ""
          && escapeJson "\SOH" == "\\u0001"
          && firstLineOfB3 "" == Nothing
          && firstLineOfB3 "a\nb" == Just "a"
          && parseLiveStdoutB3 "res\n1\n2\n3\n4\n5\n"
               == Just ("res", [1.0, 2.0, 3.0, 4.0, 5.0]))
    , check "N2 malformed inputs refused"
        (parseLiveStdoutB3 "" == Nothing
          && parseLiveStdoutB3 "only-one-line" == Nothing
          && isLeft (decodeF64 BS.empty 0)
          && isLeft (decodeF64 (BS.pack [0, 1, 2]) 0)
          && isLeft (decodeF64 (BS.pack (encodeF64 1.5)) (-1)))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW250Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w250-wasmgc-batch2-total-"))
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
            out = probe_dir / "w250-probe"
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
        """Positive: all seventeen modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all seventeen modules compile strict-clean on GHC 9.14.1."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_probe_legs_green_both_ghcs(self) -> None:
        """Positive/negative: the probe pins the R/P/N legs on both GHCs."""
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
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/`` or ``tests/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
