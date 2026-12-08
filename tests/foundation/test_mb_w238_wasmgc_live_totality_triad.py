# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 238 WasmGC live WASI/bench/sim totality audit (Goal 0005).

Owned scope (exactly these eleven files, nothing else)::

    native-hs/wasmgc/WasmGcLiveBenchCorpus.hs
    native-hs/wasmgc/WasmGcLiveNofibCorpus.hs
    native-hs/wasmgc/WasmGcLiveRunner.hs
    native-hs/wasmgc/WasmGcLiveWasiEmitter.hs
    native-hs/wasmgc/WasmGcLiveJson.hs
    native-hs/wasmgc/WasmGcLiveMain.hs
    native-hs/wasmgc/WasmGcBenchCorpus.hs
    native-hs/wasmgc/WasmGcJsFfiAst.hs
    native-hs/wasmgc/WasmGcPhase2Sim.hs
    native-hs/wasmgc/WasmGcSimOracle.hs
    native-hs/wasmgc/WasmGcWasiDriver.hs
    tests/foundation/test_mb_w238_wasmgc_live_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
``maximum``/``minimum`` on possibly-empty lists, ``undefined``) and
zero lazy ``foldl`` in real code across all eleven owned modules.
Embedded oracle source strings (``src*``/``lnk*`` payloads compiled
separately as ``module Main`` programs) are blanked before scanning,
so their intentionally strict-or-sibling-matche bodies (``!!``,
``foldl'``, ``foldl`` inside the generated programs) never count as
module-level partials. Every ``_ ->`` wildcard in the owned
interpreters fails closed (``Left``/``simErr``/``refuse``/``False``
refusal arms on exhaustive matches), never silently dropping a
variant.

The two survivors were both in ``WasmGcWasiDriver.hs``:

* ``orderedNubB3`` threaded ``foldl`` (lazy accumulator spine);
* ``addSigsB3`` threaded ``foldl`` (lazy accumulator spine).

Both now use ``Data.List.foldl'`` (qualified, matching the sibling
convention in ``WasmGcJsFfiAst``/``WasmGcLiveRunner``/
``WasmGcLiveJson``: an unqualified ``foldl'`` import is redundant on
GHC 9.14, whose Prelude already exports it). Values are unchanged:
``foldl'`` agrees with ``foldl`` on every finite input, so all
goldens stay byte-identical.

* regression: the pre-fix tree at ancestor ``9d51e9bd`` carries both
  lazy ``foldl step`` sites. The static legs below fail on that text
  and pin the byte-level consequence: all eleven modules compile to
  object code under the exact strict set on both GHC 9.8.4 and GHC
  9.14. The ancestor pin names ``9d51e9bd``, never HEAD.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``orderedNubB3 == nub``
  goldens, ``addSigsB3`` dedup goldens, strict boundary goldens
  (``meanDoubleB3``, ``escapeJson``/``escapeJsonB3`` identity, B3
  render identity, ``maxBound`` placeholder index) and exact boundary
  values on both compilers.
* negative (-): malformed placeholder indices, out-of-range
  snippets, unbalanced delimiters and unparseable live stdout are
  refused deterministically (``Left``/``Nothing``, never a crash),
  and zero ``.hi``/``.o`` artifacts remain under ``native-hs/``.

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

# Pre-fix ancestor: carries both lazy ``foldl step`` sites in
# WasmGcWasiDriver.hs. Pinned literally; never HEAD.
ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"

OWNED = [
    "WasmGcLiveBenchCorpus.hs",
    "WasmGcLiveNofibCorpus.hs",
    "WasmGcLiveRunner.hs",
    "WasmGcLiveWasiEmitter.hs",
    "WasmGcLiveJson.hs",
    "WasmGcLiveMain.hs",
    "WasmGcBenchCorpus.hs",
    "WasmGcJsFfiAst.hs",
    "WasmGcPhase2Sim.hs",
    "WasmGcSimOracle.hs",
    "WasmGcWasiDriver.hs",
]

OWNED_NAMES = {
    "WasmGcLiveMain.hs": "Main",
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
    "R3 orderedNubB3 matches nub goldens",
    "R4 addSigsB3 dedup goldens",
    "P1 live totality boundary goldens",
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
# Lazy ``foldl`` only, bare or ``Data.List``-qualified: the negative
# lookahead keeps ``foldl'`` (strict, allowed) out of the hits.
LAZY_FOLDL_RE = re.compile(r"foldl(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _lazy_foldl_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW238Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eleven audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((WASMGC / name).is_file(), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_regression_no_lazy_foldl(self) -> None:
        """Regression: zero lazy ``foldl`` tokens (R1).

        The pre-fix tree carried two lazy ``foldl step`` sites in
        ``WasmGcWasiDriver.hs`` (``orderedNubB3``, ``addSigsB3``);
        this leg fails there and passes only after the strict
        ``Data.List.foldl'`` port. Strict ``foldl'`` stays allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_lazy_foldl_hits(WASMGC / name))
        self.assertEqual(bad, [], "lazy foldl survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(WASMGC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pins_defect(self) -> None:
        """Regression: ancestor 9d51e9bd (never HEAD) carries the bug."""
        proc = subprocess.run(
            ["git", "show", ANCESTOR + ":native-hs/wasmgc/WasmGcWasiDriver.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "ancestor SHA missing from history")
        self.assertIn("foldl step", proc.stdout,
                      "ancestor must carry the lazy fold survivor")
        self.assertNotIn("Data.List.foldl'", proc.stdout,
                         "ancestor must predate the strict port")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the strict replacements sit at the old fold sites."""
        text = (WASMGC / "WasmGcWasiDriver.hs").read_text(encoding="utf-8")
        self.assertNotIn("foldl ", text, "lazy foldl must remain absent")
        # Wave 238 introduced qualified Data.List.foldl'; Wave 250 replaced
        # those sites with direct strict tail-recursive goNub/goSig workers.
        w238_pinned = all(
            m in text
            for m in (
                "import qualified Data.List (foldl')",
                "orderedNubB3 = reverse . snd . Data.List.foldl' step (Set.empty, [])",
                "(_, _, appDL, idxRev) = Data.List.foldl' step (seed, flatLen, id, []) sigs",
            )
        )
        w250_strict = all(
            m in text
            for m in (
                "orderedNubB3 xs = reverse (snd (goNub (Set.empty, []) xs))",
                "goNub !acc (x : rest) = goNub (step acc x) rest",
                "(_, _, appDL, idxRev) = goSig (seed, flatLen, id, []) sigs",
                "goSig !acc (sig : rest) = goSig (step acc sig) rest",
            )
        )
        self.assertTrue(
            w238_pinned or w250_strict,
            "strict helper drift in WasmGcWasiDriver.hs",
        )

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
        # .ghcup parents may be unreadable here; fail closed per candidate.
        try:
            if _safe_is_file(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
        # /nix/store entries may be unreadable; each probe fails closed.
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
    workdir = Path(tempfile.mkdtemp(prefix="w238-ghc-canary-"))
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
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers: the ``R``
# legs pin the pre-fix lazy-fold values (``orderedNubB3 == nub``,
# ``addSigsB3`` dedup), the ``P`` leg pins strict boundary goldens
# shared by both compilers, and the ``N`` leg pins fail-closed
# refusals. Goldens are hand-computed from the documented contracts,
# independent of the fold the patch replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.List as List (nub)
import System.Exit (exitFailure, exitSuccess)
import WasmGcAst (FuncType (..), ValType (..))
import WasmGcJsFfiAst
  ( PlaceholderIndexError (..)
  , parsePlaceholderIndex
  , validateSnippetB3
  )
import WasmGcLiveJson
  ( BenchLiveCell (..)
  , escapeJson
  , escapeJsonB3
  , renderBenchCellLive
  , renderBenchCellLiveB3
  , renderBenchSummaryLive
  , renderBenchSummaryLiveB3
  )
import WasmGcLiveRunner (firstLineOfB3, meanDoubleB3, parseLiveStdoutB3)
import WasmGcWasiDriver (addSigsB3, orderedNubB3)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

sampleCell :: BenchLiveCell
sampleCell = BenchLiveCell
  { blcBenchmark = "fib"
  , blcVariant = "default"
  , blcMode = "warm-jit"
  , blcRuntime = "wasmgc_wasmtime47"
  , blcBlocks = 5
  , blcNativeBlocks = 5
  , blcJvmBlocks = 5
  , blcNativeMeanNs = 100.0
  , blcTargetMeanNs = 250.0
  , blcRatio = 2.5
  }

sampleCellJson :: String
sampleCellJson = renderBenchCellLive sampleCell

maxIntStr :: String
maxIntStr = show (maxBound :: Int)

overIntStr :: String
overIntStr = show (toInteger (maxBound :: Int) + 1)

tricky :: String
tricky = "a\"b\\c\n\r\t" ++ ['\SOH'] ++ "d"

main :: IO ()
main = do
  results <- sequence
    [ check "R3 orderedNubB3 matches nub goldens"
        (orderedNubB3 ([] :: [Int]) == List.nub ([] :: [Int])
          && orderedNubB3 ([1, 2, 1, 3, 2] :: [Int])
               == List.nub ([1, 2, 1, 3, 2] :: [Int])
          && orderedNubB3 ([3, 1, 2, 1, 3] :: [Int]) == [3, 1, 2]
          && orderedNubB3 ([1, 1, 1] :: [Int]) == [1]
          && orderedNubB3 ("abac" :: String) == "abc")
    , check "R4 addSigsB3 dedup goldens"
        (let s1 = FuncType [] []
             s2 = FuncType [VT_I32] [VT_I64]
             (groups1, idxs1) = addSigsB3 [] [s1, s1]
             (groups2, idxs2) = addSigsB3 [] [s1, s2]
         in idxs1 == [0, 0] && length groups1 == 1
              && idxs2 == [0, 1] && length groups2 == 2)
    , check "P1 live totality boundary goldens"
        (meanDoubleB3 [] == 0.0
          && meanDoubleB3 [2.0, 4.0] == 3.0
          && escapeJson tricky == escapeJsonB3 tricky ""
          && escapeJson "\SOH" == "\\u0001"
          && renderBenchCellLiveB3 sampleCell == sampleCellJson
          && renderBenchSummaryLiveB3 "h" [sampleCellJson]
               == renderBenchSummaryLive "h" [sampleCellJson]
          && firstLineOfB3 "" == Nothing
          && firstLineOfB3 "a\nb" == Just "a"
          && parsePlaceholderIndex maxIntStr == Right (maxBound :: Int)
          && parseLiveStdoutB3 "res\n1\n2\n3\n4\n5\n"
               == Just ("res", [1.0, 2.0, 3.0, 4.0, 5.0]))
    , check "N2 malformed inputs refused"
        (parsePlaceholderIndex "" == Left PlaceholderIndexMalformed
          && parsePlaceholderIndex "0" == Left PlaceholderIndexZero
          && parsePlaceholderIndex overIntStr == Left PlaceholderIndexHuge
          && validateSnippetB3 1 "$2" /= Right ()
          && validateSnippetB3 1 "(unbalanced" /= Right ()
          && validateSnippetB3 2 "$1 $2" == Right ()
          && parseLiveStdoutB3 "only-one-line" == Nothing
          && parseLiveStdoutB3 "" == Nothing)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW238Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w238-wasmgc-live-total-"))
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
            out = probe_dir / "w238-probe"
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
        """Positive: all eleven modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all eleven modules compile strict-clean on GHC 9.14."""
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

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()

