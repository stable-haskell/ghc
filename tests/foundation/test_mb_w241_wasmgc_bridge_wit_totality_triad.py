# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 241 WasmGC E2E bridge/Exn/JsFfi/WIT totality
audit (Goal 0005).

Owned scope (exactly these thirteen files, nothing else):

    native-hs/wasmgc/WasmGcE2eBridge.hs
    native-hs/wasmgc/WasmGcExnDispatch.hs
    native-hs/wasmgc/WasmGcExnTable.hs
    native-hs/wasmgc/WasmGcJsFfiLower.hs
    native-hs/wasmgc/WasmGcJsFfiMain.hs
    native-hs/wasmgc/WasmGcJsStringBuiltins.hs
    native-hs/wasmgc/WasmGcLinkSection.hs
    native-hs/wasmgc/WasmGcMjsEmitter.hs
    native-hs/wasmgc/WasmGcMultiLinker.hs
    native-hs/wasmgc/WasmGcPhase2Emitter.hs
    native-hs/wasmgc/WasmGcRepNorm.hs
    native-hs/wasmgc/WasmGcRtsSafepoint.hs
    native-hs/wasmgc/WasmGcWitComponent.hs
    tests/foundation/test_mb_w241_wasmgc_bridge_wit_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
``maximum``/``minimum`` on possibly-empty lists, ``undefined``), zero
lazy ``foldl`` and zero bare ``foldl'`` (which GHC 9.8.4 does not
re-export from Prelude) in real code across all thirteen owned
modules. Every ``_ ->`` wildcard in the owned slices fails closed
(``Left``/``exnErr``/``linkErr``/``witErr``/``refuse`` refusal arms on
exhaustive matches) or is a mirrored total traversal, never silently
dropping a variant.

The three survivors were all lazy ``foldl`` accumulators:

* ``internAllB3`` in ``WasmGcLinkSection.hs`` threaded ``foldl step``;
* ``modNamesB3`` in ``WasmGcMjsEmitter.hs`` threaded ``foldl step``;
* ``mergeMstgModulesB11`` in ``WasmGcMultiLinker.hs`` threaded
  ``foldl collect``.

All three now use explicit strict tail recursion (``seq``-forced
accumulators, no ``foldl``/``foldl'`` token of any kind). Values are
unchanged: strict recursion agrees with ``foldl`` on every finite
input, so all goldens stay byte-identical.

* regression: the pre-fix tree at ancestor ``602014ea`` carries all
  three lazy sites. The static legs below fail on that text and pin
  the byte-level consequence: all thirteen modules compile to object
  code under the exact strict set on both GHC 9.8.4 and GHC 9.14.1.
  The ancestor pin names ``602014ea``, never HEAD.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins strict-recursion goldens
  (``internAllB3`` interning, ``modNamesB3``/``modGroupsB3`` empties,
  fused-merge refusal parity), B3-twin agreement
  (``coalesceExnFramesB3``, ``canonExnTableB3``, ``lookupBuiltinB3``,
  ``jsStringImportsB3``, ``renderSnippetFnB3``, ``isHeapRepB3``,
  ``mergeMstgModulesB11``), E2E bridge round trips
  (``checkE2eTryTable``, ``checkE2eThrowRoundTrip``,
  ``checkE2eHeapProbe == checkE2eHeapProbeB3`` bytes,
  ``checkE2eWasiStrings/Result/HostCaps``) and exact boundary values
  (live-slot sort/canon/bitmap, mask encode, canon sort bytes,
  ``isJsIdentifierName``, snippet rendering, ``parseJsType`` tokens)
  on both compilers.
* negative (-): duplicate exports/slots/arity tags, unknown WIT
  primitives, unknown builtins, unparseable type tokens and empty
  link jobs are refused deterministically (``Left``, never a crash),
  and zero ``.hi``/``.o`` artifacts remain under ``native-hs/`` or
  ``tests/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory`` (one shared ``-outputdir`` per GHC
family across the library builds so compile time stays fast), then
run the probe and require every marker. ``WasmGcJsFfiMain.hs`` is a
``module Main`` driver, so the probe cannot import it: it is covered
by the static scans plus the strict object-code legs, like every
other owned module.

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

# Pre-fix ancestor: carries all three lazy ``foldl`` sites
# (``internAllB3``, ``modNamesB3``, ``mergeMstgModulesB11``).
# Pinned literally; never HEAD.
ANCESTOR = "602014ea74f5fb162976918a2136376a202e2646"

OWNED = [
    "WasmGcE2eBridge.hs",
    "WasmGcExnDispatch.hs",
    "WasmGcExnTable.hs",
    "WasmGcJsFfiLower.hs",
    "WasmGcJsFfiMain.hs",
    "WasmGcJsStringBuiltins.hs",
    "WasmGcLinkSection.hs",
    "WasmGcMjsEmitter.hs",
    "WasmGcMultiLinker.hs",
    "WasmGcPhase2Emitter.hs",
    "WasmGcRepNorm.hs",
    "WasmGcRtsSafepoint.hs",
    "WasmGcWitComponent.hs",
]

OWNED_NAMES = {
    "WasmGcJsFfiMain.hs": "Main",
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
# sibling imports (MstgAst in mstg/, JSTG carriers in jstg/, the
# wasmgc pipeline itself).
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
    "R1 strict fold replacements match goldens",
    "P1 bridge totality boundary goldens",
    "P2 B3 twins agree with reference",
    "N1 malformed inputs refused",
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
# lookahead keeps ``foldl'`` (strict, allowed nowhere here) out of
# the hits; a dedicated leg refuses ``foldl'`` outright.
LAZY_FOLDL_RE = re.compile(r"foldl(?![\w'])")
# Bare or qualified ``foldl'``: GHC 9.8.4 does not re-export it from
# Prelude, so the slice uses explicit strict tail recursion instead.
FOLDLPRIME_RE = re.compile(r"foldl'")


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


def _foldlprime_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if FOLDLPRIME_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


class MbW241Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All thirteen audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(WASMGC / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_regression_no_lazy_foldl(self) -> None:
        """Regression: zero lazy ``foldl`` tokens (R1).

        The pre-fix tree threaded three lazy sites (``internAllB3``,
        ``modNamesB3``, ``mergeMstgModulesB11``); this leg fails there
        and passes only after the strict tail-recursion port.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_lazy_foldl_hits(WASMGC / name))
        self.assertEqual(bad, [], "lazy foldl survivors: %r" % (bad,))

    def test_regression_no_bare_foldlprime(self) -> None:
        """Regression: zero ``foldl'`` tokens, bare or qualified (R2).

        ``foldl'`` is not re-exported by the GHC 9.8.4 Prelude, so
        the slice uses explicit strict tail recursion instead.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_foldlprime_hits(WASMGC / name))
        self.assertEqual(bad, [], "foldl' survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R3)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(WASMGC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pins_defect(self) -> None:
        """Regression: ancestor 602014ea (never HEAD) carries the bug."""
        wants = {
            "native-hs/wasmgc/WasmGcLinkSection.hs": "foldl step",
            "native-hs/wasmgc/WasmGcMjsEmitter.hs": "foldl step",
            "native-hs/wasmgc/WasmGcMultiLinker.hs": "foldl collect",
        }
        for rel, marker in wants.items():
            with self.subTest(path=rel):
                proc = subprocess.run(
                    ["git", "show", ANCESTOR + ":" + rel],
                    cwd=str(ROOT), capture_output=True,
                    text=True, timeout=60)
                self.assertEqual(proc.returncode, 0,
                                 "ancestor SHA missing from history")
                self.assertIn(marker, proc.stdout,
                              "ancestor must carry the lazy fold survivor")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the strict replacements sit at the old fold sites."""
        markers = [
            ("WasmGcLinkSection.hs", "go seed (length merged)"),
            ("WasmGcMjsEmitter.hs", 'go (Set.singleton "jsffi"'),
            ("WasmGcMultiLinker.hs", "goMerge ([], [], [], [], [], [])"),
        ]
        for name, marker in markers:
            with self.subTest(marker=marker):
                text = (WASMGC / name).read_text(encoding="utf-8")
                self.assertIn(marker, text, "strict helper drift")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal/total evidence."""
        for name in OWNED:
            with self.subTest(module=name):
                text = (WASMGC / name).read_text(encoding="utf-8")
                sites = re.findall(
                    r"Left[\s(]|refuse|Nothing|Maybe|Either|maybe|fail closed",
                    text)
                self.assertGreater(len(sites), 2,
                                   "too few refusal sites in " + name)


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


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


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
    workdir = Path(tempfile.mkdtemp(prefix="w241-ghc-canary-"))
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
    try:
        objdir.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        testcase.fail("cannot create strict objdir: %s" % (exc,))
        return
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
            try:
                paths = list(root.rglob("*" + suffix))
            except OSError:
                continue
            for path in paths:
                try:
                    found.add(str(path.relative_to(ROOT)))
                except OSError:
                    continue
    return found


# Self-contained probe over the REAL repaired helpers: the ``R``
# leg pins the strict-recursion values (``internAllB3`` interning,
# ``modNamesB3``/``modGroupsB3`` empties, fused-merge refusal
# parity), the ``P`` legs pin E2E bridge round trips, B3-twin
# agreement and strict boundary goldens shared by both compilers,
# and the ``N`` leg pins fail-closed refusals. Goldens are
# hand-computed from the documented contracts, independent of the
# fold the patch replaced.
PROBE_SRC = r"""module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import MstgAst (MstgRep (..))
import WasmGcAst
  ( CompositeType (..)
  , FieldType (..)
  , FuncType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  )
import WasmGcE2eBridge
  ( checkE2eHeapProbe
  , checkE2eHeapProbeB3
  , checkE2eThrowRoundTrip
  , checkE2eTryTable
  , checkE2eWasiHostCaps
  , checkE2eWasiResult
  , checkE2eWasiStrings
  )
import WasmGcExnDispatch
  ( Delivery (..)
  , ExnClass (..)
  , MaskState (..)
  , deliveryDecision
  , encodeMaskState
  )
import WasmGcExnTable
  ( ClauseKind (..)
  , ExnFrame (..)
  , ExnTable (..)
  , HandlerOp (..)
  , canonExnTable
  , canonExnTableB3
  , checkDistinctB3
  , coalesceExnFrames
  , coalesceExnFramesB3
  )
import WasmGcJsFfiAst (JsType (..), parseJsType)
import WasmGcJsFfiLower (checkDupesB3, internSigsB3)
import WasmGcJsStringBuiltins
  ( jsStringImportsB11
  , jsStringImportsB3
  , lookupBuiltinB11
  , lookupBuiltinB3
  )
import WasmGcLinkSection (checkExportDupesB3, internAllB3)
import WasmGcMjsEmitter
  ( isJsIdentifierName
  , modGroupsB3
  , modNamesB3
  , renderSnippetFn
  , renderSnippetFnB3
  )
import WasmGcMultiLinker (mergeMstgModules, mergeMstgModulesB11)
import WasmGcPhase2Emitter (phase2MemoryB3)
import WasmGcRepNorm (isHeapRep, isHeapRepB3)
import WasmGcRtsSafepoint
  ( canonLiveSlots
  , checkLiveSlots
  , encodeLiveBitmap
  , maxLiveSlot
  , sortSlots
  )
import WasmGcTailAndWasiAst (Phase2Config (..), Phase2Memory (..))
import WasmGcWitComponent (CanonOp (..), canonSortByte, canonSortOfByte)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight _ = False

s1 :: SubType
s1 = SubType True [] (CT_Func (FuncType [] []))

s2 :: SubType
s2 = SubType False [] (CT_Array (FieldType True ST_Pack16))

sig :: FuncType
sig = FuncType [VT_I32] [VT_I64]

frame :: ExnFrame
frame = ExnFrame CK_Catch HopCatch 0 0 0 False False False 0

table :: ExnTable
table = ExnTable [(2, 0), (1, 0)] [frame, frame]

heapAgree :: Bool
heapAgree = case (checkE2eHeapProbe, checkE2eHeapProbeB3) of
  (Right (a, _), Right (b, _)) -> a == b
  _ -> False

main :: IO ()
main = do
  results <- sequence
    [ check "R1 strict fold replacements match goldens"
        (internAllB3 [] [] == ([], [])
          && internAllB3 [s1] [s2, s1] == ([s1, s2], [1, 0])
          && modNamesB3 [] == ["jsffi"]
          && modGroupsB3 [] == [("jsffi", [])]
          && isLeft (mergeMstgModules [])
          && isLeft (mergeMstgModulesB11 []))
    , check "P1 bridge totality boundary goldens"
        (checkExportDupesB3 [] == Right ()
          && checkExportDupesB3 [("a", 0)] == Right ()
          && checkDupesB3 "import" ["a", "b"] == Right ()
          && checkDistinctB3 [1, 2] == Right ()
          && sortSlots [3, 1, 2] == [1, 2, 3]
          && canonLiveSlots [2, 0, 1] == Right [0, 1, 2]
          && encodeLiveBitmap [] == Right []
          && encodeLiveBitmap [0] == Right [1]
          && maxLiveSlot == 4095
          && encodeMaskState Unmasked == [0]
          && deliveryDecision Unmasked ExnAsync == DeliverNow
          && deliveryDecision MaskedInterruptible ExnAsync == DeferUntilUnmask
          && deliveryDecision MaskedUninterruptible ExnSync == DeliverNow
          && canonSortOfByte (canonSortByte CanonLift) == Right CanonLift
          && canonSortOfByte (canonSortByte CanonLower) == Right CanonLower
          && isJsIdentifierName "foo"
          && not (isJsIdentifierName "")
          && not (isJsIdentifierName "a-b")
          && renderSnippetFn "$1" 1 == "( a1 ) => ( a1 )"
          && parseJsType "Int" == Right JT_Int
          && parseJsType "IO Bool" == Right (JT_IO JT_Bool)
          && isHeapRep (MstgRep "lifted")
          && isHeapRepB3 (MstgRep "lifted")
          && not (isHeapRep (MstgRep "word"))
          && internSigsB3 [sig, sig] == [sig]
          && checkE2eTryTable 1 == Right ()
          && checkE2eThrowRoundTrip == Right 0
          && checkE2eWasiStrings == Right ()
          && checkE2eWasiResult == Right ()
          && checkE2eWasiHostCaps == Right ()
          && isRight checkE2eHeapProbe
          && isRight checkE2eHeapProbeB3
          && heapAgree
          && phase2MemoryB3 (Phase2Config Nothing True) == []
          && phase2MemoryB3 (Phase2Config (Just (Phase2Memory 1 2)) False)
               == [Phase2Memory 1 2])
    , check "P2 B3 twins agree with reference"
        (coalesceExnFramesB3 [frame, frame] == [frame]
          && coalesceExnFrames [frame, frame] == [frame]
          && canonExnTableB3 table == canonExnTable table
          && lookupBuiltinB3 "length" == lookupBuiltinB11 "length"
          && jsStringImportsB3 == jsStringImportsB11
          && renderSnippetFnB3 "$1+$2" 2 == renderSnippetFn "$1+$2" 2
          && all repAgree ["lifted", "boxed", "unboxed", "word", ""])
    , check "N1 malformed inputs refused"
        (isLeft (checkExportDupesB3 [("a", 0), ("a", 1)])
          && isLeft (checkDupesB3 "import" ["a", "a"])
          && isLeft (checkDistinctB3 [1, 1])
          && isLeft (checkLiveSlots [0, 0])
          && isLeft (checkLiveSlots [maxLiveSlot + 1])
          && isLeft (canonLiveSlots [5, 5])
          && isLeft (encodeLiveBitmap [5, 5])
          && isLeft (canonSortOfByte 7)
          && isLeft (lookupBuiltinB3 "no-such-builtin")
          && isLeft (parseJsType "Bogus")
          && isLeft (mergeMstgModules [])
          && isLeft (mergeMstgModulesB11 []))
    ]
  if and results then exitSuccess else exitFailure

repAgree :: String -> Bool
repAgree s = isHeapRepB3 (MstgRep s) == isHeapRep (MstgRep s)
"""


class MbW241Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w241-wasmgc-bridge-wit-"))
        if not _safe_is_dir(cls.tmp):
            raise unittest.SkipTest("tempdir unusable here")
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
            out = probe_dir / "w241-probe"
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
        """Positive: all thirteen modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all thirteen modules compile strict-clean on GHC 9.14."""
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
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``/``tests/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()


