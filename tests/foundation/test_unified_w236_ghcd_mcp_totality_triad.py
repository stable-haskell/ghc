# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w236 ``native-hs/ghcd`` totality audit (Goal 0005).

Owned scope (exactly these twelve modules, nothing else)::

    native-hs/ghcd/GhcdDapJson.hs
    native-hs/ghcd/GhcdMain.hs
    native-hs/ghcd/GhcdMcpCheck.hs
    native-hs/ghcd/GhcdMcpCore.hs
    native-hs/ghcd/GhcdMcpEpoch.hs
    native-hs/ghcd/GhcdMcpHs.hs
    native-hs/ghcd/GhcdMcpMain.hs
    native-hs/ghcd/GhcdMcpTools.hs
    native-hs/ghcd/GhcdSlice13Check.hs
    native-hs/ghcd/GreenCst.hs
    native-hs/ghcd/IncrementalChecker.hs
    native-hs/ghcd/LspServer.hs
    tests/foundation/test_unified_w236_ghcd_mcp_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``)
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``) across all twelve
owned modules. The pre-fix tree (ancestor ``9d51e9bd6``) carried 27
qualified strict-fold use sites (1 in ``GhcdDapJson``, 3 in
``GhcdMain``, 2 in ``GhcdMcpCheck``, 2 in ``GhcdMcpCore``, 5 in
``GhcdMcpEpoch``, 1 in ``GhcdMcpHs``, 2 in ``GhcdMcpMain``, 2 in
``GhcdMcpTools``, 4 in ``GreenCst``, 4 in ``IncrementalChecker``, 1
in ``LspServer``; ``GhcdSlice13Check`` was already clean) plus 11
qualified imports; every site now uses a total explicit strict
recursion (complete ``[]`` / ``(:)`` patterns with a ``seq``-forced
accumulator) with byte-identical outputs. Audit verdict on the
partial vocabulary: zero real ``head``/``tail``/``init``/``last``/
``fromJust``/``!!``/``read`` in owned code (the remaining hits are
comments, string literals and oracle names; ``reads`` uses are total
with complete fail-closed casing, and ``Data.List.NonEmpty`` in
``GhcdMcpHs`` names a module, not a fold).

* regression: the pre-fix ancestor ``9d51e9bd6`` names
  ``Data.List.foldl'`` (27 use sites, verified live via
  ``git show``); the static legs below fail on that text and pin the
  byte-level consequence: the in-worktree-compilable owned modules
  compile to object code under the exact strict set on both GHC 9.8
  and GHC 9.14, and the compiled probe pins the pre-fix goldens
  (green counts, dirty sets, JSON/expr renders) end to end.
* positive (+): every in-worktree-compilable owned module is
  strict-clean on both GHC families; the self-authored probe pins
  the JSON big-int roundtrip, hole index/substitution goldens,
  green-tree counts, dirty-set goldens, epoch LRU eviction with
  commit/TTL survival, and one watched-delta batch apply driving
  the replaced ``applyAll`` walk end to end.
* negative (-): malformed inputs fail closed deterministically --
  leading-zero integers, truncated documents, over-deep and
  over-large payloads are refused; the impurity gate refuses
  ``readFile``; and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker. Six of the twelve owned modules compile inside this
(sparse) worktree; the other six (``GhcdMain``, ``GhcdMcpCheck``,
``GhcdMcpHs``, ``GhcdMcpMain``, ``GhcdMcpTools``,
``GhcdSlice13Check``) need sibling sources absent here
(``SurfaceSyntax``, ``GhcParserExtractor``, ``GotInfoLayout``, the
GHC-API package) and are covered by static legs plus the full-tree
``check-ghcd-mcp.sh`` closure (same strict set), under which all
twelve were verified strict-clean.

Environment note: every GHC family present is exercised. A compiler
whose bundled ``gcc`` lookup is broken in the current environment is
skipped as unusable; the strict warning set itself is identical
everywhere, and a compiler that stays red is skipped, never
weakened around.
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
GHCD = ROOT / "native-hs" / "ghcd"

OWNED = [
    "GhcdDapJson.hs",
    "GhcdMain.hs",
    "GhcdMcpCheck.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpMain.hs",
    "GhcdMcpTools.hs",
    "GhcdSlice13Check.hs",
    "GreenCst.hs",
    "IncrementalChecker.hs",
    "LspServer.hs",
]

OWNED_NAMES = {
    "GhcdDapJson.hs": "GhcdDapJson",
    "GhcdMain.hs": "Main",
    "GhcdMcpCheck.hs": "Main",
    "GhcdMcpCore.hs": "GhcdMcpCore",
    "GhcdMcpEpoch.hs": "GhcdMcpEpoch",
    "GhcdMcpHs.hs": "GhcdMcpHs",
    "GhcdMcpMain.hs": "Main",
    "GhcdMcpTools.hs": "GhcdMcpTools",
    "GhcdSlice13Check.hs": "Main",
    "GreenCst.hs": "GreenCst",
    "IncrementalChecker.hs": "IncrementalChecker",
    "LspServer.hs": "LspServer",
}

# Owned modules whose transitive imports resolve inside this
# (sparse) worktree: base/containers/bytestring plus sibling
# modules present under native-hs/ghcd. The remaining six need
# declscc/codegen/GHC-API sources absent here and are static-only.
COMPILE_OWNED = [
    "GhcdDapJson.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GreenCst.hs",
    "IncrementalChecker.hs",
    "LspServer.hs",
]

# Pre-fix ancestor pinned by the task statement. The regression leg
# asserts it carries the 27 qualified-fold use sites this slice
# removes (1 + 3 + 2 + 2 + 5 + 1 + 2 + 2 + 4 + 4 + 1 across the
# eleven edited modules; GhcdSlice13Check carries none).
ANCESTOR = "9d51e9bd6"
ANCESTOR_FOLD_SITES = {
    "native-hs/ghcd/GhcdDapJson.hs": 1,
    "native-hs/ghcd/GhcdMain.hs": 3,
    "native-hs/ghcd/GhcdMcpCheck.hs": 2,
    "native-hs/ghcd/GhcdMcpCore.hs": 2,
    "native-hs/ghcd/GhcdMcpEpoch.hs": 5,
    "native-hs/ghcd/GhcdMcpHs.hs": 1,
    "native-hs/ghcd/GhcdMcpMain.hs": 2,
    "native-hs/ghcd/GhcdMcpTools.hs": 2,
    "native-hs/ghcd/GhcdSlice13Check.hs": 0,
    "native-hs/ghcd/GreenCst.hs": 4,
    "native-hs/ghcd/IncrementalChecker.hs": 4,
    "native-hs/ghcd/LspServer.hs": 1,
}
ANCESTOR_FOLD_IMPORTS = 11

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

INCLUDE_DIRS = [
    "-inative-hs/ghcd",
]

# package closure for the compilable subset (base + bytestring +
# containers only; hide-all-packages keeps host leakage out).
PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 dap json big-int and render goldens",
    "R2 core hole index and substitution goldens",
    "R3 green tree count and stub-freedom goldens",
    "R4 checker dirty-set goldens",
    "P1 epoch lru eviction with commit ttl survival",
    "P2 watched delta batch applies",
    "N1 malformed json refused",
    "N2 impurity gate refuses readfile",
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
    # NOTE: ``reads`` is deliberately absent: it never throws (it
    # returns ``[]`` on failure) and every owned use cases it
    # completely with a fail-closed fallback, so it is total. Bare
    # ``read`` would throw and stays banned.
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
            # Total Data.List imports (sort/intercalate) and the
            # Data.List.NonEmpty module import are fine; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class W236Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((GHCD / name).is_file(), "missing owned module: " + name)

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
            text = (GHCD / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6`` carried ``import qualified
        Data.List (foldl')`` plus 27 ``Data.List.foldl'`` use sites
        across the eleven edited modules; this leg fails there and
        passes only after the strict-recursion port. Total
        ``Data.List`` imports (``sort``/``intercalate``/``tails``)
        stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(GHCD / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(GHCD / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6`` as the pre-fix tree: 27 qualified
        ``Data.List.foldl'`` use sites across the twelve owned
        modules. Fails if the pin drifts or the ancestor is
        unreachable. The pin names the ancestor SHA, never HEAD.
        """
        self.assertNotEqual(ANCESTOR, "HEAD")
        total = 0
        for rel, want in ANCESTOR_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "Data.List.foldl'" in line)
            self.assertEqual(got, want,
                             "ancestor fold drift in %s: %d != %d"
                             % (rel, got, want))
            total += got
        self.assertEqual(total, 27, "ancestor fold total drift: %d" % total)

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "GhcdDapJson.hs": [
                "goDigits acc [] = acc",
                "acc * 10 + fromIntegral (w - 0x30)",
            ],
            "GhcdMain.hs": [
                "applyCondBps _file sess [] = sess",
                "applyCondBps file sess (c : cs)",
                "insertPairs acc ((k, v) : rest)",
                "applySteps go acc (x : xs)",
            ],
            "GhcdMcpCheck.hs": [
                "insertPairsCheck acc ((k, v) : rest)",
                "minOfList acc (y : ys)",
            ],
            "GhcdMcpCore.hs": [
                "goHoles m hs [] = (m, hs)",
                "goArgs m acc [] = (m, acc)",
            ],
            "GhcdMcpEpoch.hs": [
                "applyAll ls [] = ls",
                "applyEdits files [] = files",
                "refreshDamaged _files decls [] = decls",
                "insertFresh m ((k, v) : rest)",
                "deleteAll m (eid : rest)",
            ],
            "GhcdMcpHs.hs": [
                "applyAll acc (r : rest)",
            ],
            "GhcdMcpMain.hs": [
                "insertSeedPairs acc ((k, v) : rest)",
                "applySeedSteps acc (x : xs)",
            ],
            "GhcdMcpTools.hs": [
                "goUnknown m hs [] = (m, hs)",
                "goPairs m acc [] = (m, acc)",
            ],
            "GreenCst.hs": [
                "goHash h [] = h",
                "goToks h [] = h",
                "combineAll acc (x : xs)",
                "goBal n [] = n",
            ],
            "IncrementalChecker.hs": [
                "insertAll _m a [] = a",
                "releaseAll st [] = st",
                "insertFresh s (x : xs)",
            ],
            "LspServer.hs": [
                "applyAll acc (d : rest)",
            ],
        }
        for name, wanted in markers.items():
            text = (GHCD / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (GHCD / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
        if _code_of(raw).strip()
    ]


def _safe_is_file(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _all_ghc_binaries() -> list[str]:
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


_CANARY_SRC = ("module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")


def _canary_ok(ghc: str) -> bool:
    workdir = Path(tempfile.mkdtemp(prefix="w236-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    try:
        proc = subprocess.run(
            [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
    except OSError:
        return False
    return proc.returncode == 0


def _usable_families() -> dict[str, str]:
    families: dict[str, str] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        if _canary_ok(binary):
            families[family] = binary
    return families


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           names: list[str], objdir: Path, tag: str) -> None:
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (name.replace(".hs", "") + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *PACKAGES,
               *INCLUDE_DIRS, "-c", "native-hs/ghcd/" + name,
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


PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString.Char8 as B8
import System.Exit (exitFailure, exitSuccess)
import GhcdDapJson (Json (..), parseJson, renderJson)
import GhcdMcpCore (canonExpr, exprHoles, parseExpr, substHole)
import GhcdMcpEpoch (TextEdit (..), advanceClock, baseEpoch, branchTtlTicks,
                     checkEditPure, commitOverlay, lookupEpoch, maxLiveBranches,
                     newStore, speculatePatch, storeLiveBranches)
import GreenCst (chunkModule, greenOfModule, isStub, renderGreenCst)
import IncrementalChecker (buildModGraph, multiDirtyModules)
import LspServer (WatchedDelta (..), emptyWorkspace, workspaceApplyWatchedDelta)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

sample :: String
sample =
  "module Sample where\n"
  ++ "\n"
  ++ "inc :: Int -> Int\n"
  ++ "inc x = x + 1\n"
  ++ "\n"
  ++ "dbl :: Int -> Int\n"
  ++ "dbl x = inc (inc x)\n"

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

epochLeg :: IO Bool
epochLeg = do
  store <- newStore
  _ <- baseEpoch store [("F", ["module Main", "def inc x = (+ x 1)"])] []
  let gate _ _ = Right ()
      reparse _ _ = []
      mk i = [TextEdit "F" 3 3 ["def inc x = (+ x " ++ show i ++ ")"]]
  rs <- mapM (\i -> speculatePatch store 0 (mk i) gate reparse) [1 .. 40 :: Int]
  let eids = [e | Right e <- rs]
  live <- storeLiveBranches store
  evicted <- case eids of
    (e1 : _) -> do
      m <- lookupEpoch store e1
      pure (m == Nothing)
    [] -> pure False
  kept <- do
    rKeep <- speculatePatch store 0 [TextEdit "F" 3 3 ["def inc x = (+ x 1000)"]] gate reparse
    case rKeep of
      Right ek -> do
        _ <- commitOverlay store ek
        advanceClock store (branchTtlTicks + 10)
        rAfter <- speculatePatch store 0 [TextEdit "F" 3 3 ["def inc x = (+ x 1001)"]] gate reparse
        case rAfter of
          Right _ -> do
            m <- lookupEpoch store ek
            pure (m /= Nothing)
          Left _ -> pure False
      Left _ -> pure False
  pure (length eids == 40 && live <= maxLiveBranches + 1 && evicted && kept)

lspLeg :: Bool
lspLeg = case workspaceApplyWatchedDelta emptyWorkspace [WatchedUpsert 7 "module Q where\n" [] []] of
  Right (dirty, _ws2) -> 7 `elem` dirty
  Left _ -> False

holesOk :: Bool
holesOk = case parseExpr "(+ _ x)" of
  Right e -> exprHoles e == [(0, Nothing)]
    && canonExpr (substHole e 0 (parseOk "(+ 1 2)")) == "(+ (+ 1 2) x)"
  Left _ -> False
  where
    parseOk s = case parseExpr s of
      Right e2 -> e2
      Left _ -> error "probe: golden expr must parse"

jsonOk :: Bool
jsonOk =
  parseJson (B8.pack "{\"n\":123456789012345678901234567890}")
    == Right (JObj [("n", JNum 123456789012345678901234567890)])
  && renderJson (JArr [JNum 1, JStr "s", JBool True]) == B8.pack "[1,\"s\",true]"
  && (case parseJson (B8.pack "\"a\\\"b\"") of
        Right (JStr s) -> s == "a\"b"
        _ -> False)

greenOk :: Bool
greenOk =
  let doc = chunkModule [] sample
      gs = greenOfModule doc
  in length gs == 4 && null (filter isStub gs) && renderGreenCst doc == sample

checkerOk :: Bool
checkerOk =
  let g = buildModGraph [("A", ["B"]), ("B", ["C"]), ("C", [])]
  in multiDirtyModules g "B" True == ["B", "A"]
    && multiDirtyModules g "C" False == ["C"]

negJsonOk :: Bool
negJsonOk =
  isLeft (parseJson (B8.pack "01"))
  && isLeft (parseJson (B8.pack "[1,"))
  && isLeft (parseJson (B8.pack (replicate 100 '[')))
  && isLeft (parseJson (B8.replicate 2000000 '['))

negGateOk :: Bool
negGateOk = checkEditPure "(+ x 1)" 3 == Right ()
  && isLeft (checkEditPure "def f = readFile x" 1)

main :: IO ()
main = do
  p1 <- epochLeg
  results <- sequence
    [ check "R1 dap json big-int and render goldens" jsonOk
    , check "R2 core hole index and substitution goldens" holesOk
    , check "R3 green tree count and stub-freedom goldens" greenOk
    , check "R4 checker dirty-set goldens" checkerOk
    , check "P1 epoch lru eviction with commit ttl survival" p1
    , check "P2 watched delta batch applies" lspLeg
    , check "N1 malformed json refused" negJsonOk
    , check "N2 impurity gate refuses readfile" negGateOk
    ]
  if and results then exitSuccess else exitFailure
"""


class W236Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w236-ghcd-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w236-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *PACKAGES,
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
        binary = self.families["9.8"]
        _strict_object_compile(self, binary, COMPILE_OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        binary = self.families["9.14"]
        _strict_object_compile(self, binary, COMPILE_OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_probe_legs_green_both_ghcs(self) -> None:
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
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
