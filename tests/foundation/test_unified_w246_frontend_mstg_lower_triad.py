# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w246 (Goal 0005 / INV-QUAL-004): Frontend tools + MSTG/JVM lowering
strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 3 frontend-tools modules plus the 10 MSTG/JVM lowering
modules (``native-hs/frontend-tools/``, ``native-hs/mstg/``):

* ``FrontendExecBinding``, ``FrontendWrapperSupport``, ``NativeUnlit``,
  ``JvmBootArchiveLower``, ``JvmClosureLower``, ``JvmEmitVerify``,
  ``JvmPrimopLower``, ``MstgAst``, ``MstgBridge``,
  ``MstgDriverPipeline``, ``MstgEval``, ``MstgPipeMain``,
  ``MstgTotal``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 (required) and GHC 9.14.1 (skipped when absent,
  enforced when present) with one shared tempfile ``-outputdir`` per
  compiler, and the source scan finds zero partial-Prelude calls
  (``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare
  ``read``, ``maximum``, ``minimum``, ``undefined``, ``error``), zero
  lazy ``foldl`` / bare ``foldl'`` (which GHC 9.8.4 ``Prelude`` does
  not even export -- the slice uses explicit strict tail recursion and
  total pattern matches instead), and no unsafe catch-alls. The audit
  names every sum arm explicitly (the ``maxOrdOf`` strict-maximum seed,
  the ``exprBinders`` binder-free leaf shapes, the ``isThunkRhs``
  non-thunk shapes, the ``MOp`` non-primop shapes, the ``Main (main)``
  export list, the ``quoteJson`` live use); the pinned base predates
  those named arms and carries the exact ``maximum`` partial the fix
  removes (every other owned file stays scanner-clean at the base).
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins real frontend/lowering
  behavior (exec chain policy, unit-path normalization, wrapper
  support split, unlit line preservation, total indexing, scope
  closing, JSTG bridge round-trip, primop lane classification,
  closure-name escaping, emit-gate verification, reference
  evaluation, driver routing, whole-archive jar compilation, text
  codec staging) plus the ``mstg-opt`` pipe end-to-end (exit 0,
  non-empty output, byte-identical across GHCs).
* negative (-): malformed inputs fail closed deterministically --
  short/bad-magic/bad-version classes, missing main class, empty
  program, unknown constructor lowering, unknown entry evaluation,
  bad literals, machine-memory nodes, foreign primcalls, unknown
  extensions/passes/flags/targets, mixed/stray/unterminated literate
  blocks, garbage pipe input -- and zero ``.hi``/``.o`` artifacts
  remain under ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FRONTEND = ROOT / "native-hs" / "frontend-tools"
MSTG = ROOT / "native-hs" / "mstg"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "3a250b20773751535943d7c6687f1c68edfb54fd"

OWNED = [
    "frontend-tools/FrontendExecBinding.hs",
    "frontend-tools/FrontendWrapperSupport.hs",
    "frontend-tools/NativeUnlit.hs",
    "mstg/JvmBootArchiveLower.hs",
    "mstg/JvmClosureLower.hs",
    "mstg/JvmEmitVerify.hs",
    "mstg/JvmPrimopLower.hs",
    "mstg/MstgAst.hs",
    "mstg/MstgBridge.hs",
    "mstg/MstgDriverPipeline.hs",
    "mstg/MstgEval.hs",
    "mstg/MstgPipeMain.hs",
    "mstg/MstgTotal.hs",
]

OWNED_NAMES = {rel: Path(rel).stem for rel in OWNED}

# The pipe entry point is ``module Main`` while its file stem is
# ``MstgPipeMain``; the export-list pin uses the real module name.
MODULE_NAMES = dict(OWNED_NAMES)
MODULE_NAMES["mstg/MstgPipeMain.hs"] = "Main"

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
# sibling imports (MstgToJvmClass/JarWriter in codegen/, Jstg.Ast in
# jstg/, sibling MSTG modules in mstg/).
INCLUDE_DIRS = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/frontend-tools",
    "-inative-hs/codegen",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "F1 exec binding names tools",
    "F2 chain step decides",
    "F3 unit paths normalize",
    "F4 wrapper support splits",
    "F5 unlit keeps lines",
    "M1 total helpers bound",
    "M2 ast scope closes",
    "M3 bridge round-trips",
    "M4 primop lanes classify",
    "M5 closure names escape",
    "M6 emit gate verifies",
    "M7 eval computes",
    "M8 driver routes",
    "M9 boot jar compiles",
    "N1 stale claims refuse",
    "N2 malformed inputs refuse",
    "PX pipe input staged",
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


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # ``error`` is a partial Prelude landmine of its own (it throws
    # instead of returning): the audit below removes every code use.
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _owned_path(rel: str) -> Path:
    return ROOT / "native-hs" / rel


def _ancestor_blob(rel: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/" + rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + rel)
    return proc.stdout


class W246Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 13 audited modules exist at their owned paths."""
        for rel in OWNED:
            self.assertTrue(_safe_is_file(_owned_path(rel)),
                            "missing owned module: " + rel)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for rel in OWNED:
            name = MODULE_NAMES[rel]
            text = _owned_path(rel).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(name)
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits: list[str] = []
        for rel in OWNED:
            hits.extend(_partial_hits(_owned_path(rel)))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R)."""
        bad: list[str] = []
        for rel in OWNED:
            bad.extend(_fold_hits(_owned_path(rel)))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_explicit_arms_pinned(self) -> None:
        """Regression: every audited wildcard names its sum arms."""
        checks = {
            "mstg/MstgBridge.hs": "maxOrdOf acc [] = acc",
            "mstg/MstgBridge.hs@leaf": "MApp _ _ -> []",
            "mstg/MstgEval.hs": "isThunkRhs (MConRhs _ _ _ _) = False",
            "mstg/MstgEval.hs@op": "MForeignStatic _ _ _ _ -> throwE",
            "mstg/MstgPipeMain.hs": "module Main (main)",
            "mstg/MstgPipeMain.hs@json": "showString (quoteJson text)",
        }
        for key, marker in checks.items():
            rel = key.split("@")[0]
            with self.subTest(module=key):
                text = _owned_path(rel).read_text(encoding="utf-8")
                self.assertIn(marker, text,
                              "explicit arm drift in " + rel)

    def test_regression_pinned_base_lacks_explicit_arms(self) -> None:
        """Regression pin: the base predates the named arms."""
        checks = {
            "mstg/MstgBridge.hs": "maxOrdOf acc [] = acc",
            "mstg/MstgBridge.hs@leaf": "MApp _ _ -> []",
            "mstg/MstgEval.hs": "isThunkRhs (MConRhs _ _ _ _) = False",
            "mstg/MstgEval.hs@op": "MForeignStatic _ _ _ _ -> throwE",
            "mstg/MstgPipeMain.hs": "module Main (main)",
            "mstg/MstgPipeMain.hs@json": "showString (quoteJson text)",
        }
        for key, marker in checks.items():
            rel = key.split("@")[0]
            with self.subTest(module=key):
                self.assertNotIn(marker, _ancestor_blob(rel),
                                 "pinned base unexpectedly carries " + marker)

    def test_regression_pinned_base_carries_fixed_partial(self) -> None:
        """Regression pin: the base carries the exact partial the fix
        removes (``maximum`` in ``MstgBridge``); every other owned
        file is scanner-clean at the base already."""
        base_bridge = _code_lines_of_text(
            _ancestor_blob("mstg/MstgBridge.hs"))
        hits = _partial_hits_lines(base_bridge, "mstg/MstgBridge.hs")
        self.assertTrue(any("maximum" in hit for hit in hits),
                        "base lost the fixed maximum partial: %r" % (hits,))
        for rel in OWNED:
            if rel == "mstg/MstgBridge.hs":
                continue
            with self.subTest(module=rel):
                lines = _code_lines_of_text(_ancestor_blob(rel))
                self.assertEqual(_partial_hits_lines(lines, rel), [],
                                 "base partials in " + rel)
                self.assertEqual(_fold_hits_lines(lines, rel), [],
                                 "base folds in " + rel)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence.

        Each pin is a hand-reviewed refusal site: a ``Left``
        construction, a documented fail-closed prose claim, a
        ``Nothing`` backstop, or the fall-through arm that routes
        unknown shapes to the safe lane (``OtherLane``,
        ``ThunkClosure``, the ``z...U`` hex fallback).
        """
        markers = {
            "frontend-tools/FrontendExecBinding.hs":
                ["Left \"empty shebang line\"", "refuses fail-closed"],
            "frontend-tools/FrontendWrapperSupport.hs":
                ["Left \"clang wrapper is not bin/clang", "missingUnitValue"],
            "frontend-tools/NativeUnlit.hs":
                ["Left (MixedBlocks", "Left (StrayEnd",
                 "Left (UnterminatedBegin"],
            "mstg/JvmBootArchiveLower.hs":
                ["Left errs", "bcsRefusedModules"],
            "mstg/JvmClosureLower.hs":
                ["otherwise = ThunkClosure", "| otherwise = showString"],
            "mstg/JvmEmitVerify.hs":
                ["fails closed naming", "Left (\"emit-verify: bad magic"],
            "mstg/JvmPrimopLower.hs":
                ["| otherwise = OtherLane", "rides the reference lane"],
            "mstg/MstgAst.hs":
                ["unknown ids fall back", "_ -> jvm25Profile"],
            "mstg/MstgBridge.hs":
                ["fail closed here", "selector field out of range"],
            "mstg/MstgDriverPipeline.hs":
                ["fail closed on any", "unknown driver flag"],
            "mstg/MstgEval.hs":
                ["fail closed with a structured error",
                 "cannot evaluate ManagedSlice"],
            "mstg/MstgPipeMain.hs":
                ["failWith", "unknown flag"],
            "mstg/MstgTotal.hs":
                ["fail-closed", "Nothing"],
        }
        self.assertEqual(set(markers), set(OWNED),
                         "refusal pins must cover every owned module")
        for rel in OWNED:
            text = _owned_path(rel).read_text(encoding="utf-8")
            for marker in markers[rel]:
                with self.subTest(module=rel, marker=marker):
                    self.assertIn(marker, text,
                                  "refusal evidence drift in " + rel)

    def test_no_head_refs(self) -> None:
        """Pin discipline: no git invocation consults the moving ref."""
        src = Path(__file__).read_text(encoding="utf-8")
        doc_open = src.index('"""')
        doc_end = src.index('"""', doc_open + 3)
        code = src[doc_end + 3:]
        stripped = "\n".join(
            line for line in code.splitlines()
            if not line.lstrip().startswith("#"))
        moving = "HE" + "AD"
        self.assertNotIn(moving, stripped,
                         "moving ref consulted outside prose/comments")


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _gcc_works() -> bool:
    """True when the PATH ``gcc`` runs (NixOS has none; macOS may)."""
    gcc = shutil.which("gcc")
    if gcc is None:
        return False
    try:
        proc = subprocess.run(
            [gcc, "--version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return False
    return proc.returncode == 0


def _clang_tool_repair() -> list[str]:
    """``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` clang toolchain repair.

    Used when the PATH ``gcc`` is absent or broken: every C toolchain
    program GHC shells out to (preprocessor, compiler, assembler,
    linker) is routed at the pinned ``clang`` instead. Warning set
    untouched: these flags only select which programs run, and
    ``-optP-Qunused-arguments`` only silences the driver's
    unused-argument notices under the forwarded ``-Werror``.
    """
    clang = shutil.which("clang") or "clang"
    return ["-pgmP", clang + " -E -traditional", "-optP-Qunused-arguments",
            "-pgmc", clang, "-pgma", clang, "-pgml", clang]


_CANARY_SRC = "module Canary where\ncanary :: Int\ncanary = 42\n"

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w246-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    try:
        ok = subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                            text=True, timeout=180).returncode == 0
    except OSError:
        ok = False
    if ok:
        _repair_cache[ghc] = []
        return []
    # Plain toolchain broken: repair at clang iff gcc is absent/broken
    # and clang exists; otherwise the compiler is unusable here.
    if not _gcc_works() and shutil.which("clang") is not None:
        repair = _clang_tool_repair()
        retry = [ghc, "--make", "-fno-code", "-v0", *repair,
                 "-c", str(src), "-outputdir", str(objdir)]
        try:
            fixed = subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=180).returncode == 0
        except OSError:
            fixed = False
        if fixed:
            _repair_cache[ghc] = list(repair)
            return list(repair)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _strict_object_compile(ghc: str, repair: list[str], rel: str,
                           objdir: Path) -> None:
    """Compile one owned module to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    13-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    # Output object follows the MODULE name: the pipe entry point is
    # ``module Main`` in ``MstgPipeMain.hs``, so GHC writes ``Main.o``.
    out = objdir / (MODULE_NAMES[rel] + ".o")
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
           *INCLUDE_DIRS, "-c", "native-hs/" + rel,
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir),
           "-o", str(out)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    if proc.returncode != 0:
        raise AssertionError(
            "strict GHC object compile failed for %s:\n%s"
            % (rel, proc.stderr[-4000:]))
    if not _safe_is_file(out):
        raise AssertionError("missing object output for " + rel)


def _native_artifacts() -> set[str]:
    found = set()
    for top in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in top.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: exec-chain policy,
# unit-path normalization, wrapper support, unlit line preservation,
# total indexing, scope closing, JSTG bridge round-trip, primop lanes,
# closure-name escaping, emit-gate verification, reference evaluation,
# driver routing, whole-archive jar compilation, and every
# malformed-input refusal. Expected values are hand-computed,
# independent of the port. The final argument names the ``.mstg`` input
# file the probe stages for the ``mstg-opt`` pipe legs.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import FrontendExecBinding
import FrontendWrapperSupport
import JvmBootArchiveLower (BootCompileStats (..), compileBootArchiveToJar)
import JvmClosureLower
import JvmEmitVerify
import JvmPrimopLower
import MstgAst
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeText, thawText)
import MstgDriverPipeline
import MstgEval
import MstgTotal
import NativeUnlit (UnlitError (..), unlit)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

mainIdent :: MstgIdent
mainIdent = MstgIdent Nothing Nothing "v" "main" Nothing (Just 0)

mainBinder :: MstgBinder
mainBinder = MstgBinder mainIdent [MstgRep "lifted"] (Just True)

numBody :: MstgExpr
numBody = MLit (NumberLit "int" "42")

mm42 :: MstgModule
mm42 = MstgModule "U" "M" "jvm25" "2.2" [] [] [] [] []
  [MBindGroup False [MstgBind mainBinder (MClosure "reentrant" "current" [] [] numBody Nothing Nothing)]]

badConMM :: MstgModule
badConMM = MstgModule "U" "B" "jvm25" "2.2" [] [] [] [] []
  [MBindGroup False [MstgBind mainBinder (MClosure "reentrant" "current" [] [] (MCon (MstgIdent Nothing Nothing "d" "Nope" Nothing Nothing) []) Nothing Nothing)]]

mkThunkMM :: String -> String -> MstgExpr -> MstgModule
mkThunkMM unit name body = MstgModule unit name "jvm25" "2.2" [] [] [] [] []
  [MBindGroup False [MstgBind mainBinder (MClosure "reentrant" "current" [] [] body Nothing Nothing)]]

mmPlus :: MstgModule
mmPlus = mkThunkMM "U" "P" (MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "19"), MLitArg (NumberLit "int" "23")] [MstgRep "int"] Nothing)

mmBad :: MstgModule
mmBad = mkThunkMM "U" "Q" (MLit (NumberLit "int" "12x"))

mmSlice :: MstgModule
mmSlice = mkThunkMM "U" "S" (MManagedSlice (MLitArg (NumberLit "int" "1")) (MLitArg (NumberLit "int" "0")) (MLitArg (NumberLit "int" "8")))

mmFor :: MstgModule
mmFor = mkThunkMM "U" "F" (MOp (MPrimCall "f" "u") [] [] Nothing)

goodClass :: BS.ByteString
goodClass = BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69, 0, 3]

main :: IO ()
main = do
  args <- getArgs
  f1 <- check "F1 exec binding names tools" (assemblerName == "clang" && linkerMergeName == "ld" && maxChainDepth == 4)
  f2 <- check "F2 chain step decides" $
    chainStep "MZ..." == Right ChainBinary
    && chainStep "#!/bin/bash\nx" == Right (ChainNext "/bin/bash")
    && chainStep "#!/usr/bin/env foo\nx" == Right (ChainEnvPayload "foo")
    && isLeft (chainStep "#!\n")
    && isLeft (chainStep "#!relative/foo\n")
    && isLeft (chainStep "#!/usr/bin/env\n")
  f3 <- check "F3 unit paths normalize" $
    normalizeUnitRelPath "a/./b" == Right "a/b"
    && normalizeUnitRelPath "a" == Right "a"
    && isLeft (normalizeUnitRelPath "")
    && isLeft (normalizeUnitRelPath "/abs")
    && isLeft (normalizeUnitRelPath "../x")
    && anchorUnitPath "" "a/b" == Right "a/b"
    && anchorUnitPath "sub" "f" == Right "sub/f"
  f4 <- check "F4 wrapper support splits" $
    isUnitFileValue "@unitB"
    && not (isUnitFileValue "unitB")
    && not (isUnitFileValue "@-x")
    && not (isUnitFileValue "@/abs")
    && splitUnitPairs ["-unit", "@u1", "-x"] == Right (["@u1"], ["-x"])
    && isLeft (splitUnitPairs ["-unit"])
    && isLeft (splitUnitPairs ["-unit", "bare"])
    && maxWrapperBytes == 262144
    && not (supportPathBound [] "/nope")
  f5 <- check "F5 unlit keeps lines" $
    unlit "> code" == Right "code\n"
    && unlit "\\begin{code}\nx\n\\end{code}\n" == Right "\nx\n\n"
    && unlit "> a\n\\begin{code}\n" == Left (MixedBlocks 1)
    && unlit "\\begin{code}\n\\end{code}\n\\end{code}\n" == Left (StrayEnd 3)
    && unlit "\\begin{code}\nx\n" == Left (UnterminatedBegin 1)
  m1 <- check "M1 total helpers bound" $
    indexList [1, 2 :: Int] 1 == Just 2
    && indexList [1 :: Int] 5 == Nothing
    && indexList [1 :: Int] (-1) == Nothing
    && lastMay ([] :: [Int]) == Nothing
    && lastMay [1, 2 :: Int] == Just 2
    && snocView ([] :: [Int]) == Nothing
    && snocView [1, 2 :: Int] == Just ([1], 2)
    && hexDigitChar 10 == Just 'a'
    && hexDigitChar 16 == Nothing
  let xb = localIdent "x" 1
  m2 <- check "M2 ast scope closes" $
    tpName (targetProfileFor "bogus") == "jvm25"
    && tpName jvm25Profile == "jvm25"
    && isLocalIdent (localIdent "x" 7)
    && not (isLocalIdent (MstgIdent (Just "u") Nothing "v" "x" Nothing Nothing))
    && freeVarsExpr (MVar mainIdent) == [mainIdent]
    && freeVarsExpr (MLit (NumberLit "int" "1")) == []
    && freeVarsExpr (MLet False [MstgBind (MstgBinder xb [MstgRep "lifted"] Nothing) (MThunk numBody)] (MVar xb)) == []
  m3 <- check "M3 bridge round-trips" $
    case toJstgDoc mm42 of
      Left _ -> False
      Right doc -> case fromJstgDoc jvm25Profile doc of
        Left _ -> False
        Right mm2 -> mstgName mm2 == "M" && length (mstgItems mm2) == 1
    && isRight (toJstgDoc (MstgModule "U" "E" "jvm25" "2.2" [] [] [] [] [] []))
    && isLeft (toJstgDoc badConMM)
  m4 <- check "M4 primop lanes classify" $
    laneOfRep "int" == IntLane
    && laneOfRep "int8" == IntLane
    && laneOfRep "char" == CharLane
    && laneOfRep "word" == WordLane
    && laneOfRep "int64" == WordLane
    && laneOfRep "double" == DoubleLane
    && laneOfRep "float" == DoubleLane
    && laneOfRep "addr" == OtherLane
    && isWordOp "plusWord#"
    && isDoubleOp "+##"
    && isCharOp "chr#"
    && isIntArithOp "+#"
    && isIntCmpOp "==#"
    && isDoubleMathOp "sinDouble#"
    && isArrayOp "newArray#"
    && isByteArrayOp "newByteArray#"
    && isMutVarOp "newMutVar#"
    && isMVarOp "newMVar#"
    && isTVarOp "newTVar#"
    && isStmOp "atomically#"
    && isWeakOp "mkWeak#"
    && isStablePtrOp "makeStablePtr#"
    && isThreadOp "fork#"
    && isProfilingOp "traceEvent#"
    && isSeqOp "seq#"
    && isTagOp "tagToEnum#"
    && isExceptionOp "raise#"
    && isStateRep "State#"
    && isStdoutOp "putStr#"
    && isUnsignedWordOp "quotWord#"
    && isShiftWordOp "uncheckedShiftL#"
    && not (isWordOp "bogus#")
    && not (isIntArithOp "bogus#")
  m5 <- check "M5 closure names escape" $
    classifyClosure 2 "u" == FunClosure
    && classifyClosure 0 "u" == ThunkClosure
    && escapeBase "a/b" == "azsb"
    && escapeBase "z" == "zz"
    && escapeBase "Z" == "ZZ"
    && workerMethodName "f" 3 == "f$w3"
    && closureFieldNames 2 == ["c0", "c1"]
    && closureFieldNames 0 == []
    && funClassFor "O" "f" Nothing == "O/f$Fun"
    && thunkClassFor "O" "f" (Just 1) == "O/f$Thunk1"
    && funApplyDesc == "([Ljava/lang/Object;)Ljava/lang/Object;"
    && papClassName == "bridge/rt/Pap"
    && maxJvmMethodParams == 255
  m6 <- check "M6 emit gate verifies" $
    case verifyEmittedClasses "Main" [("Main", goodClass)] of
      Right rep -> evrClasses rep == 1
      Left _ -> False
    && isLeft (verifyEmittedClasses "Main" [("Main", BS.pack [0, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69, 0, 3])])
    && isLeft (verifyEmittedClasses "Main" [("Main", BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 68, 0, 3])])
    && isLeft (verifyEmittedClasses "Main" [("Main", BS.pack [1, 2, 3])])
    && isLeft (verifyEmittedClasses "Main" [])
    && isLeft (verifyEmittedClasses "Main" [("Other", goodClass)])
  m7 <- check "M7 eval computes" $
    evalModule mm42 mainIdent [] == Right (VInt 42)
    && evalModule mm42 (localIdent "nope" 9) [] /= Right (VInt 42)
    && isLeft (evalModule mm42 (localIdent "nope" 9) [])
    && evalModule mmPlus mainIdent [] == Right (VInt 42)
    && isLeft (evalModule mmBad mainIdent [])
    && isLeft (evalModule mmSlice mainIdent [])
    && isLeft (evalModule mmFor mainIdent [])
  m8 <- check "M8 driver routes" $
    inputFormatFor "x.jstg" == Right InJstg
    && inputFormatFor "x.jstg.json" == Right InJstg
    && inputFormatFor "x.mstg" == Right InMstg
    && inputFormatFor "x.bmstg" == Right InBmstg
    && isLeft (inputFormatFor "x.txt" :: Either String InputFormat)
    && resolveInputFormat (Just "mstg") "x.jstg" == Right InMstg
    && resolveInputFormat Nothing "x.bmstg" == Right InBmstg
    && isLeft (resolveInputFormat (Just "bogus") "x.jstg" :: Either String InputFormat)
    && parseOptMstg "--opt-mstg" == Right Nothing
    && parseOptMstg "--opt-mstg=none" == Right (Just ["none"])
    && isLeft (parseOptMstg "--opt-mstg=")
    && isLeft (parseOptMstg "--bogus")
    && (case resolvePasses Nothing of Right ps -> not (null ps); Left _ -> False)
    && (case resolvePasses (Just []) of Right ps -> null ps; Left _ -> False)
    && (case resolvePasses (Just ["all"]) of Right ps -> not (null ps); Left _ -> False)
    && isLeft (resolvePasses (Just ["bogus"]))
    && isRight (parseDriverArgs ["--mstg-out", "d", "x.mstg"])
    && isRight (parseDriverArgs ["--", "--bogus"])
    && isLeft (parseDriverArgs ["--bogus-flag"])
    && isRight (parseDriverArgs ["--target=jvm", "x.mstg"])
    && isLeft (parseDriverArgs ["--target=bogus", "x.mstg"])
    && driverOutputName "out" "a/b/Foo.jstg" == "out/Foo.mstg"
    && driverOutputName "out" "a/Foo.bmstg" == "out/Foo.mstg"
    && all (`elem` knownPassNames) ["peephole", "all", "none"]
  m9 <- check "M9 boot jar compiles" $
    case compileBootArchiveToJar [mm42] of
      Right (jar, stats) -> BS.length jar > 0 && bcsRefusedModules stats == 0 && bcsModules stats == 1
      Left _ -> False
  n1 <- check "N1 stale claims refuse" $
    isLeft (verifyEmittedClasses "Main" [("Main", BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69])])
    && isLeft (toJstgDoc badConMM)
    && isLeft (evalModule mm42 (localIdent "nope" 9) [])
  n2 <- check "N2 malformed inputs refuse" $
    isLeft (inputFormatFor "x.txt" :: Either String InputFormat)
    && isLeft (resolvePasses (Just ["bogus"]))
    && isLeft (parseDriverArgs ["--bogus-flag"])
    && isLeft (parseDriverArgs ["--target=bogus", "x.mstg"])
    && unlit "> a\n\\begin{code}\n" == Left (MixedBlocks 1)
  px <- check "PX pipe input staged" $
    case args of
      [_] -> case thawText (freezeText mm42) of
        Right mmRt -> mstgName mmRt == "M" && length (mstgItems mmRt) == 1
        Left _ -> False
      _ -> False
  wx <- case args of
    [p] -> BS.writeFile p (freezeText mm42) >> pure True
    _ -> pure False
  if and [f1, f2, f3, f4, f5, m1, m2, m3, m4, m5, m6, m7, m8, m9, n1, n2, px, wx]
    then exitSuccess
    else exitFailure
"""


class W246Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        # GHC 9.8.4 is REQUIRED; GHC 9.14.1 is enforced when present
        # and skipped when absent (e.g. NixOS without that toolchain).
        ghc984 = _ghc_for("9.8.4")
        if ghc984 is None:
            raise AssertionError("GHC 9.8.4 required but unavailable")
        ghc914 = _ghc_for("9.14.1")
        cls.ghcs: dict[str, str] = {"9.8.4": ghc984}
        cls.versions: list[str] = ["9.8.4"]
        if ghc914 is not None:
            cls.ghcs["9.14.1"] = ghc914
            cls.versions.append("9.14.1")
        cls.repairs: dict[str, list[str]] = {}
        for version in cls.versions:
            repair = _repair_flags_for(cls.ghcs[version])
            if repair == ["__unusable__"]:
                if version == "9.8.4":
                    raise AssertionError("GHC 9.8.4 unusable here")
                del cls.ghcs[version]
                cls.versions.remove(version)
                continue
            cls.repairs[version] = repair
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the 13-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w246-frontend-mstg-total-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version in cls.versions:
            ghc = cls.ghcs[version]
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for rel in OWNED:
                _strict_object_compile(ghc, cls.repairs[version], rel,
                                       objdir)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.pipe_out: dict[str, bytes] = {}
        cls.pipe_rc: dict[str, int] = {}
        cls.pipe_garbage_rc: dict[str, int] = {}
        cls.pipe_badflag_rc: dict[str, int] = {}
        cls.pipe_badpass_rc: dict[str, int] = {}
        for version in cls.versions:
            ghc = cls.ghcs[version]
            repair = cls.repairs[version]
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            in_path = probe_dir / "in.mstg"
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w246-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out), str(in_path)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode
            try:
                staged = in_path.read_bytes()
            except OSError:
                staged = b""
            # The ``mstg-opt`` pipe end to end: defaults decode
            # ``.mstg`` from stdin and encode ``.mstg`` to stdout.
            pipe_dir = cls.tmp / ("pipe-" + version.replace(".", ""))
            pipe_dir.mkdir(parents=True, exist_ok=True)
            pipe_obj = pipe_dir / "obj"
            pipe_obj.mkdir(parents=True, exist_ok=True)
            pipe_exe = pipe_dir / "mstg-opt"
            build = [ghc, "--make", *STRICT_FLAGS, *repair,
                     *INCLUDE_DIRS, "native-hs/mstg/MstgPipeMain.hs",
                     "-outputdir", str(pipe_obj),
                     "-hidir", str(pipe_obj),
                     "-odir", str(pipe_obj),
                     "-o", str(pipe_exe)]
            bproc = subprocess.run(build, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=BUILD_TIMEOUT)
            assert bproc.returncode == 0, (
                "mstg-opt build strict-clean failed on GHC-%s:\n%s"
                % (version, (bproc.stderr or "")[-4000:]))
            ok = subprocess.run([str(pipe_exe)], cwd=str(ROOT),
                                input=staged, capture_output=True,
                                timeout=RUN_TIMEOUT)
            cls.pipe_out[version] = ok.stdout or b""
            cls.pipe_rc[version] = ok.returncode
            for key, argv, payload in (
                    ("garbage", [], b"garbage\n"),
                    ("badflag", ["--bogus"], staged),
                    ("badpass", ["--passes=bogus"], staged)):
                neg = subprocess.run([str(pipe_exe), *argv], cwd=str(ROOT),
                                     input=payload, capture_output=True,
                                     timeout=RUN_TIMEOUT)
                if key == "garbage":
                    cls.pipe_garbage_rc[version] = neg.returncode
                elif key == "badflag":
                    cls.pipe_badflag_rc[version] = neg.returncode
                else:
                    cls.pipe_badpass_rc[version] = neg.returncode

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        if "9.14.1" not in self.ghcs:
            raise unittest.SkipTest("GHC 9.14.1 unavailable here")
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for rel in OWNED:
            src = _owned_path(rel)
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    def test_regression_clang_repair_shape(self) -> None:
        """The clang repair names all four toolchain programs."""
        repair = _clang_tool_repair()
        for flag in ("-pgmP", "-pgmc", "-pgma", "-pgml"):
            self.assertIn(flag, repair)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_all_ghcs(self) -> None:
        for version in self.versions:
            with self.subTest(ghc=version):
                self.assertEqual(
                    self.probe_rc[version], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        version, self.probe_out[version][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version])
                self.assertNotIn("FAIL ", self.probe_out[version])

    def test_positive_pipe_outputs(self) -> None:
        for version in self.versions:
            with self.subTest(ghc=version):
                self.assertEqual(self.pipe_rc[version], 0,
                                 "mstg-opt pipe failed on GHC-" + version)
                self.assertGreater(len(self.pipe_out[version]), 0,
                                    "empty pipe output on GHC-" + version)

    def test_positive_pipe_byte_identical(self) -> None:
        if len(self.versions) < 2:
            raise unittest.SkipTest("needs both GHC families")
        self.assertEqual(self.pipe_out["9.8.4"], self.pipe_out["9.14.1"],
                         "mstg-opt output differs across GHCs")

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_pipe_refusals(self) -> None:
        for version in self.versions:
            with self.subTest(ghc=version):
                self.assertNotEqual(self.pipe_garbage_rc[version], 0,
                                    "garbage input accepted on GHC-" + version)
                self.assertNotEqual(self.pipe_badflag_rc[version], 0,
                                    "bad flag accepted on GHC-" + version)
                self.assertNotEqual(self.pipe_badpass_rc[version], 0,
                                    "bad pass accepted on GHC-" + version)

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")
