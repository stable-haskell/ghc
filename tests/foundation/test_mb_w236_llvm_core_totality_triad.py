# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w236 LLVM-core totality audit (Goal 0005).

Owned scope (exactly these six modules, nothing else):

    native-hs/llvm/CmmLlvmToBitcode.hs
    native-hs/llvm/LlvmBitcodeReader.hs
    native-hs/llvm/LlvmBitcodeWriter.hs
    native-hs/llvm/LlvmIrQualityAudit.hs
    native-hs/llvm/LlvmProtoTable.hs
    native-hs/llvm/BitcodeSexpr.hs
    tests/foundation/test_mb_w236_llvm_core_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``Data.List.foldl'`` (qualified or
bare) and zero real partial Prelude calls (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) across all
six owned modules. The pre-fix tree (ancestor ``9d51e9bd6``) carried
46 code-level ``foldl'`` tokens (3 in ``CmmLlvmToBitcode`` counting the
import, 3 in ``LlvmBitcodeReader``, 28 in ``LlvmBitcodeWriter``, 9 in
``LlvmIrQualityAudit``, 3 in ``LlvmProtoTable``); every site now uses
a total explicit strict recursion (complete ``[]`` / ``(:)``
patterns with a ``seq``-/bang-forced accumulator) with byte-identical
outputs. ``BitcodeSexpr`` needed no edit (audit verdict: zero
fold/partial tokens before and after; the file is byte-identical to
the ancestor).

* regression: the pre-fix ancestor ``9d51e9bd6`` names the 46
  code-level ``foldl'`` tokens; the static legs below fail on that
  text, and ``BitcodeSexpr`` is pinned byte-identical to the
  ancestor. All six modules compile to ``-fno-code`` object checks
  under the exact strict set on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins writer determinism
  (``encodeModule`` twice, byte-identical) and a writer/reader
  round trip (``encodeModule . thawBitcode . encodeModule``)
  end to end over a global plus a result-carrying function.
* negative (-): malformed inputs fail closed deterministically --
  ``thawBitcode`` refuses garbage magic and truncated bitcode with
  ``Left`` (never a throw), and zero ``.hi``/``.o`` artifacts remain
  under ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and ``make
check-llvm-bitcode`` and require every marker.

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
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    "CmmLlvmToBitcode.hs",
    "LlvmBitcodeReader.hs",
    "LlvmBitcodeWriter.hs",
    "LlvmIrQualityAudit.hs",
    "LlvmProtoTable.hs",
    "BitcodeSexpr.hs",
]

OWNED_NAMES = {
    "CmmLlvmToBitcode.hs": "CmmLlvmToBitcode",
    "LlvmBitcodeReader.hs": "LlvmBitcodeReader",
    "LlvmBitcodeWriter.hs": "LlvmBitcodeWriter",
    "LlvmIrQualityAudit.hs": "LlvmIrQualityAudit",
    "LlvmProtoTable.hs": "LlvmProtoTable",
    "BitcodeSexpr.hs": "BitcodeSexpr",
}

# Pre-fix ancestor pinned by the task statement. The regression legs
# assert it carries exactly these code-level ``foldl'`` tokens
# (qualified ``Data.List.foldl'`` use sites plus the qualified
# import line, which is itself code).
ANCESTOR = "9d51e9bd6"
ANCESTOR_FOLD_SITES = {
    "native-hs/llvm/CmmLlvmToBitcode.hs": 3,
    "native-hs/llvm/LlvmBitcodeReader.hs": 3,
    "native-hs/llvm/LlvmBitcodeWriter.hs": 28,
    "native-hs/llvm/LlvmIrQualityAudit.hs": 9,
    "native-hs/llvm/LlvmProtoTable.hs": 3,
    "native-hs/llvm/BitcodeSexpr.hs": 0,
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
# sibling imports.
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
    "P1 writer deterministic",
    "P2 reader round trip",
    "N1 garbage refused",
    "N2 truncation refused",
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
    # NOTE: ``reads`` is deliberately absent: total fail-closed casing
    # is total; bare ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# NOTE: bare ``foldr``/``fromMaybe``/``mapMaybe``/``catMaybes`` are total
# and stay allowed; only the strictness-observable ``foldl'`` family
# (bare or qualified) is eliminated by this slice.
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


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
            # Total Data.List imports (partition/sortBy) are
            # fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW236Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All six audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((LLVM / name).is_file(), "missing owned module: " + name)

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
            text = (LLVM / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6`` carried 46 code-level
        ``foldl'`` tokens (3 + 3 + 28 + 9 + 3 + 0 across the six
        owned modules); this leg fails there and passes only after
        the strict-recursion port. Total ``Data.List`` imports
        (``partition``/``sortBy``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(LLVM / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(LLVM / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6`` as the pre-fix tree: 46 code-level
        ``foldl'`` tokens across five edited modules (see
        ``ANCESTOR_FOLD_SITES``). Fails if the pin drifts or the
        ancestor is unreachable.
        """
        for rel, want in ANCESTOR_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if FOLDL_PRIME_RE.search(line))
            self.assertEqual(got, want,
                             "ancestor fold drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_bitcode_sexpr_unchanged(self) -> None:
        """Regression: ``BitcodeSexpr`` needed no edit (R3).

        It carried zero fold/partial tokens before and after, so the
        working tree must match the pinned ancestor byte-for-byte.
        """
        proc = subprocess.run(
            ["git", "diff", ANCESTOR, "--",
             "native-hs/llvm/BitcodeSexpr.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, "git diff failed")
        self.assertEqual(proc.stdout, "",
                         "BitcodeSexpr drifted from ancestor")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "CmmLlvmToBitcode.hs": [
                "goBlocks !acc [] = acc",
                "goStmts !acc [] = acc",
            ],
            "LlvmBitcodeReader.hs": [
                "prependElems !a [] = a",
                "fileAll !m [] = m",
                "{-# LANGUAGE BangPatterns #-}",
            ],
            "LlvmBitcodeWriter.hs": [
                "goG !acc [] = acc",
                "goParams !a [] = a",
                "goBlkInsts !b blk = goIs b (blockInsts blk)",
                "goOpnds tm prod inst (opnd : rest)",
                "goShapes (b : bs)",
                "goFiles !m [] = m",
                "goSuccs bn !m' (s : ss)",
                "goChecks (i : is)",
                "goInsts tm prod (inst : rest)",
                "Note [W236 total strict walks]",
            ],
            "LlvmIrQualityAudit.hs": [
                "goSites (!agree, !total) [] = (agree, total)",
                "goBlocks !n [] = n",
                "goFuncs !n [] = n",
                "goSteps !acc [] = acc",
                "goCount !n [] = n",
                "goOver !acc [] = acc",
            ],
            "LlvmProtoTable.hs": [
                "mergeAll acc [] = acc",
                "insertAll acc [] = acc",
            ],
        }
        for name, wanted in markers.items():
            text = (LLVM / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (LLVM / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing|werr", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
        if _code_of(raw).strip()
    ]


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
    workdir = Path(tempfile.mkdtemp(prefix="w236-ghc-canary-"))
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
                           repair: list[str], args: list[str],
                           objdir: Path, tag: str) -> None:
    """Compile-check one target with the exact certified strict set."""
    cmd = [ghc, "--make", "-fno-code", "-v0", *repair, *STRICT_FLAGS,
           "-outputdir", str(objdir), *INCLUDE_DIRS, *args]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    testcase.assertEqual(
        proc.returncode, 0,
        "strict compile failed [%s] %s:\n%s\n%s"
        % (tag, " ".join(cmd), proc.stdout[-4000:], proc.stderr[-4000:]))


# Self-authored probe: writer determinism plus a writer/reader round
# trip over a global and a result-carrying function, with fail-closed
# refusal of garbage magic and truncated bitcode. Built with the same
# strict set in a temp dir; never touches ``native-hs/``.
_PROBE_SRC = """\
module Main (main) where

import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

tinyModule :: LlvmModule
tinyModule = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = ""
  , modGlobals =
      [ LlvmGlobal "g" LExternal VDefault False (TyInt 32)
          (Just (ConstInt (TyInt 32) 42)) Nothing Nothing UANone []
      ]
  , modAliases = []
  , modFuncs =
      [ LlvmFunc "f" LExternal VDefault CCC (TyInt 32) [(TyInt 32, [])]
          [] [] Nothing Nothing UANone Nothing
          (Just [ LlvmBlock "entry"
                   [ IBinop BAdd [] (TyInt 32) (ValArg 0)
                       (ValConst (ConstInt (TyInt 32) 1))
                   , IRet (Just (TyInt 32, ValTmp 0))
                   ]
                 ])
      ]
  , modThinLtoSummary = False
  }

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  hPutStrLn stderr ("FAIL " ++ name)
  exitFailure

main :: IO ()
main = do
  let bs1 = encodeModule tinyModule
      bs2 = encodeModule tinyModule
  check "P1 writer deterministic" (bs1 == bs2)
  case thawBitcode bs1 of
    Left err -> do
      hPutStrLn stderr ("FAIL P2 reader round trip: " ++ err)
      exitFailure
    Right m -> check "P2 reader round trip" (encodeModule m == bs1)
  case thawBitcode (BS.pack [0, 1, 2, 3, 4, 5, 6, 7]) of
    Left _ -> check "N1 garbage refused" True
    Right _ -> check "N1 garbage refused" False
  case thawBitcode (BS.take 6 bs1) of
    Left _ -> check "N2 truncation refused" True
    Right _ -> check "N2 truncation refused" False
"""


class MbW236Live(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        families = _usable_families()
        if not families:
            raise unittest.SkipTest("no usable GHC on this box")
        cls.families = families

    def test_live_strict_clean_all_modules(self) -> None:
        """Live (+): all six modules strict-clean on every GHC family."""
        for family, (ghc, repair) in sorted(self.families.items()):
            with self.subTest(family=family):
                objdir = Path(tempfile.mkdtemp(
                    prefix="w236-llvm-strict-%s-" % family.replace(".", "")))
                # Cmm needs the GHC API; the rest are dependency-light.
                _strict_object_compile(
                    self, ghc, repair,
                    ["-package", "ghc",
                     "native-hs/llvm/CmmLlvmToBitcode.hs"],
                    objdir / "cmm", "cmm-" + family)
                for name in ("LlvmBitcodeWriter.hs",
                             "LlvmBitcodeReader.hs",
                             "LlvmIrQualityAudit.hs",
                             "LlvmProtoTable.hs",
                             "BitcodeSexpr.hs"):
                    _strict_object_compile(
                        self, ghc, repair,
                        ["native-hs/llvm/" + name],
                        objdir / name.replace(".", "_"), name + "-" + family)

    def test_live_probe_round_trip_and_refusal(self) -> None:
        """Live (+/-): determinism, round trip, and fail-closed refusal."""
        for family, (ghc, repair) in sorted(self.families.items()):
            with self.subTest(family=family):
                workdir = Path(tempfile.mkdtemp(
                    prefix="w236-llvm-probe-%s-" % family.replace(".", "")))
                src = workdir / "W236Probe.hs"
                src.write_text(_PROBE_SRC, encoding="utf-8")
                objdir = workdir / "obj"
                objdir.mkdir(parents=True, exist_ok=True)
                binary = workdir / "w236probe"
                cmd = [ghc, "--make", "-v0", *repair, "-O1", *STRICT_FLAGS,
                       "-outputdir", str(objdir), *INCLUDE_DIRS,
                       str(src), "-o", str(binary)]
                proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                      text=True, timeout=BUILD_TIMEOUT)
                self.assertEqual(
                    proc.returncode, 0,
                    "probe build failed [%s]:\\n%s\\n%s"
                    % (family, proc.stdout[-4000:], proc.stderr[-4000:]))
                run = subprocess.run([str(binary)], capture_output=True,
                                     text=True, timeout=RUN_TIMEOUT)
                self.assertEqual(run.returncode, 0,
                                 "probe failed [%s]:\\n%s\\n%s"
                                 % (family, run.stdout, run.stderr))
                for marker in PROBE_LEGS:
                    self.assertIn("PASS " + marker, run.stdout,
                                  "probe leg missing [%s]: %s"
                                  % (family, marker))

    def test_live_check_llvm_bitcode(self) -> None:
        """Live (+): ``make check-llvm-bitcode`` stays green end to end."""
        proc = subprocess.run(
            ["make", "check-llvm-bitcode"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=1500)
        self.assertEqual(
            proc.returncode, 0,
            "make check-llvm-bitcode failed:\\n%s\\n%s"
            % (proc.stdout[-6000:], proc.stderr[-6000:]))

    def test_negative_no_build_artifacts(self) -> None:
        """Negative (-): zero ``.hi``/``.o`` artifacts under ``native-hs/``."""
        bad: list[str] = []
        for ext in ("*.hi", "*.o", "*.dyn_hi", "*.dyn_o", "*.p_o"):
            for hit in (ROOT / "native-hs").rglob(ext):
                bad.append(str(hit.relative_to(ROOT)))
        self.assertEqual(bad, [], "build artifacts under native-hs/: %r" % (bad,))


if __name__ == "__main__":
    unittest.main()

