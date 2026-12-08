# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 237 driver boot-policy totality audit (Goal 0005).

Owned scope (exactly these twelve modules, nothing else)::

    native-hs/driver/BootArchiveReuseCheck.hs
    native-hs/driver/BootFullValidationCheck.hs
    native-hs/driver/BootValidatorCli.hs
    native-hs/driver/BootValidatorRun.hs
    native-hs/driver/BootValidatorRunCheck.hs
    native-hs/driver/CaptureCheck.hs
    native-hs/driver/CliHelpAndCompletions.hs
    native-hs/driver/CompilerPolicy.hs
    native-hs/driver/CompilerPolicyCheck.hs
    native-hs/driver/DriverAtUseCheck.hs
    native-hs/driver/DriverClosure.hs
    native-hs/driver/DriverSlice.hs
    tests/foundation/test_unified_w237_driver_boot_policy_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``),
zero lazy ``Prelude.foldl``, and zero real partial Prelude calls
(``head``, ``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare
``read``) across all twelve owned modules. The pre-fix tree
(ancestor ``9d51e9bd6``) carried 12 qualified strict-fold use sites
(1 in ``BootArchiveReuseCheck``, 1 in ``BootValidatorCli``, 3 in
``CliHelpAndCompletions``, 2 in ``CompilerPolicy``, 1 in
``DriverAtUseCheck``, 1 in ``DriverClosure``, 3 in ``DriverSlice``)
plus 7 qualified imports, and 3 lazy-``foldl`` use sites in
``CaptureCheck``; every site now uses a total explicit strict
recursion (complete ``[]`` / ``(:)`` patterns with a ``seq``-forced
accumulator) with byte-identical outputs. ``BootFullValidationCheck``,
``BootValidatorRun``, ``BootValidatorRunCheck`` and
``CompilerPolicyCheck`` needed no edit (audit verdict: zero real
partial/fold tokens; the remaining hits are comments, string literals
and oracle names such as ``live-read-failure`` or ``file-read*``;
``reads`` uses are total with complete fail-closed casing).

* regression: the pre-fix ancestor ``9d51e9bd6`` names the 12
  qualified ``Data.List.foldl'`` use sites plus the 7 qualified
  imports (verified live via ``git show``), and the 3 lazy ``foldl``
  sites in ``CaptureCheck``; the static legs below fail on that text
  and pin the byte-level consequence: the eleven Daemon-free modules
  compile to object code under the exact strict set on both GHC 9.8.4
  and GHC 9.14, and ``DriverClosure`` joins the 9.14 leg wherever a
  local 9.14 exposes ``GHC.Driver.Daemon`` (loud skip otherwise).
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``fnv1a64`` / ``hashOf`` /
  ``levenshtein`` goldens, the slice/trim/slash acceptances, the
  verdict/completion-context acceptances, one policy-scan count walk
  and one refusal-table gate driving the replaced walks end to end.
* negative (-): malformed inputs fail closed deterministically --
  ``validPathList`` refuses the empty list, ``interpretExit``
  reports no-evidence on empty/unexpected exits, ``hasHsSuffix``
  refuses short and wrong-suffixed names, ``breakLastSlash`` reports
  ``Nothing`` without a slash, and zero ``.hi``/``.o`` artifacts
  remain under ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker. ``DriverClosure`` (via ``UnifiedCli``) needs the
``GHC.Driver.Daemon`` API: the closure legs run on the first usable
local GHC 9.14 exposing it (stock 9.14.1 bindists and the local
oracle build observed here do not ship it). Where no local 9.14
provides it, those legs skip loudly -- never as a pass -- while the
eleven Daemon-free modules plus the common probe still compile
strict-clean on both families. On GHC 9.8.4 the closure leg is
replaced by a fail-closed negative leg asserting the 9.8 build
refuses exactly on the missing ``GHC.Driver.Daemon`` module -- never
on a totality defect ("strict-clean on GHC 9.8.4 & 9.14 where
applicable").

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
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "BootArchiveReuseCheck.hs",
    "BootFullValidationCheck.hs",
    "BootValidatorCli.hs",
    "BootValidatorRun.hs",
    "BootValidatorRunCheck.hs",
    "CaptureCheck.hs",
    "CliHelpAndCompletions.hs",
    "CompilerPolicy.hs",
    "CompilerPolicyCheck.hs",
    "DriverAtUseCheck.hs",
    "DriverClosure.hs",
    "DriverSlice.hs",
]

OWNED_NAMES = {
    "BootArchiveReuseCheck.hs": "Main",
    "BootFullValidationCheck.hs": "Main",
    "BootValidatorCli.hs": "BootValidatorCli",
    "BootValidatorRun.hs": "BootValidatorRun",
    "BootValidatorRunCheck.hs": "Main",
    "CaptureCheck.hs": "Main",
    "CliHelpAndCompletions.hs": "CliHelpAndCompletions",
    "CompilerPolicy.hs": "CompilerPolicy",
    "CompilerPolicyCheck.hs": "Main",
    "DriverAtUseCheck.hs": "Main",
    "DriverClosure.hs": "DriverClosure",
    "DriverSlice.hs": "DriverSlice",
}

# Pre-fix ancestor pinned by the task statement (NOT HEAD: the working
# tree is the post-fix tree). The regression legs assert it carries
# exactly the removed sites below.
ANCESTOR = "9d51e9bd6"
ANCESTOR_QUALIFIED_FOLD_SITES = {
    "native-hs/driver/BootArchiveReuseCheck.hs": 1,
    "native-hs/driver/BootValidatorCli.hs": 1,
    "native-hs/driver/CliHelpAndCompletions.hs": 3,
    "native-hs/driver/CompilerPolicy.hs": 2,
    "native-hs/driver/DriverAtUseCheck.hs": 1,
    "native-hs/driver/DriverClosure.hs": 1,
    "native-hs/driver/DriverSlice.hs": 3,
}
ANCESTOR_QUALIFIED_FOLD_IMPORTS = {
    "native-hs/driver/BootArchiveReuseCheck.hs": 1,
    "native-hs/driver/BootValidatorCli.hs": 1,
    "native-hs/driver/CliHelpAndCompletions.hs": 1,
    "native-hs/driver/CompilerPolicy.hs": 1,
    "native-hs/driver/DriverAtUseCheck.hs": 1,
    "native-hs/driver/DriverClosure.hs": 1,
    "native-hs/driver/DriverSlice.hs": 1,
}
# Lazy-Prelude-fold use sites (``foldl feedBytes ...`` accumulator
# walks) in the ancestor.
ANCESTOR_LAZY_FOLD_SITES = {
    "native-hs/driver/CaptureCheck.hs": 3,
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

# The exact -i closures the Makefile uses for these checks
# (driver + jstg carriers + native-cli pipeline timing + plan
# routing + frontend-tools for SourceToJar's exec/linker/wrapper
# bindings, as in native-driver-at-use-check-build), so --make
# resolves every sibling import
# (Capture/BoundedInput/FullValidation/Jstg.Json in jstg/,
# Pipeline/PipelineTiming in native-cli/, NativePlanAuto/PlanRoute
# in plan/, FrontendExecBinding/FrontendLinkerSupport/
# FrontendWrapperSupport in frontend-tools/).
INCLUDE_DIRS = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/frontend-tools",
]

# Modules strict-compiled on GHC 9.8.4: everything except
# DriverClosure, whose UnifiedCli import needs GHC.Driver.Daemon
# (shipped first in GHC 9.14). GHC 9.14 compiles all twelve.
GHC98_MODULES = [name for name in OWNED if name != "DriverClosure.hs"]
GHC914_MODULES = list(OWNED)

# Extra package flags per live compile: DriverClosure (and any probe
# importing it) needs the compiler API package, exactly as the
# Makefile's unified-driver targets pass -package ghc.
GHC_API_PKGS = ["-package", "ghc"]
CLOSURE_MODULES = {"DriverClosure.hs"}

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout).
# The common probe builds on both GHC families; the closure probe
# needs GHC.Driver.Daemon and builds on GHC 9.14 only.
PROBE_COMMON_LEGS = [
    "R3 levenshtein matches pre-fold goldens",
    "P1 slice and slash helpers accept valid inputs",
    "P1 verdict and completion context accept valid rows",
    "P1 policy scans count entries and bytes",
    "N2 empty and malformed inputs refused",
]
PROBE_CLOSURE_LEGS = [
    "R3 fnv1a64 and hashOf match pre-fold goldens",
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
    # NOTE: ``reads`` is deliberately absent: ``Numeric.reads`` never
    # throws (it returns ``[]`` on failure) and the owned ``parseTimeout``
    # use cases it completely with a fail-closed ``Left`` casing, so it
    # is total. Bare ``read`` would throw and stays banned.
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
            # Total Data.List imports (intercalate/isPrefixOf/sort/...) are
            # fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class W237Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            try:
                present = _safe_is_file(DRIVER / name)
            except OSError:
                present = False
            self.assertTrue(present, "missing owned module: " + name)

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
            text = (DRIVER / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6`` carried ``import qualified
        Data.List (foldl')`` (7 imports) plus 12 ``Data.List.foldl'``
        use sites across the seven edited modules, and 3 lazy
        ``foldl`` use sites in ``CaptureCheck``; this leg fails there
        and passes only after the strict-recursion port. Total
        ``Data.List`` imports (``intercalate``/``isPrefixOf``/``sort``)
        stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(DRIVER / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(DRIVER / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6`` (never HEAD) as the pre-fix tree: 12
        qualified ``Data.List.foldl'`` use sites plus 7 qualified
        imports across the seven edited modules, and 3 lazy ``foldl``
        sites in ``CaptureCheck``. Fails if the pin drifts or the
        ancestor is unreachable.
        """
        self.assertNotEqual(ANCESTOR, "HEAD",
                            "ancestor pin must name a SHA, not HEAD")
        for rel, want in ANCESTOR_QUALIFIED_FOLD_SITES.items():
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
        for rel, want in ANCESTOR_QUALIFIED_FOLD_IMPORTS.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "import qualified Data.List (foldl')" in line)
            self.assertEqual(got, want,
                             "ancestor import drift in %s: %d != %d"
                             % (rel, got, want))
        for rel, want in ANCESTOR_LAZY_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if LAZY_FOLDL_RE.search(line))
            self.assertEqual(got, want,
                             "ancestor lazy-fold drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "BootArchiveReuseCheck.hs": [
                "crc32 bytes = complement (go 0xFFFFFFFF bytes)",
                "go acc (byte : rest)",
                "acc' `seq` go acc' rest",
            ],
            "BootValidatorCli.hs": [
                "classifyVerdicts = go (VerdictFlags True False False True)",
                "go acc (verdict : rest)",
            ],
            "CaptureCheck.hs": [
                "feedAll :: CaptureState -> [[Word8]] -> CaptureState",
                "feedAll acc (chunk : rest)",
                "feedAll (newCapture 5)",
            ],
            "CliHelpAndCompletions.hs": [
                "kept = fst (go (0 :: Int, 0 :: Int) stripped)",
                "go row (x : rest)",
                "walk _ (w : rest) = walk w rest",
            ],
            "CompilerPolicy.hs": [
                "scanPaths = go (0, 0, True)",
                "scanEnv = go (0, 0, True, True, False, Set.empty)",
            ],
            "DriverAtUseCheck.hs": [
                "lastPosition = go Nothing",
                "go _ (pos : rest)",
            ],
            "DriverClosure.hs": [
                "fnv1a64 = go 14695981039346656037",
            ],
            "DriverSlice.hs": [
                "let (n, last3) = go (0 :: Int, []) src",
                "breakLastSlash s = case go (Nothing, 0 :: Int) s of",
                "(kept, _) = go (0 :: Int, 0 :: Int) p",
            ],
        }
        for name, wanted in markers.items():
            text = (DRIVER / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Refus|Nothing|exitFailure", text)
            # BootFullValidationCheck is a thin two-leg gate: its only
            # refusal shape is fail-fast exitFailure, so the floor is 2.
            self.assertGreaterEqual(len(sites), 2,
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
    for ver in ("9.14.1", "9.8.4"):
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
    workdir = Path(tempfile.mkdtemp(prefix="w237-ghc-canary-"))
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


_DAEMON_CANARY_SRC = ("module DaemonCanary where\n"
                      "import GHC.Driver.Daemon\n")


def _daemon_available(ghc: str, repair: list[str], workdir: Path) -> bool:
    """True iff this GHC exposes ``GHC.Driver.Daemon`` (``-package ghc``).

    Availability probe only: ``-fno-code`` with no warning flags, so the
    strict set under test plays no role in the answer.
    """
    workdir.mkdir(parents=True, exist_ok=True)
    src = workdir / "DaemonCanary.hs"
    src.write_text(_DAEMON_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", "-fno-code", "-v0", *repair,
           *GHC_API_PKGS, "-c", str(src),
           "-outputdir", str(objdir)]
    try:
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=180)
    except OSError:
        return False
    return proc.returncode == 0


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
        extra = list(GHC_API_PKGS) if name in CLOSURE_MODULES else []
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, *extra, "-c", "native-hs/driver/" + name,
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


def _run_strict_compile_once(ghc: str, repair: list[str],
                             names: list[str], objdir: Path,
                             tag: str) -> dict[str, tuple[int, str, str, bool]]:
    """Compile owned modules once into ONE shared ``-outputdir``.

    Single-flight per GHC family: the caller (``setUpClass``) owns
    ``objdir`` and every strict test below only asserts on the
    returned ``{name: (returncode, stderr_tail, object_path,
    object_exists)}`` map -- no per-test recompilation, so the full
    suite pays the 11-12 ``ghc --make`` invocations exactly once per
    family. ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside
    the caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    results: dict[str, tuple[int, str, str, bool]] = {}
    for name in names:
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        extra = list(GHC_API_PKGS) if name in CLOSURE_MODULES else []
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, *extra, "-c", "native-hs/driver/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        try:
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            rc = proc.returncode
            err = (proc.stderr or "")[-4000:]
        except OSError as exc:
            rc = 1
            err = "spawn failed: %s" % (exc,)
        try:
            exists = _safe_is_file(out)
        except OSError:
            exists = False
        results[name] = (rc, err, str(out), exists)
    return results


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained common probe over the REAL repaired helpers: the
# Levenshtein distance (previously folded with the bare qualified
# spelling), the slice/slash acceptances, the
# verdict/completion-context gates and one policy-scan count walk
# driving the replaced walks end to end. Goldens come from the
# classic kitten/sitting distance, never from running the old fold.
# Builds on both GHC families.
PROBE_COMMON_SRC = r"""module Main (main) where

import BootValidatorCli (DocVerdict (..), ExitMeaning (..), interpretExit)
import CliHelpAndCompletions (DriverKind (..), completeContext, levenshtein)
import CompilerPolicy (scanPaths, validPathList)
import DriverSlice (breakLastSlash, dropTrailingSlash, hasHsSuffix)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isNoEvidence :: ExitMeaning -> Bool
isNoEvidence (ExitNoEvidence _) = True
isNoEvidence _ = False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 levenshtein matches pre-fold goldens"
        (levenshtein "kitten" "sitting" == 3
          && levenshtein "" "" == 0
          && levenshtein "abc" "" == 3
          && levenshtein "" "abc" == 3)
    , check "P1 slice and slash helpers accept valid inputs"
        (hasHsSuffix "Main.hs"
          && breakLastSlash "a/b" == Just ("a", "b")
          && dropTrailingSlash "/" == "/"
          && dropTrailingSlash "a/b/" == "a/b")
    , check "P1 verdict and completion context accept valid rows"
        (interpretExit 0 [DocValid "d"] == ExitAllValid
          && interpretExit 1 [DocRefused "d" "R" "x" "y"] == ExitRefused
          && interpretExit 1 [DocRefused "d" "TIMEOUT" "x" "y"] == ExitTimeout
          && completeContext DriverJvm ["--completions"] "" == ["bash", "zsh", "fish"]
          && completeContext DriverJvm ["--completions"] "b" == ["bash"])
    , check "P1 policy scans count entries and bytes"
        (case scanPaths ["ab", "c"] of
           (count, total, _) -> count == 2 && total == 3)
    , check "N2 empty and malformed inputs refused"
        (validPathList [] == False
          && hasHsSuffix ".hs" == False
          && hasHsSuffix "Main.hsx" == False
          && breakLastSlash "Main.hs" == Nothing
          && isNoEvidence (interpretExit 0 [])
          && isNoEvidence (interpretExit 7 []))
    ]
  if and results then exitSuccess else exitFailure
"""

# Closure probe over the 64-bit FNV-1a hash and its receipt framing
# (previously folded with the bare qualified spelling). Goldens are
# computed by an independent Python FNV-1a model, never by running
# the old fold. Needs GHC.Driver.Daemon: GHC 9.14 only.
PROBE_CLOSURE_SRC = r"""module Main (main) where

import DriverClosure (fnv1a64, hashOf)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 fnv1a64 and hashOf match pre-fold goldens"
        (fnv1a64 "" == 14695981039346656037
          && fnv1a64 "a" == 12638187200555641996
          && hashOf [] == "cbf29ce484222325"
          && hashOf ["a", "b"] == "e5d29919042666b2")
    ]
  if and results then exitSuccess else exitFailure
"""


def _build_probe(testcase: unittest.TestCase, ghc: str,
                 repair: list[str], probe_dir: Path, source: str,
                 binary_name: str, extra_pkgs: list[str]) -> Path:
    """Build one probe strictly; assertion pins the stderr on failure."""
    probe_dir.mkdir(parents=True, exist_ok=True)
    (probe_dir / "Main.hs").write_text(source, encoding="utf-8")
    objdir = probe_dir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    out = probe_dir / binary_name
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
           *INCLUDE_DIRS, *extra_pkgs, str(probe_dir / "Main.hs"),
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir),
           "-o", str(out)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    testcase.assertEqual(
        proc.returncode, 0,
        "probe build strict-clean failed:\n%s" % ((proc.stderr or "")[-4000:]))
    return out


class W237Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w237-driver-boot-total-"))
        cls._assert = unittest.TestCase()
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            out = _build_probe(cls._assert, binary, repair, probe_dir,
                               PROBE_COMMON_SRC, "w237-probe-common", [])
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode
        # Closure probe: the first usable local GHC 9.14 exposing
        # GHC.Driver.Daemon. The stock 9.14.1 bindists and the local
        # oracle build do not ship that module, so when no usable local
        # 9.14 provides it the closure legs skip loudly -- never as a
        # pass -- while every other leg still runs.
        cls.closure_unavailable = ""
        daemon914 = None
        for binary in _all_ghc_binaries():
            if not _ghc_version(binary).startswith("9.14"):
                continue
            repair = _repair_flags_for(binary)
            if repair == ["__unusable__"]:
                continue
            if _daemon_available(binary, repair,
                                 cls.tmp / "daemon-canary914"):
                daemon914 = (binary, repair)
                break
        if daemon914 is None:
            cls.closure_unavailable = (
                "no usable local GHC 9.14 exposes GHC.Driver.Daemon; "
                "closure legs deferred")
            cls.closure_out = ""
            cls.closure_rc = None
        else:
            binary914, repair914 = daemon914
            closure_dir = cls.tmp / "probe-closure914"
            out = _build_probe(cls._assert, binary914, repair914,
                               closure_dir, PROBE_CLOSURE_SRC,
                               "w237-probe-closure", GHC_API_PKGS)
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.closure_out = run.stdout or ""
            cls.closure_rc = run.returncode
        # Negative oracle: the closure probe refuses on GHC 9.8 for the
        # documented API gap. The build must fail AND name the missing
        # GHC.Driver.Daemon module, proving the exclusion is the
        # version gap rather than a totality defect in owned code.
        binary98, repair98 = cls.families["9.8"]
        probe_dir98 = cls.tmp / "probe-closure98-refused"
        probe_dir98.mkdir(parents=True, exist_ok=True)
        (probe_dir98 / "Main.hs").write_text(PROBE_CLOSURE_SRC,
                                             encoding="utf-8")
        objdir98 = probe_dir98 / "obj"
        objdir98.mkdir(parents=True, exist_ok=True)
        cmd = [binary98, "--make", *STRICT_FLAGS, *repair98,
               *INCLUDE_DIRS, *GHC_API_PKGS, str(probe_dir98 / "Main.hs"),
               "-outputdir", str(objdir98),
               "-hidir", str(objdir98),
               "-odir", str(objdir98),
               "-o", str(probe_dir98 / "w237-probe-closure")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        cls.closure98_rc = proc.returncode
        cls.closure98_err = (proc.stderr or "") + (proc.stdout or "")
        # Single-flight strict object builds: ONE shared -outputdir per
        # GHC family for the whole class, so the suite pays the
        # 11-12 ``ghc --make`` invocations exactly once per family and
        # every strict test below only asserts on the cached map.
        binary98b, repair98b = cls.families["9.8"]
        binary914b, repair914b = cls.families["9.14"]
        cls.strict98_names = list(GHC98_MODULES)
        cls.strict914_names = list(GHC914_MODULES)
        if cls.closure_unavailable:
            cls.strict914_names = [n for n in cls.strict914_names
                                   if n not in CLOSURE_MODULES]
        cls.strict98 = _run_strict_compile_once(
            binary98b, repair98b, cls.strict98_names,
            cls.tmp / "strict98-obj", "GHC-9.8")
        cls.strict914 = _run_strict_compile_once(
            binary914b, repair914b, cls.strict914_names,
            cls.tmp / "strict914-obj", "GHC-9.14")

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: eleven modules compile strict-clean on GHC 9.8.4."""
        for name in self.strict98_names:
            with self.subTest(module=name):
                rc, err, _out, exists = self.strict98[name]
                self.assertEqual(
                    rc, 0,
                    "strict GHC-9.8 object compile failed for %s:\n%s"
                    % (name, err))
                try:
                    present = exists and _safe_is_file(Path(_out))
                except OSError:
                    present = False
                self.assertTrue(present,
                                "missing object output for " + name)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all twelve modules compile strict-clean on GHC 9.14."""
        if self.closure_unavailable:
            for name in self.strict914_names:
                with self.subTest(module=name):
                    rc, err, _out, exists = self.strict914[name]
                    self.assertEqual(
                        rc, 0,
                        "strict GHC-9.14 object compile failed for %s:\n%s"
                        % (name, err))
                    try:
                        present = exists and _safe_is_file(Path(_out))
                    except OSError:
                        present = False
                    self.assertTrue(present,
                                    "missing object output for " + name)
            raise unittest.SkipTest(
                "DriverClosure: " + self.closure_unavailable)
        for name in self.strict914_names:
            with self.subTest(module=name):
                rc, err, _out, exists = self.strict914[name]
                self.assertEqual(
                    rc, 0,
                    "strict GHC-9.14 object compile failed for %s:\n%s"
                    % (name, err))
                try:
                    present = exists and _safe_is_file(Path(_out))
                except OSError:
                    present = False
                self.assertTrue(present,
                                "missing object output for " + name)

    def test_probe_common_legs_green_both_ghcs(self) -> None:
        """Positive/negative: the common probe pins R/P/N legs on both GHCs."""
        for family in ("9.8", "9.14"):
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_COMMON_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_probe_closure_leg_green_ghc914(self) -> None:
        """Positive: the closure probe pins the FNV/hash goldens on GHC 9.14."""
        if self.closure_unavailable:
            raise unittest.SkipTest(self.closure_unavailable)
        self.assertEqual(self.closure_rc, 0,
                         "closure probe failed:\n%s" % self.closure_out[-4000:])
        for leg in PROBE_CLOSURE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.closure_out)
        self.assertNotIn("FAIL ", self.closure_out)

    def test_closure_inapplicable_fails_closed_ghc98(self) -> None:
        """Negative: DriverClosure refuses on GHC 9.8 only on GHC.Driver.Daemon."""
        self.assertNotEqual(
            self.closure98_rc, 0,
            "closure probe unexpectedly built on GHC 9.8")
        self.assertIn("GHC.Driver.Daemon", self.closure98_err,
                      "9.8 refusal names the wrong module:\n%s"
                      % self.closure98_err[-4000:])

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
