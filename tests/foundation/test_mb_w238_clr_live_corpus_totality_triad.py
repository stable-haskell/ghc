# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 238 CLR live-corpus totality audit (Goal 0005).

Owned scope (exactly these nine modules, nothing else):

    native-hs/clr/ClrLiveBenchCorpus.hs
    native-hs/clr/ClrLiveExeEmitter.hs
    native-hs/clr/ClrLiveKernelCommon.hs
    native-hs/clr/ClrLiveMain.hs
    native-hs/clr/ClrLiveNofibCorpus.hs
    native-hs/clr/ClrLiveNofibKernels.hs
    native-hs/clr/ClrLiveRunner.hs
    native-hs/clr/ClrNofibLiveExe.hs
    native-hs/clr/ClrNofibLiveMain.hs
    tests/foundation/test_mb_w238_clr_live_corpus_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``),
zero lazy ``foldl``, and zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
``maximum``, ``minimum``, ``undefined``) across all nine owned
modules. The pre-fix ancestor ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d``
carried 6 qualified strict-fold use sites (2 in
``ClrLiveNofibCorpus``, 1 in ``ClrLiveNofibKernels``, 2 in
``ClrLiveRunner``, 1 in ``ClrNofibLiveExe``) plus 4 qualified
imports; every site now uses a total explicit strict recursion
(complete ``[]`` / ``(:)`` patterns with a ``seq``-forced
accumulator, right-nested ``(++)`` for the chunk splice) with
byte-identical outputs. ``ClrLiveBenchCorpus``,
``ClrLiveExeEmitter``, ``ClrLiveKernelCommon``, ``ClrLiveMain`` and
``ClrNofibLiveMain`` needed no edit (audit verdict: zero real
partial/fold tokens; the remaining raw hits are comments, string
literals and oracle names such as ``integer-tail`` or
``last-diff``; ``reads`` uses are total with complete fail-closed
casing). All nine owned modules compile cleanly under ``-Wall
-Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints``
on GHC 9.8.4 and GHC 9.14 (tempdir only, zero in-tree artifacts).

* regression: the pre-fix ancestor ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d``
  names ``Data.List.foldl'`` (6 use sites, verified live via ``git
  show``); the static legs below fail on that text and pin the
  byte-level consequence: all nine modules compile to object code
  under the exact strict set on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins the corpus census (39 live
  cells, 12 NoFib programs), the lookup goldens, the replaced-walk
  goldens (``meanNsB9`` / ``countIfB3`` / ``appendB3`` /
  ``checkSamplesB3`` / ``programNameSetB3`` / ``nofibKernelIndexB3``),
  and the valid-input acceptances (sample checks, ratio checks,
  ``validateBenchCell``, oracle parse of well-formed output).
* negative (-): malformed inputs fail closed deterministically --
  ``checkSamplesB3`` refuses NaN/infinite/negative samples,
  ``meanNsChecked`` refuses the empty sample, ``ratioChecked``
  refuses non-positive native or negative target means,
  ``buildConstsB3`` refuses arity mismatches, ``findEntryB3``
  refuses missing/duplicate entries, ``lookupProgramB3`` refuses
  duplicates, ``parseTimedOutput`` refuses delimiter-free or
  non-integer output, and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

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
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "ClrLiveBenchCorpus.hs",
    "ClrLiveExeEmitter.hs",
    "ClrLiveKernelCommon.hs",
    "ClrLiveMain.hs",
    "ClrLiveNofibCorpus.hs",
    "ClrLiveNofibKernels.hs",
    "ClrLiveRunner.hs",
    "ClrNofibLiveExe.hs",
    "ClrNofibLiveMain.hs",
]

OWNED_NAMES = {
    "ClrLiveBenchCorpus.hs": "ClrLiveBenchCorpus",
    "ClrLiveExeEmitter.hs": "ClrLiveExeEmitter",
    "ClrLiveKernelCommon.hs": "ClrLiveKernelCommon",
    "ClrLiveMain.hs": "Main",
    "ClrLiveNofibCorpus.hs": "ClrLiveNofibCorpus",
    "ClrLiveNofibKernels.hs": "ClrLiveNofibKernels",
    "ClrLiveRunner.hs": "ClrLiveRunner",
    "ClrNofibLiveExe.hs": "ClrNofibLiveExe",
    "ClrNofibLiveMain.hs": "Main",
}

# Pre-fix ancestor pinned by the task statement. The regression leg
# asserts it carries the 6 qualified-fold use sites this slice
# removes (2 + 1 + 2 + 1 across the four edited modules).
ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"
ANCESTOR_FOLD_SITES = {
    "native-hs/clr/ClrLiveNofibCorpus.hs": 2,
    "native-hs/clr/ClrLiveNofibKernels.hs": 1,
    "native-hs/clr/ClrLiveRunner.hs": 2,
    "native-hs/clr/ClrNofibLiveExe.hs": 1,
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
# sibling imports (CilAst/CilDllWriter in clr/, kernels in clr/).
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
    "R3 corpus census matches legacy goldens",
    "R3 replaced walks match legacy goldens",
    "P1 valid samples and cells accepted",
    "P2 oracle and parse accept valid inputs",
    "N2 invalid samples refused",
    "N2 malformed protocol refused",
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
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # NOTE: ``reads`` is deliberately absent: ``Numeric.reads`` never
    # throws (it returns ``[]`` on failure) and every owned use cases
    # it completely with a fail-closed ``Left`` fallback, so it is
    # total. Bare ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")

# Refusal-evidence floor per owned module: the audit pins the current
# density of fail-closed tokens (``Left``/``Nothing``/``refuse``) so a
# later edit cannot silently strip refusal handling. Pure-data
# corpus-index modules legitimately sit near zero (their failure
# shape is ``Maybe``/``Map.lookup``); logic modules sit higher.
REFUSAL_MIN = {
    "ClrLiveBenchCorpus.hs": 1,
    "ClrLiveExeEmitter.hs": 2,
    "ClrLiveKernelCommon.hs": 2,
    "ClrLiveMain.hs": 2,
    "ClrLiveNofibCorpus.hs": 2,
    "ClrLiveNofibKernels.hs": 0,
    "ClrLiveRunner.hs": 2,
    "ClrNofibLiveExe.hs": 2,
    "ClrNofibLiveMain.hs": 1,
}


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
            # A total ``Data.List`` import (``stripPrefix``) stays
            # allowed; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW238Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All nine audited modules exist at their owned paths."""
        for name in OWNED:
            try:
                present = (CLR / name).is_file()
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
            text = (CLR / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d``
        carried ``import qualified Data.List (foldl')`` plus 6
        ``Data.List.foldl'`` use sites across the four edited modules;
        this leg fails there and passes only after the
        strict-recursion port. The total ``Data.List`` import
        (``stripPrefix``) stays allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(CLR / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CLR / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d`` as the
        pre-fix tree: 6 qualified ``Data.List.foldl'`` use sites
        across the four edited modules (2 + 1 + 2 + 1). Fails if the
        pin drifts or the ancestor is unreachable. Never ``HEAD``.
        """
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

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "ClrLiveNofibCorpus.hs": [
                "goCount [] n = n",
                "goCount (_ : rest) n",
                "n' `seq` goCount rest n'",
                "goSet (p : rest) s",
                "s' `seq` goSet rest s'",
            ],
            "ClrLiveNofibKernels.hs": [
                "goInsert m [] = m",
                "goInsert m (k : rest)",
                "m' `seq` goInsert m' rest",
            ],
            "ClrLiveRunner.hs": [
                "goWalk [] sawNaN sawInf sawNeg",
                "goWalk (x : rest) sawNaN sawInf sawNeg",
                "goWalk rest sawNaN' sawInf' sawNeg'",
                "goCount [] acc = acc",
                "goCount (x : rest) acc",
                "acc' `seq` goCount rest acc'",
            ],
            "ClrNofibLiveExe.hs": [
                "appendB3 [] = []",
                "appendB3 (xs : rest) = xs ++ appendB3 rest",
            ],
        }
        for name, wanted in markers.items():
            text = (CLR / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): refusal evidence never decreases per module."""
        for name, floor in REFUSAL_MIN.items():
            text = (CLR / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreaterEqual(len(sites), floor,
                                    "refusal evidence dropped in " + name)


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


def _strict_object_paths(names: list[str], objdir: Path) -> list[tuple[str, Path, Path]]:
    """Expected ``(source, subdir, object)`` triples under one root.

    All library modules share ``<root>/shared``; the two ``Main``
    modules keep a per-module child dir only because they would
    otherwise collide on ``Main.hi``. The root itself is the single
    ``-outputdir`` tree per GHC version.
    """
    triples: list[tuple[str, Path, Path]] = []
    for name in names:
        stem = name.replace(".hs", "")
        # Object file follows the MODULE name (``-o`` is ignored under
        # ``--make -c``); library outputs land as ``<Stem>.o`` in the
        # shared dir, while the two ``Main`` modules land as
        # ``Main.o`` in their own per-module child dirs.
        mod = OWNED_NAMES.get(name, stem)
        if mod == "Main":
            sub = objdir / stem
            out = sub / (mod + ".o")
        else:
            sub = objdir / "shared"
            out = sub / (stem + ".o")
        triples.append((name, sub, out))
    return triples


def _strict_object_compile(ghc: str, repair: list[str],
                           names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir`` all stay inside the
    caller-owned root (ONE root per GHC version, shared across
    tests), so zero ``.hi``/``.o`` artifacts can land under
    ``native-hs/``. Library modules build in ONE ``ghc --make``
    invocation sharing ``<root>/shared``; only the two ``Main``
    modules keep a per-module child dir because they would
    otherwise collide on ``Main.hi``. Raises ``AssertionError``
    (usable from ``setUpClass``) on any failure.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    libs = [n for n in names if OWNED_NAMES.get(n, n) != "Main"]
    mains = [n for n in names if OWNED_NAMES.get(n, n) == "Main"]
    shared = objdir / "shared"
    shared.mkdir(parents=True, exist_ok=True)
    if libs:
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c",
               *("native-hs/clr/" + n for n in libs),
               "-outputdir", str(shared),
               "-hidir", str(shared),
               "-odir", str(shared)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "strict %s object compile failed for libs:\n%s"
            % (tag, (proc.stderr or "")[-4000:]))
    for name in mains:
        stem = name.replace(".hs", "")
        sub = objdir / stem
        sub.mkdir(parents=True, exist_ok=True)
        out = sub / "Main.o"
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/clr/" + name,
               "-outputdir", str(sub),
               "-hidir", str(sub),
               "-odir", str(sub),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "strict %s object compile failed for %s:\n%s" % (tag, name,
                                                           (proc.stderr or "")[-4000:]))
    for name, _sub, out in _strict_object_paths(names, objdir):
        assert _safe_is_file(out), "missing object output for " + name


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers: the corpus
# census and lookups, the replaced strict walks, and the
# accept/refuse gates driving the replaced code paths end to end.
# Goldens are hand-computed, independent of the fold implementation
# the helpers replaced.
PROBE_SRC = """module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import CilAst (CilInstr (..), CilType (..))
import ClrLiveBenchCorpus
  ( LiveCell (cellExpectedStdout)
  , allLiveCells
  , liveCellCount
  , liveCellIds
  , lookupLiveCell
  )
import ClrLiveKernelCommon (RealKernel (..), staticMethod)
import ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , lookupProgram
  , lookupProgramB3
  , memberProgramB3
  , programCountB3
  , programNameSetB3
  , programNames
  )
import ClrLiveNofibKernels (lookupNofibB3, nofibKernelIndexB3, nofibKernels)
import ClrLiveRunner
  ( BenchCellOut (..)
  , checkKernelOracle
  , checkSamplesB3
  , classifyRatio
  , countIfB3
  , eqUnlinesB9
  , meanNsB9
  , meanNsChecked
  , parseTimedOutput
  , ratioChecked
  , validateBenchCell
  )
import ClrNofibLiveExe (appendB3, buildConstsB3, findEntryB3)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight _ = False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

goodCell :: BenchCellOut
goodCell = BenchCellOut
  { bcoBenchmark = "fib"
  , bcoVariant = "default"
  , bcoWarm = True
  , bcoBlocks = 5
  , bcoNativeNs = 2.0
  , bcoTargetNs = 2.0
  , bcoRatio = 1.0
  , bcoClassification = "inconclusive"
  , bcoOracleStatus = "pass"
  , bcoExtra = []
  }

oneMethod :: LiveProgram
oneMethod = LiveProgram "tak" "imaginary" "d" "s" "7\\n"

main :: IO ()
main = do
  results <- sequence
    [ check "R3 corpus census matches legacy goldens"
        ( liveCellCount == 39
          && length allLiveCells == 39
          && length liveCellIds == 39
          && programCountB3 == 12
          && length allPrograms == 12
          && length programNames == 12
          && programNameSetB3 == Set.fromList programNames
          && Map.size nofibKernelIndexB3 == 12
          && length nofibKernels == 12
          && memberProgramB3 "tak"
          && not (memberProgramB3 "no-such-program")
          && fmap cellExpectedStdout (lookupLiveCell "fib" "default") == Just "196418\\n"
          && lookupLiveCell "fib" "nope" == Nothing
          && lookupLiveCell "nope" "default" == Nothing
          && fmap lpExpectedStdout (lookupProgram "tak") == Just "7\\n"
          && fmap rkExpectedStdout (lookupNofibB3 "tak") == Just "7\\n"
          && lookupNofibB3 "nope" == Nothing
          && Map.lookup "tak" nofibKernelIndexB3 == lookupNofibB3 "tak"
        )
    , check "R3 replaced walks match legacy goldens"
        ( meanNsB9 [1.0, 2.0, 3.0] == 2.0
          && isNaN (meanNsB9 [])
          && countIfB3 even ([1 .. 10] :: [Int]) == 5
          && appendB3 [[1, 2], [3], [4, 5]] == ([1 .. 5] :: [Int])
          && checkSamplesB3 [1.0, 2.0] == Right ()
          && eqUnlinesB9 ["7"] "7\\n"
          && not (eqUnlinesB9 ["7"] "8\\n")
        )
    , check "P1 valid samples and cells accepted"
        ( meanNsChecked [2.0, 4.0] == Right 3.0
          && ratioChecked 2.0 4.0 == Right 2.0
          && classifyRatio 0.5 == "improvement"
          && classifyRatio 1.0 == "inconclusive"
          && classifyRatio 2.0 == "regression"
          && validateBenchCell goodCell == Right goodCell
          && isRight (findEntryB3 [staticMethod "f" TInt64 [] [] []] "f")
          && buildConstsB3 [("x", TInt32)] [7] "k" == Right [ILdcI4 7]
        )
    , check "P2 oracle and parse accept valid inputs"
        ( parseTimedOutput "7\\n---TIMING---\\n7\\n5\\n6\\n"
            == Right (["7"], 7, [5, 6])
          && case nofibKernels of
               (k : _) -> checkKernelOracle k (lines (rkExpectedStdout k)) == Right ()
               [] -> False
        )
    , check "N2 invalid samples refused"
        ( isLeft (checkSamplesB3 [0 / 0])
          && isLeft (checkSamplesB3 [1 / 0])
          && isLeft (checkSamplesB3 [-1.0])
          && isLeft (meanNsChecked [])
          && isLeft (meanNsChecked [0 / 0])
          && isLeft (ratioChecked 0 1)
          && isLeft (ratioChecked (0 / 0) 1)
          && isLeft (ratioChecked 1 (-1))
          && isLeft (validateBenchCell (goodCell { bcoBlocks = 0 }))
          && isLeft (validateBenchCell (goodCell { bcoRatio = 2.0 }))
        )
    , check "N2 malformed protocol refused"
        ( isLeft (parseTimedOutput "7\\n")
          && isLeft (parseTimedOutput "7\\n---TIMING---\\nabc\\n")
          && isLeft (parseTimedOutput "7\\n---TIMING---\\n")
          && isLeft (buildConstsB3 [("x", TInt32)] [1, 2] "k")
          && isLeft (buildConstsB3 [] [1] "k")
          && isLeft (findEntryB3 [] "f")
          && isLeft (findEntryB3 [staticMethod "f" TInt64 [] [] []] "g")
          && isLeft (findEntryB3 [ staticMethod "f" TInt64 [] [] []
                                 , staticMethod "f" TInt64 [] [] [] ] "f")
          && lookupProgramB3 "tak" [oneMethod, oneMethod] == Nothing
          && case nofibKernels of
               (k : _) -> isLeft (checkKernelOracle k ["bogus"])
               [] -> False
        )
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w238-clr-live-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        # ONE shared ``-outputdir`` root per GHC version: the probe
        # build and the strict object build reuse the same tree, and
        # the per-test legs below only assert (no rebuilds), so the
        # full suite compiles once per GHC (~2 minutes total).
        cls.strict_roots: dict[str, Path] = {}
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
            # Strict object build, once per GHC into the shared root.
            strict_root = cls.tmp / ("strict" + family.replace(".", "") + "-obj")
            tag = "GHC-9.8" if family == "9.8" else "GHC-9.14"
            _strict_object_compile(binary, repair, OWNED,
                                   strict_root, tag)
            cls.strict_roots[family] = strict_root

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all nine modules compile strict-clean on GHC 9.8.4."""
        for name, _sub, out in _strict_object_paths(
                OWNED, self.strict_roots["9.8"]):
            with self.subTest(module=name):
                self.assertTrue(_safe_is_file(out),
                                "missing object output for " + name)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all nine modules compile strict-clean on GHC 9.14."""
        for name, _sub, out in _strict_object_paths(
                OWNED, self.strict_roots["9.14"]):
            with self.subTest(module=name):
                self.assertTrue(_safe_is_file(out),
                                "missing object output for " + name)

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
