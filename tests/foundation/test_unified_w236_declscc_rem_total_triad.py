#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 236 declscc remaining-totality audit (Goal 0005).

Owned scope (exactly these five files, nothing else)::

    native-hs/declscc/DeclSccBootWaveBridge.hs
    native-hs/declscc/DeclSccToMstg.hs
    native-hs/declscc/GhcParserExtractor.hs
    native-hs/declscc/HindleyMilnerTc.hs
    native-hs/declscc/ParallelUnitParser.hs
    tests/foundation/test_unified_w236_declscc_rem_total_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``import qualified Data.List (foldl')``
plus ``Data.List.foldl'`` use sites, zero bare ``foldl'``, zero lazy
``foldl``, and zero real partial Prelude calls (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``read``/``reads``, ``!!``) in code
across all five owned modules. The audit found exactly twelve banned
sites, all in two modules (nine in ``HindleyMilnerTc``, three in
``ParallelUnitParser``); the other three modules were already clean and
are pinned clean. Every banned site now uses the total per-file
``strictLeft`` strict left fold (identical values to the strict list
fold on every input; the accumulator is forced at each step so no
thunks accumulate); the ``Data.List (foldl')`` imports are gone. Total
``Data.List`` imports (``sort``/``group``/``sortOn``) are retained.

Sixth-path resolution: the task names ``native-hs/Driver/DeclScc.hs``,
but no such file exists on disk or anywhere in git history
(``git log --all`` is empty for it). The similarly named
``native-hs/mstg/GHC/Driver/DeclScc.hs`` (module ``GHC.Driver.DeclScc``)
is owned by the Wave 206 triad, which pins the qualified
``Data.List.foldl'`` spelling there; this slice does not touch it. The
scope test below pins the resolution.

* regression: the pre-fix ancestor ``9d51e9bd6`` (pinned explicitly,
  NOT ``HEAD``, so the pin survives this fix commit) still names
  ``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``
  use sites (nine + three) and no ``strictLeft`` in both repaired
  modules, and fails the R1/R2 scanners there; the working tree
  carries zero banned tokens and the ``strictLeft`` repair anchors
  (definition + exact call-site counts).
* positive (+): every owned module is strict-clean under the exact
  set on both GHC families (9.8.4 and 9.14, live object compiles);
  the ``GhcParserExtractor`` GHC-API module compiles strict-clean on
  both compilers (both CPP branches checked, no owned module
  weakened); the self-authored probe pins ``strictLeft`` goldens
  end to end (multi-digit/leading-zero/zero/2^64-1 literal
  accumulation, ``TApp``/``EApp`` spine rebuilds, ``buildTcEnv``
  schemes over synonym/data/forall fixtures, all hand-computed and
  verified identical on both families).
* negative (-): malformed inputs fail closed deterministically --
  truncated declarations and duplicate modules are refused with
  ``Left`` at runtime, every owned module carries ``Left``/refusal
  evidence statically, the detector still refuses partial/``!!``/
  bare-``foldl'``/lazy-``foldl`` fixtures while accepting total
  spellings, and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir`` inside a ``tempfile`` directory,
then run the probe and require every marker. The two owned modules
whose import closure reaches outside this sparse checkout
(``native-hs/mstg/`` + ``native-hs/jstg/`` cones) compile against the
exact ``HEAD`` blobs of those seven out-of-scope files materialized
into the tempdir -- real sources, never stubs; in a full checkout the
worktree ``-i`` dirs shadow them. Out-of-scope files are read, never
modified.

Environment note: both GHC families are required (the task names
9.8.4 and 9.14). A compiler whose bundled ``gcc`` lookup is broken
in the current environment transparently gets toolchain-program
repair (``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` plus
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
DECLSCC = ROOT / "native-hs" / "declscc"

# Pre-fix ancestor pinned by the task: the last tree that still
# carried the qualified-fold violations. Pinned explicitly, NOT HEAD.
ANCESTOR = "9d51e9bd6"

OWNED = [
    "DeclSccBootWaveBridge.hs",
    "DeclSccToMstg.hs",
    "GhcParserExtractor.hs",
    "HindleyMilnerTc.hs",
    "ParallelUnitParser.hs",
]

OWNED_NAMES = {
    "DeclSccBootWaveBridge.hs": "DeclSccBootWaveBridge",
    "DeclSccToMstg.hs": "DeclSccToMstg",
    "GhcParserExtractor.hs": "GhcParserExtractor",
    "HindleyMilnerTc.hs": "HindleyMilnerTc",
    "ParallelUnitParser.hs": "ParallelUnitParser",
}

# The two files repaired in this slice, with exact post-fix
# ``strictLeft`` occurrence counts (definition site + call sites).
REPAIRED_COUNTS = {
    "HindleyMilnerTc.hs": 11,
    "ParallelUnitParser.hs": 5,
}

# Owned files the audit found already clean: zero ``strictLeft``.
ALREADY_CLEAN = [
    "DeclSccBootWaveBridge.hs",
    "DeclSccToMstg.hs",
    "GhcParserExtractor.hs",
]

# Out-of-scope closure files (mstg/jstg cones) materialized from HEAD
# blobs into the live-leg tempdir when absent from the worktree.
# Read, never modified; the worktree -i dirs shadow them when present.
CLOSURE_BLOBS = [
    "native-hs/mstg/MstgAst.hs",
    "native-hs/mstg/MstgLint.hs",
    "native-hs/mstg/AbiReusePlanner.hs",
    "native-hs/mstg/ArtifactAbi.hs",
    "native-hs/mstg/MstgTotal.hs",
    "native-hs/jstg/MstgCasHasher.hs",
    "native-hs/jstg/Jstg/Json.hs",
]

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

# Minimal sufficient package closure (mirrors the repo's GHC-API
# stanzas minus unneeded Rutgers: directory/filepath/process/unix/time
# are not imported anywhere in the closure).
PACKAGES = [
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "ghc",
    "-package", "ghc-boot",
]

INCLUDE_DIRS = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 lexNum matches hand goldens",
    "R3 TApp spine matches hand golden",
    "R3 EApp spine matches hand golden",
    "P1 buildTcEnv schemes match hand goldens",
    "N2 malformed and duplicate modules refused",
]

# Repair anchors the working tree must carry.
STRICTLEFT_DEF = "strictLeft f = go"
STRICTLEFT_STEP = "acc2 `seq` go acc2 xs"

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
# Any strict-fold token: the ``.`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char, and not
# the tail of a qualified/dotted name.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
QUAL_FOLDL_IMPORT_RE = re.compile(r"(?m)^import\s+qualified\s+Data\.List\s*\(foldl'\)")
QUAL_FOLDL_USE = "Data.List.foldl'"


def _strip(src: str) -> str:
    """Code remainder: block comments, strings, then line comments removed."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out: list[str] = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        out.append(re.sub(r"--.*$", "", line))
    return "\n".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    stripped = _strip(text).splitlines()
    return [(lineno, code.rstrip()) for lineno, code in
            enumerate(stripped, 1) if code.strip()]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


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
    """Banned fold spellings in code (imports checked separately)."""
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (sort/group/sortOn) are fine;
            # only a fold-naming import is a survivor.
            if BARE_FOLDL_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if BARE_FOLDL_RE.search(code):
            hits.append("%s:%d: bare foldl': %s"
                        % (label, lineno, code.strip()[:160]))
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: lazy foldl: %s"
                        % (label, lineno, code.strip()[:160]))
        if QUAL_FOLDL_USE in code:
            hits.append("%s:%d: qualified Data.List.foldl': %s"
                        % (label, lineno, code.strip()[:160]))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(rel: str) -> str:
    """File text at the pinned pre-fix ancestor (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", ANCESTOR + ":" + rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "ancestor %s unreachable: %s" % (ANCESTOR, proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("ancestor blob empty for " + rel)
    return proc.stdout


class W236Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All five audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((DECLSCC / name).is_file(),
                            "missing owned module: " + name)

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
            text = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_scope_sixth_path_resolution(self) -> None:
        """The task's sixth path names no tracked file (pinned).

        ``native-hs/Driver/DeclScc.hs`` exists neither on disk nor
        anywhere in git history; the similarly named
        ``native-hs/mstg/GHC/Driver/DeclScc.hs`` is owned by the Wave
        206 triad (which pins the qualified spelling there) and is
        deliberately untouched by this slice.
        """
        self.assertFalse((ROOT / "native-hs" / "Driver" / "DeclScc.hs").exists(),
                         "task sixth path unexpectedly materialised")
        proc = subprocess.run(
            ["git", "log", "--all", "--oneline", "--",
             "native-hs/Driver/DeclScc.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.stdout.strip(), "",
                         "task sixth path unexpectedly tracked: "
                         + proc.stdout.strip()[:200])

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1) across all five modules."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(DECLSCC / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))
        for name in OWNED:
            text = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertIsNone(
                QUAL_FOLDL_IMPORT_RE.search(text),
                "qualified foldl' import survives in " + name)

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(DECLSCC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_strictleft_anchors(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        for name, want in REPAIRED_COUNTS.items():
            text = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertIn(STRICTLEFT_DEF, text,
                          "strictLeft definition missing in " + name)
            self.assertIn(STRICTLEFT_STEP, text,
                          "strictLeft strict step missing in " + name)
            self.assertEqual(text.count("strictLeft"), want,
                             "strictLeft count moved in " + name)
        for name in ALREADY_CLEAN:
            text = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertEqual(text.count("strictLeft"), 0,
                             "unexpected strictLeft in clean module " + name)

    def test_regression_ancestor_carried_fold(self) -> None:
        """Regression pin: ancestor 9d51e9bd6 still names the fold.

        The pinned pre-fix tree must contain the qualified-fold
        import plus use sites (and no ``strictLeft``) in both
        repaired modules, proving the R1/R3 legs above fail pre-fix
        and pass only post-fix.
        """
        for name in REPAIRED_COUNTS:
            with self.subTest(module=name):
                blob = _ancestor_blob("native-hs/declscc/" + name)
                self.assertIn("import qualified Data.List (foldl')", blob,
                              "ancestor lost its fold import in " + name)
                self.assertIn("Data.List.foldl'", blob,
                              "ancestor lost its fold use site in " + name)
                self.assertNotIn("strictLeft", blob,
                                 "ancestor already carries the fix in " + name)

    def test_regression_ancestor_fails_clean_scanners(self) -> None:
        """Regression pin: the ancestor blobs fail the R1/R2 scanners."""
        for name in REPAIRED_COUNTS:
            with self.subTest(module=name):
                lines = _code_lines_of_text(
                    _ancestor_blob("native-hs/declscc/" + name))
                self.assertNotEqual(
                    _fold_hits_lines(lines, name), [],
                    "ancestor unexpectedly clean under fold scanner: " + name)

    def test_regression_ancestor_clean_files_stayed_clean(self) -> None:
        """Regression pin: already-clean files carry no fold at ancestor."""
        for name in ALREADY_CLEAN:
            blob = _ancestor_blob("native-hs/declscc/" + name)
            self.assertNotIn("Data.List.foldl'", blob,
                             "ancestor unexpectedly folded in " + name)
            self.assertIsNone(QUAL_FOLDL_IMPORT_RE.search(blob),
                              "ancestor fold import in clean file " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (DECLSCC / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_negative_detector_teeth(self) -> None:
        """Negative (static): the scanners refuse banned, accept total."""
        banned = ["x = head xs", "y = tail ys", "z = xs !! 0",
                  "w = fromJust m", "v = init xs", "u = last xs",
                  "t = read s", "f = foldl' (+) 0 xs",
                  "g = Data.List.foldl' (+) 0 xs",
                  "h = foldl (+) 0 xs"]
        for sample in banned:
            lines = _code_lines_of_text(sample)
            self.assertNotEqual(
                _partial_hits_lines(lines, "probe")
                + _fold_hits_lines(lines, "probe"), [],
                "scanner accepted banned sample: " + sample)
        total = ["x = strictLeft f z xs", "y = sort xs",
                 "head_ = fst p", "tails_ = snd p"]
        for sample in total:
            lines = _code_lines_of_text(sample)
            self.assertEqual(
                _partial_hits_lines(lines, "probe")
                + _fold_hits_lines(lines, "probe"), [],
                "scanner refused total sample: " + sample)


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


def _closure_dir(tmp: Path) -> Path:
    """Materialize missing out-of-scope closure files from HEAD blobs.

    Only files absent from the worktree are written (never owned
    files); in a full checkout the worktree ``-i`` dirs shadow this
    fallback. Every blob comes from ``git show HEAD:`` -- real
    sources, never stubs.
    """
    flat = tmp / "closure-flat"
    flat.mkdir(parents=True, exist_ok=True)
    for rel in CLOSURE_BLOBS:
        if (ROOT / rel).is_file():
            continue
        proc = subprocess.run(["git", "show", "HEAD:" + rel],
                              cwd=str(ROOT), capture_output=True,
                              text=True, timeout=60)
        if proc.returncode != 0 or not proc.stdout.strip():
            raise unittest.SkipTest("closure blob unreachable: " + rel)
        dest = flat / Path(rel).name
        if Path(rel).name == "Json.hs":
            (flat / "Jstg").mkdir(exist_ok=True)
            (flat / "Jstg" / "Json.hs").write_text(proc.stdout,
                                                   encoding="utf-8")
        else:
            dest.write_text(proc.stdout, encoding="utf-8")
    return flat


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           repair: list[str], names: list[str],
                           objdir: Path, flat: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir`` stay inside the caller-owned
    tempdir, so zero ``.hi``/``.o`` artifacts can land under
    ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (name.replace(".hs", "") + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *PACKAGES, *INCLUDE_DIRS, "-i" + str(flat),
               "-c", "native-hs/declscc/" + name,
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


# Self-contained probe over the REAL repaired helpers: the parser's
# ``strictLeft`` digit accumulator and ``TApp``/``EApp`` spine
# rebuilds, plus ``buildTcEnv`` schemes over a hand-built unit that
# flows through every ``strictLeft`` shape in ``HindleyMilnerTc``
# (empty + non-empty synonym expansion, data-result ``MApp`` spine,
# skolem environment). All goldens are hand-computed, independent of
# the fold implementation the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.Map.Strict as Map
import SurfaceSyntax
import ParallelUnitParser (ParseError (..), parseModuleText)
import UnitSymbolResolver
import HindleyMilnerTc
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

litOf :: Module -> [Integer]
litOf m = [ i | DVal _ cls <- modDecls m, (_, ELit (LInt i)) <- cls ]

sigOf :: Module -> [Ty]
sigOf m = [ t | DSig _ t <- modDecls m ]

exprOf :: Module -> [Expr]
exprOf m = [ e | DVal _ cls <- modDecls m, (_, e) <- cls ]

fixtureUnit :: ResolvedUnit
fixtureUnit = ResolvedUnit
  { ruModules = ["M"]
  , ruValues = Map.fromList
      [ (("M","f"), ResVal "M" "f"
          (Just (TFun (TCon "Int") (TCon "Bool"))) [] (RLit (LBool True)) [] Nothing)
      , (("M","g"), ResVal "M" "g"
          (Just (TFun (TApp (TCon "Box") (TCon "Int")) (TCon "Int"))) []
          (RLit (LInt 0)) [] Nothing)
      , (("M","h"), ResVal "M" "h"
          (Just (TForall ["a"] (TFun (TVar "a") (TVar "a")))) []
          (RLit (LInt 0)) [] Nothing)
      ]
  , ruTypes = Map.fromList
      [ (("M","MyInt"), ResType "M" "MyInt" [] [] (TkSynonym (Just (TCon "Int"))))
      , (("M","Box"), ResType "M" "Box" ["a"] [("MkBox", [TVar "a"])] TkData)
      ]
  , ruCons = Map.empty
  , ruClasses = Map.empty
  , ruInstances = []
  , ruOrphanInstances = []
  , ruMethods = Map.empty
  }

wantSchemes :: Map.Map (String, String) Scheme
wantSchemes = Map.fromList
  [ (("M","f"), Forall [] (MFun (MCon "Int") (MCon "Bool")))
  , (("M","g"), Forall [] (MFun (MApp (MCon "Box") (MCon "Int")) (MCon "Int")))
  , (("M","h"), Forall [1000000] (MFun (MVar 1000000) (MVar 1000000)))
  ]

main :: IO ()
main = do
  results <- sequence
    [ check "R3 lexNum matches hand goldens"
        (case parseModuleText "T.hs"
           ("module T where\nx = 42\ny = 007\nz = 0\nw = 18446744073709551615\n") of
           Right m -> litOf m == [42, 7, 0, 18446744073709551615]
           Left _ -> False)
    , check "R3 TApp spine matches hand golden"
        (case parseModuleText "S.hs"
           "module S where\nf :: Wrap Int Bool -> Int\nf x = 0\n" of
           Right m -> sigOf m == [TFun (TApp (TApp (TCon "Wrap")
             (TCon "Int")) (TCon "Bool")) (TCon "Int")]
           Left _ -> False)
    , check "R3 EApp spine matches hand golden"
        (case parseModuleText "E.hs" "module E where\nh = f x y\n" of
           Right m -> exprOf m == [EApp (EApp (EVar Nothing "f")
             (EVar Nothing "x")) (EVar Nothing "y")]
           Left _ -> False)
    , check "P1 buildTcEnv schemes match hand goldens"
        (case buildTcEnv fixtureUnit of
           Right env -> teGlobalSigs env == wantSchemes
           Left _ -> False)
    , check "N2 malformed and duplicate modules refused"
        ((case parseModuleText "B.hs" "module B where\nf = \n" of
           Left (ParseError _ _) -> True
           Right _ -> False)
        && (let d1 = parseModuleText "D.hs" "module D where\nx = 1\n"
                d2 = parseModuleText "D.hs" "module D where\ny = 2\n"
            in case (d1, d2) of
              (Right m1, Right m2) -> case resolveUnit [m1, m2] of
                Left _ -> True
                Right _ -> False
              _ -> False))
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w236-declscc-rem-total-"))
        cls.before = _native_artifacts()
        cls.flat = _closure_dir(cls.tmp)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w236-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair,
                   *PACKAGES, *INCLUDE_DIRS, "-i" + str(cls.flat),
                   str(probe_dir / "Main.hs"),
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
        """Positive: all five modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", self.flat,
                               "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all five modules compile strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict914-obj", self.flat,
                               "GHC-9.14")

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
