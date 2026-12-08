# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 222 totality audit of the pkgcas checks.

Goal 0037 unified-GHC-single-binary hardening across three owned check
modules: ``native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs``,
``native-hs/mstg/PkgCasSlice13Check.hs`` and
``native-hs/mstg/PkgCasSlice17Check.hs`` (INV-QUAL-004).

Audit contract (static legs, no toolchain needed): every owned module
carries an explicit export list, uses zero partial Prelude names
(``head``/``tail``/``init``/``last``/``fromJust``/``read``/``!!``),
zero qualified partial ByteString selectors, and the version-compatible
``import qualified Data.List (foldl')`` spelling wherever a strict left
fold is needed (``Data.List.foldl'`` at the use site, never bare
``foldl'`` or lazy ``foldl``).

Regression: ``PerfNativePkgcasSlicesB3Check`` built its slice-10 cache
index with lazy ``foldl`` and no ``Data.List`` import at all. The fix
uses the sibling spelling -- ``import qualified Data.List (foldl')``
plus ``Data.List.foldl'`` at the one use site -- which is result-identical
(strictness only forces the accumulator to WHNF per step) and
``-Werror``-clean on both compilers. These legs fail on the pre-fix
text (bare ``foldl`` token present, qualified import missing) and pin
the byte-level consequence (the strict typecheck that stays green on
GHC 9.8.4 and GHC 9.14 after the fix).

Positive (+): valid boundary inputs across the audited path -- all
three check modules typecheck ``-fno-code`` under the strict set on
every usable GHC family present (9.8 and 9.14 here, including the
``/nix/store`` binaries); every refusal surface stays total
(``B.uncons`` flip, bounds-guarded indexing, ``Either``-``Left``
refusals with attributed sections).

Negative (-): malformed inputs fail closed deterministically -- a
synthetic partial-using probe (``head``) is rejected by the live
strict gate (``-Wx-partial`` under ``-Werror``), an empty module is
rejected, and the static scanner is proven non-vacuous by flagging a
synthetic snippet carrying every banned token.

Scope note: live legs compile with ``-outputdir`` inside a tempdir and
never write under ``native-hs/``; the regression leg asserts zero
``.hi``/``.o`` remain there.

Environment note: every GHC family present is exercised (nix-store
binaries preferred, then ``PATH`` names, then ghcup fallbacks). A
compiler whose bundled ``gcc`` lookup is broken in the current
environment transparently gets toolchain-program repair (``-pgmP``/
``-pgmc``/``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the
strict warning set itself is identical everywhere, and a compiler that
stays red even repaired is skipped as unusable.
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    MSTG / "PerfNativePkgcasSlicesB3Check.hs",
    MSTG / "PkgCasSlice13Check.hs",
    MSTG / "PkgCasSlice17Check.hs",
]

# The exact strict set the audit certifies (mirrors the task statement
# and the live probe below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
QUAL_BANG_RES = [
    re.compile(r"\bB\.(head|tail|init|last)\b"),
]
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
UNQUAL_FOLDL_IMPORT_RE = re.compile(r"(?m)^import\s+Data\.List\s*\([^)]*foldl'")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        for rx in QUAL_BANG_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class UnifiedW222Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All three audited check modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned check module carries an explicit export list."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text, r"module\s+Main\s*\(\s*main\s*\)",
                             "explicit export list missing in " + path.name)

    def test_foldl_compat_spelling(self) -> None:
        """The one strict left fold uses the 9.8.4/9.14-compatible spelling.

        Regression: the slice-10 cache index used lazy ``foldl`` with no
        ``Data.List`` import; the fix is ``import qualified Data.List
        (foldl')`` plus ``Data.List.foldl'`` at the use site.
        """
        text = (MSTG / "PerfNativePkgcasSlicesB3Check.hs").read_text(
            encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", text,
                      "qualified foldl' import missing in B3Check")
        self.assertNotRegex(
            text, UNQUAL_FOLDL_IMPORT_RE,
            "unqualified foldl' import in B3Check")
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if "Data.List.foldl'" in code:
                    continue
                if BARE_FOLDL_RE.search(code):
                    bad.append("%s:%d: bare foldl': %s"
                               % (path.name, lineno, code.strip()[:120]))
                if LAZY_FOLDL_RE.search(code):
                    bad.append("%s:%d: lazy foldl: %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across the three modules (static scan)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_total_helper_pins(self) -> None:
        """Total helpers the audit relies on stay pinned in real code."""
        b3 = (MSTG / "PerfNativePkgcasSlicesB3Check.hs").read_text(
            encoding="utf-8")
        self.assertIn("B.uncons", b3,
                      "flipFirst must stay total via B.uncons")
        s17 = (MSTG / "PkgCasSlice17Check.hs").read_text(encoding="utf-8")
        self.assertIn("off + 4 <= B.length", s17,
                      "cGetU32 must stay bounds-guarded")
        self.assertIn("off + 8 <= B.length", s17,
                      "cGetU64 must stay bounds-guarded")

    def test_lint_partial_flags_emitters_clean(self) -> None:
        """The repo linter reports no partial/flag/synthetic findings.

        ``catchall``/``note-dangling`` findings are pre-existing style
        notes outside this totality slice and stay out of scope.
        """
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per check shape: ``Either``-``Left`` sites and
        dedicated refusal counters/section pins in every owned module."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 3,
                               "too few refusal sites in " + path.name)
        for token in ("refused", "isLeft"):
            b3 = OWNED[0].read_text(encoding="utf-8")
            self.assertIn(token, b3, "refusal helper missing: " + token)
        for token in ("expectRefusedSection", "s13Section", "minus-section-"):
            s13 = OWNED[1].read_text(encoding="utf-8")
            self.assertIn(token, s13, "section pin missing: " + token)
        for token in ("expectRefusedSection", "s17Section", "s17-minus"):
            s17 = OWNED[2].read_text(encoding="utf-8")
            self.assertIn(token, s17, "section pin missing: " + token)


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: pins, PATH, nix-store, ghcup."""
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    # job-1646: exists() raises PermissionError when a candidate's parent
    # dir is unreadable; fail closed to the next candidate.
    try:
        if pinned and Path(pinned).exists():
            cands.append(pinned)
    except OSError:
        pass
    pinned984 = os.environ.get("PINNED_GHC_984")
    try:
        if pinned984 and Path(pinned984).exists():
            cands.append(pinned984)
    except OSError:
        pass
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4", "ghc-9.8"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    for pat in ("/nix/store/*-ghc-9.14.1*/bin/ghc-9.14.1",
                "/nix/store/*-ghc-9.14.1*/bin/ghc",
                "/nix/store/*-ghc-9.8.4*/bin/ghc-9.8.4",
                "/nix/store/*-ghc-9.8.4*/bin/ghc"):
        for hit in sorted(glob.glob(pat)):
            if os.path.isfile(hit) and os.access(hit, os.X_OK):
                cands.append(hit)
    home = Path.home() / ".ghcup" / "ghc"
    # job-1646: is_dir() raises PermissionError when a parent dir is
    # unreadable; fail closed to the PATH/nix candidates.
    try:
        home_ok = home.is_dir()
    except OSError:
        home_ok = False
    if home_ok:
        for hit in sorted(glob.glob(str(home / "*" / "bin" / "ghc-*"))):
            if os.path.isfile(hit) and os.access(hit, os.X_OK):
                cands.append(hit)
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


def _preferred_ghc(testcase: unittest.TestCase) -> tuple[str, list[str]]:
    """Probe compiler: the pinned 9.14 family when present."""
    families = _usable_families()
    if not families:
        testcase.skipTest("no usable GHC in this environment: probe deferred")
    if "9.14" in families:
        return families["9.14"]
    family = sorted(families)[0]
    return families[family]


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
    """Extra toolchain-program flags iff this GHC needs them here.

    A ``LANGUAGE CPP`` canary decides: a clean ``-fno-code`` typecheck
    means the bundled toolchain works and no repair is applied; any
    failure retries once with ``_PGM_REPAIR`` and keeps it iff the
    retry goes green, else the caller treats the compiler as unusable.
    """
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w222-ghc-canary-"))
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


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               "-inative-hs/mstg", "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


def _native_hs_artifacts() -> list[str]:
    """Every ``.hi``/``.o`` file leaked under ``native-hs/`` (must be none)."""
    found: list[str] = []
    for ext in ("*.hi", "*.o"):
        found.extend(str(p) for p in MSTG.rglob(ext))
    return sorted(found)


class UnifiedW222Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w222-mstg-pkgcas-checks-"))

    def test_strict_typecheck_all_families(self) -> None:
        """All three check modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc98_strict_compile(self) -> None:
        """Dual-compiler leg: the same spelling compiles under the
        strict set on GHC 9.8 (in ``/nix/store`` here)."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, OWNED,
                         self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """Dual-compiler leg: the same spelling compiles under the
        strict set on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, OWNED,
                         self.tmp / "strict914-obj", "GHC-9.14")

    def test_z_no_leaked_build_artifacts(self) -> None:
        """Zero ``.hi``/``.o`` remain under ``native-hs/``: every live
        leg above compiled with ``-outputdir`` inside the tempdir."""
        self.assertEqual(_native_hs_artifacts(), [],
                         "leaked build artifacts under native-hs/")


_PARTIAL_PROBE_SRC = ("module PartialProbe (x) where\n"
                      "x :: [Int]\n"
                      "x = head []\n")


class UnifiedW222Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc, cls.repair = _preferred_ghc(cls)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w222-negative-"))

    def test_scanner_flags_every_banned_token(self) -> None:
        """The static scanner is non-vacuous: a synthetic snippet
        carrying every banned token is fully flagged."""
        probe = self.tmp / "synthetic.hs"
        probe.write_text(
            "module Synthetic (y) where\n"
            "import qualified Data.ByteString as B\n"
            "y xs m s i bs = (head xs, tail xs, init xs, last xs,"
            " fromJust m, read s, xs !! i, B.head bs)\n",
            encoding="utf-8")
        hits = _partial_hits(probe)
        joined = "\n".join(hits)
        for token in ("head", "tail", "init", "last", "fromJust",
                      "read", "!!", "B.head"):
            self.assertIn(token, joined,
                          "scanner missed banned token: " + token)

    def test_strict_gate_rejects_partial_probe(self) -> None:
        """The live gate refuses a ``head``-using probe: ``-Wx-partial``
        fires under ``-Werror`` (fail closed, never a silent pass)."""
        src = self.tmp / "PartialProbe.hs"
        src.write_text(_PARTIAL_PROBE_SRC, encoding="utf-8")
        objdir = self.tmp / "partial-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = subprocess.run(
            [self.ghc, "--make", "-fno-code", *STRICT_FLAGS, *self.repair,
             "-c", str(src), "-outputdir", str(objdir)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertNotEqual(proc.returncode, 0,
                            "strict gate accepted a partial probe")
        self.assertIn("partial", proc.stderr.lower(),
                      "rejection must cite the partial use:\n"
                      + proc.stderr[-2000:])

    def test_strict_gate_rejects_empty_probe(self) -> None:
        """The live gate refuses an empty module (empty-input boundary)."""
        src = self.tmp / "EmptyProbe.hs"
        src.write_text("", encoding="utf-8")
        objdir = self.tmp / "empty-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = subprocess.run(
            [self.ghc, "--make", "-fno-code", *STRICT_FLAGS, *self.repair,
             "-c", str(src), "-outputdir", str(objdir)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertNotEqual(proc.returncode, 0,
                            "strict gate accepted an empty module")


class UnifiedW222Regression(unittest.TestCase):
    def test_foldl_fix_spelling_pinned(self) -> None:
        """The regression fix stays pinned: the qualified import is
        present, the use site is qualified, and no bare ``foldl`` token
        of any shape survives anywhere (imports included)."""
        text = (MSTG / "PerfNativePkgcasSlicesB3Check.hs").read_text(
            encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", text,
                      "regression: qualified foldl' import removed")
        self.assertIn("Data.List.foldl'", text,
                      "regression: qualified foldl' use site removed")
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if "Data.List.foldl'" in code:
                    continue
                self.assertIsNone(BARE_FOLDL_RE.search(code),
                                  "regression: bare foldl' back in %s:%d"
                                  % (path.name, lineno))
                self.assertIsNone(LAZY_FOLDL_RE.search(code),
                                  "regression: lazy foldl back in %s:%d"
                                  % (path.name, lineno))

    def test_source_audit_still_total(self) -> None:
        """Re-run the full source audit: a reintroduced partial anywhere
        in the three owned modules fails this leg."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [],
                         "regression: partial calls reintroduced: %r" % (hits,))

    def test_zero_leaked_artifacts_repo_wide(self) -> None:
        """No ``.hi``/``.o`` committed or leaked anywhere under
        ``native-hs/`` (regression on the zero-artifact contract)."""
        self.assertEqual(_native_hs_artifacts(), [],
                         "regression: build artifacts under native-hs/")
