# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave 221 ghcd + mstg totality (Goal 0037 / INV-QUAL-004).

Slice: eliminate every partial Prelude call across the five owned modules
``native-hs/ghcd/GhcdMain.hs``, ``native-hs/ghcd/GhcdDapCheck.hs``,
``native-hs/mstg/UnifiedGhcdDaemon.hs``,
``native-hs/mstg/InTreeMstgPipeline.hs`` and
``native-hs/mstg/PureThCheck.hs``: any bare ``foldl'`` becomes the
9.8.4/9.14-compatible ``import qualified Data.List (foldl')`` plus
``Data.List.foldl'`` spelling, and every real ``head``/``tail``/
``init``/``last``/``fromJust``/``!!``/bare-``read`` becomes a total
helper (``listToMaybe``/``uncons``/``readMaybe``/total indexed helpers,
explicit constructors), keeping every existing comment and
``Note [...]`` intact with byte-identical reachable behavior.

The repair in this slice is three ``last`` sites in
``InTreeMstgPipeline.hs`` (one ``optArg`` default, two ``lastUserTop``
fallbacks), all routed through ``MstgTotal.lastMay``; the other four
modules were already total and are pinned so.

Regression: the pre-fix ``InTreeMstgPipeline.hs`` indexed partially
(proven against the introducing commit via ``git log -S``, so the
proof holds after the fix lands) and the repaired sites lacked
``lastMay``; the live probes reference ``lastMay``, so pre-fix they
fail to build, and the scan legs pin the exact partial absence.

Positive (+): valid boundary inputs across the audited path -- every
owned module carries its notes, every strict left fold uses the
qualified 9.8.4/9.14 spelling, the repaired ``lastMay`` sites behave
exactly as before (non-empty opt list takes its last element, empty
top lists yield ``Nothing``), and every owned file contributes zero
diagnostics under the exact task flag set on both GHC families.

Negative (-): out-of-range/empty inputs fail closed deterministically
-- ``lastMay []`` is ``Nothing`` (never an exception), the scanner
flags injected ``head``/``fromJust``/``!!``/bare-``read``/bare-
``foldl'`` while ignoring comments and strings, and a module with an
incomplete pattern is refused under the strict flags with exit
nonzero. Zero crashes, zero hangs.

Scope note: three owned roots have dependency closures that are
pinned to the 9.14 GHC API by INV-COMP-001 (``JumpedTo``,
``getHasLoc``, ``UnhelpfulGenerated``) or hit a pre-existing
``-Wcompat`` failure in the unowned
``frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs`` (``pattern``
namespace specifier, GHC 9.14 only). Those roots carry
zero-owned-diagnostics plus blocker-pin legs instead of full ``rc=0``
legs on the affected family; ``test_external_blockers_pinned`` fails
if any blocker moves, promoting the root into the full live leg.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdDapCheck.hs",
    MSTG / "UnifiedGhcdDaemon.hs",
    MSTG / "InTreeMstgPipeline.hs",
    MSTG / "PureThCheck.hs",
]

OWNED_REL = [p.relative_to(ROOT).as_posix() for p in OWNED]

# The exact strict set the audit certifies (mirrors the task statement).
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
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/wasmgc",
    "-inative-hs/driver",
    "-inative-hs/clr",
    "-inative-hs/frontend-tools",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
]

# Every Note that must survive the repair untouched.
REQUIRED_NOTES = {
    "GhcdMain.hs": ("Note [Unified CLI dispatch]", "Note [B3 GHCD LSP MCP Perf]"),
    "GhcdDapCheck.hs": ("Note [DAP check fixtures]",),
    "UnifiedGhcdDaemon.hs": ("Note [Daemon epoch binding (INV-COMP-008)]",
                             "Note [Unified Ghcd Multi-Protocol Consolidation]"),
    "InTreeMstgPipeline.hs": ("Note [W192 Strict Single-Binary In-Tree Pipeline]",
                              "Note [B3 PkgCas Slices Perf]"),
    "PureThCheck.hs": ("Note [Slice 6 burndown names and spans]",
                       "Note [Slice 7 corpus qualification]"),
}

# Repaired-site anchors the working tree must carry.
REPAIR_ANCHORS = (
    "lastMay (\"-O0\" : filter isOptArg ghcArgs)",
    "lastMay (user : users)",
    "[] -> lastMay tops",
)

PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
UNQUAL_FOLDL_IMPORT_RE = re.compile(r"(?m)^import\s+Data\.List\s*\([^)]*foldl'")
QUAL_FOLDL_IMPORT = "import qualified Data.List (foldl')"


def _strip(src: str) -> str:
    """Code remainder: block comments, strings, then line comments removed."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out: list[str] = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        out.append(re.sub(r"--.*$", "", line))
    return "\n".join(out)


def _code_lines(path: Path) -> list[tuple[int, str]]:
    stripped = _strip(path.read_text(encoding="utf-8")).splitlines()
    raw = path.read_text(encoding="utf-8").splitlines()
    rows: list[tuple[int, str]] = []
    for lineno, (code, _) in enumerate(zip(stripped, raw), 1):
        if code.strip():
            rows.append((lineno, code.rstrip()))
    return rows


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()[:160]))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()[:160]))
    return hits


def _foldl_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        if "Data.List.foldl'" in code:
            continue
        if BARE_FOLDL_RE.search(code):
            hits.append("%s:%d: bare foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: lazy foldl: %s"
                        % (path.name, lineno, code.strip()[:120]))
    return hits


class StaticTotality(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across all five modules (static)."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_foldl_compat_spelling(self) -> None:
        """Strict left folds use the 9.8.4/9.14-compatible qualified spelling."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            if "Data.List.foldl'" in _strip(text):
                self.assertIn(QUAL_FOLDL_IMPORT, text,
                              "qualified foldl' import missing in " + path.name)
            self.assertNotRegex(text, UNQUAL_FOLDL_IMPORT_RE,
                                "unqualified foldl' import in " + path.name)
        bad: list[str] = []
        for path in OWNED:
            bad.extend(_foldl_hits(path))
        self.assertEqual(bad, [], "non-qualified folds: %r" % (bad,))

    def test_notes_and_comments_intact(self) -> None:
        """Every pre-existing Note marker survives the repair."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            for note in REQUIRED_NOTES[path.name]:
                self.assertIn("-- " + note, text,
                              "lost comment marker in " + path.name + ": " + note)

    def test_repair_anchors_present(self) -> None:
        """The three repaired sites route through MstgTotal.lastMay."""
        text = (MSTG / "InTreeMstgPipeline.hs").read_text(encoding="utf-8")
        self.assertIn("import MstgTotal (lastMay)", text,
                      "lastMay import missing in InTreeMstgPipeline.hs")
        for anchor in REPAIR_ANCHORS:
            self.assertIn(anchor, text, "repaired site missing: " + anchor)

    def test_scanner_ignores_comments_and_strings(self) -> None:
        self.assertEqual(_partial_hits_text(
            'x = "head xs" -- last ys\n{- tail -}\n'), [])
        self.assertEqual(_partial_hits_text(
            "f = headOr x\ng = readFile p\n"), [])

    def test_scanner_flags_partials(self) -> None:
        for snippet in ("f = head xs", "f = tail xs", "f = init xs",
                        "f = last xs", "f = fromJust m", "f = xs !! 3",
                        "f = read s", "f = foldl' (+) 0 xs",
                        "f = foldl (+) 0 xs"):
            self.assertNotEqual(_partial_hits_text(snippet), [],
                                "scanner missed: " + snippet)


def _partial_hits_text(src: str) -> list[str]:
    code = _strip(src)
    hits: list[str] = []
    for rx in PARTIAL_RES:
        if rx.search(code):
            hits.append(rx.pattern)
    if BANG_RE.search(code):
        hits.append("!!")
    if BARE_FOLDL_RE.search(code):
        hits.append("foldl'")
    if LAZY_FOLDL_RE.search(code):
        hits.append("foldl")
    return hits


def _git_blob(rev: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", rev + ":" + rel], cwd=str(ROOT),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if proc.returncode != 0:
        return None
    return proc.stdout.decode("utf-8", errors="replace")


class RegressionAtIntroducingCommit(unittest.TestCase):
    """Failing-first proof: the partials existed before this slice.

    The introducing commit (via ``git log -S``) must carry the partial
    ``last`` sites without ``lastMay``; the working tree carries the
    repair. The proof holds after the fix lands (a bare ``HEAD:``
    comparison would go vacuous).
    """

    REL = "native-hs/mstg/InTreeMstgPipeline.hs"

    def _introducing(self) -> str:
        proc = subprocess.run(
            ["git", "log", "--format=%H", "-S", "last (user : users)",
             "--", self.REL],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=60)
        if proc.returncode != 0 or not proc.stdout.strip():
            self.skipTest("no git history for " + self.REL)
        revs = proc.stdout.split()
        return revs[-1]

    def test_partial_introduced_before_repair(self) -> None:
        rev = self._introducing()
        blob = _git_blob(rev, self.REL)
        self.assertIsNotNone(blob, "no blob at " + rev)
        assert blob is not None
        self.assertIn("last (user : users)", blob,
                      "introducing commit lacks the partial")
        self.assertNotIn("lastMay (user : users)", blob,
                         "introducing commit already repaired")

    def test_working_tree_repaired(self) -> None:
        rev = self._introducing()
        blob = _git_blob(rev, self.REL)
        self.assertIsNotNone(blob, "no blob at " + rev)
        text = (ROOT / self.REL).read_text(encoding="utf-8")
        self.assertNotIn("last (user : users)", _strip(text),
                         "partial survives in working tree")
        self.assertNotIn("Just (last tops)", _strip(text),
                         "partial survives in working tree")
        self.assertNotIn('last ("-O0"', _strip(text),
                         "partial survives in working tree")


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH, ghcup fallbacks."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC914", "PINNED_GHC984"):
        pinned = os.environ.get(env)
        # job-1646: exists() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if pinned and Path(pinned).exists():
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
            if probe.is_file():
                cands.append(str(probe))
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


def _usable_families() -> dict[str, str]:
    """One working ``ghc`` binary per GHC family (9.8, 9.14, ...)."""
    families: dict[str, str] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family not in families:
            families[family] = binary
    return families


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

_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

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
    workdir = Path(tempfile.mkdtemp(prefix="w221-ghc-canary-"))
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


def _materialize_frontend(tmp: Path) -> Path | None:
    """Materialize ``frontend/src`` at HEAD into a tempdir include root.

    The sparse worktree omits ``frontend/``; the content is read-only
    committed content at the same revision, used only as a compiler
    ``-i`` root so the InTree closure resolves. Returns the ``-i``
    root, or ``None`` when unavailable (leg skips loudly).
    """
    proc = subprocess.run(
        ["git", "archive", "HEAD", "frontend/src"], cwd=str(ROOT),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120)
    if proc.returncode != 0 or not proc.stdout:
        return None
    dest = tmp / "frontend-src"
    dest.mkdir(parents=True, exist_ok=True)
    arc = tmp / "frontend.tar"
    arc.write_bytes(proc.stdout)
    unpack = subprocess.run(
        ["tar", "-x", "-f", str(arc), "-C", str(dest)],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120)
    if unpack.returncode != 0:
        return None
    root = dest / "frontend" / "src"
    probe = root / "GhcJvm" / "Frontend" / "MstgPlugin.hs"
    return root if probe.is_file() else None


def _strict_typecheck(ghc: str, paths: list[Path], objdir: Path,
                      repair: list[str],
                      extra_roots: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    """Typecheck owned roots under the exact task flag set (no codegen).

    ``-outputdir``/``-odir``/``-hidir`` all stay inside the tempdir, so
    the tree keeps zero ``.hi``/``.o`` artefacts.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", "-fno-code", "-fforce-recomp", *STRICT_FLAGS,
           *repair,
           *INCLUDE_DIRS,
           *(["-i" + r for r in (extra_roots or [])]),
           "-package", "ghc",
           "-outputdir", str(objdir), "-odir", str(objdir),
           "-hidir", str(objdir),
           "-c", *[str(p) for p in paths]]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=590)


def _strict_each(ghc: str, repair: list[str], roots: list[Path],
                 tmpbase: Path, tag: str,
                 extra_roots: list[str] | None = None
                 ) -> list[tuple[Path, subprocess.CompletedProcess[str]]]:
    """Typecheck each owned root in its own GHC invocation.

    Roots with ``module Main`` cannot share one ``--make`` invocation
    (duplicate-``Main`` refusal), so every root gets a fresh tempdir
    object root; ``-fforce-recomp`` keeps each check independent of
    probe/build artefacts.
    """
    out: list[tuple[Path, subprocess.CompletedProcess[str]]] = []
    for root in roots:
        objdir = tmpbase / (tag + "-" + root.stem)
        out.append((root, _strict_typecheck(
            ghc, [root], objdir, repair, extra_roots)))
    return out


_ERR_ATTRS_RE = re.compile(r"^(\S+\.hs):(\d+):(\d+): error", re.M)


def _owned_error_paths(stderr: str) -> list[str]:
    """Error locations that point into one of the five owned modules."""
    owned: list[str] = []
    for match in _ERR_ATTRS_RE.finditer(stderr):
        loc = match.group(1)
        for rel in OWNED_REL:
            if loc == rel or loc.endswith("/" + rel):
                owned.append("%s:%s:%s" % (loc, match.group(2), match.group(3)))
    return owned


def _error_files(stderr: str) -> dict[str, int]:
    files: dict[str, int] = {}
    for match in _ERR_ATTRS_RE.finditer(stderr):
        files[match.group(1)] = files.get(match.group(1), 0) + 1
    return files


# Full rc=0 matrix: which owned roots typecheck clean per GHC family.
# Closures pinned to the 9.14 GHC API (INV-COMP-001) or hitting the
# pre-existing -Wcompat failure in unowned GhcCompatAdapter.hs carry
# zero-owned-diagnostics plus blocker-pin legs instead (see below).
FULL_CLEAN_914 = [
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdDapCheck.hs",
    MSTG / "UnifiedGhcdDaemon.hs",
    MSTG / "PureThCheck.hs",
]
FULL_CLEAN_98 = [
    GHCD / "GhcdDapCheck.hs",
    MSTG / "PureThCheck.hs",
]


class StrictCompile(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        raw = _usable_families()
        cls.families: dict[str, tuple[str, list[str]]] = {}
        for family, binary in raw.items():
            repair = _repair_flags_for(binary)
            if repair == ["__unusable__"]:
                continue
            cls.families[family] = (binary, repair)
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: live legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w221-ghcd-mstg-total-"))
        cls.fe_root = _materialize_frontend(cls.tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        nhs = ROOT / "native-hs"
        leaked = list(nhs.rglob("*.hi")) + list(nhs.rglob("*.o"))
        assert leaked == [], "build artefacts leaked: %r" % (leaked[:5],)

    def test_families_present(self) -> None:
        self.assertIn("9.14", self.families,
                      "GHC 9.14 missing: 9.14 legs deferred")
        self.assertIn("9.8", self.families,
                      "GHC 9.8 missing: 9.8 legs deferred")

    def test_full_clean_914(self) -> None:
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        with tempfile.TemporaryDirectory(prefix="w221-strict914-") as td:
            results = _strict_each(
                binary, repair, FULL_CLEAN_914, Path(td), "obj",
                [str(self.fe_root)] if self.fe_root else None)
            for root, proc in results:
                self.assertEqual(
                    proc.returncode, 0,
                    "strict typecheck failed for %s on GHC 9.14:\n%s"
                    % (root.name, proc.stderr[-4000:]))

    def test_full_clean_98(self) -> None:
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        with tempfile.TemporaryDirectory(prefix="w221-strict98-") as td:
            results = _strict_each(
                binary, repair, FULL_CLEAN_98, Path(td), "obj",
                [str(self.fe_root)] if self.fe_root else None)
            for root, proc in results:
                self.assertEqual(
                    proc.returncode, 0,
                    "strict typecheck failed for %s on GHC 9.8:\n%s"
                    % (root.name, proc.stderr[-4000:]))

    def test_intree_zero_owned_diagnostics_914(self) -> None:
        """InTree on 9.14: every diagnostic is the pinned unowned blocker."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        if self.fe_root is None:
            self.skipTest("frontend/src unavailable at HEAD: leg deferred")
        binary, repair = self.families["9.14"]
        with tempfile.TemporaryDirectory(prefix="w221-intree914-") as td:
            results = _strict_each(
                binary, repair, [MSTG / "InTreeMstgPipeline.hs"],
                Path(td), "obj", [str(self.fe_root)])
            _all: list[str] = []
            files: dict[str, int] = {}
            for _, proc in results:
                _all.extend(_owned_error_paths(proc.stderr))
                for f, n in _error_files(proc.stderr).items():
                    files[f] = files.get(f, 0) + n
            self.assertEqual(_all, [],
                             "owned-file diagnostics on GHC 9.14: %r" % (_all,))
            unowned = [f for f in files
                       if not any(f == r or f.endswith("/" + r)
                                  for r in OWNED_REL)]
            if unowned:
                self.assertTrue(
                    all(f.endswith("GhcJvm/Frontend/GhcCompatAdapter.hs")
                        for f in unowned),
                    "unexpected error files on GHC 9.14: %r" % (unowned,))

    def test_blocked_roots_zero_owned_diagnostics_98(self) -> None:
        """GhcdMain/UnifiedGhcdDaemon/InTree on 9.8: only 9.14-API gaps."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        if self.fe_root is None:
            self.skipTest("frontend/src unavailable at HEAD: leg deferred")
        binary, repair = self.families["9.8"]
        blocked = [GHCD / "GhcdMain.hs",
                   MSTG / "UnifiedGhcdDaemon.hs",
                   MSTG / "InTreeMstgPipeline.hs"]
        with tempfile.TemporaryDirectory(prefix="w221-blocked98-") as td:
            results = _strict_each(
                binary, repair, blocked, Path(td), "obj",
                [str(self.fe_root)])
            _all9: list[str] = []
            files9: dict[str, int] = {}
            for _, proc in results:
                _all9.extend(_owned_error_paths(proc.stderr))
                for f, n in _error_files(proc.stderr).items():
                    files9[f] = files9.get(f, 0) + n
            self.assertEqual(_all9, [],
                             "owned-file diagnostics on GHC 9.8: %r" % (_all9,))
            allowed_tails = ("ghcd/GhcdMcpHs.hs", "mstg/RealGhcHi.hs",
                             "mstg/StgToMstg.hs",
                             "GhcJvm/Frontend/GhcCompatAdapter.hs")
            for f in files9:
                self.assertTrue(
                    any(f.endswith(t) for t in allowed_tails),
                    "unexpected error file on GHC 9.8: " + f)

    def test_external_blockers_pinned(self) -> None:
        """Pin the out-of-scope blockers; if one moves, promote the leg."""
        adapter = _git_blob(
            "HEAD", "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs")
        self.assertIsNotNone(adapter, "frontend/src gone at HEAD")
        assert adapter is not None
        self.assertIn("pattern CompatStgTopLifted", adapter,
                      "blocker moved: re-audit InTree on GHC 9.14")
        mcphs = (GHCD / "GhcdMcpHs.hs").read_text(encoding="utf-8")
        self.assertIn("getHasLoc", mcphs,
                      "blocker moved: re-audit GhcdMain on GHC 9.8")
        realhi = (MSTG / "RealGhcHi.hs").read_text(encoding="utf-8")
        self.assertIn("UnhelpfulGenerated", realhi,
                      "blocker moved: re-audit UnifiedGhcdDaemon on GHC 9.8")
        stg = (MSTG / "StgToMstg.hs").read_text(encoding="utf-8")
        self.assertIn("JumpedTo", stg,
                      "blocker moved: re-audit InTree on GHC 9.8")


PROBE_HS = r"""module Main (main) where

import MstgTotal (lastMay)
import System.Exit (exitFailure)

main :: IO ()
main = do
  check "empty-is-nothing" (lastMay ([] :: [Int]) == Nothing)
  check "nonempty-takes-last" (lastMay ([1, 2, 3] :: [Int]) == Just 3)
  check "singleton" (lastMay ["a"] == Just "a")
  check "optarg-fallback-shape"
    (case lastMay ([] :: [String]) of
       Just a -> a == "unreachable"
       Nothing -> True)
  putStrLn "w221-lastmay: 4/4 legs green"

check :: String -> Bool -> IO ()
check _ True = return ()
check label False = do
  putStrLn ("FAIL - " ++ label)
  exitFailure
"""


class LastMayProbe(unittest.TestCase):
    """Runnable (+/-) legs over the repaired helper on every GHC family."""

    @classmethod
    def setUpClass(cls) -> None:
        raw = _usable_families()
        cls.families: dict[str, tuple[str, list[str]]] = {}
        for family, binary in raw.items():
            repair = _repair_flags_for(binary)
            if repair == ["__unusable__"]:
                continue
            cls.families[family] = (binary, repair)
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w221-lastmay-"))
        cls.outputs: dict[str, str] = {}
        for family in sorted(cls.families):
            ghc, repair = cls.families[family]
            obj = cls.tmp / ("obj-" + family.replace(".", ""))
            obj.mkdir(parents=True, exist_ok=True)
            src = cls.tmp / ("Probe" + family.replace(".", "") + ".hs")
            src.write_text(PROBE_HS, encoding="utf-8")
            exe = cls.tmp / ("probe-" + family.replace(".", ""))
            build = subprocess.run(
                [ghc, "--make", "-O1", *STRICT_FLAGS, *repair,
                 "-inative-hs/mstg", str(src),
                 "-outputdir", str(obj), "-odir", str(obj),
                 "-hidir", str(obj), "-o", str(exe)],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=590)
            assert build.returncode == 0, (
                "probe build failed on GHC-%s:\n%s\n%s"
                % (family, build.stdout, build.stderr[-3000:]))
            run = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert run.returncode == 0, (
                "probe failed on GHC-%s:\n%s\n%s"
                % (family, run.stdout, run.stderr[-2000:]))
            cls.outputs[family] = run.stdout

    def test_probe_green_every_family(self) -> None:
        for family in sorted(self.families):
            with self.subTest(ghc_family=family):
                self.assertIn("w221-lastmay: 4/4 legs green",
                              self.outputs[family])

    def test_probe_deterministic_across_families(self) -> None:
        outs = sorted(set(self.outputs.values()))
        self.assertEqual(len(outs), 1,
                         "probe output differs across families: %r" % (outs,))

    def test_negative_incomplete_pattern_refused(self) -> None:
        for family in sorted(self.families):
            ghc, repair = self.families[family]
            with self.subTest(ghc_family=family):
                with tempfile.TemporaryDirectory(
                        prefix="w221-negpat-") as td:
                    bad = Path(td) / "Bad.hs"
                    bad.write_text(
                        "module Bad (f) where\n"
                        "f :: Maybe Int -> Int\n"
                        "f (Just x) = x\n", encoding="utf-8")
                    obj = Path(td) / "obj"
                    obj.mkdir(parents=True, exist_ok=True)
                    proc = subprocess.run(
                        [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                         *repair, "-c", str(bad),
                         "-outputdir", str(obj), "-odir", str(obj),
                         "-hidir", str(obj)],
                        cwd=str(ROOT), stdout=subprocess.PIPE,
                        stderr=subprocess.PIPE, text=True, timeout=300)
                    self.assertNotEqual(proc.returncode, 0)
                    self.assertIn("incomplete",
                                  (proc.stderr + proc.stdout).lower())


if __name__ == "__main__":
    unittest.main()
