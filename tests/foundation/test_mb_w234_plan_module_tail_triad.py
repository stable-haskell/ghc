# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 234 module-tail totality audit (Goal 0005).

Owned scope (exactly these five files, nothing else)::

    native-hs/plan/ModuleTailLower.hs
    native-hs/plan/ModuleTailLowerCheck.hs
    native-hs/plan/ModuleTailVsVectorCheck.hs
    native-hs/plan/ModuleTerminalForwardCheck.hs
    native-hs/plan/ModuleStmSeqCheck.hs
    tests/foundation/test_mb_w234_plan_module_tail_triad.py (this file)

Audit contract (INV-QUAL-004): zero partial calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``), zero lazy or
qualified ``Data.List.foldl'``, and zero inexhaustive uni-patterns
across all five owned modules under::

    -Wall -Werror -Wcompat -Wincomplete-uni-patterns
    -Wincomplete-record-updates -Widentities -Wredundant-constraints

on both GHC 9.8.4 and GHC 9.14. The pre-fix tree (pinned ancestor
``2a595c876``, never HEAD, which moves when this slice lands)
carried seven partial sites: ``tail testImports``,
``tail testStatics``, ``head testStatics``, three ``!!`` index
sites and two inexhaustive ``let [..] = methods`` bindings in
``ModuleTailLowerCheck``, plus one ``init (fmCode method)`` site in
``ModuleTerminalForwardCheck``. The fix replaces them with total
equivalents (``drop 1``, ``duplicateFirstStatic``,
``itemAt``/``appendRenamedGroup``/``appendGroupAt``,
exhaustive ``case`` on the five methods, ``dropLastOp``) with
identical values on every previously admitted input; out-of-range
indices now leave the document unchanged so the whole-document
inventory gate refuses for a real reason instead of crashing.

* regression: the static legs fail on the pinned ancestor (partial
  tokens present there) and pass on the working tree (tokens gone,
  total helpers present); the live legs re-run the four real
  ``*Check`` executables, whose refusal rows execute every fixed
  site, and require the same pass markers with byte-identical
  behavior on both GHC families.
* positive (+): every owned module compiles strict-clean to object
  code on both GHC families; the linked ``*Check`` executables exit
  0 with their pass markers; total helpers are pinned on exact
  boundary inputs (empty/duplicate/missing tables, out-of-range
  indices).
* negative (-): malformed inputs fail closed deterministically --
  truncated/permuted/duplicated tables refuse at the producer, the
  tampered join refuses, and zero ``.hi``/``.o`` artifacts or linked
  executables remain under ``native-hs/``.

Live legs compile and link with the strict set, with
``-outputdir``/``-hidir``/``-odir``/``-o`` and all fixtures inside
a ``tempfile.TemporaryDirectory`` (fixtures are extracted from git,
so sparse and full checkouts both work), then run each executable
and require its marker.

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
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "ModuleTailLower.hs",
    "ModuleTailLowerCheck.hs",
    "ModuleTailVsVectorCheck.hs",
    "ModuleTerminalForwardCheck.hs",
    "ModuleStmSeqCheck.hs",
]

OWNED_NAMES = {
    "ModuleTailLower.hs": "ModuleTailLower",
    "ModuleTailLowerCheck.hs": "Main",
    "ModuleTailVsVectorCheck.hs": "Main",
    "ModuleTerminalForwardCheck.hs": "Main",
    "ModuleStmSeqCheck.hs": "Main",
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

# Pre-fix ancestor pinning the exact partial defect. This is an
# explicit SHA, never HEAD: HEAD moves when this slice lands, while
# the regression leg must keep failing on the pre-fix tree.
PREFACE_ANCESTOR = "2a595c876"

# Every native-hs library root the owned modules may import from.
# Only directories present in the checkout are passed (sparse slots
# materialize just the import closure; full checkouts pass all).
_INCLUDE_CANDIDATES = [
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/driver",
    "native-hs/frontend-tools",
    "native-hs/ghcd",
    "native-hs/jstg",
    "native-hs/llvm",
    "native-hs/mstg",
    "native-hs/native-cli",
    "native-hs/plan",
    "native-hs/wasmgc",
]
INCLUDE_DIRS = ["-i" + d for d in _INCLUDE_CANDIDATES if (ROOT / d).is_dir()]

BUILD_TIMEOUT = 900
LINK_TIMEOUT = 2400
RUN_TIMEOUT = 300

FIXTURE_PATH = "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
VECTOR_DIR = "tests/e2e/fixtures-finished-method/hello-tail-methods"

# (check module stem, argv tail, must appear on stdout)
CHECK_RUNS = [
    ("ModuleTailLowerCheck", ["{fixture}"], "ModuleTailLowerCheck: focused checks passed"),
    ("ModuleTailVsVectorCheck", ["{fixture}", "{vectors}"],
     "ModuleTailVsVectorCheck: producer-vs-vector acceptance passed"),
    ("ModuleTerminalForwardCheck", [], "ModuleTerminalForwardCheck: focused checks passed"),
    ("ModuleStmSeqCheck", [], "ModuleStmSeqCheck: focused checks passed"),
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
    re.compile(r"(?<![\w'.])reads(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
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
            # Total Data.List imports (sort/findIndex/...) are
            # fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _ancestor_text(name: str) -> str:
    """The pre-fix ancestor blob of one owned module (never HEAD)."""
    proc = subprocess.run(
        ["git", "show", "%s:native-hs/plan/%s" % (PREFACE_ANCESTOR, name)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120)
    assert proc.returncode == 0, (
        "cannot read pre-fix ancestor %s for %s:\n%s"
        % (PREFACE_ANCESTOR, name, (proc.stderr or "")[-2000:]))
    return proc.stdout


# Every partial token the pre-fix ancestor carried, per owned file.
# The regression leg requires each marker in the ancestor blob (the
# defect existed) while the working-tree legs require none (it is
# fixed). ``ModuleTailLower``, ``ModuleTailVsVectorCheck`` and
# ``ModuleStmSeqCheck`` were already total and pin no markers.
# ``ModuleTailVsVectorCheck`` additionally gains nine explicit
# ``expectedOpKeys`` equations (``FCheckCast``, ``FArrayLoadInt``,
# ``FArrayStoreByte``, the three guest-array allocators,
# ``FInvokeDynamic``, ``FImportDynamic``, ``FLReturn``) closing its
# ``FinishedOp`` case, plus two ``_ctx`` unused-match fixes; the
# ``ModuleScaffold`` closure it links drags two transitive
# dependencies with ``toInteger``-on-``Integer`` identity calls
# (``ModuleProduce`` x5, ``ModuleRefCaseLower`` x3), repaired
# mechanically in the same commit (identical values; the live
# strict-link legs are their regression triad: they fail before and
# pass after).
ANCESTOR_PARTIAL_MARKERS = {
    "ModuleTailLowerCheck.hs": [
        "tail testImports",
        "tail testStatics",
        "head testStatics",
        "astItems doc !! i",
        "astItems doc !! 4",
        "astItems doc !! 6",
        "let [m2, m1, mm, m4, mc] = methods",
        "let [m2, m1, _, m4, _] = methods",
    ],
    "ModuleTerminalForwardCheck.hs": [
        "init (fmCode method)",
    ],
}


class MbW234Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All five audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((PLAN / name).is_file(), "missing owned module: " + name)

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
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_ancestor_pins_partial_defect(self) -> None:
        """Regression: the pre-fix ancestor carries the partial sites.

        Each marker below is present at ``2a595c876`` (the defect
        existed exactly there) and absent from the working tree (the
        companion legs enforce absence). ``2a595c876`` is pinned, not
        HEAD, so the leg keeps failing on the pre-fix tree after this
        slice lands.
        """
        for name, markers in ANCESTOR_PARTIAL_MARKERS.items():
            blob = _ancestor_text(name)
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, blob,
                                  "ancestor lost its defect marker in " + name)

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial calls in the working tree."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero lazy/qualified-fold tokens."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ModuleTailLowerCheck.hs": [
                "itemAt :: Int -> AstDoc -> Maybe AstItem",
                "appendRenamedGroup :: String -> String -> Bool -> Int -> AstDoc -> AstDoc",
                "duplicateFirstStatic :: [LM.Identity] -> [LM.Identity]",
                "appendGroupAt i doc = case itemAt i doc of",
                "drop 1 testImports",
                "drop 1 testStatics",
                "duplicateFirstStatic testStatics",
                "case methods of",
            ],
            "ModuleTerminalForwardCheck.hs": [
                "dropLastOp :: [FinishedOp] -> [FinishedOp]",
                "dropLastOp ops = take (length ops - 1) ops",
                "dropLastOp (fmCode method)",
            ],
            "ModuleTailVsVectorCheck.hs": [
                'FCheckCast _ -> ["class", "op"]',
                'FArrayLoadInt -> ["op"]',
                'FArrayStoreByte -> ["op"]',
                'FNewWordArray _ -> ["count", "op"]',
                'FNewRefArray _ -> ["count", "op"]',
                'FNewByteArray _ -> ["count", "op"]',
                'FInvokeDynamic _ _ _ -> ["bootstrap", "descriptor", "name", "op"]',
                'FImportDynamic _ _ _ _ _ -> ["arity", "descriptor", "module", "op", "symbol", "unit"]',
                'FLReturn -> ["op"]',
                "expectObj _ctx (JObj kvs)",
                "expectArr _ctx (JArr vs)",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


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
    workdir = Path(tempfile.mkdtemp(prefix="w234-ghc-canary-"))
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
               *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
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


def _extract_fixtures(dest: Path) -> tuple[Path, Path]:
    """Extract the hello fixture and tail vectors from git into dest.

    ``git show``/``git ls-tree`` work in sparse and full checkouts
    alike, so the live legs never depend on the sparse scope.
    """
    wanted = [FIXTURE_PATH] + [
        line for line in subprocess.run(
            ["git", "ls-tree", "-r", "HEAD", "--name-only", "--", VECTOR_DIR],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=120).stdout.splitlines()
        if line.endswith(".json")]
    assert FIXTURE_PATH in wanted, "hello fixture not tracked"
    assert len([w for w in wanted if w.startswith(VECTOR_DIR + "/")]) == 5, (
        "expected five tail vectors, got: %r" % (wanted,))
    for tracked in wanted:
        proc = subprocess.run(["git", "show", "HEAD:" + tracked],
                              cwd=str(ROOT), capture_output=True, text=True,
                              timeout=120)
        assert proc.returncode == 0, "cannot extract " + tracked
        out = dest / Path(tracked).name if tracked == FIXTURE_PATH else \
            dest / VECTOR_DIR / Path(tracked).name
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(proc.stdout, encoding="utf-8")
    return dest / Path(FIXTURE_PATH).name, dest / VECTOR_DIR


class MbW234Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w234-plan-module-tail-total-"))
        cls.before = _native_artifacts()
        cls.fixture, cls.vectors = _extract_fixtures(cls.tmp / "fixtures")
        cls.check_out: dict[str, dict[str, str]] = {}
        cls.check_rc: dict[str, dict[str, int]] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            famdir = cls.tmp / ("fam-" + family.replace(".", ""))
            famdir.mkdir(parents=True, exist_ok=True)
            objdir = famdir / "obj"
            cls.check_out[family] = {}
            cls.check_rc[family] = {}
            for stem, argv_tmpl, _ in CHECK_RUNS:
                argv = [a.format(fixture=str(cls.fixture),
                                 vectors=str(cls.vectors))
                        for a in argv_tmpl]
                exe = famdir / (stem.lower().replace("_", "-") + "-check")
                link = [binary, "--make", *STRICT_FLAGS, *repair,
                        *INCLUDE_DIRS, "native-hs/plan/" + stem + ".hs",
                        "-outputdir", str(objdir),
                        "-hidir", str(objdir),
                        "-odir", str(objdir),
                        "-o", str(exe)]
                built = subprocess.run(link, cwd=str(ROOT),
                                       capture_output=True, text=True,
                                       timeout=LINK_TIMEOUT)
                assert built.returncode == 0, (
                    "check link strict-clean failed for %s GHC-%s:\n%s"
                    % (stem, family, (built.stderr or "")[-4000:]))
                run = subprocess.run([str(exe), *argv], cwd=str(ROOT),
                                     capture_output=True, text=True,
                                     timeout=RUN_TIMEOUT)
                cls.check_out[family][stem] = run.stdout or ""
                cls.check_rc[family][stem] = run.returncode

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all five modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        # The setUpClass link already built this closure strict-clean
        # in the family objdir; recompile there so --make verifies
        # freshness and every object output still exists.
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "fam-98" / "obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all five modules compile strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "fam-914" / "obj", "GHC-9.14")

    def test_checks_green_both_ghcs(self) -> None:
        """Regression/positive/negative: the real checks pass both GHCs.

        Each linked ``*Check`` executable runs its full table over the
        real producer, executing every fixed totality site (the
        ``drop``/``itemAt``/``duplicateFirstStatic``/``dropLastOp``
        refusal and tamper rows) with byte-identical pass markers.
        """
        for family in ("9.8", "9.14"):
            for stem, _, marker in CHECK_RUNS:
                with self.subTest(ghc_family=family, check=stem):
                    self.assertIn(marker, self.check_out[family][stem])
                    self.assertNotIn("FAIL ", self.check_out[family][stem])

    def test_checks_exit_zero_both_ghcs(self) -> None:
        """All four checks exit 0 on both GHC families."""
        for family in ("9.8", "9.14"):
            for stem, _, _ in CHECK_RUNS:
                with self.subTest(ghc_family=family, check=stem):
                    self.assertEqual(self.check_rc[family][stem], 0,
                                     "nonzero exit for %s GHC-%s" % (stem, family))

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
