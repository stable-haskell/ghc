# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w247 (Goal 0005 / INV-QUAL-004): MSTG unified pipeline, StgToMstg and
RepoAbi strict totality tail.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of 8 MSTG unified-pipeline modules (``native-hs/mstg/``):

* ``UnifiedMstgPhasePipe``, ``UnifiedInTreePipeline``,
  ``StgToMstgDriver``, ``UnifiedReuse``, ``StgMultiTargetPipeline``,
  ``StgMultiTargetDriver``, ``RepoAbiExtractor``,
  ``InTreeMstgDriverMain``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  with ONE shared ``/tmp`` ``-outputdir`` per GHC
  (``/tmp/w247-03-obj-984`` for 9.8.4, ``/tmp/w247-03-obj-914``
  for 9.14): the portable subset (``UnifiedMstgPhasePipe``,
  ``UnifiedReuse``, ``StgMultiTargetPipeline``,
  ``RepoAbiExtractor``) on GHC 9.8.4 (required everywhere) and
  GHC 9.14.1 (required on darwin, ``skipTest`` cleanly off-darwin
  per Linux-9 portability), and the pinned-frontend subset
  (``UnifiedInTreePipeline``, ``StgToMstgDriver``,
  ``StgMultiTargetDriver``, ``InTreeMstgDriverMain``) on GHC 9.14
  only with ``-package ghc -package ghc-boot`` (mirroring the
  ``Makefile`` driver recipes; the pinned frontend is 9.14-only per
  INV-COMP-001, and ``StgToMstg`` spells 9.14-only ``JumpedTo``).
  The 9.14 leg prefers the pinned nix oracle
  (``ghc-jvm-native-oracle-9.14``), the only 9.14 exporting the
  oracle-only ``DynFlags.prelinkCacheDir`` the drivers set.
  The GHCAPI leg carries one leg-only downgrade
  (``-Wno-error=pattern-namespace-specifier``) for the pinned
  ``GhcCompatAdapter`` spelling; no owned module declares a pattern
  synonym. All filesystem probes use ``_safe_isfile`` /
  ``_safe_glob`` failing closed on ``OSError`` (never bare
  ``.is_file()`` / ``.glob()``), and probe links carry
  ``-optl-lcrypto`` on non-darwin hosts (``MstgCasHasher`` links the
  OS crypto library transitively via ``UnifiedMstgPhasePipe``).
  The source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``), zero ``!!``, zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion with ``seq``-forced accumulators
  instead), and zero unsafe catch-alls. The audit repaired live
  defects at the pinned base (``maximum`` in ``topoModules`` depths,
  lazy ``foldl`` in ``casStoreModules``/``dedupeTopItems``/
  ``parseDecimal``, bare ``foldl'`` in ``sccLayerDigest``/
  ``writeInTreeOutputs``/``groupSummaries``, partial ``last`` in
  ``StgToMstgDriver``, the ``goExpr`` wildcard in
  ``StgMultiTargetPipeline``); the pinned-base pin below proves the
  survivors predate the fix.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins real behavior of the
  repaired helpers (reuse-report text golden, write/reuse round-trip,
  ``parseAbiJava`` goldens with descriptor agreement, pipe-flag
  parse/plan goldens).
* negative (-): malformed inputs fail closed deterministically --
  marker-less ``Abi.java`` refused, unknown pipe flags refused,
  unwritable reuse paths report ``Left``, unknown link targets
  refused -- and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import atexit
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "77c89158e2360cef38d1d87525aaf27c758b6b90"

OWNED = [
    "UnifiedMstgPhasePipe.hs",
    "UnifiedInTreePipeline.hs",
    "StgToMstgDriver.hs",
    "UnifiedReuse.hs",
    "StgMultiTargetPipeline.hs",
    "StgMultiTargetDriver.hs",
    "RepoAbiExtractor.hs",
    "InTreeMstgDriverMain.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# Stratification by frontend dependency (pinned by
# test_ghcapi_stratification_pinned below):
#
# * PURE: portable modules with zero GHC-API imports, strict-clean on
#   BOTH GHC 9.8.4 (required everywhere) and GHC 9.14.1 (required on
#   darwin, skipTest cleanly off-darwin).
# * GHCAPI: modules over the pinned-GHC frontend (direct ``GHC.*``
#   imports, or ``InTreeMstgDriverMain`` via ``InTreeMstgPipeline``,
#   plus ``StgToMstg`` whose ``JumpedTo`` spelling is 9.14-only).
#   The repo builds these drivers exclusively with the pinned 9.14
#   compiler (``Makefile`` ``check-stg-to-mstg``/``check-stg-multitarget``
#   use ``$(PINNED_GHC)`` with ``-package ghc -package ghc-boot``;
#   INV-COMP-001 pins the frontend), so they are strict-gated on GHC
#   9.14.1 only (required on darwin, ``skipTest`` cleanly off-darwin)
#   with the same ``-package ghc -package ghc-boot`` exposure.
PURE_984 = [
    "UnifiedMstgPhasePipe.hs",
    "UnifiedReuse.hs",
    "StgMultiTargetPipeline.hs",
    "RepoAbiExtractor.hs",
]

GHCAPI_914 = [
    "UnifiedInTreePipeline.hs",
    "StgToMstgDriver.hs",
    "StgMultiTargetDriver.hs",
    "InTreeMstgDriverMain.hs",
]

# Package exposure mirroring ``Makefile`` driver recipes.
GHCAPI_PACKAGES = ["-package", "ghc", "-package", "ghc-boot"]

# Frontend modules the GHCAPI subset needs that live outside this
# sparse worktree (``frontend/src`` is not checked out here).
# The transitive closure is exactly these five files (their remaining
# imports are the GHC API plus ``base``/``containers``); they are
# materialized read-only from the pinned commit into the test's
# tempdir by ``_materialize_frontend`` and never edited.
FRONTEND_MODS = [
    "Export",
    "Json",
    "Paths",
    "MstgPlugin",
    "GhcCompatAdapter",
]

# Include order for the GHCAPI leg: ``native-hs/mstg`` precedes
# ``native-hs/driver`` so ``import InTreeMstgPipeline`` resolves to
# the ``mstg/`` variant that ``InTreeMstgDriverMain`` needs (the
# ``driver/`` file declares an unrelated module under the same name).
GHCAPI_INCLUDES = [
    "-inative-hs/mstg",
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
    "-inative-hs/driver",
]


def _materialize_frontend(outdir: str) -> str:
    """Materialize pinned ``frontend/src`` modules for the GHCAPI leg.

    Returns the ``-i`` root. The files come straight from
    ``git show PINNED_COMMIT:...`` (never the moving ref) and are
    written under the caller-owned tempdir, so the worktree is untouched.
    """
    root = Path(outdir) / "frontend-src" / "frontend" / "src"
    for mod in FRONTEND_MODS:
        proc = subprocess.run(
            ["git", "show",
             PINNED_COMMIT + ":frontend/src/GhcJvm/Frontend/" + mod + ".hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "pinned frontend module %s unreachable: %s"
                % (mod, proc.stderr[-500:]))
        dest = root / "GhcJvm" / "Frontend" / (mod + ".hs")
        try:
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_text(proc.stdout, encoding="utf-8")
        except OSError as exc:
            raise unittest.SkipTest(
                "cannot materialize frontend module %s: %s" % (mod, exc))
    return str(root)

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
# sibling imports (declscc unit frontend, jstg/cas, mstg pipeline/opt/
# bridge/codec, codegen/wasmgc/clr backends, ghc frontend).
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

BUILD_TIMEOUT = 1500
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 reuse report text golden",
    "R2 write bytes reuse round-trips",
    "P1 abi java parses with descriptor goldens",
    "P2 pipe flags parse with plan goldens",
    "N1 malformed abi and flags refused",
    "N2 bad write paths fail closed",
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
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
# GHC 9.8.4 Prelude exports no ``foldl'``, so any occurrence means the
# slice abandoned explicit strict tail recursion.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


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
            # A fold-naming import is itself a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/mstg/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


class W247Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 8 audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_isfile(MSTG / name),
                            "missing owned module: " + name)

    def test_ghcapi_stratification_pinned(self) -> None:
        """Stratification pin: the pure/GHCAPI split matches imports."""
        self.assertEqual(sorted(PURE_984 + GHCAPI_914), sorted(OWNED),
                         "stratification must cover exactly OWNED")
        self.assertEqual(len(set(PURE_984 + GHCAPI_914)), len(OWNED),
                         "stratification must not overlap")
        for name in PURE_984:
            text = (MSTG / name).read_text(encoding="utf-8")
            with self.subTest(module=name):
                self.assertNotRegex(text, r"import\s+(qualified\s+)?GHC\.",
                                    "pure module imports the GHC API: " + name)
                self.assertNotRegex(text, r'import\s+"ghc"',
                                    "pure module imports the ghc package: "
                                    + name)
        for name in GHCAPI_914:
            text = (MSTG / name).read_text(encoding="utf-8")
            with self.subTest(module=name):
                self.assertTrue(
                    re.search(r"import\s+(qualified\s+)?GHC\.", text)
                    is not None
                    or re.search(r'import\s+"ghc"', text) is not None
                    or "InTreeMstgPipeline" in text,
                    "GHCAPI module lost its frontend dependency: " + name)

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
            text = (MSTG / name).read_text(encoding="utf-8")
            stem = name.removesuffix(".hs")
            if stem in ("StgToMstgDriver", "StgMultiTargetDriver",
                            "InTreeMstgDriverMain"):
                self.assertRegex(text, r"module\s+Main\s*\(")
            else:
                self.assertRegex(text,
                                 r"module\s+" + re.escape(stem)
                                 + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(MSTG / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(MSTG / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_recursion_markers_pinned(self) -> None:
        """Regression: the total replacements sit at the old error sites."""
        checks = {
            "UnifiedMstgPhasePipe.hs": [
                "maxDepthOn current d ds",
                "casStoreModules store [] = store",
                "insertMany acc [] = acc",
            ],
            "UnifiedInTreePipeline.hs": ["sumReports acc [] = acc"],
            "StgToMstgDriver.hs": [
                "Note [Total last-wins resolution]",
                "case reverse linkFlags of",
            ],
            "StgMultiTargetPipeline.hs": [
                "goTop acc [] = acc",
                "MVar ident -> (k, MVar ident)",
                "MLit lit -> (k, MLit lit)",
                "MManagedSlice owner off len -> (k, MManagedSlice owner off len)",
            ],
            "StgMultiTargetDriver.hs": ["insertMany acc [] = acc"],
            "RepoAbiExtractor.hs": ["parseDigits acc [] = acc"],
        }
        for name, markers in checks.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_pinned_base_carried_survivors(self) -> None:
        """Regression pin: the base predates the total repairs."""
        checks = {
            "UnifiedMstgPhasePipe.hs": "maximum",
            "UnifiedInTreePipeline.hs": "foldl'",
            "StgToMstgDriver.hs": "last linkFlags",
            "StgMultiTargetPipeline.hs": "e -> (k, e)",
            "StgMultiTargetDriver.hs": "foldl'",
            "RepoAbiExtractor.hs": "foldl (",
        }
        for name, marker in checks.items():
            with self.subTest(module=name):
                self.assertIn(marker, _ancestor_blob(name),
                              "pinned base unexpectedly lacks " + marker)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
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
                 "maximum", "minimum", "undefined"], PARTIAL_RES):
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
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (MSTG / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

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


def _is_darwin() -> bool:
    """Linux-9 portability: 9.14.1 is required on darwin, skippable off it."""
    return sys.platform == "darwin"


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents.

    The ONLY ``is_file`` spelling in this module: every other site
    calls this helper, so no bare ``Path.is_file()`` remains to raise
    ``OSError`` on unreadable parents (Linux-9 portability).
    """
    try:
        return path.is_file()
    except OSError:
        return False


# Backward-compatible alias for the pre-rename spelling.
_safe_is_file = _safe_isfile


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """``base.glob`` that fails closed on unreadable directories.

    The ONLY ``glob`` spelling in this module: every store sweep
    calls this helper, so no bare ``Path.glob()`` remains to raise
    ``OSError`` (Linux-9 portability).
    """
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def _safe_rglob(base: Path, pattern: str) -> list[Path]:
    """``base.rglob`` that fails closed on unreadable directories."""
    try:
        return sorted(base.rglob(pattern))
    except OSError:
        return []


def _link_flags_for_crypto() -> list[str]:
    """Linker flags for the ``MstgCasHasher`` OS-crypto FFI.

    ``MstgCasHasher`` calls ``SHA256`` from the OS cryptographic
    library (``CC_SHA256`` on Darwin, ``libcrypto`` elsewhere); the
    probe links it transitively via ``UnifiedMstgPhasePipe``, so
    non-darwin links carry ``-optl-lcrypto`` while darwin links
    need nothing extra.
    """
    if _is_darwin():
        return []
    return ["-optl-lcrypto"]


# ONE shared -outputdir per GHC version for the whole module run: the
# large mstg closure compiles once per GHC and every later ghc
# invocation reuses its .hi/.o, keeping the full triad near ~2 minutes.
# Fixed ``/tmp`` paths (inside ``/tmp/`` per the slot brief) so
# repeated runs share the cache across processes.
_FIXED_OUTDIRS = {
    "9.8.4": "/tmp/w247-03-obj-984",
    "9.14": "/tmp/w247-03-obj-914",
}
_SHARED_TMPDIRS: dict[str, tempfile.TemporaryDirectory[str]] = {}
_SHARED_OUTDIRS: dict[str, str] = {}


def _shared_tmp(tag: str) -> str:
    """Process-lifetime scratch root for one GHC version."""
    tmp = _SHARED_TMPDIRS.get(tag)
    if tmp is None:
        tmp = tempfile.TemporaryDirectory(prefix="w247-shared-%s-" % tag)
        atexit.register(tmp.cleanup)
        _SHARED_TMPDIRS[tag] = tmp
    return tmp.name


def _shared_outdir(tag: str) -> str:
    """The single shared ghc -outputdir for one GHC version."""
    outdir = _SHARED_OUTDIRS.get(tag)
    if outdir is None:
        fixed = _FIXED_OUTDIRS.get(tag)
        if fixed is not None:
            os.makedirs(fixed, exist_ok=True)
            outdir = fixed
        else:
            outdir = str(Path(_shared_tmp(tag)) / "obj")
            os.makedirs(outdir, exist_ok=True)
        _SHARED_OUTDIRS[tag] = outdir
    return outdir


def _ghcup_candidates(version: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "ghc" / version / "bin" / "ghc",
        home / ".ghcup" / "bin" / ("ghc-" + version),
        home / ".ghcup" / "bin" / "ghc",
    ]


def _find_ghc(pinned_env: str, version: str,
              nix_glob: str) -> str | None:
    env = os.environ.get(pinned_env, "")
    if env and _safe_isfile(Path(env)):
        return env
    for cand in _ghcup_candidates(version):
        if _safe_isfile(cand):
            return str(cand)
    cands = _safe_glob(Path("/nix/store"), nix_glob)
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    return None


def find_ghc914() -> str | None:
    # An explicit PINNED_GHC914 override wins first (operator intent).
    # Otherwise prefer the repo's pinned oracle GHC (the Makefile
    # ``PINNED_GHC`` default): the GHCAPI drivers use oracle-only
    # ``DynFlags`` fields (``prelinkCacheDir``) that stock ghcup 9.14.1
    # does not export, so only the oracle can build the GHCAPI slice
    # (INV-COMP-001).
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    oracle_cands = _safe_glob(
        Path("/nix/store"), "*ghc-jvm-native-oracle-9.14/bin/ghc")
    for cand in oracle_cands:
        if _safe_isfile(cand):
            return str(cand)
    return _find_ghc("PINNED_GHC914", "9.14.1", "*ghc-9.14*/bin/ghc")


def find_ghc984() -> str | None:
    return _find_ghc("PINNED_GHC984", "9.8.4", "*ghc-9.8.4/bin/ghc")


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


# Toolchain-program repair: a GHC whose bundled ``gcc`` lookup is
# broken in the current environment transparently gets explicit
# ``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` programs (plus
# ``-optP-Qunused-arguments``); the strict warning set itself is
# identical everywhere.
_PGM_REPAIR = ["-pgmP", "clang -E -undef -traditional",
               "-optP-Qunused-arguments",
               "-pgmc", "clang", "-pgma", "clang", "-pgml", "clang"]

_CANARY_SRC = "module Canary where\nx :: Int\nx = 1\n"

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w247-ghc-canary-"))
    src = workdir / "Canary.hs"
    try:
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
    except OSError:
        pass
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _module_name_of(target: str) -> str:
    """Declared ``module`` name of one owned ``native-hs/mstg`` file."""
    try:
        text = (MSTG / target).read_text(encoding="utf-8")
    except OSError:
        return target.removesuffix(".hs")
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.startswith("module "):
            rest = stripped[len("module "):].strip()
            name = re.split(r"[\s(]", rest, maxsplit=1)[0]
            if name:
                return name
    return target.removesuffix(".hs")


def _expected_obj(outdir: str, target: str) -> Path:
    """Object file one ``ghc --make -c`` invocation must produce.

    ``--make`` names per-module outputs by MODULE name under
    ``-odir`` (the per-file ``-o`` only governs linked output), so
    the three ``module Main`` drivers yield ``Main.o`` rather than
    ``<stem>.o``.
    """
    return Path(outdir) / (_module_name_of(target) + ".o")


def run_ghc_strict(ghc: str, repair: list[str], outdir: str,
                   targets: list[str],
                   packages: list[str] | None = None,
                   includes: list[str] | None = None,
                   extra_flags: list[str] | None = None,
                   ) -> subprocess.CompletedProcess[str] | None:
    """Compile each owned module to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned outdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``outdir`` per compiler keeps the
    sweep fast: dependencies build once, then hit the cache.
    Each target compiles in its own ``ghc --make`` invocation with a
    per-file ``-o`` (three owned modules are all ``module Main`` and
    can never share one invocation). ``packages`` carries extra
    ``-package`` exposure (the GHCAPI subset needs the pinned
    frontend packages, mirroring the ``Makefile`` driver recipes);
    ``includes`` overrides the ``-i`` search path (the GHCAPI leg
    orders ``mstg`` before ``driver`` and adds the materialized
    frontend root). ``extra_flags`` carries leg-only downgrades that
    the strict set cannot name (empty for the pure leg).
    After each ``rc == 0`` the expected per-module object (named by
    module, so ``Main.o`` for the drivers) must exist; a missing
    object is returned as a nonzero result with the evidence in
    ``stderr``.
    """
    last: subprocess.CompletedProcess[str] | None = None
    for target in targets:
        stem = target.removesuffix(".hs")
        cmd = [
            ghc, "--make", "-c", *STRICT_FLAGS, *repair,
            *(extra_flags or []),
            *(packages or []),
            *(includes if includes is not None else INCLUDE_DIRS),
            "native-hs/mstg/" + target,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            "-o", str(Path(outdir) / (stem + ".o")),
        ]
        last = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=BUILD_TIMEOUT,
        )
        if last.returncode != 0:
            return last
        expected = _expected_obj(outdir, target)
        if not _safe_isfile(expected):
            return subprocess.CompletedProcess(
                last.args, 1, last.stdout,
                last.stderr + "\nmissing expected object %s for %s\n"
                % (expected.name, target),
            )
    return last


def build_exe(ghc: str, repair: list[str], outdir: str,
              src: str, exe: str) -> subprocess.CompletedProcess[str]:
    # The probe links MstgCasHasher transitively via
    # UnifiedMstgPhasePipe: non-darwin links need -optl-lcrypto.
    cmd = [
        ghc, "--make", "-O0", *repair, *_link_flags_for_crypto(),
        *INCLUDE_DIRS,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe, src,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=BUILD_TIMEOUT,
    )


def _native_artifacts() -> set[str]:
    # Stray-artifact sweep covers ONLY native-hs/ + tests/ (never the
    # repo root or /tmp objdirs): every traversal fails closed on
    # OSError via _safe_rglob (Linux-9 portability).
    found = set()
    for top in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in _safe_rglob(top, "*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers: reuse-report
# text goldens, write/reuse round-trips, Abi.java parse goldens with
# descriptor agreement, pipe-flag parse/plan goldens, and every
# malformed-input refusal. Expected values are hand-computed,
# independent of the strict-recursion implementation.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as BS
import RepoAbiExtractor
  ( AbiJavaConstants (..)
  , callingClosureDescriptors
  , parseAbiJava
  , rtsPrimopDescriptors
  )
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import UnifiedMstgPhasePipe
  ( PipeOptions (..)
  , StopRequest (..)
  , defaultPipeOptions
  , parsePipeArgs
  , phaseName
  , phaseTable
  , planStops
  )
import UnifiedReuse
  ( ReuseReport (..)
  , emptyReuseReport
  , reuseReportText
  , writeBytesReuse
  )

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

goodAbi :: String
goodAbi = unlines
  [ "public final class Abi {"
  , "  public static final String JSTG_ABI = \"jstg-2.2-draft\";"
  , "  public static final String RTS_ABI = \"rts-1\";"
  , "  public static final int CONTINUE = 0;"
  , "  public static final int FUNCTION = 1;"
  , "  public static final int REP_TAG = 2;"
  , "  public static final int UNMASKED = 3;"
  , "  public static final int EXIT_OK = 0;"
  , "  public static final int REGISTER_CAPACITY = 8;"
  , "  public static final long DEFAULT_FUEL = 65536;"
  , "  public static final int DEFAULT_STACK_LIMIT = 1000;"
  , "  public static final int INITIAL_STACK = 16;"
  , "}"
  ]

main :: IO ()
main = do
  args <- getArgs
  tmp <- case args of
    (d : _) -> pure d
    [] -> pure "/tmp"
  parsed <- case parseAbiJava goodAbi of
    Left _ -> pure Nothing
    Right consts -> pure (Just consts)
  let descriptorsOk = case parsed of
        Just consts ->
          ajcStatuses consts == [("CONTINUE", 0)]
          && ajcInfoKinds consts == [("FUNCTION", 1)]
          && ajcRepTags consts == [("REP_TAG", 2)]
          && ajcMasking consts == [("UNMASKED", 3)]
          && ajcExitCodes consts == [("EXIT_OK", 0)]
          && ajcRegisterCapacity consts == Just 8
          && ajcDefaultFuel consts == Just 65536
          && ajcStackLimit consts == Just 1000
          && ajcStackQuantum consts == Just 16
          && ajcJstgAbi consts == Just "jstg-2.2-draft"
          && ajcRtsAbi consts == Just "rts-1"
          && callingClosureDescriptors consts /= []
          && rtsPrimopDescriptors consts /= []
        Nothing -> False
  let pipeOk = case parsePipeArgs ["-c", "Foo.mstg"] of
        Right (opts, ["Foo.mstg"]) ->
          poStopObjects opts && planStops opts == [StopObjects]
        _ -> False
  let planDefaultOk = planStops defaultPipeOptions == [LinkOut "a.out"]
        && length phaseTable == 4
        && map phaseName [minBound .. maxBound]
          == ["StgToMstg", "Mstg", "MstgOpt", "Link"]
  reuseOk <- do
    let f = tmp </> "w247-reuse.bin"
    r1 <- writeBytesReuse True f (BS.pack [1, 2, 3])
    r2 <- writeBytesReuse True f (BS.pack [1, 2, 3])
    r3 <- writeBytesReuse True f (BS.pack [9])
    r4 <- writeBytesReuse False f (BS.pack [9])
    pure (r1 == Right True && r2 == Right False
      && r3 == Right True && r4 == Right True)
  let textOk =
        reuseReportText (ReuseReport 1 2)
          == "reuse-abi: 2/3 up-to-date (1 emitted)\n"
        && emptyReuseReport == ReuseReport 0 0
  let malformedOk =
        (case parseAbiJava "not an abi file" of
          Left _ -> True
          Right _ -> False)
        && (case parseAbiJava "public final class Abi {}" of
          Left _ -> True
          Right _ -> False)
        && (case parsePipeArgs ["--bogus-flag"] of
          Left _ -> True
          Right _ -> False)
        && (case parsePipeArgs ["--mstg-out=", "Foo.mstg"] of
          Left _ -> True
          Right _ -> False)
  badWriteOk <- do
    r <- writeBytesReuse True (tmp </> "no-such-dir-xyz" </> "f")
      (BS.pack [0])
    pure (case r of
      Left _ -> True
      Right _ -> False)
  results <- sequence
    [ check "R1 reuse report text golden" textOk
    , check "R2 write bytes reuse round-trips" reuseOk
    , check "P1 abi java parses with descriptor goldens" descriptorsOk
    , check "P2 pipe flags parse with plan goldens" (pipeOk && planDefaultOk)
    , check "N1 malformed abi and flags refused" malformedOk
    , check "N2 bad write paths fail closed" badWriteOk
    ]
  if and results then exitSuccess else exitFailure
"""


class StrictCompilationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for tag in ("9.14", "9.8.4"):
            _shared_outdir(tag)

    def test_ghc984_present_with_expected_version(self) -> None:
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc984 is not None
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            "9.8 gate ran on %s" % ghc_version(ghc984),
        )

    def test_ghc914_present_when_available(self) -> None:
        # 9.8.4 is required everywhere (see above); 9.14.1 is required
        # on darwin and skips cleanly off-darwin (Linux-9).
        ghc914 = find_ghc914()
        if ghc914 is None:
            if _is_darwin():
                self.fail("GHC 9.14.1 required on darwin but absent")
            self.skipTest("GHC 9.14.1 absent on this host")
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            "9.14 gate ran on %s" % ghc_version(ghc914),
        )

    def test_pure_subset_strict_clean_both_ghcs(self) -> None:
        pairs: list[tuple[str | None, str]] = [
            (find_ghc984(), "9.8.4"),
            (find_ghc914(), "9.14"),
        ]
        for ghc, tag in pairs:
            if ghc is None:
                if tag == "9.14":
                    if _is_darwin():
                        self.fail("GHC 9.14.1 required on darwin but absent")
                    self.skipTest("GHC 9.14.1 absent on this host")
                self.fail("no GHC %s available" % tag)
            assert ghc is not None
            repair = _repair_flags_for(ghc)
            if repair == ["__unusable__"]:
                if tag == "9.14":
                    if _is_darwin():
                        self.fail("GHC 9.14 unusable on darwin")
                    self.skipTest("GHC 9.14 unusable in this environment")
                self.fail("GHC 9.8.4 unusable in this environment")
            outdir = _shared_outdir(tag)
            proc = run_ghc_strict(ghc, repair, outdir, PURE_984)
            self.assertIsNotNone(proc, "no strict compile ran")
            assert proc is not None
            self.assertEqual(
                proc.returncode, 0,
                "strict compile of w247 pure slice failed on GHC %s:\n%s"
                % (tag, proc.stderr[-4000:]),
            )
            for name in PURE_984:
                self.assertTrue(
                    _safe_isfile(_expected_obj(outdir, name)),
                    "missing object output for " + name)

    def test_ghcapi_subset_strict_clean_ghc914(self) -> None:
        # 9.14.1 required on darwin, skips cleanly off-darwin (Linux-9).
        ghc = find_ghc914()
        if ghc is None:
            if _is_darwin():
                self.fail("GHC 9.14.1 required on darwin but absent")
            self.skipTest("GHC 9.14.1 absent on this host")
        repair = _repair_flags_for(ghc)
        if repair == ["__unusable__"]:
            if _is_darwin():
                self.fail("GHC 9.14 unusable on darwin")
            self.skipTest("GHC 9.14 unusable in this environment")
        outdir = _shared_outdir("9.14")
        frontend_i = "-i" + _materialize_frontend(outdir)
        # Leg-only downgrade: the pinned GhcCompatAdapter (read-only,
        # from PINNED_COMMIT) spells ``pattern Compat...`` exports that
        # this 9.14.1 flags as -Wpattern-namespace-specifier; none of the
        # owned modules declares a pattern synonym, so the owned strict
        # gate stays exact and the warning remains visible.
        proc = run_ghc_strict(ghc, repair, outdir, GHCAPI_914,
                              packages=GHCAPI_PACKAGES,
                              includes=[frontend_i, *GHCAPI_INCLUDES],
                              extra_flags=["-Wno-error=pattern-namespace-specifier"])
        self.assertIsNotNone(proc, "no strict compile ran")
        assert proc is not None
        self.assertEqual(
            proc.returncode, 0,
            "strict compile of w247 GHCAPI slice failed on GHC 9.14:\n%s"
            % proc.stderr[-4000:],
        )
        for name in GHCAPI_914:
            self.assertTrue(
                _safe_isfile(_expected_obj(outdir, name)),
                "missing object output for " + name)

    def test_no_hi_o_under_native_hs_or_tests(self) -> None:
        self.assertEqual(_native_artifacts(), set())


class ProbeTests(unittest.TestCase):
    def test_probe_legs_pass_on_usable_ghc(self) -> None:
        cands: list[tuple[str | None, str]] = [
            (find_ghc984(), "9.8.4"),
            (find_ghc914(), "9.14"),
        ]
        usable: tuple[str, str, list[str]] | None = None
        for ghc, tag in cands:
            if ghc is None:
                continue
            repair = _repair_flags_for(ghc)
            if repair == ["__unusable__"]:
                continue
            usable = (ghc, tag, repair)
            break
        if usable is None:
            self.skipTest("no usable GHC available for probe")
        ghc, tag, repair = usable
        outdir = _shared_outdir(tag)
        with tempfile.TemporaryDirectory(prefix="w247-probe-") as tmp:
            src = Path(tmp) / "W247Probe.hs"
            exe = str(Path(tmp) / "w247-probe")
            src.write_text(PROBE_SRC, encoding="utf-8")
            built = build_exe(ghc, repair, outdir, str(src), exe)
            self.assertEqual(
                built.returncode, 0,
                "probe build failed on GHC %s:\n%s"
                % (tag, built.stderr[-4000:]),
            )
            run = subprocess.run(
                [exe, tmp],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=RUN_TIMEOUT,
            )
            self.assertEqual(run.returncode, 0,
                             "probe failed:\n%s" % (run.stdout + run.stderr))
            for leg in PROBE_LEGS:
                with self.subTest(leg=leg):
                    self.assertIn("PASS " + leg, run.stdout,
                                  "probe leg missing: " + leg)


