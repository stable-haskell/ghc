#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 228 triad: strict totality + GHC 9.8.4/9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037) / INV-QUAL-004.

Defect (fixed in this slice, owned ``native-hs/mstg/`` files only):

* five modules folded with the banned bare ``foldl`` idiom behind
  ``import qualified Data.List (foldl')`` / ``Data.List.foldl'``
  (``MstgCodec`` x2, ``MstgLint`` x2, ``MstgOpt`` x3,
  ``UnifiedMstgDriverMain`` x2), and ``MstgOptGeneral`` additionally
  folded with 33 lazy ``foldl`` sites (INV-QUAL-004: lazy accumulation
  and the bare qualified spelling are both banned by this wave's
  contract). No partial ``head``/``tail``/``init``/``last``/
  ``fromJust``/``!!``/``read`` calls existed in code (comments and
  string literals excluded); the audit pins that too.

Fix (owned files only, exact runtime behaviour preserved):

* every banned site now uses the total per-file ``strictLeft``
  strict left fold (identical values to the strict list fold on every
  input; the accumulator is forced at each step so no thunks
  accumulate); the ``Data.List (foldl')`` imports are gone. The two
  fully-qualified strict container folds (``Map.foldlWithKey'``,
  ``BS.foldl'``) are retained and pinned. Comments/``Note`` blocks are
  preserved (one ``Note`` parenthetical now names ``strictLeft``).

Triad layout (INV-QUAL-007):

* regression: the HEAD (pre-fix) blobs of the five repaired files
  still carry the banned spellings (the detector has teeth), the
  working tree carries zero banned tokens across all eleven owned
  files, and the ``strictLeft`` repair anchors (definition + exact
  call-site counts) are present;
* positive (+): ``strictLeft`` helper shapes, retained
  ``Map.foldlWithKey'``/``BS.foldl'`` call sites, required ``Note``
  blocks, and a runnable 9-leg probe per GHC family exercising the
  repaired folds end to end (binary round-trip incl. a 100-bit
  constructor tag through the ``strictLeft`` magnitude fold,
  deterministic magic prefix, ``\\u``-escape text round-trip through
  the ``strictLeft`` hex fold; identical output across families);
* negative (-): corrupt inputs refused at runtime (truncated frame,
  overlong ULEB128, bad ``\\u`` escape, lone surrogate), the detector
  still refuses bare-``foldl'``/lazy-``foldl``/partial/``!!`` fixtures
  and accepts the total spellings, and incomplete patterns are still
  refused under the strict flags.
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
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    "InTreeMstgDriverMain.hs",
    "MstgAst.hs",
    "MstgBackendBridgeCheck.hs",
    "MstgBridge.hs",
    "MstgCanonicalRtsCheck.hs",
    "MstgCodec.hs",
    "MstgDriverPipeline.hs",
    "MstgLint.hs",
    "MstgOpt.hs",
    "MstgOptGeneral.hs",
    "UnifiedMstgDriverMain.hs",
]

OWNED_REL = ["native-hs/mstg/" + name for name in OWNED]

# The five files repaired in this slice, with exact post-fix
# ``strictLeft`` occurrence counts (definition site + call sites).
REPAIRED_COUNTS = {
    "MstgCodec.hs": 4,
    "MstgLint.hs": 4,
    "MstgOpt.hs": 5,
    "MstgOptGeneral.hs": 36,
    "UnifiedMstgDriverMain.hs": 5,
}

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

# Package/include closure mirroring the Makefile canonical-rts stanza
# (plus the materialised frontend root appended per-leg).
PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
    "-package", "time",
]

INCLUDE_DIRS = [
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/jstg",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/wasmgc",
    "-inative-hs/ghcd",
    "-inative-hs/frontend-tools",
    "-inative-hs/llvm",
    "-inative-hs/native-cli",
]

# Every Note that must survive the repair untouched.
REQUIRED_NOTES = {
    "InTreeMstgDriverMain.hs": ("Note [B3 Mstg Omni Perf]",),
    "MstgAst.hs": ("Note [B3 Mstg Driver Perf]",
                   "Note [Scope-correct free variables]"),
    "MstgBridge.hs": ("Note [B3 PkgCas Slices Perf]",
                      "Note [Total indexing over guarded lists]"),
    "MstgCodec.hs": ("Note [W180 bounded BMSTG decode]",),
    "MstgOpt.hs": ("Note [B3 Mstg Driver Perf]",),
    "MstgOptGeneral.hs": ("Note [Lifted Higher-Order Pair Results]",
                         "Note [Summary-Guided GRIN Eval Devirtualization]",
                         "Note [Split f$cpr and f$strictFields Producer Cloning]"),
    "UnifiedMstgDriverMain.hs": ("Note [B3 Mstg Omni Perf]",),
}

# Repair anchors the working tree must carry.
STRICTLEFT_DEF = "strictLeft f = go"
STRICTLEFT_STEP = "acc2 `seq` go acc2 xs"
RETAINED_QUALS = (
    "Map.foldlWithKey'",
    "BS.foldl'",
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


def _code_lines(path: Path) -> list[tuple[int, str]]:
    stripped = _strip(path.read_text(encoding="utf-8")).splitlines()
    rows: list[tuple[int, str]] = []
    for lineno, code in enumerate(stripped, 1):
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
    """Bare/lazy/qualified fold spellings in code (imports checked separately)."""
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        if BARE_FOLDL_RE.search(code):
            # Fully-qualified strict container folds are retained, never bare.
            if "Map.foldlWithKey'" in code or "BS.foldl'" in code:
                continue
            hits.append("%s:%d: bare foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(code):
            if "Map.foldlWithKey'" in code or "BS.foldl'" in code:
                continue
            hits.append("%s:%d: lazy foldl: %s"
                        % (path.name, lineno, code.strip()[:120]))
        if QUAL_FOLDL_USE in code:
            hits.append("%s:%d: qualified Data.List.foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
    return hits


def _git_blob(rev: str, rel: str) -> str | None:
    try:
        proc = subprocess.run(
            ["git", "show", "%s:%s" % (rev, rel)],
            cwd=str(ROOT), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=120)
    except OSError:
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def _candidate_ghcs() -> list[str]:
    """Every usable GHC on the box: env pins, nix store, PATH, ghcup.

    Every ``is_file``/``exists`` probe is fail-closed under ``OSError``
    (unreadable parent dirs must never abort discovery).
    """
    cands: list[str] = []
    for env in ("PINNED_GHC914", "PINNED_GHC984", "PINNED_GHC"):
        pinned = os.environ.get(env, "")
        try:
            if pinned and Path(pinned).is_file():
                cands.append(pinned)
        except OSError:
            continue
    for store in (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc",
        "/nix/store/5l6s4b824c6kainnxmn3crqfy0sjxj71-"
        "ghc-9.8.4/bin/ghc",
    ):
        try:
            if Path(store).is_file():
                cands.append(store)
        except OSError:
            continue
    try:
        nix_bins = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        nix_bins = []
    for cand in nix_bins:
        try:
            if cand.is_file():
                cands.append(str(cand))
        except OSError:
            continue
    try:
        nix_bins = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        nix_bins = []
    for cand in nix_bins:
        try:
            if cand.is_file():
                cands.append(str(cand))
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
    for binary in _candidate_ghcs():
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
    workdir = Path(tempfile.mkdtemp(prefix="w228-ghc-canary-"))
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
    """Materialise ``frontend/src`` at HEAD into a tempdir include root.

    The sparse worktree omits ``frontend/``; the content is read-only
    committed content at the same revision, used only as a compiler
    ``-i`` root so the InTree closure resolves. Returns the ``-i``
    root, or ``None`` when unavailable (legs skip loudly).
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
    try:
        found = probe.is_file()
    except OSError:
        return None
    return root if found else None


def _strict_typecheck(ghc, path, objdir, repair, extra_roots=None):
    """Typecheck one owned root under the exact task flag set (no codegen).

    One target per invocation (``module Main`` roots cannot share one
    ``--make`` invocation); ``-outputdir``/``-odir``/``-hidir`` all stay
    inside the tempdir, so the tree keeps zero ``.hi``/``.o`` artefacts.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
           *repair,
           *PACKAGES,
           *INCLUDE_DIRS,
           *["-i" + r for r in (extra_roots or [])],
           "-outputdir", str(objdir), "-odir", str(objdir),
           "-hidir", str(objdir),
           str(path)]
    return subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=900)


_ERR_ATTRS_RE = re.compile(r"^(\S+\.hs):(\d+):(\d+): error", re.M)


def _owned_error_paths(stderr):
    """Error locations that point into one of the eleven owned modules."""
    owned = []
    for match in _ERR_ATTRS_RE.finditer(stderr):
        loc = match.group(1)
        for rel in OWNED_REL:
            if loc == rel or loc.endswith("/" + rel):
                owned.append("%s:%s:%s" % (loc, match.group(2), match.group(3)))
    return owned


def _error_files(stderr):
    files = {}
    for match in _ERR_ATTRS_RE.finditer(stderr):
        files[match.group(1)] = files.get(match.group(1), 0) + 1
    return files


class StaticTotality(unittest.TestCase):
    def test_slice_files_present(self):
        for name in OWNED:
            self.assertTrue((MSTG / name).is_file(),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self):
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_zero_partial_prelude_calls(self):
        """Zero partial Prelude calls across all eleven modules (static)."""
        hits = []
        for name in OWNED:
            hits.extend(_partial_hits(MSTG / name))
        self.assertEqual(hits, [])

    def test_zero_banned_fold_spellings(self):
        """Zero bare/lazy/qualified fold spellings in code (static)."""
        hits = []
        for name in OWNED:
            hits.extend(_foldl_hits(MSTG / name))
        self.assertEqual(hits, [])

    def test_zero_qualified_foldl_import(self):
        for name in OWNED:
            raw = (MSTG / name).read_text(encoding="utf-8")
            self.assertIsNone(QUAL_FOLDL_IMPORT_RE.search(raw),
                              "banned import in " + name)

    def test_retained_quals_are_the_only_dotted_folds(self):
        """The only ``.foldl`` tokens left are the two retained strict folds."""
        for name in OWNED:
            code = _strip((MSTG / name).read_text(encoding="utf-8"))
            for line in code.splitlines():
                if ".foldl" not in line:
                    continue
                if "strictLeft" in line:
                    continue
                self.assertTrue(
                    any(qual in line for qual in RETAINED_QUALS),
                    "unexpected dotted fold in %s: %s" % (name, line.strip()[:120]))

    def test_repair_anchors_present(self):
        for name, want in REPAIRED_COUNTS.items():
            raw = (MSTG / name).read_text(encoding="utf-8")
            self.assertIn(STRICTLEFT_DEF, raw, "missing helper in " + name)
            self.assertIn(STRICTLEFT_STEP, raw, "missing helper step in " + name)
            self.assertEqual(raw.count("strictLeft"), want,
                             "strictLeft count moved in " + name)

    def test_required_notes_preserved(self):
        for name, notes in REQUIRED_NOTES.items():
            raw = (MSTG / name).read_text(encoding="utf-8")
            for note in notes:
                self.assertIn(note, raw, "lost %s in %s" % (note, name))


PRE_FIX_REF = "aeb03682a"


class RegressionTests(unittest.TestCase):
    def test_head_blobs_carry_banned_spellings(self):
        """The pre-fix ancestor blobs still trip the detector (it has teeth)."""
        for name in REPAIRED_COUNTS:
            blob = _git_blob(PRE_FIX_REF, "native-hs/mstg/" + name)
            self.assertIsNotNone(blob, "no pre-fix blob for " + name)
            assert blob is not None
            self.assertIsNotNone(
                QUAL_FOLDL_IMPORT_RE.search(blob),
                "pre-fix blob lost the banned import in " + name)
            self.assertIn(QUAL_FOLDL_USE, _strip(blob),
                          "pre-fix blob lost the qualified use in " + name)

    def test_head_blob_lazy_foldl_in_opt_general(self):
        blob = _git_blob(PRE_FIX_REF, "native-hs/mstg/MstgOptGeneral.hs")
        self.assertIsNotNone(blob, "no pre-fix blob for MstgOptGeneral.hs")
        assert blob is not None
        lazy = [line for line in _strip(blob).splitlines()
                if not line.strip().startswith("import ")
                and LAZY_FOLDL_RE.search(line)]
        self.assertGreaterEqual(len(lazy), 20,
                                "pre-fix lazy-foldl census moved: %d" % len(lazy))

    def test_head_blobs_of_untouched_files_are_clean(self):
        """The defect is exactly the five-file fold idiom; nothing else."""
        for name in OWNED:
            if name in REPAIRED_COUNTS:
                continue
            blob = _git_blob(PRE_FIX_REF, "native-hs/mstg/" + name)
            self.assertIsNotNone(blob, "no HEAD blob for " + name)
            assert blob is not None
            code = _strip(blob)
            self.assertIsNone(QUAL_FOLDL_IMPORT_RE.search(blob), name)
            self.assertNotIn(QUAL_FOLDL_USE, code, name)
            self.assertEqual(
                [line.strip() for line in code.splitlines()
                 if BARE_FOLDL_RE.search(line)
                 and "Map.foldlWithKey'" not in line
                 and "BS.foldl'" not in line], [], name)
            self.assertEqual(
                [line.strip() for line in code.splitlines()
                 if LAZY_FOLDL_RE.search(line)
                 and "Map.foldlWithKey'" not in line
                 and "BS.foldl'" not in line], [], name)

    def test_working_tree_banned_imports_gone(self):
        for name in REPAIRED_COUNTS:
            raw = (MSTG / name).read_text(encoding="utf-8")
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", _strip(raw), name)


class DetectorFixtureTests(unittest.TestCase):
    """Positive (+) and negative (-) legs for the detector itself."""

    def test_detector_refuses_bare_foldl_fixture(self):
        self.assertTrue(BARE_FOLDL_RE.search("x = foldl' (+) 0 xs"))
        self.assertIsNone(BARE_FOLDL_RE.search("x = Data.List.foldl' (+) 0 xs"))
        # The banned import line trips the bare detector too (its token is
        # banned); the dedicated import leg pins its absence separately.
        self.assertTrue(BARE_FOLDL_RE.search("import qualified Data.List (foldl')"))

    def test_detector_refuses_lazy_foldl_fixture(self):
        self.assertTrue(LAZY_FOLDL_RE.search("x = foldl (+) 0 xs"))
        self.assertIsNone(LAZY_FOLDL_RE.search("x = Data.List.foldl' (+) 0 xs"))
        self.assertIsNone(LAZY_FOLDL_RE.search("x = strictLeft f z xs"))

    def test_detector_refuses_qualified_use_fixture(self):
        self.assertIn(QUAL_FOLDL_USE, "let mag = Data.List.foldl' f 0 bytes")

    def test_detector_refuses_partial_fixtures(self):
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            found = any(rx.search(snippet) for rx in PARTIAL_RES)
            self.assertTrue(found, snippet)

    def test_detector_accepts_total_spellings(self):
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "s = strictLeft f z xs",
        ):
            self.assertFalse(any(rx.search(snippet) for rx in PARTIAL_RES), snippet)
            self.assertIsNone(BARE_FOLDL_RE.search(snippet), snippet)
            self.assertIsNone(LAZY_FOLDL_RE.search(snippet), snippet)
            self.assertIsNone(BANG_RE.search(snippet), snippet)

    def test_detector_accepts_retained_quals(self):
        for snippet in (
            "bindRhs = Map.foldlWithKey' addRhs bind0 m",
            "fnv = BS.foldl' step 14695981039346656037 bytes",
        ):
            self.assertIsNone(BARE_FOLDL_RE.search(snippet), snippet)
            self.assertIsNone(LAZY_FOLDL_RE.search(snippet), snippet)

    def test_detector_ignores_noise(self):
        self.assertEqual(_strip('-- y = head xs'), '')
        self.assertEqual(_strip('x = SAtom "tail"'), 'x = SAtom ""')
        self.assertFalse(any(rx.search(_strip('v = "last-diff"')) for rx in PARTIAL_RES))
        self.assertFalse(any(rx.search(_strip('w = "mvar.read.loop"')) for rx in PARTIAL_RES))
        self.assertIsNone(BANG_RE.search(_strip('s = "$w!!"')))
        self.assertIsNone(LAZY_FOLDL_RE.search(_strip('o = "table = foldl (flip f) [] ks"')))
        self.assertIsNone(BARE_FOLDL_RE.search(_strip("-- x = foldl' (+) 0 xs")))

    def test_detector_refuses_bang_fixture(self):
        self.assertTrue(BANG_RE.search("v = xs !! k"))
        self.assertIsNone(BANG_RE.search("v = safeIdx xs k"))


# Full rc=0 matrix: which owned roots typecheck clean per GHC family.
# Closures pinned to the 9.14 GHC API (INV-COMP-001) or hitting the
# pre-existing -Wcompat failure in unowned GhcCompatAdapter.hs carry
# zero-owned-diagnostics plus blocker-pin legs instead (see below).
FULL_CLEAN_914 = [
    "MstgAst.hs",
    "MstgBridge.hs",
    "MstgCodec.hs",
    "MstgDriverPipeline.hs",
    "MstgLint.hs",
    "MstgOpt.hs",
    "MstgOptGeneral.hs",
    "MstgBackendBridgeCheck.hs",
    "MstgCanonicalRtsCheck.hs",
    "UnifiedMstgDriverMain.hs",
]
FULL_CLEAN_98 = [
    "MstgAst.hs",
    "MstgBridge.hs",
    "MstgCodec.hs",
    "MstgDriverPipeline.hs",
    "MstgLint.hs",
    "MstgOpt.hs",
    "MstgOptGeneral.hs",
    "MstgBackendBridgeCheck.hs",
]
BLOCKED_98 = [
    "MstgCanonicalRtsCheck.hs",
    "UnifiedMstgDriverMain.hs",
    "InTreeMstgDriverMain.hs",
]
INTREE_914 = ["InTreeMstgDriverMain.hs"]

ALLOWED_INTREE_914_TAILS = ("GhcJvm/Frontend/GhcCompatAdapter.hs",)
ALLOWED_98_TAILS = ("mstg/StgToMstg.hs",
                    "ghcd/GhcdMcpHs.hs",
                    "mstg/RealGhcHi.hs",
                    "GhcJvm/Frontend/GhcCompatAdapter.hs")


class StrictCompile(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        raw = _usable_families()
        cls.families = {}
        for family, binary in raw.items():
            repair = _repair_flags_for(binary)
            if repair == ["__unusable__"]:
                continue
            cls.families[family] = (binary, repair)
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: live legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w228-mstg-core-total-"))
        cls.fe_root = _materialize_frontend(cls.tmp)

    @classmethod
    def tearDownClass(cls):
        nhs = ROOT / "native-hs"
        leaked = list(nhs.rglob("*.hi")) + list(nhs.rglob("*.o"))
        assert leaked == [], "build artefacts leaked: %r" % (leaked[:5],)

    def _extra(self):
        return [str(self.fe_root)] if self.fe_root else None

    def _each(self, family, names, tag):
        binary, repair = self.families[family]
        out = []
        with tempfile.TemporaryDirectory(prefix="w228-strict-" + tag + "-") as td:
            for name in names:
                obj = Path(td) / ("obj-" + name.replace(".hs", ""))
                proc = _strict_typecheck(binary, MSTG / name, obj, repair, self._extra())
                out.append((name, proc))
        return out

    def test_families_present(self):
        self.assertIn("9.14", self.families,
                      "GHC 9.14 missing: 9.14 legs deferred")
        self.assertIn("9.8", self.families,
                      "GHC 9.8 missing: 9.8 legs deferred")

    def test_full_clean_914(self):
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        for name, proc in self._each("9.14", FULL_CLEAN_914, "914"):
            self.assertEqual(
                proc.returncode, 0,
                "strict typecheck of %s failed on GHC 9.14:\n%s"
                % (name, proc.stderr[-4000:]))

    def test_intree_zero_owned_diagnostics_914(self):
        """InTree on 9.14: every diagnostic is the pinned unowned blocker."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        if self.fe_root is None:
            self.skipTest("frontend/src unavailable at HEAD: leg deferred")
        owned = []
        files = {}
        for _, proc in self._each("9.14", INTREE_914, "intree914"):
            owned.extend(_owned_error_paths(proc.stderr))
            for loc, count in _error_files(proc.stderr).items():
                files[loc] = files.get(loc, 0) + count
        self.assertEqual(owned, [],
                         "owned-file diagnostics on GHC 9.14: %r" % (owned,))
        unowned = [loc for loc in files
                   if not any(loc == rel or loc.endswith("/" + rel)
                              for rel in OWNED_REL)]
        self.assertTrue(unowned, "InTree unexpectedly clean: promote the leg")
        for loc in unowned:
            self.assertTrue(
                any(loc.endswith(tail) for tail in ALLOWED_INTREE_914_TAILS),
                "unexpected error file on GHC 9.14: " + loc)

    def test_full_clean_98(self):
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        for name, proc in self._each("9.8", FULL_CLEAN_98, "98"):
            self.assertEqual(
                proc.returncode, 0,
                "strict typecheck of %s failed on GHC 9.8:\n%s"
                % (name, proc.stderr[-4000:]))

    def test_blocked_roots_zero_owned_diagnostics_98(self):
        """CanonicalRts/Unified/InTree on 9.8: only 9.14-API gaps."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        owned = []
        files = {}
        for _, proc in self._each("9.8", BLOCKED_98, "blocked98"):
            owned.extend(_owned_error_paths(proc.stderr))
            for loc, count in _error_files(proc.stderr).items():
                files[loc] = files.get(loc, 0) + count
        self.assertEqual(owned, [],
                         "owned-file diagnostics on GHC 9.8: %r" % (owned,))
        for loc in files:
            self.assertTrue(
                any(loc.endswith(tail) for tail in ALLOWED_98_TAILS),
                "unexpected error file on GHC 9.8: " + loc)

    def test_external_blockers_pinned(self):
        """Pin the out-of-scope blockers; if one moves, promote the leg."""
        stg = (MSTG / "StgToMstg.hs").read_text(encoding="utf-8")
        self.assertIn("JumpedTo", stg,
                      "blocker moved: re-audit CanonicalRts/InTree on GHC 9.8")
        mcphs = (ROOT / "native-hs" / "ghcd" / "GhcdMcpHs.hs").read_text(encoding="utf-8")
        self.assertIn("getHasLoc", mcphs,
                      "blocker moved: re-audit Unified on GHC 9.8")
        realhi = (MSTG / "RealGhcHi.hs").read_text(encoding="utf-8")
        self.assertIn("UnhelpfulGenerated", realhi,
                      "blocker moved: re-audit Unified on GHC 9.8")
        adapter = _git_blob(
            "HEAD", "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs")
        self.assertIsNotNone(adapter, "frontend/src gone at HEAD")
        assert adapter is not None
        self.assertIn("pattern CompatStgTopLifted", adapter,
                      "blocker moved: re-audit InTree on GHC 9.14")
        plugin = _git_blob(
            "HEAD", "frontend/src/GhcJvm/Frontend/MstgPlugin.hs")
        self.assertIsNotNone(plugin, "frontend MstgPlugin gone at HEAD")

    def test_no_hi_o_under_native_hs(self):
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


PROBE_HS = r'''module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import MstgAst
import MstgCodec
  ( binaryMagic
  , freezeBinary
  , freezeText
  , stringToUtf8
  , thawBinary
  , thawText
  , utf8ToString
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

sampleModule :: MstgModule
sampleModule =
  MstgModule
    { mstgUnit = "w228unit"
    , mstgName = "w228probe"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = "2.2"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = [MstgDataCon conIdent tyConIdent bigTag 2 (FieldReps [MstgRep "int", MstgRep "word"])]
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = [MBindGroup False [MstgBind topBinder (MThunk (MLit (NumberLit "int" "42")))]]
    }
  where
    conIdent = MstgIdent (Just "w228unit") (Just "w228probe") "con" "MkAnswer" Nothing Nothing
    tyConIdent = MstgIdent (Just "w228unit") (Just "w228probe") "tycon" "Answer" Nothing Nothing
    bigTag = 123456789012345678901234567890
    topBinder =
      MstgBinder
        (MstgIdent (Just "w228unit") (Just "w228probe") "v" "answer" Nothing Nothing)
        [MstgRep "int"]
        (Just True)

spliceEscape :: String -> String -> String -> String
spliceEscape _ _ [] = []
spliceEscape needle rep hay@(h : t)
  | needle `isPrefixOf` hay = rep ++ spliceEscape needle rep (drop (length needle) hay)
  | otherwise = h : spliceEscape needle rep t

isLeft :: Either String MstgModule -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

main :: IO ()
main = do
  let frozen = freezeBinary sampleModule
      textBs = freezeText sampleModule
  checks <- case utf8ToString textBs of
    Left err -> do
      hPutStrLn stderr ("frozen text not UTF-8: " ++ err)
      exitFailure
    Right text -> do
      let esc = spliceEscape "\"w228probe\"" "\"\\u0077228probe\"" text
          bad = spliceEscape "\"w228probe\"" "\"\\u007x228probe\"" text
          lone = spliceEscape "\"w228probe\"" "\"\\ud800228probe\"" text
      return
        [ ("binary-roundtrip", thawBinary frozen == Right sampleModule)
        , ("binary-magic-prefix", BS.take 8 frozen == binaryMagic)
        , ("binary-truncated-refused", isLeft (thawBinary (BS.take 3 frozen)))
        , ( "binary-overlong-uleb-refused"
          , isLeft (thawBinary (binaryMagic <> BS.pack (replicate 10 0x80)))
          )
        , ("text-roundtrip", thawText textBs == Right sampleModule)
        , ("text-uescape-present", esc /= text)
        , ("text-uescape-roundtrip", thawText (stringToUtf8 esc) == Right sampleModule)
        , ("text-bad-escape-refused", isLeft (thawText (stringToUtf8 bad)))
        , ("text-lone-surrogate-refused", isLeft (thawText (stringToUtf8 lone)))
        ]
  let bad = [name | (name, ok) <- checks, not ok]
  case bad of
    [] -> putStrLn ("w228-probe: " ++ show (length checks) ++ "/" ++ show (length checks) ++ " legs green")
    _ -> do
      mapM_ (hPutStrLn stderr . ("FAIL: " ++)) bad
      exitFailure
'''


class StrictLeftProbe(unittest.TestCase):
    """Runnable (+/-) legs over the repaired codec folds, every family."""

    @classmethod
    def setUpClass(cls):
        raw = _usable_families()
        cls.families = {}
        for family, binary in raw.items():
            repair = _repair_flags_for(binary)
            if repair == ["__unusable__"]:
                continue
            cls.families[family] = (binary, repair)
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w228-probe-"))
        cls.outputs = {}
        for family in sorted(cls.families):
            ghc, repair = cls.families[family]
            obj = cls.tmp / ("obj-" + family.replace(".", ""))
            obj.mkdir(parents=True, exist_ok=True)
            src = cls.tmp / ("Probe" + family.replace(".", "") + ".hs")
            src.write_text(PROBE_HS, encoding="utf-8")
            exe = cls.tmp / ("probe-" + family.replace(".", ""))
            build = subprocess.run(
                [ghc, "--make", "-O1", *STRICT_FLAGS, *repair,
                 "-inative-hs/mstg", "-inative-hs/jstg", str(src),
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

    def test_probe_green_every_family(self):
        for family in sorted(self.families):
            with self.subTest(ghc_family=family):
                self.assertIn("w228-probe: 9/9 legs green",
                              self.outputs[family])

    def test_probe_deterministic_across_families(self):
        outs = sorted(set(self.outputs.values()))
        self.assertEqual(len(outs), 1,
                         "probe output differs across families: %r" % (outs,))

    def test_negative_incomplete_pattern_refused(self):
        for family in sorted(self.families):
            ghc, repair = self.families[family]
            with self.subTest(ghc_family=family):
                with tempfile.TemporaryDirectory(
                        prefix="w228-negpat-") as td:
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
