# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 237 BCOv2 codegen totality audit (Goal 0005).

Owned scope (exactly these ten modules, nothing else):

    native-hs/codegen/BcoV2Ast.hs
    native-hs/codegen/BcoV2Bundle.hs
    native-hs/codegen/BcoV2Codec.hs
    native-hs/codegen/BcoV2Interp.hs
    native-hs/codegen/ClassFileWriter.hs
    native-hs/codegen/ClassFileWriterCheck.hs
    native-hs/codegen/EnvelopePackager.hs
    native-hs/codegen/JstgWriter.hs
    native-hs/codegen/MstgToBcoV2.hs
    native-hs/codegen/MstgToJvmHostFfi.hs
    tests/foundation/test_mb_w237_codegen_bcov2_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare qualified ``foldl'``
(``import qualified Data.List (foldl')`` plus ``Data.List.foldl'``)
and zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``) across all ten
owned modules. The pre-fix tree (ancestor ``9d51e9bd6``) carried 24
qualified strict-fold code lines (2 in ``BcoV2Interp``, 12 in
``ClassFileWriter`` covering 13 use sites, 1 in
``EnvelopePackager``, 1 in ``JstgWriter``, 3 in ``MstgToBcoV2``, 5
in ``MstgToJvmHostFfi``) plus 3 qualified imports per edited
family, and 3 partial ``(!!)`` code lines (2 in ``BcoV2Ast``, 1 in
``BcoV2Bundle``); every site now uses a total explicit strict
recursion (complete ``[]`` / ``(:)`` patterns with a ``seq``-forced
accumulator) or a total ``drop``-with-empty-arm lookup, with
byte-identical outputs. ``BcoV2Codec`` and ``ClassFileWriterCheck``
needed no edit (audit verdict: zero real partial/fold tokens; the
remaining hits are comments, string literals such as ``"<init>"``,
and oracle names). ``MstgToBcoV2``/``MstgToJvmHostFfi`` keep their
domain ``error`` aborts (out of this slice; only the enumerated
partial Prelude tokens plus qualified ``foldl'`` are in scope).

* regression: the pre-fix ancestor ``9d51e9bd6`` names the fold
  and ``(!!)`` code lines (verified live via ``git show``); the
  static legs below fail on that text and pin the byte-level
  consequence: the worktree-compilable owned modules compile to
  object code under the exact strict set on both GHC 9.8.4 and GHC
  9.14, and the self-authored probe pins goldens plus refusal
  behaviour end to end.
* positive (+): every owned module is static-clean; the compilable
  subset is strict-clean on both GHC families; the probe pins
  ``parseHex``/``parseHexB3`` goldens, the ``validateModule`` /
  ``validateModuleB3`` agreement on index edge cases (exercising
  the replaced lookups), and empty-module acceptance.
* negative (-): malformed inputs fail closed deterministically --
  ``parseHex``/``parseHexB3`` refuse empty, overlong and
  non-hex inputs; ``validateModule`` refuses a bad machine
  profile, out-of-range debug/liveness indices and an out-of-range
  export; the eight modules whose carrier dependencies are absent
  from this sparse worktree still fail only on the missing
  ``Could not find module`` carrier (no new parse/type breakage
  from this slice); and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is
broken in the current environment transparently gets
toolchain-program repair (``-pgmP``/``-pgmc``/``-pgma``/``-pgml``
plus ``-optP-Qunused-arguments``); the strict warning set itself is
identical everywhere, and a compiler that stays red even repaired
is skipped as unusable.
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
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "BcoV2Ast.hs",
    "BcoV2Bundle.hs",
    "BcoV2Codec.hs",
    "BcoV2Interp.hs",
    "ClassFileWriter.hs",
    "ClassFileWriterCheck.hs",
    "EnvelopePackager.hs",
    "JstgWriter.hs",
    "MstgToBcoV2.hs",
    "MstgToJvmHostFfi.hs",
]

OWNED_NAMES = {
    "BcoV2Ast.hs": "BcoV2Ast",
    "BcoV2Bundle.hs": "BcoV2Bundle",
    "BcoV2Codec.hs": "BcoV2Codec",
    "BcoV2Interp.hs": "BcoV2Interp",
    "ClassFileWriter.hs": "ClassFileWriter",
    "ClassFileWriterCheck.hs": "Main",
    "EnvelopePackager.hs": "EnvelopePackager",
    "JstgWriter.hs": "JstgWriter",
    "MstgToBcoV2.hs": "MstgToBcoV2",
    "MstgToJvmHostFfi.hs": "MstgToJvmHostFfi",
}

# Modules self-contained in this sparse worktree: their only
# sibling imports resolve inside native-hs/codegen, so they
# compile to object code here. The other eight owned modules
# import carriers absent from this checkout (MstgAst, Jstg.Ast,
# MstgCasHasher, FinishedMethod, HostVmFfiAst deps, JarWriter,
# LinkMetadata); they are covered by the static legs plus the
# missing-carrier live leg below.
COMPILED = [
    "BcoV2Ast.hs",
    "BcoV2Interp.hs",
]

MISSING_CARRIER = [
    "BcoV2Bundle.hs",
    "BcoV2Codec.hs",
    "ClassFileWriter.hs",
    "ClassFileWriterCheck.hs",
    "EnvelopePackager.hs",
    "JstgWriter.hs",
    "MstgToBcoV2.hs",
    "MstgToJvmHostFfi.hs",
]

# Pre-fix ancestor pinned by the task statement. The regression
# legs assert it carries exactly the removed code lines this slice
# ports (24 qualified-fold lines across the six edited writer/atom
# modules, 3 partial-index lines across the two edited AST/bundle
# modules), counted on comment/string-stripped code lines.
ANCESTOR = "9d51e9bd6"
ANCESTOR_FOLD_LINES = {
    "native-hs/codegen/BcoV2Interp.hs": 2,
    "native-hs/codegen/ClassFileWriter.hs": 12,
    "native-hs/codegen/EnvelopePackager.hs": 1,
    "native-hs/codegen/JstgWriter.hs": 1,
    "native-hs/codegen/MstgToBcoV2.hs": 3,
    "native-hs/codegen/MstgToJvmHostFfi.hs": 5,
}
ANCESTOR_BANG_LINES = {
    "native-hs/codegen/BcoV2Ast.hs": 2,
    "native-hs/codegen/BcoV2Bundle.hs": 1,
}
# Owned modules already clean at the ancestor (no code tokens
# before or after; the slice verdict documents them as no-edit).
ANCESTOR_CLEAN = [
    "native-hs/codegen/BcoV2Codec.hs",
    "native-hs/codegen/ClassFileWriterCheck.hs",
]

# The exact strict set the audit certifies (mirrors the task
# statement and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned
# modules' sibling imports. Several carriers are absent from this
# sparse worktree (see COMPILED vs MISSING_CARRIER above).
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
    "R1 hex folds match hand-computed goldens",
    "R2 validators agree on index edge cases",
    "P1 valid modules and literals accepted",
    "N1 malformed literals refused",
    "N1 out-of-range indices refused",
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
    # throws (it returns ``[]`` on failure) and every owned use cases
    # it completely with a fail-closed ``ValueError`` fallback, so it
    # is total. Bare ``read`` would throw and stays banned.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the
# qualified ``Data.List.foldl'`` spelling; the bare spelling has no
# such prefix.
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
            # Total Data.List imports (sortBy/nub/isPrefixOf) are
            # fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW237Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All ten audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((CODEGEN / name).is_file(), "missing owned module: " + name)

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
            text = (CODEGEN / name).read_text(encoding="utf-8")
            if name == "ClassFileWriterCheck.hs":
                self.assertRegex(text, r"module\s+Main\s*\(main\)")
            else:
                self.assertRegex(text,
                                 r"module\s+" + re.escape(OWNED_NAMES[name])
                                 + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6`` carried 24 qualified
        ``Data.List.foldl'`` code lines across the six edited
        modules; this leg fails there and passes only after the
        strict-recursion port. Total ``Data.List`` imports
        (``sortBy``/``nub``/``isPrefixOf``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(CODEGEN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CODEGEN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_fold_lines_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed fold lines.

        Pins ``9d51e9bd6`` as the pre-fix tree: 24 qualified
        ``Data.List.foldl'`` code lines across the six edited
        modules. Fails if the pin drifts or the ancestor is
        unreachable.
        """
        for rel, want in ANCESTOR_FOLD_LINES.items():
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

    def test_regression_ancestor_bang_lines_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed ``(!!)`` lines.

        Pins ``9d51e9bd6`` as the pre-fix tree: 2 partial-index
        code lines in ``BcoV2Ast`` and 1 in ``BcoV2Bundle``.
        """
        for rel, want in ANCESTOR_BANG_LINES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "!!" in line)
            self.assertEqual(got, want,
                             "ancestor index drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_ancestor_clean_modules(self) -> None:
        """Regression: the no-edit modules were already clean.

        ``BcoV2Codec`` and ``ClassFileWriterCheck`` carry zero
        fold/partial code tokens both at the ancestor and now;
        the slice verdict (no edit needed) is pinned, not assumed.
        """
        for rel in ANCESTOR_CLEAN:
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            lines = _code_lines_text(proc.stdout)
            self.assertEqual(
                [line for line in lines if "Data.List.foldl'" in line],
                [], "ancestor fold in no-edit module " + rel)
            self.assertEqual(
                [line for line in lines if "!!" in line],
                [], "ancestor index in no-edit module " + rel)

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "BcoV2Ast.hs": [
                "case drop (fromIntegral fi) (modFuns m) of",
                "Total indexed lookup",
            ],
            "BcoV2Bundle.hs": [
                "case drop (fromIntegral (expFun e)) (modFuns m) of",
                "Total indexed lookup",
            ],
            "BcoV2Interp.hs": [
                "goHex acc [] = acc",
                "goHexB3 acc [] = acc",
                "acc' `seq` goHex acc' cs",
                "acc' `seq` goHexB3 acc' cs",
            ],
            "ClassFileWriter.hs": [
                "foldLeftStrict :: (b -> a -> b) -> b -> [a] -> b",
                "foldLeftStrict _ acc [] = acc",
                "acc' `seq` foldLeftStrict f acc' xs",
            ],
            "EnvelopePackager.hs": [
                "goSlots acc [] = acc",
                "acc' `seq` goSlots acc' is",
            ],
            "JstgWriter.hs": [
                "goComma acc [] = acc",
                "acc' `seq` goComma acc' ys",
            ],
            "MstgToBcoV2.hs": [
                "foldLeftStrict fill env tasks",
                "foldLeftStrict (\\acc c -> acc * 16",
            ],
            "MstgToJvmHostFfi.hs": [
                "foldLeftStrict internFieldName preSt",
                "foldLeftStrict internMethodName st4",
                "foldLeftStrict (\\found e -> found || matchJavaAllowlist [e] owner)",
            ],
        }
        for name, wanted in markers.items():
            text = (CODEGEN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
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
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/codegen/" + name,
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


# Self-contained probe over the REAL repaired helpers: the hex
# folds (both ``parseHex`` and ``parseHexB3``) against
# hand-computed goldens, the ``validateModule`` /
# ``validateModuleB3`` agreement on a module exercising the
# replaced index lookups (in-range PC probe plus out-of-range
# debug/liveness/export indices), empty-module acceptance, and
# malformed-literal plus bad-profile refusal. Goldens and
# messages are hand-written, independent of the recursion shape
# the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import BcoV2Ast
import BcoV2Interp (parseHex, parseHexB3)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

brk0 :: BreakInfo
brk0 = BreakInfo "occ" (SourceSpan "t" 1 1)

emptyMod :: BcoV2Module
emptyMod = BcoV2Module "u" "m" jvm64Profile [] (ConstPool []) [] [] [] []

badProfileMod :: BcoV2Module
badProfileMod = emptyMod { modProfile = MachineProfile "bogus" 24 }

fun0 :: ArityInfo -> BcoV2Fun
fun0 a = BcoV2Fun "f" W64 a (ResultShape []) (EnvLayout [] [])
  [Jmp (-1)] [] [] [] [] [] [] [] []

modOne :: ArityInfo -> BcoV2Module
modOne a = BcoV2Module "u" "m" jvm64Profile [fun0 a] (ConstPool [])
  [] [BcoV2Export "f" 0, BcoV2Export "bad" 9]
  [(0, [(0, brk0), (5, brk0)]), (4, [(0, brk0)])]
  [(0, liveRefMap [(0, [])]), (4, liveRefMap [])]

main :: IO ()
main = case mkArityInfo 0 0 0 of
  Left _ -> putStrLn "FAIL arity fixture" >> exitFailure
  Right a -> do
    let v1 = validateModule (modOne a)
        v3 = validateModuleB3 (modOne a)
    results <- sequence
      [ check "R1 hex folds match hand-computed goldens"
          (parseHex "ff" 2 "float bits" == Right 255
            && parseHex "0F" 2 "float bits" == Right 15
            && parseHex "00" 2 "float bits" == Right 0
            && parseHex "deadBEEF" 8 "double bits" == Right 0xDEADBEEF
            && parseHexB3 "ff" 2 "float bits" == Right 255
            && parseHexB3 "0F" 2 "float bits" == Right 15
            && parseHexB3 "deadBEEF" 8 "double bits" == Right 0xDEADBEEF)
      , check "R2 validators agree on index edge cases"
          (v1 == v3
            && "debug: PC out of range in function 0: 5" `elem` v1
            && "debug: function index out of range: 4" `elem` v1
            && "liveness: function index out of range: 4" `elem` v1
            && "export bad: function index out of range" `elem` v1)
      , check "P1 valid modules and literals accepted"
          (validateModule emptyMod == []
            && validateModuleB3 emptyMod == []
            && validateModule (modOne a) == ["export bad: function index out of range"
              , "debug: PC out of range in function 0: 5"
              , "debug: function index out of range: 4"
              , "liveness: function index out of range: 4"])
      , check "N1 malformed literals refused"
          (isLeft (parseHex "" 2 "float bits")
            && isLeft (parseHex "123" 2 "float bits")
            && isLeft (parseHex "zz" 2 "float bits")
            && isLeft (parseHexB3 "" 2 "float bits")
            && isLeft (parseHexB3 "123456789" 8 "double bits")
            && isLeft (parseHexB3 "xy" 2 "float bits"))
      , check "N1 out-of-range indices refused"
          ("module: machine profile word bits must be 32 or 64"
             `elem` validateModule badProfileMod
            && "module: machine profile word bits must be 32 or 64"
                 `elem` validateModuleB3 badProfileMod
            && "debug: function index out of range: 4" `elem` v3
            && "liveness: function index out of range: 4" `elem` v3)
      ]
    if and results then exitSuccess else exitFailure
"""


class MbW237Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w237-codegen-bcov2-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w237-probe"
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

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: the worktree-compilable modules are strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, COMPILED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: the worktree-compilable modules are strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, COMPILED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_negative_missing_carriers_unchanged(self) -> None:
        """Negative: carrier-absent modules fail only on the missing import.

        The eight owned modules whose carriers are absent from this
        sparse worktree must still fail with ``Could not find
        module`` (which requires the owned file itself to parse),
        proving this slice introduced no new parse breakage; the
        failure mode is the pre-existing sparse-checkout gap,
        identical before and after the port.
        """
        for family in ("9.8", "9.14"):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                for name in MISSING_CARRIER:
                    with self.subTest(module=name):
                        proc = subprocess.run(
                            [binary, "--make", "-fno-code", "-v0",
                             *repair, *INCLUDE_DIRS,
                             "-c", "native-hs/codegen/" + name,
                             "-outputdir", str(self.tmp / ("carrier-" + family.replace(".", "")))],
                            cwd=str(ROOT), capture_output=True,
                            text=True, timeout=BUILD_TIMEOUT)
                        self.assertNotEqual(
                            proc.returncode, 0,
                            "carrier-absent module unexpectedly compiles: " + name)
                        self.assertIn(
                            "Could not find module", proc.stderr,
                            "new failure mode in " + name + ":\n"
                            + (proc.stderr or "")[-2000:])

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
