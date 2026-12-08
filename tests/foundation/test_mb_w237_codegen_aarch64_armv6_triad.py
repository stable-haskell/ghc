# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 237 AArch64/ARMv6 totality audit (Goal 0005).

Owned scope (exactly these twelve modules, nothing else)::

    native-hs/codegen/AArch64NcgAtomics.hs
    native-hs/codegen/AArch64NcgSlice3Check.hs
    native-hs/codegen/AArch64NcgSlice7Check.hs
    native-hs/codegen/AArch64NcgSlice9Check.hs
    native-hs/codegen/AArch64NcgTlsVeneer.hs
    native-hs/codegen/Armv6ImageWriter.hs
    native-hs/codegen/Armv6ImageWriterCheck.hs
    native-hs/codegen/Armv6NcgCheck.hs
    native-hs/codegen/HostVmFfiCheck.hs
    native-hs/codegen/ImageWriterCodesignCheck.hs
    native-hs/codegen/ImageWriterElfRelrCheck.hs
    native-hs/codegen/MstgPhase0CutoverCheck.hs
    tests/foundation/test_mb_w237_codegen_aarch64_armv6_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl'`` / lazy ``foldl``
(``import qualified Data.List (foldl')`` plus any ``foldl'``/``foldl``
use site) and zero real partial Prelude calls (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) across all
twelve owned modules. The pre-fix tree (ancestor ``9d51e9bd6``)
carried 2 partial-(``!!``) code sites (1 in ``Armv6ImageWriter``
diagnostic hex rendering, 1 in ``Armv6ImageWriterCheck`` veneer
address assertion); every site now uses a total explicit
case-recursion (complete ``[]`` / ``(:)`` patterns, exhaustive
nibble mapping) with byte-identical outputs. The ten other modules
needed no edit (audit verdict: zero real partial/fold tokens; the
remaining hits are comments, string literals, oracle names such as
``neg-stub-bad-tail``, and total helpers such as ``atMay`` /
``startsWith`` / ``endsWith`` / ``middleWords`` / ``lastLines``).
``Arm64MstgCodegen.hs`` / ``MstgToArm64Atoms.hs`` are explicitly out
of scope and untouched.

* regression: the pre-fix ancestor ``9d51e9bd6`` names the 2 code
  ``!!`` sites (verified live via ``git show``); the static legs
  below fail on that text and pin the byte-level consequence: all
  twelve modules compile to object code under the exact strict set
  on both GHC 9.8.4 and GHC 9.14.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``hexDigit`` refusal-string
  goldens covering all 16 nibbles, the interworking veneer words,
  the LSE/TLS goldens, and one attributes/header writer round trip
  end to end.
* negative (-): malformed inputs fail closed deterministically --
  ``verifyArmv6Eflags`` refuses softfp and bad flags, ``encCasal``
  refuses register 31, ``checkAtomicEa`` refuses misaligned EAs,
  and zero ``.hi``/``.o`` artifacts remain under ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker. Sources resolve through a ``git archive HEAD
native-hs`` overlay tree with the twelve working-tree owned files
copied over it (the sparse checkout lacks the sibling ``mstg/``,
``jstg/``, ``clr/`` and ``wasmgc/`` carriers), so the compiled code
is the fixed tree even where the worktree is sparse.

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
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "AArch64NcgAtomics.hs",
    "AArch64NcgSlice3Check.hs",
    "AArch64NcgSlice7Check.hs",
    "AArch64NcgSlice9Check.hs",
    "AArch64NcgTlsVeneer.hs",
    "Armv6ImageWriter.hs",
    "Armv6ImageWriterCheck.hs",
    "Armv6NcgCheck.hs",
    "HostVmFfiCheck.hs",
    "ImageWriterCodesignCheck.hs",
    "ImageWriterElfRelrCheck.hs",
    "MstgPhase0CutoverCheck.hs",
]

OWNED_NAMES = {
    "AArch64NcgAtomics.hs": "AArch64NcgAtomics",
    "AArch64NcgSlice3Check.hs": "Main",
    "AArch64NcgSlice7Check.hs": "Main",
    "AArch64NcgSlice9Check.hs": "Main",
    "AArch64NcgTlsVeneer.hs": "AArch64NcgTlsVeneer",
    "Armv6ImageWriter.hs": "Armv6ImageWriter",
    "Armv6ImageWriterCheck.hs": "Main",
    "Armv6NcgCheck.hs": "Main",
    "HostVmFfiCheck.hs": "Main",
    "ImageWriterCodesignCheck.hs": "Main",
    "ImageWriterElfRelrCheck.hs": "Main",
    "MstgPhase0CutoverCheck.hs": "Main",
}

# Pre-fix ancestor pinned by the task statement. The regression leg
# asserts it carries the 2 partial-(``!!``) code sites this slice
# removes (1 + 1 across the two edited ARMv6 modules). The pin names
# the ancestor SHA, never HEAD (which moves once the fix commits).
ANCESTOR = "9d51e9bd6"
ANCESTOR_BANG_SITES = {
    "native-hs/codegen/AArch64NcgAtomics.hs": 0,
    "native-hs/codegen/AArch64NcgSlice3Check.hs": 0,
    "native-hs/codegen/AArch64NcgSlice7Check.hs": 0,
    "native-hs/codegen/AArch64NcgSlice9Check.hs": 0,
    "native-hs/codegen/AArch64NcgTlsVeneer.hs": 0,
    "native-hs/codegen/Armv6ImageWriter.hs": 1,
    "native-hs/codegen/Armv6ImageWriterCheck.hs": 1,
    "native-hs/codegen/Armv6NcgCheck.hs": 0,
    "native-hs/codegen/HostVmFfiCheck.hs": 0,
    "native-hs/codegen/ImageWriterCodesignCheck.hs": 0,
    "native-hs/codegen/ImageWriterElfRelrCheck.hs": 0,
    "native-hs/codegen/MstgPhase0CutoverCheck.hs": 0,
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

# Overlay-tree include roots, built per session by _session(): every
# directory under the extracted ``native-hs`` tree except fixture
# trees and the stage-2 container/ByteString shims (normal GHC builds
# resolve ``Data.*`` to the packages, as in the w179 strict triad).
# The worktree here is a sparse checkout (``native-hs/codegen`` plus
# ``tests/foundation``), so sibling imports (MSTG carriers in mstg/,
# JSTG carriers in jstg/, CLR AST in clr/, WasmGC AST in wasmgc/) come
# from a ``git archive HEAD native-hs`` overlay with the twelve
# working-tree owned files copied over it, so the fixes under test
# are what gets compiled.
def _overlay_include_dirs(tree: Path) -> list[str]:
    base = tree / "native-hs"
    dirs = [
        str(d) for d in sorted(base.rglob("*"))
        if d.is_dir()
        and "fixtures" not in d.parts
        and "stage2-shims" not in d.name
        and "shims" not in d.name
    ]
    return ["-i" + d for d in dirs]


_SESSION: dict = {}


def _session() -> dict:
    """Overlay tree: HEAD's native-hs plus working-tree owned files.

    ``git archive HEAD native-hs`` materialises the sibling modules
    this sparse worktree lacks; the twelve owned files are then copied
    over the archive so the strict legs compile the fixes, not HEAD.
    """
    if "flags" in _SESSION:
        return _SESSION
    tmp = Path(tempfile.mkdtemp(prefix="w237-overlay-"))
    tree = tmp / "tree"
    tree.mkdir()
    arc = subprocess.run(["git", "archive", "HEAD", "native-hs"], cwd=str(ROOT),
                         capture_output=True, check=True, timeout=300)
    subprocess.run(["tar", "-x", "-C", str(tree)], input=arc.stdout, check=True,
                   timeout=300)
    for name in OWNED:
        subprocess.run(["cp", str(CODEGEN / name),
                        str(tree / "native-hs" / "codegen" / name)],
                       check=True, timeout=60)
    incl = _overlay_include_dirs(tree)
    _SESSION.update(tmp=tmp, tree=tree, flags=list(STRICT_FLAGS) + incl)
    return _SESSION

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 hexDigit refusal goldens cover all nibbles",
    "R3 interworking veneer words unchanged",
    "P1 atomics and TLS veneer goldens unchanged",
    "P2 writer attributes and header round trip",
    "N2 softfp and bad flags refused",
    "N2 out-of-contract atomics refused",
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
    # throws (it returns ``[]`` on failure) and both owned uses case
    # it completely with a fail-closed fallback, so it is total. Bare
    # ``read`` would throw and stays banned.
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
            # Total Data.List imports (isInfixOf/isPrefixOf/sort/nub)
            # are fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW237Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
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
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix audit found no fold survivors either; this leg
        fails if any ``foldl'``/lazy-``foldl`` token (use or
        fold-naming import) ever lands in the twelve owned modules.
        Total ``Data.List`` imports (``isInfixOf``/``sort``/``nub``)
        stay allowed.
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

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6`` as the pre-fix tree: 1 partial-(``!!``)
        code site in each of the two ARMv6 modules, zero elsewhere.
        Fails if the pin drifts or the ancestor is unreachable. The
        pin names the ancestor SHA, never HEAD.
        """
        for rel, want in ANCESTOR_BANG_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "!!" in line)
            self.assertEqual(got, want,
                             "ancestor bang drift in %s: %d != %d"
                             % (rel, got, want))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old bang sites."""
        markers = {
            "Armv6ImageWriter.hs": [
                "hexDigit :: Word32 -> Char",
                "hexDigit 15 = 'f'",
                "hexDigit _ = '0'",
                "no partial '(!!)'",
            ],
            "Armv6ImageWriterCheck.hs": [
                "veneerTargetPreserved :: Word32 -> Bool",
                "addrWord",
                "no partial '(!!)'",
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

    Sources come from the overlay tree (working-tree owned files over
    HEAD's ``native-hs``); ``-outputdir``/``-hidir``/``-odir``/``-o``
    all stay inside the caller-owned tempdir, so zero ``.hi``/``.o``
    artifacts can land under ``native-hs/``.
    """
    session = _session()
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        # Check modules are `module Main`, so their object lands at
        # Main.o; library modules land at <Module>.o. Either way the
        # `-o` spelling is ignored under `--make -c`.
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        src = session["tree"] / "native-hs" / "codegen" / name
        cmd = [ghc, "--make", *session["flags"], *repair,
               "-c", str(src),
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


# Self-contained probe over the REAL repaired helpers: the ARMv6
# diagnostic hex renderer (driven through its public refusal
# strings), the interworking veneer words, the untouched AArch64
# LSE/TLS goldens, and one attributes/header writer round trip
# driving the repaired check helper's shape end to end. Goldens are
# hand-computed, independent of the implementation the helpers
# replaced. The four refusal-string probes together cover all 16
# nibbles (deadbeef, 12345678, 00000000, 9c000000).
PROBE_SRC = r"""module Main (main) where

import qualified AArch64NcgAtomics as A
import qualified AArch64NcgTlsVeneer as T
import qualified Armv6ImageWriter as W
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

secondWord :: [a] -> Maybe a
secondWord (_ : x : _) = Just x
secondWord _ = Nothing

main :: IO ()
main = do
  results <- sequence
    [ check "R3 hexDigit refusal goldens cover all nibbles"
        (W.verifyArmv6Eflags 0xDEADBEEF
           == Left "armv6: bad e_flags 0xdeadbeef (want 0x05000400)"
          && W.verifyArmv6Eflags 0x12345678
           == Left "armv6: bad e_flags 0x12345678 (want 0x05000400)"
          && W.verifyArmv6Eflags 0
           == Left "armv6: bad e_flags 0x00000000 (want 0x05000400)"
          && W.verifyArmv6Eflags 0x9C000000
           == Left "armv6: bad e_flags 0x9c000000 (want 0x05000400)")
    , check "R3 interworking veneer words unchanged"
        (W.genArmToThumbVeneerV6 0x20000 == [0xE51FF004, 0x20001]
          && W.genArmV6BranchVeneer 0x20000 == [0xE51FF004, 0x20000]
          && secondWord (W.genArmToThumbVeneerV6 0x20000) == Just 0x20001)
    , check "P1 atomics and TLS veneer goldens unchanged"
        (A.encCasal 0 1 2 == Right 0xC8E0FC41
          && A.encLdaddal 4 5 6 == Right 0xF8E400C5
          && A.dmbIsh == 0xD5033BBF
          && T.emitVeneer 16 0x1000 0x12345678
               == Right [0x90091A30, 0x9119E210, 0xD61F0200])
    , check "P2 writer attributes and header round trip"
        (W.parseArmAttributes W.armAttributesBytes == Right W.armv6Attributes
          && W.verifyArmv6ExecHeader (W.emitArmv6ExecHeader 0x11000)
               == Right 0x11000
          && isRight (W.verifyArmv6Eflags W.armv6EFlagsHard)
          && W.normalizeArmv6Triple "armv6-linux-gnueabihf" == Right "arm"
          && W.normalizeArmv6Triple W.armv6TripleFull == Right "arm")
    , check "N2 softfp and bad flags refused"
        (isLeft (W.verifyArmv6Eflags W.efArmEabiVer5)
          && isLeft (W.verifyArmv6Eflags 0)
          && isLeft (W.verifyArmv6Eflags 0xDEADBEEF))
    , check "N2 out-of-contract atomics refused"
        (isLeft (A.encCasal 31 1 2)
          && isLeft (A.encCasal 0 31 2)
          && isLeft (A.checkAtomicEa 4)
          && isLeft (A.encDmb 0)
          && isLeft (T.emitVeneer 0 0x1000 0x12345678))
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w237-codegen-aarch64-armv6-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        session = _session()
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w237-probe"
            cmd = [binary, "--make", *session["flags"], *repair,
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
        """Positive: all twelve modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all twelve modules compile strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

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
