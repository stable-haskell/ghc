# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the CLR live-kernel tiers & FFI/ILC totality slice.

Owned scope (exactly these ten modules, nothing else):

    native-hs/clr/ClrLiveKernelsTier1.hs
    native-hs/clr/ClrLiveKernelsTier2.hs
    native-hs/clr/ClrLiveKernelsTier2b.hs
    native-hs/clr/ClrLiveKernelsTier3.hs
    native-hs/clr/ClrLiveKernelsTier4.hs
    native-hs/clr/CabalClrSources.hs
    native-hs/clr/ClrCompilerDaemon.hs
    native-hs/clr/ClrCompilerMain.hs
    native-hs/clr/ClrFfiLowering.hs
    native-hs/clr/ClrIlcPipeline.hs
    tests/foundation/test_mb_w238_clr_live_tiers_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero real partial Prelude calls
(``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare ``read``,
``maximum``, ``minimum``, ``undefined``), zero ``!!``, zero lazy
``foldl`` and zero bare ``foldl'`` across all ten owned modules. The
strict qualified ``Data.List.foldl'`` idiom behind ``appendB3`` in
Tier1-4 stays exactly as Wave 222 certified it (that triad pins the
qualified import and the ``appendB3 chunks = Data.List.foldl'``
shape as positive evidence); every lookup is fail-closed
``Maybe``/``Either``. The two sum-type catch-all wildcards the audit
surfaced -- ``isWindowsRid _ = False`` over ``TargetRid`` and
``isClockDowncall _ _ _ _ = False`` over ``FfiSafety`` -- are now
explicit total enumerations, so a future constructor fails
compilation (``-Wincomplete-uni-patterns``) instead of silently
taking the old default path. All remaining ``tail``/``head``/``!!``
shaped tokens live inside embedded oracle ``String`` literals or
``--`` comments and are preserved verbatim.

* regression: the pre-fix ancestor ``9d51e9bd`` carries the two
  wildcard defaults (verified live via ``git show``) and lacks the
  explicit enumerations; the static legs below fail on that text and
  pin the byte-level consequence: all ten modules compile to object
  code under the exact strict set on both GHC 9.8.4 and GHC 9.14.1.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins tier kernel counts and
  stdout goldens (driving ``snocB3``/``appendB3`` end to end),
  kernel benchmark/variant identities, the explicit RID/safety
  verdicts, and valid-input acceptances across the Cabal/daemon/
  driver/FFI/ILC gates.
* negative (-): malformed inputs fail closed deterministically --
  empty/traversal/absolute Cabal paths, unknown predicates, unknown
  driver flags, void FFI arguments, empty entries, refused RTS
  symbols, NUL bytes, blank/duplicated/conflicting ILC flags,
  unknown RIDs, unconfined paths, out-of-bound struct layouts,
  hot/cold descriptor overlap, truncated response files -- and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.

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
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier2b.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
    "CabalClrSources.hs",
    "ClrCompilerDaemon.hs",
    "ClrCompilerMain.hs",
    "ClrFfiLowering.hs",
    "ClrIlcPipeline.hs",
]

OWNED_NAMES = {
    "ClrLiveKernelsTier1.hs": "ClrLiveKernelsTier1",
    "ClrLiveKernelsTier2.hs": "ClrLiveKernelsTier2",
    "ClrLiveKernelsTier2b.hs": "ClrLiveKernelsTier2b",
    "ClrLiveKernelsTier3.hs": "ClrLiveKernelsTier3",
    "ClrLiveKernelsTier4.hs": "ClrLiveKernelsTier4",
    "CabalClrSources.hs": "CabalClrSources",
    "ClrCompilerDaemon.hs": "ClrCompilerDaemon",
    "ClrCompilerMain.hs": "ClrCompilerMain",
    "ClrFfiLowering.hs": "ClrFfiLowering",
    "ClrIlcPipeline.hs": "ClrIlcPipeline",
}

# The four Tier modules keep the Wave-222-certified strict fold idiom:
# the qualified import plus the qualified ``appendB3`` use site.
FOLD_MODULES = [
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
]
QUALIFIED_IMPORT = "import qualified Data.List (foldl')"
QUALIFIED_APPEND = "appendB3 chunks = Data.List.foldl'"

# Pre-fix ancestor pinned by the task statement (never HEAD). The
# regression legs assert it carries the two wildcard defaults and
# lacks the explicit enumerations this slice adds.
ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"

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
# sibling imports (CilAst/ClrLiveKernelCommon in clr/, encoders in
# codegen/, CAS hashing in mstg/).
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
    "R1 rid enumeration matches old wildcard goldens",
    "R2 safety enumeration matches old wildcard goldens",
    "R3 tier counts and stdout goldens byte-identical",
    "P1 cabal sources resolve valid inputs",
    "P2 daemon parses and normalizes valid inputs",
    "P3 driver parses and renders valid inputs",
    "P4 ffi lowering accepts valid modes",
    "P5 ilc pipeline accepts valid inputs",
    "P6 tier kernel identities preserved",
    "N1 ffi lowering refuses corrupt modes",
    "N2 ilc pipeline refuses corrupt inputs",
    "N3 cabal sources refuse corrupt inputs",
    "N4 driver refuses corrupt inputs",
    "N5 daemon routing and confinement refuse",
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


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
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
    # NOTE: ``reads``/``readMaybe``/``readFile``/``readTVarIO`` never
    # throw-or-crash the way bare ``read`` does, so only bare ``read``
    # stays banned here.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# A bare foldl' token: not preceded by a qualifier dot, word char or
# quote (so the certified ``Data.List.foldl'`` spelling is quiet).
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")

# The two pre-fix wildcard defaults this slice replaces with explicit
# total enumerations (code-remainder text, string/comment-insensitive).
OLD_RID_WILDCARD = "isWindowsRid _ = False"
OLD_CLOCK_WILDCARD = "isClockDowncall _ _ _ _ = False"
# The explicit enumerations that replace them.
NEW_RID_MARKERS = [
    "isWindowsRid RidOsxArm64 = False",
    "isWindowsRid RidOsxX64 = False",
    "isWindowsRid RidLinuxX64 = False",
    "isWindowsRid RidLinuxArm64 = False",
    "isWindowsRid RidWinX64 = True",
    "isWindowsRid RidWinArm64 = True",
]
NEW_CLOCK_MARKERS = [
    "isClockDowncall FfiSafe _ _ _ = False",
    "isClockDowncall FfiInterruptible _ _ _ = False",
]


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _bare_fold_hits(path: Path) -> list[str]:
    """Bare ``foldl'`` tokens (the certified qualified spelling is quiet)."""
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            if BARE_FOLDL_RE.search(code) and "Data.List" not in code:
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
            continue
        if BARE_FOLDL_RE.search(code) and "Data.List.foldl'" not in code:
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _lazy_foldl_hits(path: Path) -> list[str]:
    return [
        "%s:%d: %s" % (path.name, lineno, code.strip())
        for lineno, code in _code_lines(path)
        if LAZY_FOLDL_RE.search(code)
    ]


class MbW238Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All ten audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((CLR / name).is_file(), "missing owned module: " + name)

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

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls and ``!!`` (R)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CLR / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_lazy_foldl(self) -> None:
        """Regression: zero lazy ``foldl`` tokens (R)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_lazy_foldl_hits(CLR / name))
        self.assertEqual(hits, [], "lazy foldl survivors: %r" % (hits,))

    def test_regression_no_bare_foldl_prime(self) -> None:
        """Regression: zero bare ``foldl'`` tokens (R).

        The certified ``Data.List.foldl'`` spelling behind
        ``appendB3`` (Wave 222) stays quiet here on purpose.
        """
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_bare_fold_hits(CLR / name))
        self.assertEqual(hits, [], "bare foldl' survivors: %r" % (hits,))

    def test_positive_qualified_fold_idiom_retained(self) -> None:
        """Positive: the Wave-222-certified fold idiom is intact (+)."""
        for name in FOLD_MODULES:
            text = (CLR / name).read_text(encoding="utf-8")
            self.assertIn(QUALIFIED_IMPORT, text,
                          "qualified import drift in " + name)
            self.assertIn(QUALIFIED_APPEND, text,
                          "appendB3 shape drift in " + name)

    def test_positive_explicit_enumerations_present(self) -> None:
        """Positive: both sum-type wildcards are explicit now (+)."""
        ilc = (CLR / "ClrIlcPipeline.hs").read_text(encoding="utf-8")
        for marker in NEW_RID_MARKERS:
            self.assertIn(marker, ilc, "RID enumeration drift: " + marker)
        ffi = (CLR / "ClrFfiLowering.hs").read_text(encoding="utf-8")
        for marker in NEW_CLOCK_MARKERS:
            self.assertIn(marker, ffi, "safety enumeration drift: " + marker)
        self.assertNotIn(OLD_RID_WILDCARD, ilc, "RID wildcard survivor")
        self.assertNotIn(OLD_CLOCK_WILDCARD, ffi, "safety wildcard survivor")

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries the pre-fix wildcards.

        Pins ``9d51e9bd`` as the pre-fix tree: the wildcard defaults
        this slice replaces, plus the certified qualified-fold idiom
        it keeps. Fails if the pin drifts or is unreachable.
        """
        ilc = subprocess.run(
            ["git", "show", "%s:native-hs/clr/ClrIlcPipeline.hs" % ANCESTOR],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(ilc.returncode, 0, "ancestor unreachable: " + ANCESTOR)
        self.assertIn(OLD_RID_WILDCARD, ilc.stdout, "ancestor RID drift")
        # The two True equations pre-date this slice; only the four
        # explicit False equations are new.
        for marker in NEW_RID_MARKERS:
            if marker.endswith("= True"):
                self.assertIn(marker, ilc.stdout,
                              "ancestor True-equation drift: " + marker)
            else:
                self.assertNotIn(marker, ilc.stdout,
                                 "ancestor already explicit: " + marker)
        ffi = subprocess.run(
            ["git", "show", "%s:native-hs/clr/ClrFfiLowering.hs" % ANCESTOR],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(ffi.returncode, 0, "ancestor unreachable: " + ANCESTOR)
        self.assertIn(OLD_CLOCK_WILDCARD, ffi.stdout, "ancestor safety drift")
        for marker in NEW_CLOCK_MARKERS:
            self.assertNotIn(marker, ffi.stdout,
                             "ancestor already explicit: " + marker)
        tier = subprocess.run(
            ["git", "show",
             "%s:native-hs/clr/ClrLiveKernelsTier1.hs" % ANCESTOR],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(tier.returncode, 0, "ancestor unreachable: " + ANCESTOR)
        self.assertIn(QUALIFIED_IMPORT, tier.stdout, "ancestor fold drift")
        self.assertIn(QUALIFIED_APPEND, tier.stdout, "ancestor fold drift")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): refusal plumbing where it exists (-).

        The five plumbing modules fail closed through ``Either``;
        the five emitter tiers are total constructors by design
        (zero partials plus strict compile above), with oracle
        mismatches failing loudly in the campaign driver.
        """
        plumbing = [
            "CabalClrSources.hs",
            "ClrCompilerDaemon.hs",
            "ClrCompilerMain.hs",
            "ClrFfiLowering.hs",
            "ClrIlcPipeline.hs",
        ]
        for name in plumbing:
            code = "\n".join(code for _, code in _code_lines(CLR / name))
            # ``Either`` refusal, ``Maybe`` absence, ``readMaybe``
            # total parsing: whichever fail-closed idiom the module
            # uses (the daemon threads ``Maybe`` throughout).
            sites = re.findall(r"Left[\s(]|refuse|Nothing|readMaybe", code)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_detector_refuses_partial_fixtures(self) -> None:
        """Negative: the detector fires on synthetic defect spellings."""
        bad = [
            "x = head xs",
            "x = tail xs",
            "x = init xs",
            "x = last xs",
            "x = fromJust m",
            "x = read s",
            "x = maximum xs",
            "x = minimum xs",
            "x = undefined",
            "x = xs !! 0",
            "x = foldl (+) 0 xs",
            "x = foldl' (+) 0 xs",
        ]
        for line in bad:
            with self.subTest(line=line):
                hit = any(rx.search(line) for rx in PARTIAL_RES)
                hit = hit or bool(BANG_RE.search(line))
                hit = hit or bool(LAZY_FOLDL_RE.search(line))
                hit = hit or bool(BARE_FOLDL_RE.search(line))
                self.assertTrue(hit, "detector missed: " + line)

    def test_detector_accepts_total_spellings(self) -> None:
        """Positive: the detector stays quiet on total spellings."""
        good = [
            "appendB3 chunks = Data.List.foldl' (\\d xs -> d . (xs ++)) id chunks []",
            "import qualified Data.List (foldl')",
            "isWindowsRid RidOsxArm64 = False",
            "isClockDowncall FfiSafe _ _ _ = False",
            "x = readMaybe s",
            "x = map toLower s",
            "x = sortNubB8 xs",
            "-- x = head xs",
            'oracle = "x = head xs !! 0"',
        ]
        for line in good:
            with self.subTest(line=line):
                code = _code_of(line)
                self.assertFalse(any(rx.search(code) for rx in PARTIAL_RES),
                                 "false positive: " + line)
                self.assertFalse(BANG_RE.search(code), "false positive: " + line)
                if line.strip().startswith("import "):
                    continue
                if "Data.List.foldl'" not in code:
                    self.assertFalse(BARE_FOLDL_RE.search(code),
                                     "false positive: " + line)
                self.assertFalse(LAZY_FOLDL_RE.search(code),
                                 "false positive: " + line)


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
               *INCLUDE_DIRS, "-c", "native-hs/clr/" + name,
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


# Self-contained probe over the REAL repaired helpers: the explicit
# RID/safety enumerations against the old wildcard goldens, tier
# kernel counts and stdout goldens (driving snocB3/appendB3 end to
# end), kernel identities, and valid/refusal gates across the
# Cabal/daemon/driver/FFI/ILC surface. Goldens are hand-computed from
# the corpus constants, independent of the helpers they exercise.
PROBE_SRC = r"""module Main (main) where

import qualified CabalClrSources as Cab
import qualified ClrCompilerDaemon as D
import qualified ClrCompilerMain as M
import qualified ClrFfiLowering as F
import qualified ClrIlcPipeline as I
import qualified ClrLiveKernelCommon as K
import qualified ClrLiveKernelsTier1 as T1
import qualified ClrLiveKernelsTier2 as T2
import qualified ClrLiveKernelsTier2b as T2b
import qualified ClrLiveKernelsTier3 as T3
import qualified ClrLiveKernelsTier4 as T4
import Data.List (isInfixOf)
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

stdouts :: [K.RealKernel] -> [String]
stdouts = map K.rkExpectedStdout

tgt :: Cab.CabalClrTarget
tgt = Cab.resolveCabalClrTarget [("fast", True)]

cabalDoc :: String
cabalDoc = "library\n  clr-sources: Foo.hs\n  if os(net10)\n    c-sources: bar.c\n"

main :: IO ()
main = do
  secs <- D.daemonIdleSecs (Just 5)
  results <- sequence
    [ check "R1 rid enumeration matches old wildcard goldens"
        (map I.isWindowsRid I.allTargetRids
          == [False, False, False, False, True, True]
          && I.isWindowsRid I.RidWinX64
          && I.isWindowsRid I.RidWinArm64
          && not (I.isWindowsRid I.RidLinuxX64))
    , check "R2 safety enumeration matches old wildcard goldens"
        (F.isClockDowncall F.FfiUnsafe "getMonotonicNSec" [] F.FfiWord
          && F.isClockDowncall F.FfiUnsafe "clock_gettime" [] F.FfiInt
          && F.isClockDowncall F.FfiUnsafe "ghcjvm_monotonic_ns" [] F.FfiWord
          && not (F.isClockDowncall F.FfiSafe "getMonotonicNSec" [] F.FfiWord)
          && not (F.isClockDowncall F.FfiInterruptible "getMonotonicNSec" [] F.FfiWord)
          && not (F.isClockDowncall F.FfiUnsafe "getMonotonicNSec" [F.FfiInt] F.FfiWord)
          && not (F.isClockDowncall F.FfiUnsafe "getMonotonicNSec" [] F.FfiVoid)
          && not (F.isClockDowncall F.FfiUnsafe "nope" [] F.FfiWord))
    , check "R3 tier counts and stdout goldens byte-identical"
        (length T1.tier1Kernels == 10
          && length T2.tier2Kernels == 10
          && length T2b.tier2bKernels == 3
          && length T3.tier3Kernels == 12
          && length T4.tier4Kernels == 4
          && "859845\n" `elem` stdouts T1.tier1Kernels
          && "196418\n" `elem` stdouts T1.tier1Kernels
          && "8\n" `elem` stdouts T1.tier1Kernels
          && "724\n" `elem` stdouts T1.tier1Kernels
          && "1784293664\n" `elem` stdouts T1.tier1Kernels
          && "6450170324462725651\n" `elem` stdouts T2.tier2Kernels
          && "335373469987319\n" `elem` stdouts T2.tier2Kernels
          && "-26999291015155\n" `elem` stdouts T2.tier2Kernels
          && "524180800\n" `elem` stdouts T2.tier2Kernels
          && "524179248\n" `elem` stdouts T2.tier2Kernels
          && "524286095\n" `elem` stdouts T2.tier2Kernels
          && "845735325\n" `elem` stdouts T2.tier2Kernels
          && "5624\n" `elem` stdouts T2b.tier2bKernels
          && "315653\n" `elem` stdouts T2b.tier2bKernels
          && "46447452\n" `elem` stdouts T2b.tier2bKernels
          && "21475644948600\n" `elem` stdouts T3.tier3Kernels
          && "128001\n" `elem` stdouts T3.tier3Kernels
          && "40001\n" `elem` stdouts T3.tier3Kernels
          && "20001\n" `elem` stdouts T3.tier3Kernels
          && "16018\n" `elem` stdouts T3.tier3Kernels
          && "64001\n" `elem` stdouts T3.tier3Kernels
          && "2001\n" `elem` stdouts T3.tier3Kernels
          && "150085000\n" `elem` stdouts T3.tier3Kernels
          && "21475644948601\n" `elem` stdouts T3.tier3Kernels
          && "762445568\n" `elem` stdouts T4.tier4Kernels
          && "37221636\n" `elem` stdouts T4.tier4Kernels
          && "Hello, benchmark!\n" `elem` stdouts T4.tier4Kernels)
    , check "P1 cabal sources resolve valid inputs"
        (Cab.evalClrCondition tgt "arch(clr)" == Right True
          && Cab.evalClrCondition tgt "os(net10)" == Right True
          && Cab.evalClrCondition tgt "flag(fast)" == Right True
          && Cab.evalClrCondition tgt "flag(slow)" == Right False
          && Cab.evalClrCondition tgt "!(flag(slow))" == Right True
          && Cab.parseCabalClrSources tgt "pkg" "pkg/pkg.cabal" cabalDoc
               == Right ["Foo.hs", "bar.c"]
          && Cab.parseCabalClrSources tgt "pkg" "pkg/pkg.cabal"
               "library\n  if os(win32)\n    c-sources: w.c\n" == Right [])
    , check "P2 daemon parses and normalizes valid inputs"
        (let c = D.parseDaemonArgs
                   ["--daemon", "--socket", "s", "--daemon-idle-secs", "7"]
         in D.dcMode c == D.ModeServe
          && D.dcSocketPath c == Just "s"
          && D.dcIdleSecs c == Just 7
          && D.parseDaemonArgs ["--stop-daemon"] == D.parseDaemonArgs ["--stop-daemon"]
          && D.dcMode (D.parseDaemonArgs ["--stop-daemon"]) == D.ModeStop
          && D.stripRoutingB11 ["--daemon", "--stop-daemon", "x"] == ["x"]
          && D.allDigitsB9 "123" && not (D.allDigitsB9 "")
          && D.daemonCacheToListB3 (D.daemonCacheFromListB3 [("b", "2"), ("a", "1")])
               == [("a", "1"), ("b", "2")]
          && D.lookupDaemonCache "a" (D.daemonCacheFromListB3 [("a", "1")])
               == Just "1"
          && D.daemonCacheSize (D.daemonCacheFromListB3 [("a", "1"), ("b", "2")]) == 2
          && secs == 5)
    , check "P3 driver parses and renders valid inputs"
        (M.parseXLangB11 "HS" == Right (Just "hs")
          && M.parseXLangB11 "none" == Right Nothing
          && M.hasSrcSuffixB11 "Foo.HS" && not (M.hasSrcSuffixB11 "foo.o")
          && (case M.parseClrArgsB11 "clr-unknown-net10-ghc" ["-o", "a", "x.hs"] of
                Right o -> M.optSources o == ["x.hs"] && M.optOut o == Just "a"
                Left _ -> False)
          && "net10.0" `isInfixOf` M.runtimeConfigJsonB3 "myapp"
          && "myapp" `isInfixOf` M.depsJsonB11 "myapp" ""
          && "#!/bin/sh" `isInfixOf` M.launcherScriptB11 "myapp" ""
          && "runtimes/linux-x64/native/" `isInfixOf` M.nativeManifestB11 [] ""
          && M.bundleFileNames "myapp"
               == ["myapp.dll", "myapp.runtimeconfig.json", "myapp.deps.json",
                   "META-INF/native-manifest.txt", "myapp"])
    , check "P4 ffi lowering accepts valid modes"
        ((case F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "bench_transform" [] F.FfiWord False) of
            Right l -> F.loweredHasSuppressGc l && F.isLeafDowncall l
              && not (F.loweredReversePInvoke l)
              && "entry=bench_transform" `isInfixOf` F.ppFfiB8 l ""
            Left _ -> False)
          && (case F.lowerFfi (F.FfiExport "cb" [] F.FfiVoid) of
                Right l -> F.loweredReversePInvoke l && not (F.isLeafDowncall l)
                Left _ -> False)
          && (case F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "f" [] F.FfiWord False) of
                Right l -> length (F.dedupStubsB3 [l, l]) == 1
                Left _ -> False)
          && F.sortNubB8 [3, 1, 2, 1 :: Int] == [1, 2, 3]
          && isRight (F.checkFfiModeB3 (F.FfiDowncall F.FfiSafe "lib" "f" [F.FfiInt] F.FfiVoid False)))
    , check "P5 ilc pipeline accepts valid inputs"
        (map I.parseRid ["osx-arm64", "osx-x64", "linux-x64", "linux-arm64", "win-x64", "win-arm64"]
           == [Just I.RidOsxArm64, Just I.RidOsxX64, Just I.RidLinuxX64,
               Just I.RidLinuxArm64, Just I.RidWinX64, Just I.RidWinArm64]
          && I.parseRid "nope" == Nothing
          && I.ridExeExt I.RidWinX64 == ".exe" && I.ridExeExt I.RidLinuxX64 == ""
          && isRight (I.rootDescriptorXmlB3Checked "app" ["E"] ["F"] ["H"] ["C"])
          && isRight (I.ilcResponseFileChecked "app" I.RidLinuxX64 [])
          && isRight (I.verifyIlcResponseFile
                        (I.ilcResponseFile "app" I.RidLinuxX64 []) "app" I.RidLinuxX64 [])
          && I.validateAssemblyName "app" == Right "app"
          && I.validateTargetAssembly "app" "linux-x64" == Right ("app", I.RidLinuxX64)
          && I.validateStructLayout "S" 8 [I.StructFieldLayout 0 4, I.StructFieldLayout 4 4]
               == Right 8
          && I.validateValueTupleLayout [4, 4] == Right 8
          && isRight (I.verifyPeCoffStub (I.peCoffStubBytes "app"))
          && isRight (I.verifyMachOStub (I.machoStubBytes "app"))
          && isRight (I.verifyElfStub (I.elfStubBytes "app")))
    , check "P6 tier kernel identities preserved"
        ((case T1.tier1Kernels of
            (k : _) -> K.rkBenchmark k == "collatz" && K.rkVariant k == "default"
            [] -> False)
          && (case T2.tier2Kernels of
                (k : _) -> K.rkBenchmark k == "word-bitops" && K.rkVariant k == "direct"
                [] -> False)
          && (case T2b.tier2bKernels of
                (k : _) -> K.rkBenchmark k == "bignum-arith-show" && K.rkVariant k == "show"
                [] -> False)
          && (case T3.tier3Kernels of
                (k : _) -> K.rkBenchmark k == "ffi-downcall-upcall"
                  && K.rkVariant k == "unsafe-downcall"
                [] -> False)
          && (case T4.tier4Kernels of
                (k : _) -> K.rkBenchmark k == "compile-module-graph"
                  && K.rkVariant k == "default"
                [] -> False))
    , check "N1 ffi lowering refuses corrupt modes"
        (isLeft (F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "" [] F.FfiWord False))
          && isLeft (F.lowerFfi (F.FfiDowncall F.FfiUnsafe "" "f" [] F.FfiWord False))
          && isLeft (F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "myStgClosure" [] F.FfiWord False))
          && isLeft (F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "f\0g" [] F.FfiWord False))
          && isLeft (F.lowerFfi (F.FfiDowncall F.FfiUnsafe "lib" "f" [F.FfiVoid] F.FfiWord False))
          && isLeft (F.checkFfiModeB3 (F.FfiExport "e" [F.FfiVoid] F.FfiVoid))
          && not (F.refusedRts "bench_transform"))
    , check "N2 ilc pipeline refuses corrupt inputs"
        (isLeft (I.validateIlcCapFlags [])
          && isLeft (I.validateIlcCapFlags ["--trimmode:full", "--trimmode:full"])
          && isLeft (I.validateIlcCapFlags ["--trimmode:fast"])
          && isLeft (I.validateIlcCapFlags ["--runtimeidentifier:linux-x64"])
          && isLeft (I.validateIlcCapFlags ["--trimmode:full", "--runtimeidentifier:nope-9"])
          && isLeft (I.validateIlcCapFlags
                        ["--trimmode:full", "--runtimeidentifier:linux-x64",
                         "--runtimeidentifier:win-x64"])
          && isLeft (I.validateAssemblyName "")
          && isLeft (I.validateAssemblyName "/abs")
          && isLeft (I.validateAssemblyName "a.dll")
          && isLeft (I.validateAssemblyName "a/b")
          && isLeft (I.validateTargetAssembly "app" "nope")
          && isLeft (I.validateStructLayout "" 8 [I.StructFieldLayout 0 8])
          && isLeft (I.validateStructLayout "S" 0 [I.StructFieldLayout 0 1])
          && isLeft (I.validateStructLayout "S" 8 [])
          && isLeft (I.validateStructLayout "S" 8 [I.StructFieldLayout (-1) 4])
          && isLeft (I.validateStructLayout "S" 8 [I.StructFieldLayout 4 8])
          && isLeft (I.validateStructLayout "S" 8
                        [I.StructFieldLayout 0 8, I.StructFieldLayout 4 4])
          && isLeft (I.validateValueTupleLayout [])
          && isLeft (I.validateValueTupleLayout (replicate 9 1))
          && isLeft (I.validateValueTupleLayout [0])
          && isLeft (I.rootDescriptorXmlB3Checked "" [] [] [] [])
          && isLeft (I.rootDescriptorXmlB3Checked "app" [] [] ["H"] ["H"])
          && isLeft (I.ilcResponseFileChecked "" I.RidLinuxX64 [])
          && isLeft (I.ilcResponseFileChecked "app" I.RidLinuxX64 ["/abs"])
          && isLeft (I.nativeLinkerRspChecked "app" I.RidLinuxX64 ["a/../b"])
          && isLeft (I.confineOutputPath "/abs")
          && isLeft (I.confineOutputPath "a/../b")
          && isLeft (I.confineOutputPath "https://x/y")
          && isLeft (I.verifyIlcResponseFile "truncated" "app" I.RidLinuxX64 []))
    , check "N3 cabal sources refuse corrupt inputs"
        (isLeft (Cab.evalClrCondition tgt "bogus(x)")
          && isLeft (Cab.evalClrCondition tgt "read me")
          && isLeft (Cab.parseCabalClrSources tgt "pkg" "pkg/pkg.cabal"
                       "library\n  clr-sources: ../evil.hs\n")
          && isLeft (Cab.parseCabalClrSources tgt "pkg" "pkg/pkg.cabal"
                       "library\n  clr-sources: /abs.hs\n"))
    , check "N4 driver refuses corrupt inputs"
        (isLeft (M.parseXLangB11 "bogus")
          && isLeft (M.parseClrArgsB11 "p" ["--bogus-flag"])
          && isLeft (M.parseClrArgsB11 "p" ["-fclr-ref"])
          && isLeft (M.parseClrArgsB11 "p" ["-fclr-target=bogus"])
          && isLeft (M.parseClrArgsB11 "p" ["-Ddarwin_HOST_OS"])
          && not (M.hasSrcSuffixB11 ""))
    , check "N5 daemon routing and confinement refuse"
        (not (D.isRoutingB11 "foo")
          && D.stripRoutingB11 ["--daemon", "--stop-daemon", "x"] == ["x"]
          && D.normalizeDaemonRequestB11 "/tmp" ["--daemon", "x"] [] ==
             D.DaemonRequest "/tmp" ["x"] [])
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w238-clr-live-tiers-total-"))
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

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all ten modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all ten modules compile strict-clean on GHC 9.14."""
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
