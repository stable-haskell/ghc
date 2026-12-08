# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave 249 Slot w249-07: strict totality, batch 1.

Owned scope (exactly these twelve modules, nothing else):

    native-hs/clr/CilBlobSig.hs
    native-hs/clr/CilDllWriter.hs
    native-hs/clr/CilDllWriterCheck.hs
    native-hs/clr/CilSimOracle.hs
    native-hs/clr/ClrBenchCheck.hs
    native-hs/clr/ClrLiveBenchCorpus.hs
    native-hs/clr/ClrLiveKernelCommon.hs
    native-hs/clr/ClrLiveKernelsTier1.hs
    native-hs/clr/ClrLiveKernelsTier2.hs
    native-hs/clr/ClrLiveKernelsTier2b.hs
    native-hs/clr/ClrLiveKernelsTier3.hs
    native-hs/clr/ClrLiveKernelsTier4.hs
    tests/foundation/test_mb_w249_clr_batch1_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero lazy ``foldl``, zero ``foldl'`` in ANY
spelling -- bare, ``Data.List``-qualified, or ``Data.ByteString``-qualified
-- and zero partial Prelude helpers (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``, ``undefined``) in
non-comment, non-string code across all twelve owned modules. The four
``appendB3`` difference-list splices (Tier1-4) that used the strict
``Data.List.foldl'`` idiom are now total pattern-matched strict tail
recursion (``go !d []`` / ``go !d (xs : xss)`` behind ``BangPatterns``)
with byte-identical observable behavior; the now-unused qualified
``Data.List (foldl')`` imports are gone. Every remaining
``foldl``/``foldr``-shaped token lives inside embedded oracle ``String``
literals or ``--`` comments and is preserved verbatim. All twelve
modules keep explicit export lists and compile clean under the exact
strict set on both GHC 9.8.4 and GHC 9.14.1.

* regression: the pre-fix shape (``appendB3 chunks =
  Data.List.foldl' ...`` plus ``import qualified Data.List (foldl')``)
  is reconstructed exactly per Tier file and the static scanners are
  shown to fail on it (failing-first reproducer for every replaced
  site); the same-leg scanner self-check proves the detector is not
  vacuous.
* positive (+): strict compile of all twelve owned modules plus live
  probe execution on GHC 9.8.4 and GHC 9.14.1; the probe pins tier
  kernel counts, per-tier method/stdout goldens (driving the repaired
  ``appendB3``/``snocB3`` paths end to end), corpus/oracle identities,
  and valid-input acceptances.
* negative (-): malformed inputs fail closed deterministically
  (unknown benchmark/variant lookups, empty partitions, NUL-hostile
  blob bytes, refused assembly scopes, unknown oracle kernels) plus
  static zero-partial / zero-fold checks and a zero-leaked-artifacts
  check (``.hi``/``.o`` inside ``native-hs/`` and ``tests/`` are
  excluded per the slot contract; ``.dyn_*`` anywhere under those
  trees is a leak).

Live legs compile the ten library modules plus the probe with the
strict set into the shared ``-outputdir`` closures
(``/tmp/w249-07-obj-984`` / ``/tmp/w249-07-obj-914``); the two ``Main``
check modules compile ``-c`` into caller-owned tempdirs (their shared
``Main`` module name would collide in one outputdir). Probe sources,
check objects, and binaries live in ``tempfile.TemporaryDirectory``
and are cleaned after.
"""

from __future__ import annotations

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
TESTS = ROOT / "tests"

OWNED = [
    "CilBlobSig.hs",
    "CilDllWriter.hs",
    "CilDllWriterCheck.hs",
    "CilSimOracle.hs",
    "ClrBenchCheck.hs",
    "ClrLiveBenchCorpus.hs",
    "ClrLiveKernelCommon.hs",
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier2b.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
]

OWNED_NAMES = {
    "CilBlobSig.hs": "CilBlobSig",
    "CilDllWriter.hs": "CilDllWriter",
    "CilDllWriterCheck.hs": "Main",
    "CilSimOracle.hs": "CilSimOracle",
    "ClrBenchCheck.hs": "Main",
    "ClrLiveBenchCorpus.hs": "ClrLiveBenchCorpus",
    "ClrLiveKernelCommon.hs": "ClrLiveKernelCommon",
    "ClrLiveKernelsTier1.hs": "ClrLiveKernelsTier1",
    "ClrLiveKernelsTier2.hs": "ClrLiveKernelsTier2",
    "ClrLiveKernelsTier2b.hs": "ClrLiveKernelsTier2b",
    "ClrLiveKernelsTier3.hs": "ClrLiveKernelsTier3",
    "ClrLiveKernelsTier4.hs": "ClrLiveKernelsTier4",
}

# The four Tier modules whose ``appendB3`` sites this slice repairs.
TIER_FOLD_FILES = [
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
]

# Exact pre-fix spellings this slice replaces (one use site plus one
# import per Tier file: eight textual sites total).
OLD_APPEND = (
    "appendB3 chunks = Data.List.foldl' (\\d xs -> d . (xs ++)) id chunks []"
)
OLD_IMPORT = "import qualified Data.List (foldl')"

# Exact post-fix markers: total strict tail recursion behind BangPatterns.
NEW_GO_BASE = "go !d [] = d []"
NEW_GO_STEP = "go !d (xs : xss) = go (d . (xs ++)) xss"
NEW_PRAGMA = "{-# LANGUAGE BangPatterns #-}"

# The exact strict set the audit certifies (mirrors the slot contract
# and the live legs below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (CilAst/PeCliVerifier in clr/, plus codegen/mstg).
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

# Shared object closures (slot contract: reuse across runs, never in-tree).
OBJDIR_984 = Path("/tmp/w249-07-obj-984")
OBJDIR_914 = Path("/tmp/w249-07-obj-914")

# Probe goldens: hand-recorded from the post-fix probe on GHC 9.8.4 and
# verified byte-identical on GHC 9.14.1 and against the pre-fix tree
# (pre-fix overlay build output equals post-fix output exactly).
GOLDEN_COUNTS = {
    "tier1": 10,
    "tier2": 10,
    "tier2b": 3,
    "tier3": 12,
    "tier4": 4,
}
GOLDEN_METHODS = {
    "tier1": 32,
    "tier2": 67,
    "tier2b": 8,
    "tier3": 78,
    "tier4": 24,
}
GOLDEN_STDOUT = {
    "tier1": 91,
    "tier2": 132,
    "tier2b": 21,
    "tier3": 102,
    "tier4": 55,
}
GOLDEN_LIVECELLS = 39

# (leg name, must appear as "W249 PASS <name>" in probe stdout)
PROBE_LEGS = [
    "counts",
    "shapes",
    "livecells",
    "lookup-valid",
    "lookup-refused",
    "partition",
    "istop",
    "unlines",
    "blob-refuse",
    "blob-roundtrip",
    "ext-support",
    "ext-refuse",
    "oracle",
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
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # NOTE: ``reads``/``readMaybe``/``readFile``/``readIORef`` never
    # throw-or-crash the way bare ``read`` does, so only bare ``read``
    # stays banned here.
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Lazy ``foldl``: ``foldl`` not followed by ``'`` or a word char, and
# not preceded by a qualifier dot or word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
# ANY ``foldl'`` token in ANY spelling (bare, ``Data.List``-qualified,
# ``BS``-qualified, or inside an import list): this slot replaces them
# all, so no qualifier exception applies.
ANY_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _lazy_foldl_hits(path: Path) -> list[str]:
    return [
        "%s:%d: %s" % (path.name, lineno, code.strip())
        for lineno, code in _code_lines(path)
        if LAZY_FOLDL_RE.search(code)
    ]


def _fold_prime_hits(path: Path) -> list[str]:
    """ANY ``foldl'`` token in code remainder (no qualifier exception)."""
    return [
        "%s:%d: %s" % (path.name, lineno, code.strip())
        for lineno, code in _code_lines(path)
        if ANY_FOLDL_PRIME_RE.search(code)
    ]


def _prefix_text(path: Path) -> str:
    """Reconstruct the exact pre-fix text of one repaired Tier file.

    Replaces the post-fix ``go`` block with the old ``appendB3``
    ``Data.List.foldl'`` line and re-adds the old qualified import.
    The regression leg below feeds this text to the scanners: a green
    scanner must fail on it.
    """
    text = path.read_text(encoding="utf-8")
    post_block = (
        "appendB3 chunks = go id chunks\n"
        "  where\n"
        "    -- Total strict tail recursion: the same difference-list fold the\n"
        "    -- former 'Data.List.foldl'' site performed, with identical heap\n"
        "    -- on every input.\n"
        "    go !d [] = d []\n"
        "    go !d (xs : xss) = go (d . (xs ++)) xss"
    )
    assert post_block in text, "post-fix block drift in " + path.name
    intro, _, _ = text.partition("appendB3 chunks = go id chunks")
    pre = intro + OLD_APPEND + text.split(post_block, 1)[1]
    anchor = None
    for cand in ("import Data.Int (Int32)\n", "import Data.Int (Int64)\n",
                 "import Data.Word (Word32)\n"):
        if cand in pre:
            anchor = cand
            break
    assert anchor is not None, "import anchor drift in " + path.name
    pre = pre.replace(anchor, anchor + OLD_IMPORT + "\n", 1)
    return pre


def _hits_in_text(text: str) -> tuple[list[str], list[str], list[str]]:
    partial = [
        code.strip()
        for code in _code_lines_text(text)
        if any(rx.search(code) for rx in PARTIAL_RES) or BANG_RE.search(code)
    ]
    lazy = [
        code.strip()
        for code in _code_lines_text(text)
        if LAZY_FOLDL_RE.search(code)
    ]
    prime = [
        code.strip()
        for code in _code_lines_text(text)
        if ANY_FOLDL_PRIME_RE.search(code)
    ]
    return partial, lazy, prime


class MbW249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((CLR / name).is_file(), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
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

    def test_regression_no_foldl_prime_any_spelling(self) -> None:
        """Regression: zero ``foldl'`` tokens in ANY spelling (R).

        Bare, ``Data.List``-qualified, or inside an import list: this
        slot replaces them all, so no qualifier exception applies.
        """
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_fold_prime_hits(CLR / name))
        self.assertEqual(hits, [], "foldl' survivors: %r" % (hits,))

    def test_positive_strict_recursion_shape(self) -> None:
        """Positive: all four sites are strict ``go !acc`` recursion (+)."""
        for name in TIER_FOLD_FILES:
            text = (CLR / name).read_text(encoding="utf-8")
            with self.subTest(module=name):
                self.assertIn(NEW_PRAGMA, text, "BangPatterns drift")
                self.assertIn(NEW_GO_BASE, text, "base-case drift")
                self.assertIn(NEW_GO_STEP, text, "step-case drift")
                self.assertNotIn(OLD_APPEND, text, "old fold survivor")
                self.assertNotIn(OLD_IMPORT, text, "old import survivor")

    def test_regression_prefix_reproducer_per_site(self) -> None:
        """Regression: the exact pre-fix text fails the scanners (R).

        Failing-first reproducer for every replaced fold/partial site:
        reconstructing the pre-fix shape (old ``appendB3`` line plus
        old qualified import) makes both fold scanners fire on each of
        the four Tier files.
        """
        for name in TIER_FOLD_FILES:
            with self.subTest(module=name):
                pre = _prefix_text(CLR / name)
                _, lazy, prime = _hits_in_text(pre)
                self.assertTrue(
                    any(OLD_APPEND.split(" = ")[0] in hit or "foldl'" in hit
                        for hit in prime),
                    "scanner misses pre-fix fold in " + name)
                self.assertGreaterEqual(len(prime), 2,
                                        "want use-site + import hits: " + name)
                self.assertEqual(lazy, [], "lazy scanner misfires: " + name)

    def test_regression_scanner_not_vacuous(self) -> None:
        """Regression: the scanners fire on every banned class (R)."""
        bad = "\n".join([
            "x = head xs",
            "x = tail xs",
            "x = init xs",
            "x = last xs",
            "x = fromJust m",
            "x = read s",
            "x = undefined",
            "x = xs !! 0",
            "x = foldl (+) 0 xs",
            "x = foldl' (+) 0 xs",
            "x = Data.List.foldl' f z xs",
            "import qualified Data.List (foldl')",
            "x = BS.foldl' f z xs",
        ])
        partial, lazy, prime = _hits_in_text(bad)
        self.assertEqual(len(partial), 8, "partial classes: %r" % (partial,))
        self.assertEqual(len(lazy), 1, "lazy classes: %r" % (lazy,))
        self.assertEqual(len(prime), 4, "prime classes: %r" % (prime,))

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): fail-closed refusal plumbing where used (-).

        The ``Either``/``Maybe`` plumbing modules fail closed through
        ``Left``/``Nothing``/``readMaybe``; the emitter tiers are total
        constructors by design (zero partials plus strict compile
        above), with oracle mismatches failing loudly in the probe.
        """
        plumbing = [
            "CilBlobSig.hs",
            "CilDllWriter.hs",
            "CilDllWriterCheck.hs",
            "CilSimOracle.hs",
            "ClrBenchCheck.hs",
        ]
        for name in plumbing:
            code = "\n".join(code for _, code in _code_lines(CLR / name))
            sites = re.findall(r"Left[\s(]|refuse|Nothing|readMaybe", code)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)
        corpus = "\n".join(
            code for _, code in _code_lines(CLR / "ClrLiveBenchCorpus.hs"))
        self.assertGreaterEqual(
            len(re.findall(r"Left[\s(]|refuse|Nothing|readMaybe", corpus)), 1,
            "corpus lookup never fails closed")

    def test_detector_refuses_partial_fixtures(self) -> None:
        """Negative: the detector fires on synthetic defect spellings."""
        bad = [
            "x = head xs",
            "x = tail xs",
            "x = init xs",
            "x = last xs",
            "x = fromJust m",
            "x = read s",
            "x = undefined",
            "x = xs !! 0",
            "x = foldl (+) 0 xs",
            "x = foldl' (+) 0 xs",
            OLD_APPEND,
            OLD_IMPORT,
        ]
        for line in bad:
            with self.subTest(line=line):
                hit = any(rx.search(line) for rx in PARTIAL_RES)
                hit = hit or bool(BANG_RE.search(line))
                hit = hit or bool(LAZY_FOLDL_RE.search(line))
                hit = hit or bool(ANY_FOLDL_PRIME_RE.search(line))
                self.assertTrue(hit, "detector missed: " + line)

    def test_detector_accepts_total_spellings(self) -> None:
        """Positive: the detector stays quiet on total spellings."""
        good = [
            "appendB3 chunks = go id chunks",
            "go !d [] = d []",
            "go !d (xs : xss) = go (d . (xs ++)) xss",
            "x = readMaybe s",
            "x = map toLower s",
            "-- x = head xs",
            '-- appendB3 chunks = Data.List.foldl\' f z xs',
            'oracle = "x = head xs !! 0"',
            'src = "foldl\' step 0 [0 .. n]"',
        ]
        for line in good:
            with self.subTest(line=line):
                code = _code_of(line)
                self.assertFalse(any(rx.search(code) for rx in PARTIAL_RES),
                                 "false positive: " + line)
                self.assertFalse(BANG_RE.search(code),
                                 "false positive: " + line)
                self.assertFalse(LAZY_FOLDL_RE.search(code),
                                 "false positive: " + line)
                self.assertFalse(ANY_FOLDL_PRIME_RE.search(code),
                                 "false positive: " + line)

    def test_negative_no_leaked_artifacts(self) -> None:
        """Negative: zero leaked build artifacts under source trees (-).

        Per the slot contract, ``.hi``/``.o`` inside ``native-hs/``
        and ``tests/`` are excluded from the failure condition;
        ``.dyn_hi``/``.dyn_o`` anywhere under those trees is a leak.
        """
        leaks: list[str] = []
        for root in (ROOT / "native-hs", TESTS):
            for path in root.rglob("*"):
                if path.suffix in (".dyn_hi", ".dyn_o"):
                    leaks.append(str(path.relative_to(ROOT)))
        self.assertEqual(leaks, [], "leaked artifacts: %r" % (leaks,))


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
    import glob as _glob

    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _ghc_candidates() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup/nix."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc-9.14", "ghc"):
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
        for hit in _safe_glob(pattern):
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


def _find_ghc(major: str, minor: str) -> str | None:
    """First candidate binary whose version matches ``major.minor``."""
    for binary in _ghc_candidates():
        if _ghc_version(binary).split(".")[:2] == [major, minor]:
            return binary
    return None


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment. Warning set untouched: these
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
    workdir = Path(tempfile.mkdtemp(prefix="w249-ghc-canary-"))
    try:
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
    finally:
        shutil.rmtree(str(workdir), ignore_errors=True)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


# Self-contained probe over the REAL repaired helpers: tier kernel
# counts and per-tier method/stdout goldens (driving the repaired
# ``appendB3``/``snocB3`` paths end to end), corpus/oracle identities,
# and fail-closed boundary legs. Goldens are recorded from the
# post-fix tree and verified byte-identical against the pre-fix tree
# and across both GHC families.
PROBE_SRC = r"""module Main (main) where

import CilAst (CilTypeDef (..))
import CilBlobSig (decodeCompressedUInt, encodeCompressedUInt)
import CilDllWriter (defaultClrHostFfiPolicy, isSupportedExtName)
import CilSimOracle (expectedResults, fuelBound, kernelArgs)
import ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , lookupLiveCell
  , lookupLiveCellB10
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , isTopDeclB10
  , partitionTopB10
  , unlinesB10
  )
import ClrLiveKernelsTier1 (tier1Kernels)
import ClrLiveKernelsTier2 (tier2Kernels)
import ClrLiveKernelsTier2b (tier2bKernels)
import ClrLiveKernelsTier3 (tier3Kernels)
import ClrLiveKernelsTier4 (tier4Kernels)
import System.Exit (exitFailure)

emit :: String -> IO ()
emit = putStrLn

check :: String -> Bool -> IO ()
check name True = emit ("W249 PASS " ++ name)
check name False = do
  emit ("W249 FAIL " ++ name)
  exitFailure

methodTotal :: [RealKernel] -> Int
methodTotal ks = go ks 0
  where
    go [] !n = n
    go (k : rest) !n = go rest (n + length (tdMethods (rkProgram k)))

stdoutTotal :: [RealKernel] -> Int
stdoutTotal ks = go ks 0
  where
    go [] !n = n
    go (k : rest) !n = go rest (n + length (rkExpectedStdout k))

shapeOk :: RealKernel -> Bool
shapeOk k =
  not (null (rkApp k))
  && not (null (rkBenchmark k))
  && not (null (rkVariant k))
  && not (null (rkNativeSource k))
  && not (null (rkExpectedStdout k))
  && last (rkExpectedStdout k) == '\n'
  && length (tdMethods (rkProgram k)) >= 2

main :: IO ()
main = do
  let t1 = tier1Kernels
      t2 = tier2Kernels
      t2b = tier2bKernels
      t3 = tier3Kernels
      t4 = tier4Kernels
  emit ("W249 count tier1 " ++ show (length t1))
  emit ("W249 count tier2 " ++ show (length t2))
  emit ("W249 count tier2b " ++ show (length t2b))
  emit ("W249 count tier3 " ++ show (length t3))
  emit ("W249 count tier4 " ++ show (length t4))
  emit ("W249 methods tier1 " ++ show (methodTotal t1))
  emit ("W249 methods tier2 " ++ show (methodTotal t2))
  emit ("W249 methods tier2b " ++ show (methodTotal t2b))
  emit ("W249 methods tier3 " ++ show (methodTotal t3))
  emit ("W249 methods tier4 " ++ show (methodTotal t4))
  emit ("W249 stdout tier1 " ++ show (stdoutTotal t1))
  emit ("W249 stdout tier2 " ++ show (stdoutTotal t2))
  emit ("W249 stdout tier2b " ++ show (stdoutTotal t2b))
  emit ("W249 stdout tier3 " ++ show (stdoutTotal t3))
  emit ("W249 stdout tier4 " ++ show (stdoutTotal t4))
  check "counts" (length t1 == 10 && length t2 == 10 && length t2b == 3)
  check "shapes" (all shapeOk (t1 ++ t2 ++ t2b ++ t3 ++ t4))
  check "livecells" (liveCellCount == length allLiveCells && liveCellCount == 39)
  case allLiveCells of
    [] -> do
      emit "W249 FAIL livecells-empty"
      exitFailure
    (c : _) ->
      check "lookup-valid" (lookupLiveCell (cellBenchmark c) (cellVariant c) == Just c)
  check "lookup-refused"
    ( lookupLiveCell "no-such-bench" "no-such-variant" == Nothing
      && lookupLiveCellB10 "fib" "int64" [] == Nothing
    )
  check "partition"
    ( partitionTopB10 [] == ([], [])
      && partitionTopB10 ["data Foo", "x = 1"] == (["data Foo"], ["x = 1"])
    )
  check "istop" (isTopDeclB10 "" == False && isTopDeclB10 "data Foo" == True)
  check "unlines" (unlinesB10 [] "" == "" && unlinesB10 ["a"] "" == "a\n")
  check "blob-refuse" (decodeCompressedUInt [] == Left "blob: truncated compressed integer")
  check "blob-roundtrip" (decodeCompressedUInt (encodeCompressedUInt 300) == Right (300, []))
  check "ext-support" (isSupportedExtName defaultClrHostFfiPolicy "System.Runtime" == True)
  check "ext-refuse" (isSupportedExtName defaultClrHostFfiPolicy "" == False
    && isSupportedExtName defaultClrHostFfiPolicy "System.Runtime.dll" == False)
  check "oracle"
    ( fuelBound == 50000000
      && not (null expectedResults)
      && kernelArgs "fib20" == [20]
      && kernelArgs "no-such-kernel" == []
    )
  emit "W249 DONE"
"""

LIB_MODULES = [n for n in OWNED if OWNED_NAMES[n] != "Main"]
MAIN_MODULES = [n for n in OWNED if OWNED_NAMES[n] == "Main"]


def _closure_imports_cashasher() -> list[str]:
    """Owned/closure modules importing ``MstgCasHasher`` (lcrypto gate)."""
    hits: list[str] = []
    for name in OWNED:
        for lineno, code in _code_lines(CLR / name):
            if "MstgCasHasher" in code:
                hits.append("%s:%d" % (name, lineno))
    return hits


def _run_strict_probe(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], objdir: Path, tag: str) -> str:
    """Strict-compile the shared closure, link the probe, run it.

    Returns probe stdout. The shared ``-outputdir`` closure is reused
    across runs; probe sources, the two ``Main`` check objects, and
    the binary live in a caller-owned tempdir that is cleaned after.
    On non-darwin, a link failure mentioning crypto retries once with
    ``-optl-lcrypto`` (dormant here: the closure never links
    ``MstgCasHasher``; see ``test_lcrypto_helper_scope``).
    """
    with tempfile.TemporaryDirectory(prefix="w249-07-probe-") as tmp:
        tmpdir = Path(tmp)
        probe_src = tmpdir / "W249ProbeMain.hs"
        probe_src.write_text(PROBE_SRC, encoding="utf-8")
        probe_bin = tmpdir / ("probe-" + tag)
        objdir.mkdir(parents=True, exist_ok=True)
        link_cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *INCLUDE_DIRS,
                    "-outputdir", str(objdir),
                    "-hidir", str(objdir),
                    "-odir", str(objdir),
                    str(probe_src), "-o", str(probe_bin)]
        proc = subprocess.run(link_cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0 and sys.platform != "darwin" and re.search(
                r"lcrypto|crypto", proc.stderr):
            retry = list(link_cmd)
            retry[-2:-2] = ["-optl-lcrypto"]
            proc = subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s probe build failed:\n%s" % (tag, proc.stderr[-4000:]))
        testcase.assertTrue(_safe_is_file(probe_bin),
                            "missing probe binary: " + tag)
        for name in MAIN_MODULES:
            # NOTE: ``--make -c`` derives the object path from
            # ``-odir`` plus the module name and ignores ``-o``, so
            # both ``Main`` checks land at ``<checkdir>/Main.o``;
            # each gets its own temp outputdir to avoid any shared
            # ``Main.o``/``Main.hi`` collision.
            checkdir = tmpdir / ("check-" + name.replace(".hs", ""))
            checkdir.mkdir(parents=True, exist_ok=True)
            out = checkdir / "Main.o"
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *INCLUDE_DIRS,
                   "-c", "native-hs/clr/" + name,
                   "-outputdir", str(checkdir),
                   "-hidir", str(checkdir),
                   "-odir", str(checkdir)]
            check = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=BUILD_TIMEOUT)
            testcase.assertEqual(
                check.returncode, 0,
                "strict %s check compile failed for %s:\n%s"
                % (tag, name, check.stderr[-4000:]))
            testcase.assertTrue(_safe_is_file(out),
                                "missing check object for " + name)
        run = subprocess.run([str(probe_bin)], cwd=str(ROOT),
                             capture_output=True, text=True,
                             timeout=RUN_TIMEOUT)
        testcase.assertEqual(
            run.returncode, 0,
            "probe failed on GHC-%s:\n%s" % (tag, run.stdout[-4000:]))
        return run.stdout


def _assert_probe_output(testcase: unittest.TestCase, out: str,
                         tag: str) -> None:
    for tier, want in GOLDEN_COUNTS.items():
        testcase.assertIn("W249 count %s %d" % (tier, want), out,
                          "count golden drift on GHC-%s: %s" % (tag, tier))
    for tier, want in GOLDEN_METHODS.items():
        testcase.assertIn("W249 methods %s %d" % (tier, want), out,
                          "methods golden drift on GHC-%s: %s" % (tag, tier))
    for tier, want in GOLDEN_STDOUT.items():
        testcase.assertIn("W249 stdout %s %d" % (tier, want), out,
                          "stdout golden drift on GHC-%s: %s" % (tag, tier))
    testcase.assertIn("W249 DONE", out, "probe incomplete on GHC-" + tag)
    for leg in PROBE_LEGS:
        with testcase.subTest(leg=leg):
            testcase.assertIn("W249 PASS " + leg, out)
    testcase.assertNotIn("W249 FAIL ", out)


class MbW249Live(unittest.TestCase):
    def test_lcrypto_helper_scope(self) -> None:
        """The link closure never needs ``-optl-lcrypto`` here (R).

        No owned module imports ``MstgCasHasher``; the retry helper in
        the link leg exists for non-darwin runners whose wider closure
        does, and stays dormant on this slot.
        """
        self.assertEqual(_closure_imports_cashasher(), [])

    def test_positive_strict_probe_ghc984(self) -> None:
        """Positive: strict compile + live probe on GHC 9.8.4 (+)."""
        ghc = _find_ghc("9", "8")
        self.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere")
        assert ghc is not None
        repair = _repair_flags_for(ghc)
        self.assertNotEqual(repair, ["__unusable__"],
                            "GHC 9.8.4 unusable in this environment")
        out = _run_strict_probe(self, ghc, repair, OBJDIR_984, "984")
        _assert_probe_output(self, out, "984")

    def test_positive_strict_probe_ghc914(self) -> None:
        """Positive: strict compile + live probe on GHC 9.14.1 (+).

        Required on darwin; on other platforms a missing 9.14.1 skips
        cleanly while 9.8.4 still carries the positive leg.
        """
        ghc = _find_ghc("9", "14")
        if ghc is None:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 is required on darwin")
            self.skipTest("GHC 9.14.1 absent on non-darwin")
            return
        repair = _repair_flags_for(ghc)
        self.assertNotEqual(repair, ["__unusable__"],
                            "GHC 9.14.1 unusable in this environment")
        out = _run_strict_probe(self, ghc, repair, OBJDIR_914, "914")
        _assert_probe_output(self, out, "914")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
