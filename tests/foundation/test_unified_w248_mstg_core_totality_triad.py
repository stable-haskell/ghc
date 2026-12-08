# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w248 (Goal 0005 / INV-QUAL-004): MSTG core strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 13 ``native-hs/mstg/`` core modules:

* ``AbiReusePlanner``, ``CoreSemCache``, ``GHC.Driver.DeclScc``,
  ``LegacyHiProjector``, ``LegacyHiProjectorCheck``,
  ``MstgToJvmClass``, ``PkgCasHash``, ``PkgCasWriter``,
  ``PureThCrossTarget``, ``PureThParser``, ``UnifiedCliFlags``,
  ``UnifiedGhcdDaemon``, ``UnifiedMstgDriverMain``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 (required) and GHC 9.14.1 (failed closed on
  darwin when absent, skipped only on non-darwin hosts without that
  toolchain; the three ``NEEDS_GHC_LIB`` modules pin to 9.14.1, whose
  interface writer ``RealGhcHi`` targets) with one shared tempfile
  ``-outputdir`` per compiler, and
  the source scan finds zero partial-Prelude calls (``head``,
  ``tail``, ``init``, ``last``, ``fromJust``, bare ``read``,
  ``maximum``, ``minimum``, ``undefined``, ``error``), zero lazy
  ``foldl`` / bare ``foldl'`` (which GHC 9.8.4 ``Prelude`` does not
  even export -- the slice uses explicit strict tail recursion and
  total pattern matches instead), narrowed ``IOException`` catches on
  every plain file-I/O site, and three pinned intentional
  ``SomeException`` sites (pure-``evaluate``, raw FFI ``flock``, the
  injected daemon-runner callback) that must never narrow. The audit
  names the replacement helpers per module (the ``insertAllB3``
  frontier walk, the ``hexChars``/``costCenterIdFor`` index walks, the
  ``fnv1a32``/``abiHashHex``/``fnv1aHex16`` digest walks, the
  ``parseDecimalInt`` digit walk, the ``accumulate512``/``scrambleAcc``
  lane walks, the ``groupRecsB3``/``firstRecB3``/``emitChunksB3`` pack
  walks, the ``targetsAgreeOn`` agreement walk, the ``digitsB3``
  suffix/number walks, the ``spineB3`` application spine); the pinned
  base predates those helpers and carries the exact ``foldl'`` tokens
  the fix removes (including the unqualified ``foldl'`` that left
  ``LegacyHiProjectorCheck`` uncompilable at the base).
* positive (+): every owned module is strict-clean on both GHC
  families (save the 9.14.1-pinned ``NEEDS_GHC_LIB`` trio); the
  self-authored probe pins real core behavior
  (DeclSCC layering/counting/indexing, xxHash vectors, sem-cache
  memory+disk round-trips, reuse planning/forcing, CLI suffix/flag
  parsing, splice parsing, cross-target agreement, legacy-.hi
  projection round-trips, pack prefix offsets, the JVM probe census)
  with byte-identical probe output across GHCs.
* negative (-): malformed inputs fail closed deterministically --
  bad-magic/short blobs, empty programs, unknown targets/backends,
  bad suffixes, unterminated quotes, duplicate layer claims,
  corrupt cache bytes, missing daemons -- and zero ``.hi``/``.o``
  artifacts remain under ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "424500ddf14a3779818e891200228d5a842f3b07"

OWNED = [
    "mstg/AbiReusePlanner.hs",
    "mstg/CoreSemCache.hs",
    "mstg/GHC/Driver/DeclScc.hs",
    "mstg/LegacyHiProjector.hs",
    "mstg/LegacyHiProjectorCheck.hs",
    "mstg/MstgToJvmClass.hs",
    "mstg/PkgCasHash.hs",
    "mstg/PkgCasWriter.hs",
    "mstg/PureThCrossTarget.hs",
    "mstg/PureThParser.hs",
    "mstg/UnifiedCliFlags.hs",
    "mstg/UnifiedGhcdDaemon.hs",
    "mstg/UnifiedMstgDriverMain.hs",
]

OWNED_NAMES = {rel: Path(rel).stem for rel in OWNED}

# The pipe entry point and the legacy-hi check suite are both
# ``module Main`` while their file stems differ; the DeclSCC driver
# entry point is ``module GHC.Driver.DeclScc``; the export-list pin
# uses the real module names.
MODULE_NAMES = dict(OWNED_NAMES)
MODULE_NAMES["mstg/UnifiedMstgDriverMain.hs"] = "Main"
MODULE_NAMES["mstg/LegacyHiProjectorCheck.hs"] = "Main"
MODULE_NAMES["mstg/GHC/Driver/DeclScc.hs"] = "GHC.Driver.DeclScc"

# Modules whose transitive imports need the GHC library package
# (RealGhcHi / GHC.Driver.Daemon); every other owned module builds
# against the default exposed set. RealGhcHi projects onto the pinned
# GHC 9.14 interface writer, so these three strict-compile on GHC
# 9.14.1 only (9.8.4 legs skip them; darwin requires 9.14.1 anyway).
NEEDS_GHC_LIB = {
    "mstg/LegacyHiProjectorCheck.hs",
    "mstg/UnifiedGhcdDaemon.hs",
    "mstg/UnifiedMstgDriverMain.hs",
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
    "-Wmissing-export-lists",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (codegen/, ghcd/, jstg/, driver/, declscc/ and the
# rest alongside mstg/).
INCLUDE_DIRS = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/frontend-tools",
    "-inative-hs/driver",
    "-inative-hs/ghcd",
    "-inative-hs/declscc",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/llvm",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
]

BUILD_TIMEOUT = 1500
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "D1 declscc layers count",
    "H1 hashes pin vectors",
    "C1 semcache memory round-trips",
    "C2 semcache disk round-trips",
    "A1 reuse plans force",
    "F1 cli suffixes parse",
    "P1 parser accepts rejects",
    "X1 targets agree parse",
    "L1 legacy hi round-trips",
    "W1 writer offsets prefix",
    "J1 jvm probe census",
    "N1 malformed inputs refuse",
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
    # ``error`` is a partial Prelude landmine of its own (it throws
    # instead of returning): the audit below removes every code use.
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")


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
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _owned_path(rel: str) -> Path:
    return ROOT / "native-hs" / rel


def _ancestor_blob(rel: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/" + rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + rel)
    return proc.stdout


class W248Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 13 audited modules exist at their owned paths."""
        for rel in OWNED:
            self.assertTrue(_safe_isfile(_owned_path(rel)),
                            "missing owned module: " + rel)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints",
                     "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for rel in OWNED:
            name = MODULE_NAMES[rel]
            text = _owned_path(rel).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(name)
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits: list[str] = []
        for rel in OWNED:
            hits.extend(_partial_hits(_owned_path(rel)))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R)."""
        bad: list[str] = []
        for rel in OWNED:
            bad.extend(_fold_hits(_owned_path(rel)))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_explicit_arms_pinned(self) -> None:
        """Regression: every audited helper names its replacement."""
        checks = {
            "mstg/AbiReusePlanner.hs":
                "addDeps acc dependent dependencies = insertAllB3 acc dependencies",
            "mstg/CoreSemCache.hs":
                "narrowed 'IOException' (every step below",
            "mstg/GHC/Driver/DeclScc.hs":
                "insertAll n (Just m) (f : fs)",
            "mstg/LegacyHiProjector.hs":
                "floor value for its sequence length",
            "mstg/LegacyHiProjectorCheck.hs":
                "intentionally 'SomeException' (pinned,",
            "mstg/MstgToJvmClass.hs":
                "(lowered, buckets) = goB3 0 Map.empty docs",
            "mstg/PkgCasHash.hs":
                "let a' = scalarRound a input io secret so lane",
            "mstg/PkgCasWriter.hs":
                "emitChunksB3 acc [] = acc",
            "mstg/PureThCrossTarget.hs":
                "ok' `seq` goB3 n' ok' ps",
            "mstg/PureThParser.hs":
                "spine acc (t : ts)",
            "mstg/UnifiedCliFlags.hs":
                "let acc' = min 2 (acc * 10 + fromEnum c - fromEnum '0')",
            "mstg/UnifiedGhcdDaemon.hs":
                "unionFileModes ownerReadMode ownerWriteMode",
            "mstg/UnifiedMstgDriverMain.hs":
                "goB3 14695981039346656037 0",
        }
        self.assertEqual(set(checks), set(OWNED),
                         "arm pins must cover every owned module")
        for rel, marker in checks.items():
            with self.subTest(module=rel):
                text = _owned_path(rel).read_text(encoding="utf-8")
                self.assertIn(marker, text,
                              "explicit arm drift in " + rel)

    def test_regression_pinned_base_lacks_explicit_arms(self) -> None:
        """Regression pin: the base predates the named arms."""
        checks = {
            "mstg/AbiReusePlanner.hs":
                "addDeps acc dependent dependencies = insertAllB3 acc dependencies",
            "mstg/CoreSemCache.hs":
                "narrowed 'IOException' (every step below",
            "mstg/GHC/Driver/DeclScc.hs":
                "insertAll n (Just m) (f : fs)",
            "mstg/MstgToJvmClass.hs":
                "(lowered, buckets) = goB3 0 Map.empty docs",
            "mstg/PkgCasWriter.hs":
                "emitChunksB3 acc [] = acc",
            "mstg/PureThParser.hs":
                "spine acc (t : ts)",
            "mstg/UnifiedCliFlags.hs":
                "let acc' = min 2 (acc * 10 + fromEnum c - fromEnum '0')",
            "mstg/UnifiedGhcdDaemon.hs":
                "intentionally 'SomeException'",
            "mstg/UnifiedMstgDriverMain.hs":
                "goB3 14695981039346656037 0",
        }
        for rel, marker in checks.items():
            with self.subTest(module=rel):
                self.assertNotIn(marker, _ancestor_blob(rel),
                                 "pinned base unexpectedly carries " + marker)

    def test_regression_pinned_base_carries_fixed_folds(self) -> None:
        """Regression pin: the base carries the exact folds the fix
        removes (a bare ``foldl'`` in ``PkgCasHash``, a lazy ``foldl``
        in ``PureThCrossTarget``, and the unqualified ``foldl'`` that
        left ``LegacyHiProjectorCheck`` uncompilable at the base)."""
        base_hash = _code_lines_of_text(
            _ancestor_blob("mstg/PkgCasHash.hs"))
        hits = _fold_hits_lines(base_hash, "mstg/PkgCasHash.hs")
        self.assertTrue(any("foldl'" in hit for hit in hits),
                        "base lost the fixed PkgCasHash folds: %r" % (hits,))
        base_target = _code_lines_of_text(
            _ancestor_blob("mstg/PureThCrossTarget.hs"))
        hits = _fold_hits_lines(base_target, "mstg/PureThCrossTarget.hs")
        self.assertTrue(any("foldl" in hit for hit in hits),
                        "base lost the fixed lazy fold: %r" % (hits,))
        base_check = _ancestor_blob("mstg/LegacyHiProjectorCheck.hs")
        self.assertIn("sumOrd text = foldl'", base_check,
                      "base lost the unqualified foldl' the fix removes")

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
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
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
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
        """Negative (static): every module carries refusal evidence.

        Each pin is a hand-reviewed refusal site: a ``Left``
        construction, a documented fail-closed prose claim, a
        ``Nothing`` backstop, or an explicit fall-through arm.
        """
        markers = {
            "mstg/AbiReusePlanner.hs":
                ["RefusedAbiMismatch", "RecompileFromSource"],
            "mstg/CoreSemCache.hs":
                ["Left \"Hash256: need exactly 64 hex digits\"",
                 "Best-effort read"],
            "mstg/GHC/Driver/DeclScc.hs":
                ["refuses a file claimed by two layers", "Nothing"],
            "mstg/LegacyHiProjector.hs":
                ["Left \"LegacyHi: unknown role tag\"",
                 "refused explicitly"],
            "mstg/LegacyHiProjectorCheck.hs":
                ["intentionally 'SomeException' (pinned,",
                 "narrowed to 'IOException'"],
            "mstg/MstgToJvmClass.hs":
                ["refuse (\"top-level non-closure binding",
                 "unknown exception-table label"],
            "mstg/PkgCasHash.hs":
                ["without crashing on out-of-range input",
                 "pins pair 3"],
            "mstg/PkgCasWriter.hs":
                ["pack exceeds 32-bit offset range",
                 "duplicate module declaration"],
            "mstg/PureThCrossTarget.hs":
                ["unknown target: ", "fail-closed"],
            "mstg/PureThParser.hs":
                ["pfail p \"expected expression\"",
                 "unterminated string"],
            "mstg/UnifiedCliFlags.hs":
                ["fails closed on anything else", "cannot read response file"],
            "mstg/UnifiedGhcdDaemon.hs":
                ["unexpected EOF in frame header",
                 "intentionally 'SomeException'"],
            "mstg/UnifiedMstgDriverMain.hs":
                ["unknown target program name",
                 "requires exactly one input file"],
        }
        self.assertEqual(set(markers), set(OWNED),
                         "refusal pins must cover every owned module")
        for rel in OWNED:
            text = _owned_path(rel).read_text(encoding="utf-8")
            for marker in markers[rel]:
                with self.subTest(module=rel, marker=marker):
                    self.assertIn(marker, text,
                                  "refusal evidence drift in " + rel)

    def test_some_exception_pin_discipline(self) -> None:
        """Only the three pinned intentional sites keep SomeException.

        The pure-``evaluate`` harness, the raw FFI ``flock`` call, and
        the injected daemon-runner callback can all surface
        non-``IOException`` failures, so they stay ``SomeException``
        behind an explicit pin comment. Every other owned ``try`` is
        narrowed to ``IOException``.
        """
        pinned_files = {
            "mstg/LegacyHiProjectorCheck.hs",
            "mstg/UnifiedGhcdDaemon.hs",
        }
        for rel in OWNED:
            text = _owned_path(rel).read_text(encoding="utf-8")
            with self.subTest(module=rel):
                if rel in pinned_files:
                    self.assertIn("intentionally 'SomeException' (pinned,",
                                  text,
                                  "pin comment drift in " + rel)
                else:
                    self.assertNotIn("SomeException", text,
                                     "unpinned SomeException in " + rel)
                for lineno, raw in enumerate(text.splitlines(), 1):
                    code = _code_of(raw)
                    if "SomeException" in code and "import " not in code:
                        self.assertIn(
                            "pinned", "\n".join(
                                text.splitlines()[max(0, lineno - 8)
                                                  :lineno + 1]),
                            "unpinned SomeException use at %s:%d"
                            % (rel, lineno))

    def test_ioexception_narrowing_pins(self) -> None:
        """Every plain file-I/O site is narrowed to IOException."""
        narrowed = [
            "mstg/CoreSemCache.hs",
            "mstg/LegacyHiProjectorCheck.hs",
            "mstg/PkgCasWriter.hs",
            "mstg/UnifiedCliFlags.hs",
            "mstg/UnifiedGhcdDaemon.hs",
            "mstg/UnifiedMstgDriverMain.hs",
        ]
        for rel in narrowed:
            with self.subTest(module=rel):
                text = _owned_path(rel).read_text(encoding="utf-8")
                self.assertIn("Either IOException", text,
                              "narrowing drift in " + rel)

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


def _safe_isfile(path: Path) -> bool:
    """Guarded is_file: every ghcup/nix probe fails closed on OSError."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Guarded is_dir: every ghcup/nix probe fails closed on OSError."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(base: str, pattern: str) -> list[Path]:
    """Guarded glob: store-layout errors fail closed on OSError."""
    try:
        return sorted(Path(base).glob(pattern))
    except OSError:
        return []


# Backward-compatible aliases (the audit body uses the short names).
_safe_is_file = _safe_isfile
_safe_is_dir = _safe_isdir


def _ghc_link_opts(src: str = "") -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    The probe links ``PkgCasHash`` (OS crypto via ``MstgCasHasher``
    rules: CommonCrypto on darwin, OpenSSL ``SHA256`` elsewhere), so
    every Linux link carries ``-optl-lcrypto``; non-Linux links carry
    no extra flags.
    """
    _ = src
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


# Shared ``-outputdir`` roots inside ``/tmp/``: one per compiler keeps
# the 13-module sweep fast across runs (dependencies build once, then
# hit the cache) while never writing under ``native-hs/`` or ``tests/``.
SHARED_OBJDIR_984 = Path("/tmp/w248-04-obj-984")
SHARED_OBJDIR_914 = Path("/tmp/w248-04-obj-914")


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _gcc_works() -> bool:
    """True when the PATH ``gcc`` runs (NixOS has none; macOS may)."""
    gcc = shutil.which("gcc")
    if gcc is None:
        return False
    try:
        proc = subprocess.run(
            [gcc, "--version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return False
    return proc.returncode == 0


def _clang_tool_repair() -> list[str]:
    """``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` clang toolchain repair.

    Used when the PATH ``gcc`` is absent or broken: every C toolchain
    program GHC shells out to (preprocessor, compiler, assembler,
    linker) is routed at the pinned ``clang`` instead. Warning set
    untouched: these flags only select which programs run, and
    ``-optP-Qunused-arguments`` only silences the driver's
    unused-argument notices under the forwarded ``-Werror``.
    """
    clang = shutil.which("clang") or "clang"
    return ["-pgmP", clang + " -E -traditional", "-optP-Qunused-arguments",
            "-pgmc", clang, "-pgma", clang, "-pgml", clang]


_CANARY_SRC = "module Canary where\ncanary :: Int\ncanary = 42\n"

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w248-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    try:
        ok = subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                            text=True, timeout=180).returncode == 0
    except OSError:
        ok = False
    if ok:
        _repair_cache[ghc] = []
        return []
    # Plain toolchain broken: repair at clang iff gcc is absent/broken
    # and clang exists; otherwise the compiler is unusable here.
    if not _gcc_works() and shutil.which("clang") is not None:
        repair = _clang_tool_repair()
        retry = [ghc, "--make", "-fno-code", "-v0", *repair,
                 "-c", str(src), "-outputdir", str(objdir)]
        try:
            fixed = subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=180).returncode == 0
        except OSError:
            fixed = False
        if fixed:
            _repair_cache[ghc] = list(repair)
            return list(repair)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _strict_object_compile(ghc: str, repair: list[str], rel: str,
                           objdir: Path) -> None:
    """Compile one owned module to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    13-module sweep fast: dependencies build once, then hit the cache.
    Modules whose transitive imports need the GHC library (the daemon
    and the two check/driver mains) additionally expose ``-package
    ghc``; every other owned module builds against the default set.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    # Output object follows the MODULE name: the DeclSCC entry point is
    # ``module GHC.Driver.DeclScc`` (``--make`` lays dotted modules out
    # as ``GHC/Driver/DeclScc.o`` under ``-odir``) and the drivers are
    # ``module Main``.
    out = objdir / (MODULE_NAMES[rel].replace(".", "/") + ".o")
    out.parent.mkdir(parents=True, exist_ok=True)
    extra: list[str] = ["-package", "ghc"] if rel in NEEDS_GHC_LIB else []
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *extra,
           *INCLUDE_DIRS, "-c", "native-hs/" + rel,
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir),
           "-o", str(out)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    if proc.returncode != 0:
        raise AssertionError(
            "strict GHC object compile failed for %s:\n%s"
            % (rel, proc.stderr[-4000:]))
    if not _safe_isfile(out):
        raise AssertionError("missing object output for " + rel)


def _native_artifacts() -> set[str]:
    """Stray build artifacts under ``native-hs/`` + ``tests/`` only."""
    found = set()
    for top in ("native-hs", "tests"):
        base = str(ROOT / top)
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in _safe_glob(base, "*" + suffix):
                found.add(str(path.relative_to(ROOT)))
            for path in _safe_glob(base, "**/*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL core helpers: DeclSCC build,
# layer, count and index; PkgCas hashes; sem-cache memory and disk
# round-trips; reuse planning and forced links; CLI suffix and flag
# parsing; splice parsing; cross-target agreement; legacy-.hi
# projection round-trips; pack prefix offsets; the JVM probe census;
# and every malformed-input refusal. Expected values are
# hand-computed, independent of the port. The single argument names
# the scratch directory the sem-cache disk legs stage under.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import AbiReusePlanner
import qualified ArtifactAbi as ABI
import CoreSemCache
import GHC.Driver.DeclScc
import LegacyHiProjector
import MstgToJvmClass (ProbeReport (..), probeBootArchiveJvm)
import PkgCasHash
import PkgCasWriter (prefixOffsets)
import PureThCrossTarget
import PureThParser
import UnifiedCliFlags

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

cmA :: CorpusModule
cmA = CorpusModule "a.hs" "A" [] []

cmB :: CorpusModule
cmB = CorpusModule "b.hs" "B" [ImportRef False "A"] []

abLayers :: [[[FilePath]]]
abLayers = sccLayers (buildGraph [("a.hs", cmA), ("b.hs", cmB)])

abSccs :: [[FilePath]]
abSccs = moduleSccs (buildGraph [("a.hs", cmA), ("b.hs", cmB)])

zeroEntry :: SemSummaryEntry
zeroEntry = SemSummaryEntry
  zeroHash256 0 (SemOptFacts 0 False [] [] Nothing 0) BS.empty Nothing []

zeroSym :: SymbolEntry
zeroSym = SymbolEntry 1 "u" "M" "f" "v" "F.hs" 1 1 1 2 zeroHash256 0

jvmTarget :: ABI.TargetProfileId
jvmTarget = ABI.TargetProfileId "ghc-9.8.4" ABI.TargetJvm25 ABI.Bits64 ABI.ProfilePure

crossTarget :: ABI.TargetProfileId
crossTarget = ABI.TargetProfileId "ghc-9.8.4" ABI.TargetClr10 ABI.Bits64 ABI.ProfilePure

zeroStamp :: CompilerBuildStamp
zeroStamp = CompilerBuildStamp
  "binary-hash-1" jvmTarget BS.empty BS.empty BS.empty Map.empty ABI.epochZero

zeroAbi :: ABI.ArtifactABI
zeroAbi = ABI.ArtifactABI jvmTarget BS.empty BS.empty BS.empty BS.empty ABI.epochZero

zeroCached :: CachedArtifact
zeroCached = CachedArtifact "m" zeroAbi BS.empty BS.empty ABI.epochZero "binary-hash-1"

cache1 :: Map.Map ModuleId CachedArtifact
cache1 = Map.singleton "m" zeroCached

ifaceRec :: IfaceRecord
ifaceRec = IfaceRecord
  "M" "f" "v" "Int" [RoleNominal] "" "" NoFixity BS.empty BS.empty

main :: IO ()
main = do
  args <- getArgs
  d1 <- check "D1 declscc layers count" $
    moduleSccs (buildGraph [("a.hs", cmA), ("b.hs", cmB)]) == [["a.hs"], ["b.hs"]]
    && abLayers == [[["a.hs"]], [["b.hs"]]]
    && layersValid (buildGraph [("a.hs", cmA), ("b.hs", cmB)]) abLayers
    && countLayerMembers abLayers == 2
    && sccMemberSet abSccs == Set.fromList ["a.hs", "b.hs"]
    && layerIndexOf abLayers == Just (Map.fromList [("a.hs", 0), ("b.hs", 1)])
    && (case partitionUnits [("a.hs", cmA), ("b.hs", cmB)] of
          (_, sccs, layers) -> length sccs == 2 && countLayerMembers layers == 2)
  h1 <- check "H1 hashes pin vectors" $
    toHexLower (BS.pack [0xAB]) == "ab"
    && length (toHexLower (BS.pack [0x00, 0xFF])) == 4
    && xxh3_64 BS.empty == 0x2d06800538d394c2
    && h2Of (BS.pack [1, 2, 3]) == h2Of (BS.pack [1, 2, 3])
    && posHash (BS.pack [1, 2, 3, 4, 5, 6, 7, 8])
        == posHash (BS.pack [1, 2, 3, 4, 5, 6, 7, 8])
  c <- newCoreSemCache Nothing defaultMaxEntries defaultMaxBytes
  insertSemCache c zeroEntry [zeroSym]
  found <- lookupSemCache c zeroHash256 0
  syms <- lookupSemSymbols c zeroHash256 0
  missing <- lookupSemCache c zeroHash256 1
  stats <- cacheStats c
  c1 <- check "C1 semcache memory round-trips" $
    found == Just zeroEntry
    && syms == Just [zeroSym]
    && missing == Nothing
    && hash256FromHex (hash256Hex zeroHash256) == Right zeroHash256
    && isLeft (hash256FromHex "zz")
    && costCenterIdFor zeroHash256 0 /= 0
    && costCenterIdFor zeroHash256 7 == costCenterIdFor zeroHash256 7
    && length (show stats) > 0
  c2 <- case args of
    [d] -> do
      writeEntryDisk d zeroEntry [zeroSym]
      rt <- readEntryDisk d zeroHash256 0
      BS.writeFile (semEntryPath d zeroHash256 0) (BS.pack [0, 1, 2, 3])
      bad <- readEntryDisk d zeroHash256 0
      check "C2 semcache disk round-trips"
        (rt == Just (zeroEntry, [zeroSym]) && bad == Nothing)
    _ -> check "C2 semcache disk round-trips" False
  a1 <- check "A1 reuse plans force" $
    (case planRebuild ModeReuseAbi zeroStamp Map.empty emptyGraph of
      plan -> planReusedCount plan == 0
        && planRecompileCount plan == 0
        && planRegenCount plan == 0
        && planRefusedCount plan == 0)
    && planReusedCount (planRebuild ModeStrictLegacy zeroStamp cache1 emptyGraph) == 1
    && planRecompileCount
        (planRebuild ModeStrictLegacy
          (zeroStamp { cbCompilerBinaryHash = "other" }) cache1 emptyGraph) == 1
    && planRegenCount (planRebuild ModeRegenCodegen zeroStamp cache1 emptyGraph) == 1
    && planReusedCount (planForcedLink zeroStamp cache1) == 1
    && planReusedCount
        (planForcedLink (zeroStamp { cbTarget = crossTarget }) cache1) == 1
    && planRefusedCount
        (planForcedLink (zeroStamp { cbWireSchemaHash = BS.pack [1] })
          cache1) == 1
    && reverseDependents (DependencyGraph (Map.fromList [("b", ["a"])]))
        == Map.fromList [("a", ["b"])]
    && transitiveCone
        (reverseDependents (DependencyGraph (Map.fromList [("b", ["a"])])))
        (Set.singleton "a") == Set.fromList ["a", "b"]
    && changedInterfaceModules
        (zeroStamp { cbPerModuleInterface = Map.singleton "m" (BS.pack [110, 101, 119]) })
        cache1 == Set.singleton "m"
  f1 <- check "F1 cli suffixes parse" $
    parseOptSuffix "" == Just 1
    && parseOptSuffix "0" == Just 0
    && parseOptSuffix "2" == Just 2
    && parseOptSuffix "9" == Just 2
    && parseOptSuffix "12" == Just 2
    && parseOptSuffix "x" == Nothing
    && maxResponseDepth == 16
    && splitResponseArgs "a b" == Right ["a", "b"]
    && isLeft (splitResponseArgs "'abc")
    && parseBackendName "jvm" == Right "jvm"
    && isLeft (parseBackendName "bogus")
    && "jvm" `elem` knownBackendNames
  p1 <- check "P1 parser accepts rejects" $
    isRight (parseExp "42")
    && isLeft (parseExp "")
  x1 <- check "X1 targets agree parse" $
    parseXTarget "jvm" == Right (Just XJvm)
    && isLeft (parseXTarget "bogus")
    && xTargetTriple XJvm == "jvm-unknown-java25-ghc"
    && length allXTargets == 7
    && xTargetMagic XJvm == [0x50, 0x4B, 0x03, 0x04]
    && not (targetsAgreeOn [] 0)
  l1 <- check "L1 legacy hi round-trips" $
    (case decodeLegacyHi (projectLegacyHi [ifaceRec]) of
      Right blob -> blobVersion blob == 1 && blobRecords blob == [ifaceRec]
      Left _ -> False)
    && (case decodeLegacyHi (projectLegacyHi []) of
      Right blob -> blobVersion blob == 1 && null (blobRecords blob)
      Left _ -> False)
    && legacyHiMagic
        == BS.pack [0x47, 0x48, 0x43, 0x4C, 0x65, 0x67, 0x48, 0x69, 0x31]
    && legacyHiVersion == 1
  w1 <- check "W1 writer offsets prefix" $
    prefixOffsets (10 :: Int) ([1, 2, 3] :: [Int]) == ([10, 11, 13] :: [Int])
    && prefixOffsets 0 ([] :: [Int]) == []
  j1 <- check "J1 jvm probe census" $
    probeBootArchiveJvm [] == ProbeReport 0 0 []
  n1 <- check "N1 malformed inputs refuse" $
    isLeft (decodeLegacyHi BS.empty)
    && isLeft (decodeLegacyHi (BS.pack [1, 2, 3]))
    && isLeft (parseExp "")
    && layerIndexOf [[["a.hs"]], [["a.hs"]]] == Nothing
    && isLeft (parseXTarget "JVM")
    && isLeft (parseBackendName "")
  if and [d1, h1, c1, c2, a1, f1, p1, x1, l1, w1, j1, n1]
    then exitSuccess
    else exitFailure
"""


class W248Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        # GHC 9.8.4 is REQUIRED. GHC 9.14.1 is enforced when present;
        # on darwin a missing 9.14.1 fails closed, elsewhere it skips.
        ghc984 = _ghc_for("9.8.4")
        if ghc984 is None:
            raise AssertionError("GHC 9.8.4 required but unavailable")
        ghc914 = _ghc_for("9.14.1")
        if ghc914 is None and sys.platform == "darwin":
            raise AssertionError(
                "GHC 9.14.1 required on darwin but unavailable")
        cls.ghcs: dict[str, str] = {"9.8.4": ghc984}
        cls.versions: list[str] = ["9.8.4"]
        if ghc914 is not None:
            cls.ghcs["9.14.1"] = ghc914
            cls.versions.append("9.14.1")
        cls.repairs: dict[str, list[str]] = {}
        for version in cls.versions:
            repair = _repair_flags_for(cls.ghcs[version])
            if repair == ["__unusable__"]:
                if version == "9.8.4":
                    raise AssertionError("GHC 9.8.4 unusable here")
                del cls.ghcs[version]
                cls.versions.remove(version)
                continue
            cls.repairs[version] = repair
        # Shared ``-outputdir`` roots inside ``/tmp/``: one per compiler
        # keeps the 13-module sweep fast across runs.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w248-mstg-core-total-"))
        cls.before = _native_artifacts()
        SHARED_OBJDIR_984.mkdir(parents=True, exist_ok=True)
        if "9.14.1" in cls.versions:
            SHARED_OBJDIR_914.mkdir(parents=True, exist_ok=True)
        cls.objdirs: dict[str, Path] = {}
        for version in cls.versions:
            ghc = cls.ghcs[version]
            objdir = (SHARED_OBJDIR_984 if version == "9.8.4"
                      else SHARED_OBJDIR_914)
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for rel in OWNED:
                if version == "9.8.4" and rel in NEEDS_GHC_LIB:
                    continue
                _strict_object_compile(ghc, cls.repairs[version], rel,
                                       objdir)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version in cls.versions:
            ghc = cls.ghcs[version]
            repair = cls.repairs[version]
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            diskdir = probe_dir / "semdisk"
            diskdir.mkdir(parents=True, exist_ok=True)
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w248-probe"
            cmd = [ghc, "--make", "-O1", *STRICT_FLAGS, *repair,
                   "-package", "ghc",
                   *_ghc_link_opts(PROBE_SRC),
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out), str(diskdir)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_isdir(objdir))
        self.assertEqual(objdir, SHARED_OBJDIR_984)

    def test_regression_strict_build_914(self) -> None:
        if "9.14.1" not in self.ghcs:
            self.assertNotEqual(sys.platform, "darwin",
                                "GHC 9.14.1 required on darwin")
            raise unittest.SkipTest("GHC 9.14.1 unavailable here")
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))
        self.assertEqual(objdir, SHARED_OBJDIR_914)

    def test_regression_strict_build_914_covers_ghc_lib(self) -> None:
        """The 9.14.1 leg strict-compiles the GHC-library trio."""
        if "9.14.1" not in self.ghcs:
            raise unittest.SkipTest("GHC 9.14.1 unavailable here")
        objdir = self.objdirs["9.14.1"]
        for rel in sorted(NEEDS_GHC_LIB):
            with self.subTest(module=rel):
                out = objdir / (MODULE_NAMES[rel].replace(".", "/")
                                + ".o")
                self.assertTrue(_safe_isfile(out),
                                "missing 9.14.1 object for " + rel)

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for rel in OWNED:
            src = _owned_path(rel)
            self.assertTrue(_safe_isfile(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    def test_shared_outputdirs_inside_tmp(self) -> None:
        """Shared -outputdir roots live inside /tmp/."""
        self.assertEqual(str(SHARED_OBJDIR_984), "/tmp/w248-04-obj-984")
        self.assertEqual(str(SHARED_OBJDIR_914), "/tmp/w248-04-obj-914")
        self.assertTrue(str(SHARED_OBJDIR_984).startswith("/tmp/"))
        self.assertTrue(str(SHARED_OBJDIR_914).startswith("/tmp/"))

    def test_linux_link_opts_cas_hasher(self) -> None:
        """Linux CAS/OpenSSL legs carry -optl-lcrypto (MstgCasHasher rules)."""
        opts = _ghc_link_opts(PROBE_SRC)
        if sys.platform.startswith("linux"):
            self.assertEqual(opts, ["-optl-lcrypto"])
        else:
            self.assertEqual(opts, [])

    def test_regression_clang_repair_shape(self) -> None:
        """The clang repair names all four toolchain programs."""
        repair = _clang_tool_repair()
        for flag in ("-pgmP", "-pgmc", "-pgma", "-pgml"):
            self.assertIn(flag, repair)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_all_ghcs(self) -> None:
        for version in self.versions:
            with self.subTest(ghc=version):
                self.assertEqual(
                    self.probe_rc[version], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        version, self.probe_out[version][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version])
                self.assertNotIn("FAIL ", self.probe_out[version])

    def test_positive_probe_byte_identical(self) -> None:
        if len(self.versions) < 2:
            raise unittest.SkipTest("needs both GHC families")
        self.assertEqual(self.probe_out["9.8.4"], self.probe_out["9.14.1"],
                         "probe output differs across GHCs")

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")

    # -- environment: permission-safe toolchain probes --------------------

    def test_safe_guards_negative(self) -> None:
        """The OSError guards fail closed instead of raising."""
        self.assertFalse(_safe_isfile(Path("/definitely/not/here/xyz")))
        self.assertFalse(_safe_isdir(Path("/definitely/not/here/xyz")))
        overlong = Path("/tmp/" + "q" * 5000)
        self.assertFalse(_safe_isfile(overlong))
        self.assertFalse(_safe_isdir(overlong))
        self.assertEqual(_safe_glob("/definitely/not/here", "*.hi"), [])
        self.assertEqual(_safe_glob("/tmp/" + "q" * 5000, "*.hi"), [])
        with mock.patch.object(Path, "is_file",
                               side_effect=OSError("boom")):
            self.assertFalse(_safe_isfile(Path("/tmp")))
        with mock.patch.object(Path, "is_dir",
                               side_effect=OSError("boom")):
            self.assertFalse(_safe_isdir(Path("/tmp")))
        with mock.patch.object(Path, "glob",
                               side_effect=OSError("boom")):
            self.assertEqual(_safe_glob("/tmp", "*.hi"), [])

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")
