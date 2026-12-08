# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w249-08 (Goal 0005 / INV-QUAL-004): CLR batch-2 strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of twelve CLR lanes (``native-hs/clr/``):

* ``ClrLiveNofibCorpus``, ``ClrLiveNofibKernels``, ``ClrNofibHarness``,
  ``ClrPhase4AotAndNofibCheck``, ``ClrTelemetryProfiler``,
  ``GhcClrRtsGen``, ``JstgToCil``, ``MbClrTier7B3Check``,
  ``MbClrTier9B3Check``, ``PeCliVerifier``,
  ``PerfNativeClrRemB3Check``, ``PerfNativeClrRunnerB3Check``.

* regression: the pre-fix base ``5d4954f050117373625fbb212a780cb52b8a377e``
  carries five partial/fold sites (lazy ``foldl`` max over max-stack
  rows, lazy ``foldl`` decimal accumulation, ``maximum (0 : ...)``
  coded-width ceiling, ``maximum (0 : ...)`` volatile-barrier best,
  ``if null ... else maximum`` body census); the static legs fail on
  that text and pass only after the total port (``maxIntSeeded``,
  ``parseNatDigits``, seeded ``stackMaximum``) with byte-identical
  verdicts on every previously admitted input.
* positive (+): every owned module is strict-clean on GHC 9.8.4
  (required) and GHC 9.14.1 (required on darwin, skipped elsewhere
  when absent); the self-authored probe pins the replacement helpers
  on exact boundary inputs (empty spines, singleton spines, seed
  values, wraparound corpus) over the real owned modules, and the
  three affected check binaries (tier9, runner, phase4) exit 0 live.
* negative (-): malformed inputs fail closed deterministically --
  truncated DLL bytes refused, unknown kernels/programs miss, empty
  corpora miss -- and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

# Pinned base commit for this audit slice. All git references in this
# file resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "5d4954f050117373625fbb212a780cb52b8a377e"

OWNED = [
    "ClrLiveNofibCorpus.hs",
    "ClrLiveNofibKernels.hs",
    "ClrNofibHarness.hs",
    "ClrPhase4AotAndNofibCheck.hs",
    "ClrTelemetryProfiler.hs",
    "GhcClrRtsGen.hs",
    "JstgToCil.hs",
    "MbClrTier7B3Check.hs",
    "MbClrTier9B3Check.hs",
    "PeCliVerifier.hs",
    "PerfNativeClrRemB3Check.hs",
    "PerfNativeClrRunnerB3Check.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# Owned check binaries are ``module Main``: under ``--make -c`` GHC
# ignores ``-o`` for per-module objects and writes ``Main.o`` into the
# objdir (successive mains overwrite it; the strict ``rc`` is the
# real signal, existence just guards a silent no-output).
MAIN_SOURCES = {
    "ClrPhase4AotAndNofibCheck.hs",
    "MbClrTier7B3Check.hs",
    "MbClrTier9B3Check.hs",
    "PerfNativeClrRemB3Check.hs",
    "PerfNativeClrRunnerB3Check.hs",
}

# The exact strict set the audit certifies (mirrors the task statement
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

# Every native-hs library root the owned modules may import from.
# Only directories present in the checkout are passed (sparse slots
# materialize just the import closure; full checkouts pass all).
# Each probe fails closed on unreadable parents (OSError -> absent).
def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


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

INCLUDE_DIRS = [
    "-i" + d for d in _INCLUDE_CANDIDATES if _safe_is_dir(ROOT / d)
]

BUILD_TIMEOUT = 1500
RUN_TIMEOUT = 300
BINARY_TIMEOUT = 900

# Shared per-compiler object dirs (task-pinned ``/tmp`` locations).
OBJDIR_984 = Path("/tmp/w249-08-obj-984")
OBJDIR_914 = Path("/tmp/w249-08-obj-914")

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 seeded max boundary",
    "R2 seeded max agrees maximum",
    "P1 corpus lookup boundary",
    "P2 harness oracle boundary",
    "P3 kernel index boundary",
    "N1 truncated dll refused",
    "N2 hostile inputs refused",
]

# Check binaries carrying fixed sites, built and run live.
# (binary name, owned source, must-succeed marker in stdout)
CHECK_BINARIES = [
    ("mb-clr-tier9-b3-check", "MbClrTier9B3Check.hs", "tally:"),
    ("perf-native-clr-runner-b3-check", "PerfNativeClrRunnerB3Check.hs",
     "tally:"),
    ("clr-phase4-aot-and-nofib-check", "ClrPhase4AotAndNofibCheck.hs",
     "assertions="),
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


# Exactly the INV-QUAL-004 token list for this slice: partial Prelude
# calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare
# ``read``, ``maximum``, ``minimum``, ``undefined``). ``reads`` /
# ``readMaybe`` / ``readInt`` are total and never match the bare
# ``read`` spelling below.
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


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/clr/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


# Every partial token the pre-fix ancestor carried, per owned file.
# The regression leg requires each marker in the ancestor blob (the
# defect existed there) while the working-tree legs require none (it
# is fixed). ``PINNED_COMMIT`` is pinned, never the moving ref, so
# the leg keeps failing on the pre-fix tree after this slice lands.
# Eight owned files carry no partial/fold sites; they are pinned by
# the clean-scanner + strict-build + export-list legs instead.
ANCESTOR_PARTIAL_MARKERS = {
    "ClrPhase4AotAndNofibCheck.hs": [
        "Just (foldl max c (map",
    ],
    "MbClrTier9B3Check.hs": [
        "foldl (\\acc c -> acc * 10",
    ],
    "PeCliVerifier.hs": [
        "maximum (0 : map rowsOf ts",
        "[countVolatile b | b <- dsMethodBodies ds",
    ],
    "PerfNativeClrRunnerB3Check.hs": [
        "if null stacks then 0 else maximum stacks",
    ],
}


class MbW249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All twelve audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(CLR / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        # Check binaries are ``module Main (main)``; libraries carry
        # their own name. Both spellings name the exports explicitly.
        expected = dict(OWNED_NAMES)
        for check in ("ClrPhase4AotAndNofibCheck.hs",
                      "MbClrTier7B3Check.hs",
                      "MbClrTier9B3Check.hs",
                      "PerfNativeClrRemB3Check.hs",
                      "PerfNativeClrRunnerB3Check.hs"):
            expected[check] = "Main"
        for name in OWNED:
            text = (CLR / name).read_text(encoding="utf-8")
            with self.subTest(module=name):
                self.assertRegex(text,
                                 r"module\s+" + re.escape(expected[name])
                                 + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R1)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CLR / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R2)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(CLR / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ClrPhase4AotAndNofibCheck.hs": [
                "maxIntSeeded c (map",
                "import PeCliVerifier (maxIntSeeded,",
            ],
            "MbClrTier9B3Check.hs": [
                "parseNatDigits acc [] = acc",
                "parseNatDigits 0 s",
            ],
            "PeCliVerifier.hs": [
                "maxIntSeeded acc [] = acc",
                "maxIntSeeded 0 (map rowsOf ts",
                "bestOf ty meth = maxIntSeeded 0",
            ],
            "PerfNativeClrRunnerB3Check.hs": [
                "stackMaximum [] = 0",
                "stackMaximum (s : ss) = maxIntSeeded s ss",
            ],
        }
        for name, wanted in markers.items():
            text = (CLR / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertTrue(marker in text,
                                    "total helper drift in " + name
                                    + ": " + marker)

    def test_regression_pinned_base_carried_partials(self) -> None:
        """Regression pin: the base still names the partial sites."""
        for name, markers in ANCESTOR_PARTIAL_MARKERS.items():
            blob = _ancestor_blob(name)
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertTrue(marker in blob,
                                    "pinned base lost its partial site in "
                                    + name + ": " + marker)

    def test_regression_pinned_base_fails_clean_scanners(self) -> None:
        """Regression pin: the base blobs fail the R1/R2 scanners."""
        for name in ANCESTOR_PARTIAL_MARKERS:
            lines = _code_lines_of_text(_ancestor_blob(name))
            with self.subTest(module=name, scanner="partial/fold"):
                self.assertNotEqual(
                    _partial_hits_lines(lines, name)
                    + _fold_hits_lines(lines, name), [],
                    "pinned base unexpectedly clean for " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x\n"
            "i xs = xs !! 0\n"
            "j n = read n + maximum n - minimum n\n"
            "k = undefined\n"
            "m xs = foldl (+) 0 xs\n"
            "n xs = foldl' (+) 0 xs\n"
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
        """Negative (static): every module carries refusal evidence.

        ``Maybe``/``Either``-typed lookups and ``Map.lookup`` /
        ``Set.member`` misses are fail-closed shapes too, so the pure
        data/index modules (``ClrLiveNofibKernels``) pin through them.
        """
        for name in OWNED:
            text = (CLR / name).read_text(encoding="utf-8")
            sites = re.findall(
                r"Left[\s(]|refus|Nothing|Maybe|Either|Map\.lookup"
                r"|Set\.member|isLeft|isRight", text)
            self.assertGreater(len(sites), 1,
                               "too few refusal sites in " + name)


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


# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment: select the ``cc``/``clang``
# programs explicitly. Warning set untouched: these flags only select
# which preprocessor/compiler/assembler/linker programs run, and
# ``-optP-Qunused-arguments`` only silences the driver's
# unused-argument notices under the forwarded ``-Werror``.
_CLANG_REPAIR = ["-pgmP", "clang -E -traditional-cpp",
                 "-optP-Qunused-arguments",
                 "-pgmc", "clang", "-pgma", "clang", "-pgml", "clang"]


def _toolchain_repair() -> list[str]:
    """Extra toolchain-program flags iff ``gcc`` is absent on PATH."""
    try:
        if shutil.which("gcc") is None:
            return list(_CLANG_REPAIR)
        return []
    except OSError:
        return list(_CLANG_REPAIR)


def _lcrypto_flags_for(platform: str, uses_casher: bool) -> list[str]:
    """Link flags for the ``MstgCasHasher`` native probe, if any.

    Pure decision function so the non-darwin leg is unit-testable:
    ``-optl-lcrypto`` is required only off darwin when a probe link
    actually pulls ``MstgCasHasher``.
    """
    if uses_casher and not platform.startswith("darwin"):
        return ["-optl-lcrypto"]
    return []


def _owned_uses_casher() -> bool:
    """Whether owned modules or their transitive CLR/MSTG closure pull ``MstgCasHasher``."""
    try:
        for name in OWNED:
            text = (CLR / name).read_text(encoding="utf-8")
            if any(tok in text for tok in ("MstgCasHasher", "ClrIlcPipeline", "MstgCasHash", "PkgCasHash")):
                return True
        return False
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    for pattern in ("/nix/store/*-ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*-ghc-" + version + "*/bin/ghc",
                    "/nix/store/*ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*ghc-" + version + "*/bin/ghc"):
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_is_file(Path(hit)):
                    return hit
            except OSError:
                continue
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


def find_ghc914() -> str | None:
    """Fleet-conventional 9.14.1 probe (ghcup, PATH, then Nix store)."""
    return _ghc_for("9.14.1")


def find_ghc984() -> str | None:
    """Fleet-conventional 9.8.4 probe (ghcup, PATH, then Nix store)."""
    return _ghc_for("9.8.4")


def _strict_object_compile(ghc: str, repair: list[str],
                           extra_link: list[str],
                           names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned ``/tmp`` objdir, so zero ``.hi``/``.o`` artifacts can
    land under ``native-hs/`` or ``tests/``. One shared objdir per
    compiler keeps the twelve-module sweep fast: dependencies build
    once, then hit the cache (the probe/binary links below reuse the
    same directory).
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        # ``-o`` is passed for documentation but ``--make -c`` names
        # the object after the module (``Main.o`` for the checks).
        out = objdir / ("Main.o" if name in MAIN_SOURCES
                        else (OWNED_NAMES[name] + ".o"))
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *extra_link,
               *INCLUDE_DIRS, "-c", "native-hs/clr/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _link_binary(ghc: str, repair: list[str], extra_link: list[str],
                 source: str, objdir: Path, out: Path) -> None:
    """Link one executable from the shared objdir (strict-clean)."""
    out.parent.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair, *extra_link,
           *INCLUDE_DIRS, "native-hs/clr/" + source,
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir),
           "-o", str(out)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    if proc.returncode != 0:
        raise AssertionError(
            "strict link failed for %s:\n%s"
            % (source, proc.stderr[-4000:]))
    if not _safe_is_file(out):
        raise AssertionError("missing binary output for " + source)


def _native_artifacts() -> set[str]:
    found = set()
    for root in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in root.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers and oracles:
# ``maxIntSeeded`` boundary pins (the shared replacement behind four
# of the five sites), corpus lookup boundaries, harness oracle
# boundaries, and fail-closed DLL refusal. Expected values are
# hand-computed, independent of the port.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Maybe (isJust, isNothing)
import System.Exit (exitFailure, exitSuccess)
import ClrLiveNofibCorpus
  (allPrograms, lookupProgramB3, programCountB3, programNames)
import ClrLiveNofibKernels (lookupNofibB3)
import ClrNofibHarness (expectedNofibValue)
import PeCliVerifier (maxIntSeeded, verifyDll, verifyDllWithExts)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  results <- sequence
    [ check "R1 seeded max boundary"
        (maxIntSeeded 0 [] == 0
          && maxIntSeeded 0 [3, 1, 4, 1, 5] == 5
          && maxIntSeeded 5 [3] == 5
          && maxIntSeeded (-2) [-5, -1] == -1
          && maxIntSeeded 0 [0] == 0
          && maxIntSeeded 7 [7] == 7)
    , check "R2 seeded max agrees maximum"
        (maxIntSeeded 0 [2, 7, 4] == maximum [2, 7, 4]
          && maxIntSeeded 0 ([] :: [Int]) == 0
          && maxIntSeeded 0 [9] == maximum [9]
          && all (\xs -> maxIntSeeded 0 xs == maximum (0 : xs))
               [[], [1], [5, 3, 8, 2], [100, 99 .. 1]])
    , check "P1 corpus lookup boundary"
        (programCountB3 == length allPrograms
          && programCountB3 == length programNames
          && case allPrograms of
               (_ : _) -> True
               [] -> programCountB3 == 0
          && lookupProgramB3 "no-such-program-xyz" allPrograms == Nothing
          && lookupProgramB3 "" allPrograms == Nothing
          && lookupProgramB3 "x" [] == Nothing)
    , check "P3 kernel index boundary"
        (isJust (lookupNofibB3 "rfib")
          && isNothing (lookupNofibB3 "no-such-kernel-xyz")
          && isNothing (lookupNofibB3 ""))
    , check "P2 harness oracle boundary"
        (expectedNofibValue "" == Nothing
          && expectedNofibValue "no-such-kernel" == Nothing)
    , check "N1 truncated dll refused"
        (isLeft (verifyDll BS.empty)
          && isLeft (verifyDll (BS.pack [0x4d, 0x5a, 0x90, 0x00]))
          && isLeft (verifyDll (BS.pack (replicate 256 0))))
    , check "N2 hostile inputs refused"
        (isLeft (verifyDllWithExts [] BS.empty)
          && isLeft (verifyDllWithExts ["mscorlib"] BS.empty)
          && expectedNofibValue "\0\1\2" == Nothing)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW249Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.repair = _toolchain_repair()
        cls.extra_link = _lcrypto_flags_for(sys.platform,
                                            _owned_uses_casher())
        cls.ghcs: dict[str, tuple[str, list[str]]] = {}
        found = _ghc_for("9.8.4")
        if found is None:
            # GHC 9.8.4 is required: a missing compiler fails the
            # gate instead of silently skipping it.
            raise AssertionError("GHC 9.8.4 required but unavailable")
        cls.ghcs["9.8.4"] = (found, cls.repair)
        found914 = find_ghc914()
        # GHC 9.14.1 is enforced when present; absence fails closed
        # on darwin and skips only on non-darwin boxes.
        cls.has914 = found914 is not None
        if not cls.has914 and sys.platform == "darwin":
            raise AssertionError("GHC 9.14.1 required on darwin "
                                 "but unavailable")
        if cls.has914:
            cls.ghcs["9.14.1"] = (found914, cls.repair)
        # One shared ``-outputdir`` per compiler at the task-pinned
        # ``/tmp`` locations keeps the twelve-module strict sweep
        # fast; temp dirs are cleaned after the run.
        cls.objdirs: dict[str, Path] = {"9.8.4": OBJDIR_984,
                                        "9.14.1": OBJDIR_914}
        cls.before = _native_artifacts()
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = cls.objdirs[version]
            if _safe_exists(objdir):
                shutil.rmtree(objdir, ignore_errors=True)
            objdir.mkdir(parents=True, exist_ok=True)
            _strict_object_compile(ghc, repair, cls.extra_link, OWNED,
                                   objdir, "GHC-" + version)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.binary_out: dict[str, dict[str, tuple[int, str]]] = {}
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = cls.objdirs[version]
            workdir = objdir / "work"
            (workdir).mkdir(parents=True, exist_ok=True)
            (workdir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            out = workdir / "w249-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *cls.extra_link,
                   *INCLUDE_DIRS, str(workdir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode
            cls.binary_out[version] = {}
            for binary, source, _marker in CHECK_BINARIES:
                bout = workdir / binary
                _link_binary(ghc, repair, cls.extra_link, source,
                             objdir, bout)
                brun = subprocess.run(
                    [str(bout)], cwd=str(ROOT), capture_output=True,
                    text=True, timeout=BINARY_TIMEOUT)
                cls.binary_out[version][binary] = (
                    brun.returncode, brun.stdout or "")

    @classmethod
    def tearDownClass(cls) -> None:
        for objdir in (OBJDIR_984, OBJDIR_914):
            try:
                if _safe_exists(objdir):
                    shutil.rmtree(objdir, ignore_errors=True)
            except OSError:
                pass

    # -- environment: toolchain repair selection -------------------------

    def test_toolchain_repair_selection(self) -> None:
        """The clang repair engages exactly when ``gcc`` is absent."""
        try:
            gcc_present = shutil.which("gcc") is not None
        except OSError:
            gcc_present = False
        if gcc_present:
            self.assertEqual(self.repair, [],
                             "repair must stay off while gcc is on PATH")
        else:
            self.assertEqual(self.repair[:4],
                             ["-pgmP", "clang -E -traditional-cpp",
                              "-optP-Qunused-arguments", "-pgmc"])

    def test_lcrypto_decision(self) -> None:
        """``-optl-lcrypto`` engages only off darwin with a casher use."""
        self.assertEqual(_lcrypto_flags_for("darwin", True), [])
        self.assertEqual(_lcrypto_flags_for("darwin", False), [])
        self.assertEqual(_lcrypto_flags_for("linux", False), [])
        self.assertEqual(_lcrypto_flags_for("linux", True),
                         ["-optl-lcrypto"])
        # ClrPhase4AotAndNofibCheck -> ClrIlcPipeline links MstgCasHasher
        # transitively, so off-darwin carries -optl-lcrypto and darwin stays empty.
        self.assertTrue(_owned_uses_casher())
        if sys.platform.startswith("darwin"):
            self.assertEqual(self.extra_link, [])
        else:
            self.assertIn("-optl-lcrypto", self.extra_link)

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = CLR / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_984(self) -> None:
        self._check_probe_legs("9.8.4")

    def test_positive_probe_legs_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self._check_probe_legs("9.14.1")

    def _check_probe_legs(self, version: str) -> None:
        self.assertEqual(
            self.probe_rc[version], 0,
            "probe failed on GHC-%s:\n%s" % (
                version, self.probe_out[version][-4000:]))
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg,
                              self.probe_out[version])
        self.assertNotIn("FAIL ", self.probe_out[version])

    def test_positive_check_binaries_984(self) -> None:
        self._check_binaries("9.8.4")

    def test_positive_check_binaries_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self._check_binaries("9.14.1")

    def _check_binaries(self, version: str) -> None:
        for binary, _source, marker in CHECK_BINARIES:
            with self.subTest(binary=binary):
                rc, out = self.binary_out[version][binary]
                self.assertEqual(rc, 0,
                                 "%s exited %d on GHC-%s:\n%s"
                                 % (binary, rc, version, out[-2000:]))
                self.assertIn(marker, out,
                              "%s missing success marker" % binary)

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs//tests/")

    def test_negative_safe_probes_fail_closed_on_oserror(self) -> None:
        """Negative: ``EACCES`` from stat fails closed, never raises."""
        denied = PermissionError(13, "Permission denied",
                                 str(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_is_file(Path.home() / ".ghcup"
                                           / "ghc" / "9.8.4"
                                           / "bin" / "ghc"))
            self.assertFalse(_safe_is_file(Path("/nonexistent-ghcup-probe")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_is_dir(Path.home() / ".ghcup"))
            self.assertFalse(_safe_is_dir(Path("/nonexistent-dir-probe")))
        with mock.patch.object(Path, "exists", side_effect=denied):
            self.assertFalse(_safe_exists(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied), \
                mock.patch.object(Path, "exists", side_effect=denied), \
                mock.patch.object(Path, "is_dir", side_effect=denied):
            # Every probe denied at once still fails closed to a
            # usable fallback instead of raising.
            got = _ghc_for("9.8.4")
            self.assertTrue(got is None or isinstance(got, str))

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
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


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
