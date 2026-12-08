# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 235 WasmGC JSFFI totality audit (Goal 0005).

Owned scope (exactly these seven files, nothing else)::

    native-hs/wasmgc/MstgToWasmGc.hs
    native-hs/wasmgc/WasmGcJsFfiAbiCheck.hs
    native-hs/wasmgc/WasmGcJsFfiCheck.hs
    native-hs/wasmgc/WasmGcCanonicalE2eCheck.hs
    native-hs/wasmgc/WasmGcPhase2Check.hs
    native-hs/wasmgc/WasmGcPhase2Sim.hs
    native-hs/wasmgc/WasmGcSimOracle.hs
    tests/foundation/test_mb_w235_wasmgc_jsffi_totality_triad.py (this file)

Explicitly out of scope: ``WasmGcLive*`` (untouched by this slice).

Audit contract (INV-QUAL-004): zero ``Data.List.foldl'``
(``import qualified Data.List (foldl')`` plus any ``foldl'`` use) and
zero real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, bare ``read``) across all seven
owned modules. The two survivors were:

* ``MstgToWasmGc.digitsValue``, which folded the guarded decimal run
  with ``List.foldl'`` -- now total strict explicit recursion with
  identical values on the guarded domain;
* ``WasmGcJsFfiAbiCheck``, which indexed the fixed fixture table
  with ``fixtureSigs !! 0`` / ``!! 1`` -- now the total indexer
  ``fixtureSigAt`` plus the self-consistent ``probeTypeSigs`` head.

* regression: the pre-fix tree at ancestor ``6a30cb2fc`` named
  ``List.foldl'`` (import plus the ``digitsValue`` use site) and
  ``fixtureSigs !! 0`` (two use sites). The static legs below fail
  on that text and pin the byte-level consequence: all seven modules
  compile to object code under the exact strict set on both GHC 9.8.4
  and GHC 9.14. The ancestor pin names ``6a30cb2fc``, never HEAD.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``parseDecimal`` goldens
  (which exercise ``digitsValue`` on the guarded domain) and exact
  boundary values on both compilers.
* negative (-): malformed decimal inputs are refused
  deterministically (``Nothing``, never a crash), every owned module
  carries ``Left``/refusal evidence, and zero ``.hi``/``.o``
  artifacts remain under ``native-hs/``.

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
WASMGC = ROOT / "native-hs" / "wasmgc"

# Pre-fix ancestor: carries List.foldl' + fixtureSigs !! sites.
# Pinned literally; never HEAD.
ANCESTOR = "6a30cb2fc"

OWNED = [
    "MstgToWasmGc.hs",
    "WasmGcJsFfiAbiCheck.hs",
    "WasmGcJsFfiCheck.hs",
    "WasmGcCanonicalE2eCheck.hs",
    "WasmGcPhase2Check.hs",
    "WasmGcPhase2Sim.hs",
    "WasmGcSimOracle.hs",
]

OWNED_NAMES = {
    "MstgToWasmGc.hs": "MstgToWasmGc",
    "WasmGcJsFfiAbiCheck.hs": "Main",
    "WasmGcJsFfiCheck.hs": "Main",
    "WasmGcCanonicalE2eCheck.hs": "Main",
    "WasmGcPhase2Check.hs": "Main",
    "WasmGcPhase2Sim.hs": "WasmGcPhase2Sim",
    "WasmGcSimOracle.hs": "WasmGcSimOracle",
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

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (MstgAst in mstg/, carriers in jstg/, the wasmgc
# pipeline itself).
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
    "R3 parseDecimal matches pre-fix fold goldens",
    "P1 strict decimal boundary goldens",
    "N2 malformed decimals refused",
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
# The strict-fold token only: ``Data.List.foldl'`` qualified or bare.
# Plain Prelude ``foldl`` (lazy accumulator loops in MstgToWasmGc) is
# out of this slice's contract and stays allowed.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")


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
        if FOLDL_PRIME_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW235Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All seven audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((WASMGC / name).is_file(), "missing owned module: " + name)

    def test_live_modules_untouched(self) -> None:
        """The slice owns no WasmGcLive* module (out of scope)."""
        self.assertEqual(OWNED_NAMES.get("WasmGcLiveCheck.hs"), None)
        live = sorted(p.name for p in WASMGC.glob("WasmGcLive*.hs"))
        self.assertGreater(len(live), 0, "expected WasmGcLive* modules to exist")
        for name in live:
            self.assertNotIn(name, OWNED, "live module must stay out of scope: " + name)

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
            text = (WASMGC / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*(\(|where)")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero ``foldl'`` tokens (R1).

        The pre-fix tree carried ``import qualified Data.List
        (foldl')`` plus the ``digitsValue`` use site; this leg fails
        there and passes only after the total-recursion port. Plain
        ``foldl`` accumulator loops stay allowed (out of contract).
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(WASMGC / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(WASMGC / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pins_prefix(self) -> None:
        """Regression: ancestor 6a30cb2fc (never HEAD) carries the bug."""
        mstg = subprocess.run(
            ["git", "show", ANCESTOR + ":native-hs/wasmgc/MstgToWasmGc.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(mstg.returncode, 0, "ancestor SHA missing from history")
        self.assertIn("List.foldl'", mstg.stdout,
                      "ancestor must carry the fold survivor")
        abi = subprocess.run(
            ["git", "show", ANCESTOR + ":native-hs/wasmgc/WasmGcJsFfiAbiCheck.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(abi.returncode, 0, "ancestor SHA missing from history")
        self.assertIn("fixtureSigs !! 0", abi.stdout,
                      "ancestor must carry the (!!) survivor")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "MstgToWasmGc.hs": [
                "digitsValue = go 0",
                "go :: Integer -> String -> Integer",
                "acc' `seq` go acc' ds",
            ],
            "WasmGcJsFfiAbiCheck.hs": [
                "fixtureSigAt :: Int -> Maybe FuncType",
                "probeTypeSigs :: [FuncType]",
                "encodeFuncType <$> fixtureSigAt 0",
                "concatMap encodeFuncType probeTypeSigs",
            ],
        }
        for name, wanted in markers.items():
            text = (WASMGC / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (WASMGC / name).read_text(encoding="utf-8")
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
    workdir = Path(tempfile.mkdtemp(prefix="w235-ghc-canary-"))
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
               *INCLUDE_DIRS, "-c", "native-hs/wasmgc/" + name,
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


# Self-contained probe over the REAL repaired helper: ``parseDecimal``
# exercises ``digitsValue`` on its guarded domain. Goldens are
# hand-computed from the lint contract (``0`` or a nonzero leading
# digit; leading zeros refused), independent of the fold the helper
# replaced.
PROBE_SRC = r"""module Main (main) where

import MstgToWasmGc (parseDecimal)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  results <- sequence
    [ check "R3 parseDecimal matches pre-fix fold goldens"
        (parseDecimal "0" == Just 0
          && parseDecimal "5" == Just 5
          && parseDecimal "10" == Just 10
          && parseDecimal "42" == Just 42
          && parseDecimal "007" == Nothing
          && parseDecimal "18446744073709551615" == Just 18446744073709551615
          && parseDecimal "9223372036854775807" == Just 9223372036854775807)
    , check "P1 strict decimal boundary goldens"
        (parseDecimal "1" == Just 1
          && parseDecimal "-1" == Just (-1)
          && parseDecimal "-42" == Just (-42)
          && parseDecimal "00" == Nothing
          && parseDecimal "-0" == Nothing
          && parseDecimal "18446744073709551616" == Just 18446744073709551616)
    , check "N2 malformed decimals refused"
        (parseDecimal "" == Nothing
          && parseDecimal "-" == Nothing
          && parseDecimal "abc" == Nothing
          && parseDecimal "5 " == Nothing
          && parseDecimal " 5" == Nothing
          && parseDecimal "0x10" == Nothing
          && parseDecimal "3.5" == Nothing)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW235Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w235-wasmgc-jsffi-total-"))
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
            out = probe_dir / "w235-probe"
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
        """Positive: all seven modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.14."""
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

