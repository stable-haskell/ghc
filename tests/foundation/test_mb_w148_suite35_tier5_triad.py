# SPDX-License-Identifier: Apache-2.0
"""Tier5/layer1 native-denominator plumbing triad (w148).

Covers the w148 defect in ``scripts/run_canonical_multibackend_suite35.py``:
``tier5/layer1/*`` cells failed the native leg with
``native ghc -O2 failed``.

Diagnosis (verified against the workspace pinned ``ghc -O2``): the seven
``tier5/layer1`` programs importing the sibling support module
``Tier5Util`` (``benchmarks/suite/tier5/Tier5Util.hs``) cannot resolve it
through the raw ``-i <harness> -i <source-dir>`` search path, so GHC
refuses with ``Could not find module 'Tier5Util'`` before any ``llvm`` /
``clr`` / ``wasmgc`` denominator can pair. The driver stages a per-cell
harness dir symlinking the harness plus ``Tier5Util.hs``
(``cell_harness_dir``); only module search paths change, never the
compiled canonical bytes (INV-TEST-003/004).

On top of the include path, the tier5 loader diverged from the Slot 8
cell contract (``run_canonical_multibackend.load_cells``) in two
flag-plumbing spots, fixed alongside (see Note [Tier5 loader parity]
in the driver):

* non-default variants never reached the executable: a ``parsec`` /
  ``bellman-ford`` / ``heap-merge`` / ``inline-let`` cell silently ran
  the default code path, so both variants measured the same hollow
  denominator;
* ``bench.json`` ``c_sources`` companions were dropped, so tier5
  native ``ghc -O2`` commands never linked them.

Test triad (INV-QUAL-007), all on self-authored ``w148`` fixtures
(never the canonical kernels, INV-TEST-004):

* regression: multi-variant fixture cells carry ``--variant=<v>``
  (``default`` cells pass no ``--variant`` flag); ``c_sources`` ride
  the cell into the native command; the Tier5Util diagnosis is locked
  (raw harness fails closed with the missing-module note, staged
  harness passes the native leg);
* positive (+): Tier5Util-importing, multi-module, and all-three-target
  (``clr`` / ``llvm-pb`` / ``wasmgc``) gap paths pass the native leg
  through ``run_suite35_cell``; explicit ``parameters["variant"]``
  still wins over the injected default;
* negative (-): unresolvable imports and malformed ``.hs`` inputs fail
  closed (``native-compile-or-run-failed``, verdict ``compile_error``,
  no timings, no ratios, no pairing).

The native leg runs through a faithful hermetic ``ghc`` stand-in (see
Note [W148 resolution-model ghc]) plus the real pinned ``ghc -O2``
whenever one is available (``$PINNED_GHC``, ``PATH``, or the workspace
default); real-toolchain legs skip cleanly otherwise.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import stat
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb
import run_canonical_multibackend_suite35 as s35

# Workspace pinned GHC default (Makefile ``PINNED_GHC ?= ...``); the
# ``$PINNED_GHC`` environment override and ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)


def find_ghc() -> str | None:
    """Resolve a real ``ghc`` or return None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = find_ghc()

_FIXTURE_HARNESS = """module BenchmarkHarness (runBenchmark) where

runBenchmark :: (Int -> Int) -> IO ()
runBenchmark kernel = print (kernel 41)
"""

_FIXTURE_UTIL = """module Tier5Util (utilId) where

utilId :: Int -> Int
utilId x = x + 1
"""

_FIXTURE_MAIN_UTIL = """module Main (main) where

import BenchmarkHarness (runBenchmark)
import Tier5Util (utilId)

main :: IO ()
main = runBenchmark utilId
"""

_FIXTURE_MAIN_MULTI = """module Main (main) where

import BenchmarkHarness (runBenchmark)
import Helper (helper)

main :: IO ()
main = runBenchmark helper
"""

_FIXTURE_HELPER = """module Helper (helper) where

helper :: Int -> Int
helper x = x + 2
"""

_FIXTURE_MAIN_BAD_IMPORT = """module Main (main) where

import BenchmarkHarness (runBenchmark)
import DoesNotExistW148 (missing)

main :: IO ()
main = runBenchmark missing
"""

_FIXTURE_MAIN_MALFORMED = """module Main (main) where

import BenchmarkHarness (runBenchmark)

main :: IO ()
main =
"""

# Note [W148 resolution-model ghc]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The hermetic ``ghc`` stand-in models exactly the GHC home-module
# search the native leg depends on: every ``-i`` directory resolves a
# dotted module ``A.B.C`` to ``A/B/C.hs`` over the transitive import
# closure of the top source. An unresolvable import exits 1 with the
# genuine ``Could not find module '<M>'`` phrase; success installs an
# executable stub at ``-o``. It never models parsing or code generation
# (malformed-input refusal is covered by the real-ghc legs), and it
# appends its full argv to ``$FAKE_GHC_ARGV_LOG`` so tests can assert
# companion/flag plumbing end to end.
_FAKE_GHC_PY = """#!{python}
import os
import re
import stat
import sys
from pathlib import Path

_IMPORT_RE = re.compile(r"^\\s*import\\s+(?:qualified\\s+)?([A-Z][\\w.']*)", re.M)

inc_dirs: list[str] = []
out = ""
top = ""
argv = sys.argv[1:]
i = 0
while i < len(argv):
    a = argv[i]
    if a == "-i" and i + 1 < len(argv):
        inc_dirs.append(argv[i + 1])
        i += 2
    elif a.startswith("-i"):
        inc_dirs.append(a[2:])
        i += 1
    elif a == "-o" and i + 1 < len(argv):
        out = argv[i + 1]
        i += 2
    elif a.startswith("-o"):
        out = a[2:]
        i += 1
    elif a.endswith(".hs") and not top:
        top = a
        i += 1
    else:
        i += 1

log = os.environ.get("FAKE_GHC_ARGV_LOG")
if log:
    with open(log, "a", encoding="utf-8") as fh:
        fh.write(" ".join(argv) + "\\n")


def module_of(path: str) -> str:
    return Path(path).stem


seen: set[str] = set()
stack = [top]
missing = ""
while stack:
    cur = stack.pop()
    if cur in seen:
        continue
    seen.add(cur)
    try:
        text = Path(cur).read_text(encoding="utf-8")
    except OSError:
        missing = cur
        break
    own = module_of(cur)
    for mod in _IMPORT_RE.findall(text):
        if mod == own:
            continue
        rel = Path(*mod.split(".")).with_suffix(".hs")
        found = ""
        for d in inc_dirs:
            cand = Path(d) / rel
            if cand.is_file():
                found = str(cand)
                break
        if not found:
            missing = mod
            stack = []
            break
        stack.append(found)

if missing:
    sys.stderr.write("[w148-model] Could not find module '" + missing + "'.\\n")
    sys.exit(1)
if out:
    Path(out).write_text(
        "#!/bin/sh\\nprintf 'w148-stub\\\\n'\\n", encoding="utf-8")
    os.chmod(out, os.stat(out).st_mode | stat.S_IXUSR | stat.S_IXGRP)
sys.exit(0)
"""

_FAKE_GAP_SH = """#!/bin/sh
echo 'CANONICAL_COMPILE_UNSUPPORTED stage=emit-target reason=w148-fixture-gap'
exit 3
"""


class _Fixture:
    """Self-authored w148 fixture suite (plumbing only, never kernels)."""

    def __init__(self, base: Path) -> None:
        self.base = base
        self.suite = base / "suite"
        self.harness = base / "harness"
        self.work = base / "work"
        self.harness.mkdir(parents=True)
        self.work.mkdir(parents=True)
        (self.harness / "BenchmarkHarness.hs").write_text(_FIXTURE_HARNESS)
        tier5 = self.suite / "tier5"
        tier5.mkdir(parents=True)
        (tier5 / "Tier5Util.hs").write_text(_FIXTURE_UTIL)

    def add_bench(self, bid: str, files: dict, variants: tuple = ("default",),
                  parameters: dict | None = None,
                  c_sources: list | None = None,
                  source: str = "Main.hs") -> Path:
        """Add a tier5/layer1 bench; returns its directory."""
        bench_dir = self.suite / "tier5" / "layer1" / bid
        bench_dir.mkdir(parents=True)
        for name, content in files.items():
            (bench_dir / name).write_text(content)
        spec: dict = {"id": bid, "source": source, "variants": list(variants),
                      "parameters": dict(parameters or {})}
        if c_sources is not None:
            spec["c_sources"] = list(c_sources)
        (bench_dir / "bench.json").write_text(json.dumps(spec))
        return bench_dir


def _write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)


def _write_fake_ghc(path: Path) -> None:
    _write_exe(path, _FAKE_GHC_PY.format(python=sys.executable))


def _args(harness: Path, ghc: str, compiler: Path) -> argparse.Namespace:
    # Executors name tools that must never run on gap paths: if the leg
    # ever invoked one, the cell would fail closed instead of gaping.
    return argparse.Namespace(
        ghc=ghc, dotnet="dotnet-missing-w148",
        wasmtime="wasmtime-missing-w148", node="node-missing-w148",
        clang="clang-missing-w148", compiler=str(compiler),
        libdir=None, timeout=120, iterations=1, warmup=0, seed=1)


class Tier5LoaderParityTests(unittest.TestCase):
    """Regression: tier5 loader mirrors the Slot 8 cell contract.

    Fails on the pre-fix tree (no ``--variant`` injection, ``c_sources``
    dropped); passes with Note [Tier5 loader parity] in the driver.
    """

    def _bench(self, tmp: str, variants: tuple,
               parameters: dict | None = None,
               c_sources: list | None = None) -> list:
        fx = _Fixture(Path(tmp))
        fx.add_bench("demo5", {"Main.hs": "module Main where\n"},
                     variants=variants, parameters=parameters,
                     c_sources=c_sources)
        return s35.load_tier5_layer1_cells(fx.suite)

    def test_non_default_variant_reaches_argv(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            cells = self._bench(tmp, ("dijkstra", "bellman-ford"))
        by_variant = {c["variant"]: c for c in cells}
        for variant in ("dijkstra", "bellman-ford"):
            argv = cmb.build_argv(by_variant[variant]["parameters"],
                                  3, 1, 1)
            self.assertIn("--variant=" + variant, argv,
                          msg="variant missing from argv: " + variant)

    def test_default_variant_preserves_legacy_argv(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            cells = self._bench(tmp, ("default",))
        self.assertEqual(len(cells), 1)
        argv = cmb.build_argv(cells[0]["parameters"], 3, 1, 1)
        self.assertNotIn("--variant=default", argv)
        self.assertFalse([a for a in argv if a.startswith("--variant=")])

    def test_explicit_variant_parameter_wins(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            cells = self._bench(tmp, ("parsec",),
                                parameters={"variant": "custom"})
        argv = cmb.build_argv(cells[0]["parameters"], 3, 1, 1)
        self.assertIn("--variant=custom", argv)
        self.assertNotIn("--variant=parsec", argv)

    def test_c_sources_propagate_to_cell(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            cells = self._bench(tmp, ("default",), c_sources=["helper.c"])
        self.assertEqual(cells[0].get("c_sources"), ["helper.c"])

    def test_c_sources_absent_defaults_empty(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            cells = self._bench(tmp, ("default",))
        self.assertEqual(cells[0].get("c_sources"), [])

    def test_suite35_cells_include_tier5_and_gap(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-loader-") as tmp:
            fx = _Fixture(Path(tmp))
            fx.add_bench("demo5", {"Main.hs": "module Main where\n"},
                         variants=("dijkstra", "bellman-ford"))
            cells = s35.load_suite35_cells(fx.suite)
        tier5 = [c for c in cells if c["tier"] == "tier5"]
        self.assertEqual(len(tier5), 2)
        gap = [c for c in cells if c.get("suite35_gap_reason")]
        self.assertEqual(len(gap), 1)


class Tier5NativePlumbingTests(unittest.TestCase):
    """Positive (+): tier5 cells pass the native leg via staging.

    Runs through ``run_suite35_cell`` with the hermetic resolution-model
    ghc and a gap compiler: every cell below must clear the native leg
    (status ``unsupported-canonical-gap`` from the fixture compiler)
    instead of failing it.
    """

    def _cell(self, fx: _Fixture, bid: str, variant: str = "default") -> dict:
        cells = [c for c in s35.load_tier5_layer1_cells(fx.suite)
                 if c["benchmark"] == bid and c["variant"] == variant]
        self.assertEqual(len(cells), 1)
        return cells[0]

    def _run(self, fx: _Fixture, cell: dict, target: str,
             ghc: str, compiler: Path) -> dict:
        args = _args(fx.harness, ghc, compiler)
        return s35.run_suite35_cell(cell, target, args, fx.harness,
                                    fx.suite, fx.work)

    def test_staged_tier5_util_passes_native_all_targets(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-plumb-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("util-bench", {"Main.hs": _FIXTURE_MAIN_UTIL})
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            compiler = base / "fake-compiler"
            _write_exe(compiler, _FAKE_GAP_SH)
            cell = self._cell(fx, "util-bench")
            # See Note [Tier5 loader parity]: the cell needs the staged
            # include path on both legs.
            harness = s35.cell_harness_dir(cell, fx.harness, fx.suite,
                                           fx.work)
            self.assertNotEqual(harness, fx.harness)
            self.assertTrue((harness / "Tier5Util.hs").is_file())
            for target in ("clr", "llvm-pb", "wasmgc"):
                with self.subTest(target=target):
                    record = self._run(fx, cell, target, str(fake_ghc),
                                       compiler)
                    self.assertEqual(record["status"], cmb.STATUS_GAP)
                    self.assertEqual(record["verdict"],
                                     cmb.VERDICT_UNSUPPORTED)

    def test_raw_harness_fails_closed_without_tier5_util(self) -> None:
        # Diagnosis lock: the pre-staging shape (raw harness straight
        # into the Slot 8 native leg) fails with the genuine GHC
        # missing-module phrase; the compiler binary is never reached.
        with tempfile.TemporaryDirectory(prefix="w148-plumb-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("util-bench", {"Main.hs": _FIXTURE_MAIN_UTIL})
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            cell = self._cell(fx, "util-bench")
            args = _args(fx.harness, str(fake_ghc),
                         Path("/nonexistent/w148-compiler"))
            record = cmb.run_cell(cell, "clr", args, fx.harness,
                                  fx.suite, fx.work)
            self.assertEqual(record["status"], cmb.STATUS_NATIVE_FAILED)
            self.assertIn("native ghc -O2 failed", record.get("note", ""))
            self.assertIn("Could not find module", record.get("note", ""))
            self.assertIn("Tier5Util", record.get("note", ""))

    def test_companion_rides_native_command(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-plumb-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            bench_dir = fx.add_bench(
                "comp-bench", {"Main.hs": _FIXTURE_MAIN_UTIL,
                               "helper.c": "int w148_helper(void){return 7;}\n"},
                c_sources=["helper.c"])
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            argv_log = base / "ghc-argv.log"
            old_argv_log = os.environ.get("FAKE_GHC_ARGV_LOG")
            os.environ["FAKE_GHC_ARGV_LOG"] = str(argv_log)
            try:
                compiler = base / "fake-compiler"
                _write_exe(compiler, _FAKE_GAP_SH)
                cell = self._cell(fx, "comp-bench")
                record = self._run(fx, cell, "clr", str(fake_ghc),
                                   compiler)
            finally:
                if old_argv_log is None:
                    os.environ.pop("FAKE_GHC_ARGV_LOG", None)
                else:
                    os.environ["FAKE_GHC_ARGV_LOG"] = old_argv_log
            self.assertEqual(record["status"], cmb.STATUS_GAP)
            # Companion paths are resolved (see Note [B3 resolved-path
            # dedup set] in the Slot 8 runner); resolve the expectation
            # the same way (macOS ``/var`` is a ``/private/var`` link).
            self.assertEqual(record.get("c_companions"),
                             [str((bench_dir / "helper.c").resolve())])
            logged = argv_log.read_text(encoding="utf-8")
            self.assertIn("helper.c", logged)

    def test_multi_module_cell_passes_native(self) -> None:
        # mtl-service-pipeline shape: sibling modules resolve through
        # ``-i <source-dir>`` with no support staging required.
        with tempfile.TemporaryDirectory(prefix="w148-plumb-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("multi-bench",
                         {"Main.hs": _FIXTURE_MAIN_MULTI,
                          "Helper.hs": _FIXTURE_HELPER})
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            compiler = base / "fake-compiler"
            _write_exe(compiler, _FAKE_GAP_SH)
            cell = self._cell(fx, "multi-bench")
            harness = s35.cell_harness_dir(cell, fx.harness, fx.suite,
                                           fx.work)
            self.assertEqual(harness, fx.harness)
            record = self._run(fx, cell, "clr", str(fake_ghc), compiler)
            self.assertEqual(record["status"], cmb.STATUS_GAP)

    def test_gap_cell_never_invokes_ghc(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-plumb-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            argv_log = base / "ghc-argv.log"
            old_argv_log = os.environ.get("FAKE_GHC_ARGV_LOG")
            os.environ["FAKE_GHC_ARGV_LOG"] = str(argv_log)
            try:
                compiler = base / "fake-compiler"
                _write_exe(compiler, _FAKE_GAP_SH)
                cell = s35.compile_module_graph_gap_cell(fx.suite)
                record = self._run(fx, cell, "clr", str(fake_ghc),
                                   compiler)
            finally:
                if old_argv_log is None:
                    os.environ.pop("FAKE_GHC_ARGV_LOG", None)
                else:
                    os.environ["FAKE_GHC_ARGV_LOG"] = old_argv_log
            self.assertEqual(record["status"], cmb.STATUS_GAP)
            self.assertEqual(record["verdict"], cmb.VERDICT_UNSUPPORTED)
            self.assertFalse(argv_log.exists())


class Tier5NegativeFailClosedTests(unittest.TestCase):
    """Negative (-): broken inputs fail closed, never paired."""

    def test_unresolvable_import_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-neg-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("bad-bench",
                         {"Main.hs": _FIXTURE_MAIN_BAD_IMPORT})
            fake_ghc = base / "fake-ghc"
            _write_fake_ghc(fake_ghc)
            compiler = base / "fake-compiler"
            _write_exe(compiler, _FAKE_GAP_SH)
            cells = s35.load_tier5_layer1_cells(fx.suite)
            self.assertEqual(len(cells), 1)
            args = _args(fx.harness, str(fake_ghc), compiler)
            record = s35.run_suite35_cell(cells[0], "llvm-pb", args,
                                          fx.harness, fx.suite, fx.work)
            self.assertEqual(record["status"], cmb.STATUS_NATIVE_FAILED)
            self.assertEqual(record["verdict"], cmb.VERDICT_COMPILE_ERROR)
            self.assertIn("DoesNotExistW148", record.get("note", ""))
            for key in ("native_ms", "target_ms",
                        "ratio_target_over_native"):
                self.assertNotIn(key, record)


@unittest.skipUnless(GHC, "pinned ghc unavailable: real legs skipped")
class Tier5RealGhcTests(unittest.TestCase):
    """Positive/negative over the real pinned ``ghc -O2`` (no execution).

    The gap compiler stops each leg right after the native
    compile+link, so slow benchmark loops never run: these legs prove
    the real toolchain accepts (or refuses) the fixture sources.
    """

    def test_real_ghc_staged_util_compiles(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-real-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("util-bench", {"Main.hs": _FIXTURE_MAIN_UTIL})
            compiler = base / "fake-compiler"
            _write_exe(compiler, _FAKE_GAP_SH)
            cells = s35.load_tier5_layer1_cells(fx.suite)
            args = _args(fx.harness, GHC, compiler)
            record = s35.run_suite35_cell(cells[0], "clr", args,
                                          fx.harness, fx.suite, fx.work)
            self.assertEqual(record["status"], cmb.STATUS_GAP,
                             msg=record.get("note", ""))
            work_exe = Path(record["workdir"]) / "native-exe"
            self.assertTrue(work_exe.is_file())

    def test_real_ghc_malformed_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-real-") as tmp:
            base = Path(tmp)
            fx = _Fixture(base)
            fx.add_bench("malformed-bench",
                         {"Main.hs": _FIXTURE_MAIN_MALFORMED})
            cells = s35.load_tier5_layer1_cells(fx.suite)
            args = _args(fx.harness, GHC, Path("/nonexistent/w148-compiler"))
            record = s35.run_suite35_cell(cells[0], "clr", args,
                                          fx.harness, fx.suite, fx.work)
            self.assertEqual(record["status"], cmb.STATUS_NATIVE_FAILED)
            self.assertEqual(record["verdict"], cmb.VERDICT_COMPILE_ERROR)
            self.assertIn("native ghc -O2 failed", record.get("note", ""))
            for key in ("native_ms", "target_ms",
                        "ratio_target_over_native"):
                self.assertNotIn(key, record)


if __name__ == "__main__":
    unittest.main()
