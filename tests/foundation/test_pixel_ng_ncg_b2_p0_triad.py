#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel B2 ng-ncg repo-level way translation (Lane pixel-ng-ncg-b2).

Defect repaired (see Note [Pixel P0 ng-ncg b2: repo-level optimized
ways need translation] in ``scripts/run_upstream_runtests.py``):
``--way opt``/``O2``/``threaded2_O2`` name no upstream gate key, but
the runner forwarded them verbatim.  The upstream driver then prints
``WARNING: Unknown WAY ...``, leaves ``config.cmdline_ways`` empty,
and at the default ``speed > 0`` each test degrades to its first
default way (``normal``) at default flags -- so a ``--way O2`` run on
``ghc-ng-ncg``/``temurin-ncg`` silently re-ran ``normal`` with zero
``-O2`` anywhere (reproduced: the warning plus ``ds001(normal)`` in
the JUnit against a real 9.14 compiler/tree).  With ``--ingest-into``
the ``--source-way`` inference then labeled that unoptimized evidence
``normal``, duplicating the normal facet instead of measuring the
optimized lane.  The fix translates before the driver argv is built
(``normal`` + ``-O1``/``-O2``, ``threaded2`` + ``-O2``); the repo way
stays on the ingest facet while the evidence way matches the executed
driver way.

* regression: the exact failing-first shapes (verbatim ``--way O2`` /
  ``opt`` / ``threaded2_O2`` with no ``-O`` flag in
  ``ghc_compiler_always_flags``) now emit the translated driver way
  plus the trailing opt flag at both the ``resolve_driver_way`` and
  the ``main --dry-run`` level on ``ghc-ng-ncg`` and ``temurin-ncg``;
* positive (``+``): upstream-known ways map to themselves with no
  flag on every canonical variant key (backend-neutral); ``-O`` /
  ``-O1`` / ``O1`` spell ``opt``; explicit ``--always-flags`` are
  preserved with the opt flag appended last; ``TEST_HC_OPTS`` carries
  the same level for makefile recipes; ``--source-way`` infers
  ``normal`` (``threaded2`` for ``threaded2_O2``) only under
  ``--ingest-into``;
* negative (``-``): unknown ways, backend-mismatched optimized ways,
  stale/unknown targets, ``--source-way`` without ``--ingest-into``,
  and ``--ingest-into`` with ``--speed 2`` all still fail closed;
  non-string ways pass through untouched.

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003) or benchmark kernels (INV-TEST-004): argv-level,
guard-level, and hermetic ``main --dry-run`` checks only (a
self-contained fake compiler/tree under a temp dir; no toolchain, no
GHC tree, and no ``.git`` needed -- the tree guard skips the commit
check when ``.git`` is absent).
"""

import contextlib
import importlib.util
import io
import os
import stat
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

NCG_TARGETS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "temurin-ncg")
LLVM_TARGETS = ("ghc-ng-llvm", "temurin-llvm")
JAR_TARGETS = ("temurin-jar", "graal-jar")
LEGACY_MANAGED = ("jvm", "jvm-temurin", "jvm-graal")
ALL_TARGETS = NCG_TARGETS + LLVM_TARGETS + JAR_TARGETS + LEGACY_MANAGED

UPSTREAM_KNOWN_WAYS = (
    "normal", "optasm", "optllvm", "prof", "profasm", "profthreaded",
    "threaded1", "threaded2", "ghci", "ghci-opt",
)

# Deterministic tool env: resolve every optional companion from the
# fake compiler dir only, never from host PATH/tool env.
_HERMETIC_ENV = {
    "JVM_GHC_ISOLATED_TOOLS": "1",
    "GHC_PKG": "",
    "RUNGHC": "",
    "HSC2HS": "",
    "MAKE": "",
    "SHELL": "",
    "TIMEOUT_PROG": "",
    "EXTRA_HC_OPTS": "",
    "SKIP_PERF_TESTS": "",
}


def _make_fixture(root):
    """Self-contained fake compiler + tree for hermetic --dry-run."""
    bindir = Path(root) / "bin"
    tree = Path(root) / "tree"
    (tree / "testsuite" / "driver").mkdir(parents=True)
    (tree / "testsuite" / "config").mkdir(parents=True)
    (tree / "testsuite" / "timeout").mkdir(parents=True)
    bindir.mkdir(parents=True)
    hc = bindir / "fake-ghc-ng"
    hc.write_text(
        '#!/bin/sh\n'
        'case "$1" in\n'
        '  --info) cat <<INFO\n'
        '("Target platform","aarch64-apple-darwin")\n'
        '("target os string","darwin")\n'
        '("target arch string","aarch64")\n'
        '("target word size in bits","64")\n'
        '("Have native code generator","YES")\n'
        '("Have interpreter","YES")\n'
        '("Unregisterised","NO")\n'
        '("target has RTS linker","YES")\n'
        '("GHC Dynamic","YES")\n'
        '("GHC Profiled","NO")\n'
        '("Debug on","NO")\n'
        '("RTS ways","thr thr_debug")\n'
        '("Support SMP","YES")\n'
        '("Tables next to code","YES")\n'
        '("Leading underscore","YES")\n'
        '("LibDir","%s/lib")\n'
        '("Stage","2")\n'
        '("Project version","9.14.1")\n'
        '("Project Git commit id","abc123")\n'
        'INFO\n'
        '    ;;\n'
        '  --numeric-version) echo "9.14.1" ;;\n'
        '  --print-libdir) echo "%s/lib" ;;\n'
        '  *) echo "hi" ;;\n'
        'esac\n' % (root, root),
        encoding="utf-8",
    )
    hc.chmod(hc.stat().st_mode | stat.S_IEXEC)
    pkg = bindir / "ghc-pkg"
    pkg.write_text('#!/bin/sh\necho "9.14.1"\n', encoding="utf-8")
    pkg.chmod(pkg.stat().st_mode | stat.S_IEXEC)
    (tree / "testsuite" / "driver" / "runtests.py").write_text(
        "# fake upstream driver (never executed by --dry-run)\n",
        encoding="utf-8",
    )
    (tree / "testsuite" / "config" / "ghc").write_text(
        "# fake driver config\n", encoding="utf-8"
    )
    (tree / "testsuite" / "timeout" / "timeout.py").write_text(
        "# fake timeout shim source\n", encoding="utf-8"
    )
    (tree / "configure.ac").write_text(
        "AC_INIT([Glasgow Haskell Compiler],[9.14.1])\n", encoding="utf-8"
    )
    return str(hc), str(tree)


def _dry_run_argv(hc, tree, target, way, tmpd, extra=()):
    argv = [
        "--ghc-src", tree, "--hc", hc, "--target", target,
        "--way", way, "--dry-run", "--python", sys.executable,
        "--junit", str(Path(tmpd) / "j.xml"),
        "--summary-file", str(Path(tmpd) / "s.txt"),
    ] + list(extra)
    buf = io.StringIO()
    with mock.patch.dict(os.environ, _HERMETIC_ENV, clear=False):
        with contextlib.redirect_stdout(buf):
            rc = runner.main(argv)
    assert rc == 0, "dry-run failed for %s/%s" % (target, way)
    lines = buf.getvalue().strip().splitlines()
    return lines[-1]


def _always_flags(argv_line):
    import re

    match = re.search(r"ghc_compiler_always_flags='([^']*)'", argv_line)
    assert match, "no always_flags in driver argv"
    return match.group(1)


class DriverWayRegressionTest(unittest.TestCase):
    """Regression: repo-level ways no longer forwarded verbatim."""

    def test_resolve_never_forwards_repo_ways_verbatim(self):
        # Failing-first shape: before the fix these returned the repo
        # token unchanged with no flag, so build_argv emitted the
        # upstream-unknown --way verbatim and no -O flag anywhere.
        for target in ("ghc-ng-ncg", "temurin-ncg"):
            for repo_way, driver_way, flag in (
                    ("opt", "normal", "-O1"),
                    ("O2", "normal", "-O2"),
                    ("threaded2_O2", "threaded2", "-O2")):
                with self.subTest(target=target, way=repo_way):
                    self.assertEqual(
                        runner.resolve_driver_way(repo_way),
                        (driver_way, flag))

    def test_dry_run_argv_carries_driver_way_and_opt_flag(self):
        with tempfile.TemporaryDirectory() as tmpd:
            hc, tree = _make_fixture(tmpd)
            for target in ("ghc-ng-ncg", "temurin-ncg"):
                for repo_way, driver_way, flag in (
                        ("opt", "normal", "-O1"),
                        ("O2", "normal", "-O2"),
                        ("threaded2_O2", "threaded2", "-O2")):
                    with self.subTest(target=target, way=repo_way):
                        line = _dry_run_argv(hc, tree, target, repo_way, tmpd)
                        self.assertIn("--way %s" % driver_way, line)
                        self.assertNotIn("--way %s" % repo_way, line)
                        self.assertTrue(
                            _always_flags(line).endswith(" " + flag),
                            "opt flag must travel last so it wins: %s"
                            % _always_flags(line)[-60:])


class DriverWayPositiveTest(unittest.TestCase):
    """Positive: identity mapping, aliases, backend neutrality, ingest."""

    def test_upstream_known_ways_map_to_themselves_without_flag(self):
        for way in UPSTREAM_KNOWN_WAYS:
            with self.subTest(way=way):
                self.assertEqual(runner.resolve_driver_way(way), (way, ""))

    def test_translation_is_backend_neutral(self):
        for target in ALL_TARGETS:
            with self.subTest(target=target):
                self.assertEqual(
                    runner.resolve_driver_way("opt"), ("normal", "-O1"))
                self.assertEqual(
                    runner.resolve_driver_way("O2"), ("normal", "-O2"))
                self.assertEqual(runner.resolve_driver_way("threaded2_O2"),
                                 ("threaded2", "-O2"))

    def test_optimization_spellings_normalize_then_translate(self):
        for spelling in ("-O", "-O1", "O1", "opt"):
            with self.subTest(spelling=spelling):
                self.assertEqual(runner.normalize_way(spelling), "opt")
                self.assertEqual(
                    runner.resolve_driver_way(runner.normalize_way(spelling)),
                    ("normal", "-O1"))

    def test_explicit_always_flags_preserved_with_opt_flag_last(self):
        with tempfile.TemporaryDirectory() as tmpd:
            hc, tree = _make_fixture(tmpd)
            line = _dry_run_argv(hc, tree, "ghc-ng-ncg", "O2", tmpd,
                                 extra=("--always-flags=-dcore-lint",))
            flags = _always_flags(line)
            self.assertIn("-dcore-lint", flags)
            self.assertTrue(flags.endswith(" -O2"))

    def test_test_hc_opts_bundle_carries_opt_level(self):
        with tempfile.TemporaryDirectory() as tmpd:
            hc, tree = _make_fixture(tmpd)
            buf = io.StringIO()
            argv = ["--ghc-src", tree, "--hc", hc, "--target", "temurin-ncg",
                    "--way", "O2", "--dry-run", "--python", sys.executable,
                    "--junit", str(Path(tmpd) / "j.xml"),
                    "--summary-file", str(Path(tmpd) / "s.txt")]
            with mock.patch.dict(os.environ, _HERMETIC_ENV, clear=False):
                with contextlib.redirect_stdout(buf):
                    self.assertEqual(runner.main(argv), 0)
            bundle = buf.getvalue().splitlines()[:-1]
            opts = {}
            for line in bundle:
                if "=" not in line:
                    continue
                key, quoted = line.split("=", 1)
                # Bundle values are shlex.quote'd; unquote before asserting.
                opts[key] = quoted[1:-1] if len(quoted) >= 2 and \
                    quoted.startswith("'") and quoted.endswith("'") \
                    else quoted
            self.assertTrue(opts["TEST_HC_OPTS"].rstrip().endswith("-O2"))

    def test_source_way_inference_matches_executed_driver_way(self):
        base = ["--ghc-src", "x", "--hc", "y", "--ingest-into", "z.json"]
        cases = (("opt", "normal"), ("O2", "normal"),
                 ("O1", "normal"), ("threaded2_O2", "threaded2"),
                 ("normal", None), ("optasm", None), ("threaded2", None))
        for way, expected in cases:
            with self.subTest(way=way):
                args = runner.parse_args(base + ["--way", way])
                self.assertEqual(args.source_way, expected)

    def test_explicit_source_way_wins_over_inference(self):
        args = runner.parse_args(
            ["--ghc-src", "x", "--hc", "y", "--ingest-into", "z.json",
             "--way", "O2", "--source-way", "normal"])
        self.assertEqual(args.source_way, "normal")


class DriverWayNegativeTest(unittest.TestCase):
    """Negative: refusals intact, no silent pass-through."""

    def test_unknown_ways_still_refused(self):
        for way in ("llvm", "O3", "opt2", "threaded2-O2", "", "NORMAL"):
            with self.subTest(way=way):
                with self.assertRaises(SystemExit):
                    runner.validate_way(way)

    def test_backend_mismatch_refusals_intact(self):
        with self.assertRaises(SystemExit):
            runner.check_way_for_target("optasm", "temurin-jar")
        with self.assertRaises(SystemExit):
            runner.check_way_for_target("optllvm", "ghc-ng-ncg")
        with self.assertRaises(SystemExit):
            runner.check_way_for_target("optllvm", "temurin-ncg")

    def test_stale_and_unknown_targets_still_refused(self):
        for target in ("jvm-temurin25", "temurin", "ghc-ng", "o2"):
            with self.subTest(target=target):
                with self.assertRaises(SystemExit):
                    runner.validate_variant_target(target)

    def test_non_string_ways_pass_through_untouched(self):
        self.assertEqual(runner.resolve_driver_way(["O2"]), (["O2"], ""))
        self.assertEqual(runner.resolve_driver_way(None), (None, ""))

    def test_source_way_without_ingest_still_refused(self):
        with tempfile.TemporaryDirectory() as tmpd:
            hc, tree = _make_fixture(tmpd)
            with mock.patch.dict(os.environ, _HERMETIC_ENV, clear=False):
                with contextlib.redirect_stdout(io.StringIO()):
                    with self.assertRaises(SystemExit):
                        runner.main(["--ghc-src", tree, "--hc", hc,
                                     "--target", "ghc-ng-ncg", "--way", "O2",
                                     "--source-way", "normal", "--dry-run",
                                     "--python", sys.executable,
                                     "--junit", str(Path(tmpd) / "j.xml"),
                                     "--summary-file",
                                     str(Path(tmpd) / "s.txt")])

    def test_ingest_with_speed2_still_refused_before_probing(self):
        with mock.patch.dict(os.environ, _HERMETIC_ENV, clear=False):
            with contextlib.redirect_stdout(io.StringIO()):
                with self.assertRaises(SystemExit):
                    runner.main(["--ghc-src", "/nonexistent", "--hc",
                                 "/nonexistent", "--target", "ghc-ng-ncg",
                                 "--way", "normal", "--speed", "2",
                                 "--ingest-into", "z.json", "--dry-run"])


if __name__ == "__main__":
    unittest.main()
