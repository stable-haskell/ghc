#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel P0 ng-ncg backend/way consistency (Lane pixel-ng-ways-ncg).

Defect repaired (see Note [Pixel P0 ng ways: backend/way consistency]
in ``scripts/run_upstream_runtests.py``): ``check_way_for_target``
refused ``optasm`` on managed targets but accepted the symmetric
mismatch ``--way optllvm`` on every non-LLVM variant.  Forwarding
``--way optllvm`` for ``ghc-ng-ncg`` (or any NCG/jar/managed target)
emitted ``--way optllvm`` next to ``-e config.have_llvm=False``: the
upstream driver then compiles the whole way with LLVM way-flags on a
compiler whose matrix identity has no LLVM backend, so one shared
driver/config bug becomes an entire way of unexpected failures (the
highest-count cluster shape for ``ghc-ng-ncg``).  The fix refuses
``optllvm`` off the LLVM-backend variants with the honest per-target
correction (``optasm`` on native NCG, ``opt`` on managed/jar).

* regression: the exact failing-first invocations (``ghc-ng-ncg`` /
  ``optllvm`` at both the ``check_way_for_target`` and the
  ``main --dry-run`` level, plus ``temurin-jar`` / ``optllvm``) now
  fail closed naming the correction (before the fix they were
  accepted and emitted the self-contradictory argv);
* positive (``+``): ``optllvm`` stays accepted on both LLVM-backend
  variants with ``config.have_llvm=True`` in the built argv;
  ``optasm`` stays accepted on the native NCG variants; the
  backend-neutral ways route on every canonical variant key;
* negative (``-``): ``optllvm`` on every non-LLVM canonical key and
  on every managed/legacy label refuses deterministically, stale and
  unknown targets stay refused, and ``main`` refuses end-to-end
  before any compiler is probed.

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003) or benchmark kernels (INV-TEST-004): argv-level
and guard-level checks only, never executing the real driver.  All
legs are hermetic (pure function calls plus a ``main`` refusal that
fires before compiler probing, so no toolchain or GHC tree needed).
"""

import importlib.util
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

LLVM_VARIANTS = ("ghc-ng-llvm", "temurin-llvm")
NCG_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "temurin-ncg")
JAR_VARIANTS = ("temurin-jar", "graal-jar")
LEGACY_MANAGED = ("jvm", "jvm-temurin", "jvm-graal")


def _facts(**overrides):
    facts = {
        "platform": "aarch64-apple-darwin", "os": "darwin",
        "arch": "aarch64", "wordsize": "64", "windows": False,
        "darwin": True, "have_ncg": True, "have_interp": True,
        "unregisterised": False, "have_rts_linker": True,
        "ghc_dynamic": False, "compiler_profiled": False,
        "compiler_debugged": False, "debug_rts": False,
        "threaded_rts": True, "dynamic_rts": False,
        "target_has_smp": True, "tables_next_to_code": True,
        "leading_underscore": True,
        "libdir": "/tmp/fake-lib", "stage": "2",
    }
    facts.update(overrides)
    return facts


def _tools():
    return {
        "target_wrapper": "", "test_hc": "/tmp/fake-hc",
        "ghc_pkg": "/tmp/fake-ghc-pkg", "haddock": "",
        "hp2ps": "", "hpc": "", "gs": "",
        "timeout_prog": "/tmp/fake-timeout",
        "have_fast_bignum": False, "have_gdb": False,
        "have_readelf": False, "cross": False,
    }


def _args(target="ghc-ng-ncg", way="normal"):
    return SimpleNamespace(
        ghc_src="/tmp/fake-ghc-src", top=None, rootdir=[],
        only=[], python="python3", way=way, threads=8,
        junit="/tmp/j.xml", summary_file="/tmp/s.txt",
        config_file="/tmp/fake-config", always_flags="",
        timeout=None, speed=None, local=False, hc="/tmp/fake-hc",
        target=target)


def _e_payloads(argv):
    """``-e`` exec payloads in order from a built driver argv."""
    out = []
    for i, token in enumerate(argv):
        if token == "-e":
            out.append(argv[i + 1])
    return out


class BackendWayRegressionTest(unittest.TestCase):
    """Regression: optllvm off LLVM backends fails closed."""

    def test_ncg_optllvm_check_refused_with_optasm_correction(self):
        # Failing-first shape: before the fix this call returned
        # ``"optllvm"`` unchanged, so ``main`` forwarded ``--way
        # optllvm`` next to ``-e config.have_llvm=False`` for the
        # whole ghc-ng-ncg way.
        for target in NCG_VARIANTS:
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optllvm", target)
            self.assertIn("--way optasm", str(ctx.exception))

    def test_jar_optllvm_check_refused_with_opt_correction(self):
        # Same defect on jar backends: the honest optimized way there
        # is ``opt`` (-O1), never the LLVM way.
        for target in JAR_VARIANTS + LEGACY_MANAGED:
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optllvm", target)
            self.assertIn("--way opt", str(ctx.exception))

    def test_main_dry_run_refuses_ng_ncg_optllvm_before_probe(self):
        # End-to-end through ``main``: the refusal fires in argument
        # validation, before any compiler is probed, so a fake ``--hc``
        # suffices and the mismatched way can never reach the driver.
        with self.assertRaises(SystemExit) as ctx:
            runner.main(["--ghc-src", "/tmp/x", "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-pkg",
                         "--target", "ghc-ng-ncg", "--way", "optllvm",
                         "--dry-run"])
        self.assertIn("--way optasm", str(ctx.exception))

    def test_main_dry_run_refuses_jar_optllvm_before_probe(self):
        with self.assertRaises(SystemExit) as ctx:
            runner.main(["--ghc-src", "/tmp/x", "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-pkg",
                         "--target", "temurin-jar", "--way", "optllvm",
                         "--dry-run"])
        self.assertIn("--way opt", str(ctx.exception))


class BackendWayPositiveTest(unittest.TestCase):
    """Positive (+): honest backend/way pairs route cleanly."""

    def test_optllvm_accepted_on_llvm_variants(self):
        # Both LLVM-backend variants keep the LLVM optimized way.
        for target in LLVM_VARIANTS:
            with self.subTest(target=target):
                self.assertEqual(
                    runner.check_way_for_target("optllvm", target),
                    "optllvm")

    def test_optllvm_argv_carries_have_llvm_true(self):
        # Valid boundary corpus: the built driver argv pairs ``--way
        # optllvm`` with ``config.have_llvm=True`` on LLVM variants
        # only (self-consistent, never the pre-fix contradiction).
        for target in LLVM_VARIANTS:
            with self.subTest(target=target):
                argv = runner.build_argv(
                    _args(target, "optllvm"), _facts(), _tools())
                self.assertIn("--way", argv)
                self.assertIn("optllvm", argv)
                payloads = [p for p in _e_payloads(argv)
                            if p.startswith("config.have_llvm=")]
                self.assertEqual(payloads, ["config.have_llvm=True"])

    def test_optasm_accepted_on_ncg_variants(self):
        # The native NCG optimized way is untouched on NCG variants.
        for target in NCG_VARIANTS:
            with self.subTest(target=target):
                self.assertEqual(
                    runner.check_way_for_target("optasm", target),
                    "optasm")

    def test_neutral_ways_route_on_all_canonical_variants(self):
        # Backend-neutral ways are unaffected on every canonical key.
        for target in (NCG_VARIANTS + LLVM_VARIANTS + JAR_VARIANTS):
            for way in ("normal", "opt", "O2", "threaded2"):
                with self.subTest(target=target, way=way):
                    self.assertEqual(
                        runner.check_way_for_target(way, target), way)


class BackendWayNegativeTest(unittest.TestCase):
    """Negative (-): mismatched and malformed combos refuse."""

    def test_optllvm_refused_on_every_non_llvm_canonical_key(self):
        # Adversarial corpus: every canonical non-LLVM key refuses,
        # each with its honest per-target correction.
        for target in NCG_VARIANTS:
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optllvm", target)
            self.assertIn("optasm", str(ctx.exception))
            self.assertIn("LLVM backend", str(ctx.exception))
        for target in JAR_VARIANTS:
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optllvm", target)
            self.assertIn("--way opt", str(ctx.exception))
            self.assertIn("LLVM backend", str(ctx.exception))

    def test_optllvm_refused_on_legacy_managed_labels(self):
        # Out-of-contract labels never reach the driver with the LLVM
        # way, managed or otherwise.
        for target in LEGACY_MANAGED + ("clr-net10", "llvm-bc"):
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optllvm", target)
            self.assertIn("--way opt", str(ctx.exception))

    def test_stale_and_unknown_targets_stay_refused(self):
        # The variant gate stays strict: stale matrix labels and typos
        # refuse before any way/backend reasoning runs.
        for bad in ("jvm-temurin25", "temurin", "ghc-ng-wasm", ""):
            with self.subTest(target=bad), \
                    self.assertRaises(SystemExit) as ctx:
                runner.validate_variant_target(bad)
            self.assertIn("unknown --target", str(ctx.exception))

    def test_optasm_refusal_unchanged_on_managed(self):
        # The pre-existing managed ``optasm`` refusal (owned contract)
        # is preserved verbatim by the extended gate.
        for target in JAR_VARIANTS + LEGACY_MANAGED:
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optasm", target)
            self.assertIn("--way opt", str(ctx.exception))
            self.assertIn("native assembly", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
