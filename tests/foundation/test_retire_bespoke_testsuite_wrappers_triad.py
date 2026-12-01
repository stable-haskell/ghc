#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: retire bespoke testsuite wrappers.

Lane 99 removes the fabricated-stats/lint-stripped stock wrapper, the
lint-stripping fast config, and the dead legacy testsuite runners spelled
out in the Lane 99 work order:

* ``scripts/ghc_testsuite_hc_wrapper.py`` (fabricated zero ``+RTS -t``
  stats, 0-byte ``.o``/``.hi`` stubs, dropped ``-ohi``/``-odir`` /
  ``-outputdir``/``-g``, synthetic stderr banners,
  ``#include <Rts.h>`` rewrite);
* ``tests/ghc-testsuite/jvm-fast-config.py`` (strips ``-dcore-lint``
  ``-dstg-lint`` ``-dcmm-lint``, blanks ``config.target_wrapper``);
* ``scripts/run_stock_ghc_testsuite.py`` (hardcoded 34-suite subset runner);
* ``scripts/run_upstream_testsuite_campaign.py`` (Phase 27 custom runner);
* ``scripts/conformance_import_ghc_testsuite.py`` (permanently disabled:
  ``DIFFERENTIAL_PIPELINE_READY = False``);
* ``scripts/pureth_testsuite_bridge.py`` (synthetic shape probes);
* Nov-2 helpers ``scripts/testsuite_adapter_probe.py``,
  ``scripts/ghc_testsuite_capability_query.py``,
  ``scripts/ghc_testsuite_capture_inputs.py``.

Kept deliberately (live dependents, verified by the Lane 99 audit):

* ``scripts/testsuite_exec_route.py`` — imported at module level by
  ``tests/e2e/test_ghc_testsuite_exec.py`` and exercised throughout it.
* ``scripts/testsuite_warm_worker.py`` — ``WarmCompilerPool`` /
  ``is_reusable_runner`` are exercised by live suites
  (``test_testsuite_backpack_cluster_triad``,
  ``test_pkg_cas_slice6/7/8_triad``, ``test_p3_th_compile_timeout_triad``,
  ``test_pixel_timeout_mitigation_triad``); deleting it would gut live
  coverage rather than retire dead code.

* regression: none of the retired files exist on disk, and the
  ``stock-runtests-refresh`` buildqueue preset runs the upstream-native
  ``run_upstream_runtests.py --use-test-mk`` instead of the deleted
  ``run_stock_ghc_testsuite.py``;
* positive (``+``): ``run_upstream_runtests.py --use-test-mk`` and
  ``ghc_testsuite_target_wrapper.py`` stay intact (the preset argv parses
  against the real parser with a canonical target/way; the wrapper
  module loads with its ``translate_rts_args`` entry intact), the kept
  ``testsuite_exec_route.py`` / ``testsuite_warm_worker.py`` stay
  importable with their live entries intact, and the gate suites
  ``test_build_root_layout.py`` / ``test_unified_remote_queue_triad.py``
  are still collected (they are executed separately);
* negative (``-``): zero remaining references to
  ``ghc_testsuite_hc_wrapper.py`` or ``jvm-fast-config.py`` in
  ``Makefile`` or ``scripts/``, and none of the deleted modules resolve
  on disk anymore.
"""

import importlib.util
import shlex
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
MAKEFILE = REPO / "Makefile"

sys.path.insert(0, str(SCRIPTS))

import buildqueue  # noqa: E402 -- repo scripts on sys.path
import run_upstream_runtests as runtests_mod  # noqa: E402

# Every file Lane 99 deletes: the six bespoke wrappers plus the three
# Nov-2 helpers with zero live production callers.
RETIRED = (
    SCRIPTS / "ghc_testsuite_hc_wrapper.py",
    REPO / "tests/ghc-testsuite/jvm-fast-config.py",
    SCRIPTS / "run_stock_ghc_testsuite.py",
    SCRIPTS / "run_upstream_testsuite_campaign.py",
    SCRIPTS / "conformance_import_ghc_testsuite.py",
    SCRIPTS / "pureth_testsuite_bridge.py",
    SCRIPTS / "testsuite_adapter_probe.py",
    SCRIPTS / "ghc_testsuite_capability_query.py",
    SCRIPTS / "ghc_testsuite_capture_inputs.py",
)

RETIRED_STEMS = tuple(p.stem for p in RETIRED)


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name + "_lane99_guard", SCRIPTS / (name + ".py"))
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    # Register before exec: dataclass field types resolve through
    # ``sys.modules[__module__]`` (same pattern as the e2e exec tests).
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


def _preset_python_argv(cmd):
    """``(script, args)`` for every ``python3 scripts/<name>.py`` segment."""
    out = []
    for segment in cmd.split("&&"):
        argv = shlex.split(segment)
        if (len(argv) >= 2 and Path(argv[0]).name == "python3"
                and argv[1].startswith("scripts/") and argv[1].endswith(".py")):
            out.append((argv[1], argv[2:]))
    return out


class RetirementRegressionTest(unittest.TestCase):
    """Regression: the bespoke wrappers are gone; the preset moved."""

    def test_retired_wrappers_absent_from_disk(self) -> None:
        for path in RETIRED:
            self.assertFalse(path.exists(), f"retired file still present: {path}")

    def test_stock_preset_runs_upstream_test_mk_not_deleted_runner(self) -> None:
        cmd = buildqueue.PRESETS["stock-runtests-refresh"]
        self.assertIn("run_upstream_runtests.py", cmd)
        self.assertIn("--use-test-mk", cmd)
        self.assertNotIn("run_stock_ghc_testsuite.py", cmd)
        self.assertNotIn("run_upstream_testsuite_campaign.py", cmd)
        segments = _preset_python_argv(cmd)
        self.assertTrue(segments)
        for script, _args in segments:
            self.assertTrue((REPO / script).is_file(), script)


class RetirementPositiveTest(unittest.TestCase):
    """Positive (+): the upstream-native replacements stay intact."""

    def test_preset_argv_parses_with_real_parser(self) -> None:
        cmd = buildqueue.PRESETS["stock-runtests-refresh"]
        seen = False
        for script, args in _preset_python_argv(cmd):
            if Path(script).name != "run_upstream_runtests.py":
                continue
            seen = True
            # The remote shell resolves $(...) / ${...} at launch; drop
            # those flag values (with their flags) before parsing.
            static = []
            skip_next = False
            for arg in args:
                if skip_next:
                    skip_next = False
                    continue
                if "$(" in arg or "${" in arg:
                    continue
                if arg in ("--hc", "--ghc-src"):
                    # Value follows (or is itself an expansion, already
                    # dropped above): consume it so argparse never eats
                    # the next flag as a value.
                    skip_next = True
                    continue
                static.append(arg)
            parsed = runtests_mod.parse_args(static)
            self.assertTrue(parsed.use_test_mk)
            self.assertEqual(
                runtests_mod.validate_variant_target(parsed.target),
                parsed.target)
            runtests_mod.validate_way(runtests_mod.normalize_way(parsed.way))
            self.assertEqual(parsed.way, "normal")
        self.assertTrue(seen, "no run_upstream_runtests.py segment in preset")

    def test_target_wrapper_intact(self) -> None:
        wrapper = _load("ghc_testsuite_target_wrapper")
        self.assertTrue((SCRIPTS / "ghc_testsuite_target_wrapper.py").is_file())
        self.assertEqual(wrapper.translate_rts_args(["prog", "a1"]),
                         ([], ["prog", "a1"]))
        with self.assertRaises(wrapper.Refused):
            wrapper.detect_target_kind("not-an-executable")

    def test_exec_route_kept_for_e2e(self) -> None:
        route = _load("testsuite_exec_route")
        self.assertTrue((SCRIPTS / "testsuite_exec_route.py").is_file())
        self.assertTrue(route.CASES)
        self.assertGreater(route.inventory().total, 0)

    def test_warm_worker_kept_for_live_dependents(self) -> None:
        warm = _load("testsuite_warm_worker")
        self.assertTrue((SCRIPTS / "testsuite_warm_worker.py").is_file())
        self.assertTrue(callable(warm.is_reusable_runner))
        self.assertTrue(warm.is_reusable_runner("compile"))
        self.assertFalse(warm.is_reusable_runner("ghc --interactive"))

    def test_gate_suites_still_collected(self) -> None:
        loader = unittest.TestLoader()
        for dotted in ("tests.foundation.test_build_root_layout",
                       "tests.foundation.test_unified_remote_queue_triad"):
            with self.subTest(suite=dotted):
                self.assertGreater(loader.loadTestsFromName(dotted).countTestCases(),
                                   0, dotted)


class RetirementNegativeTest(unittest.TestCase):
    """Negative (-): no live wiring may reference the retired wrappers."""

    def test_no_wrapper_or_fast_config_refs_in_makefile_or_scripts(self) -> None:
        offenders = []
        haystacks = [MAKEFILE] + sorted(SCRIPTS.glob("*.py"))
        for path in haystacks:
            try:
                text = path.read_text(encoding="utf-8")
            except OSError:
                continue
            for needle in ("ghc_testsuite_hc_wrapper.py", "jvm-fast-config.py"):
                if needle in text:
                    offenders.append(f"{path}:{needle}")
        self.assertEqual(offenders, [])

    def test_no_deleted_module_resolves_on_disk(self) -> None:
        for stem in RETIRED_STEMS:
            with self.subTest(module=stem):
                self.assertFalse((SCRIPTS / (stem + ".py")).exists())
        self.assertFalse(
            (REPO / "tests/ghc-testsuite/jvm-fast-config.py").exists())


if __name__ == "__main__":
    unittest.main()
