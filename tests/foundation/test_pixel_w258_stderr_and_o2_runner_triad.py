#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for driver-argv integrity
at the ``build_argv`` choke point, plus the w258-06 O2/stderr-mismatch
diagnosis pins (w258-06).

Scope (``INV-TEST-001/003``): no oracle, golden, threshold, normalizer,
or classification is touched.  The defect fixed here is a poisoned
driver argv, not a verdict: ``build_argv`` emitted ``--config-file
None`` (a ``None`` argv element) for every caller that did not go
through :func:`main`'s composition -- ``TypeError`` on join, exec
failure downstream.  The same choke point assembles the O2 lane's
argv, so the triad also pins the O2/stderr-mismatch diagnosis recorded
below.

Diagnosis (facts, from ``d3``/``d4`` pixel ``junit.xml`` evidence plus
code execution; inferences are labeled as such):

* Fact: the O2 lane differs from the normal lane only by the trailing
  `` -O2`` in ``ghc_compiler_always_flags``/``TEST_HC_OPTS`` (the
  ``resolve_driver_way`` translation plus last-wins append, pinned by
  the ng-ncg batch2 dry-run triad).  The ``graal-normal`` vs
  ``temurin-opt`` stderr-mismatch sets are near-identical (415 vs 414
  with the same per-suite distribution), so the jar-lane invariant
  set is ``-O``-independent compile-seam gaps.
* Inference: the normal(217)-vs-O2(411) delta on ``temurin-jar`` is
  the optimization-sensitive remainder (simplifier/arity dumps such
  as ``T21755``/``T13157``, specialization warnings) shifting under
  ``-O2`` against ``-O0``-recorded goldens.  That remainder must be
  classified per-way; goldens stay untouched.
* Fact: ``bkpfail*`` stderr mismatches are the compiler seam
  refusing ``--backpack`` elaboration (``unsupported --backpack
  lane``) against Backpack elaboration goldens; the runner already
  guards its shared channel and run-target routing (w255-03, pinned).
* Fact: ``T7130``/``T12625``/``T12062``/``T11789a`` are compiler-seam
  refusals standing in for GHC's own CLI banners (``unrecognised
  flag``, ``missing argument for flag: -I``, ``Usage:`` trailer,
  exit 1 vs exit 2).  The wrapper seam already emits GHC's ``Usage:``
  trailer only for usage-shaped refusals (pinned).
* Fact: ``RecordDotSyntaxFail6/7``, ``DefaultImportFail01``,
  ``T12441`` differ only by the ``--make`` multimod progress
  preamble (oracle) vs the single-file ``Compiling X.hs`` shape; the
  diagnostics themselves match.  ``T21755``/``DumpParsedAst``/
  ``T13157``/``haddockA001`` show empty actual dumps.  Both shapes
  are compile/pipeline-seam behavior, out of these seams' reach.
* Outcome of the wrapper-vs-adapter consistency check: no
  divergence.  The heap grammars and defaults are identical
  (``-Xmx[0-9]+[kKmMgGtT]?$``, ``-Xmx4g``, shared
  ``GHC_JVM_RUNNER_HEAP``); ``GHCRTS`` is preserved in the wrapper
  child env but refused downstream (pinned); only ``-N2`` is
  acknowledged-and-dropped (``-N4`` refusal is pinned); RTS launch
  property names match the RTS readers (pinned by the w182/-prof
  triads).  The triad below locks that outcome in.

Defect (failing-first reproducers below): ``build_argv`` with an
unset ``--config-file`` (the ``parse_args`` default ``None``, i.e.
every legacy direct caller) produced ``["--config-file", None,
...]``; ``" ".join`` raises ``TypeError`` and a subprocess launch
fails.  After the fix the exact default :func:`main` applies
(``<ghc-src>/testsuite/config/ghc``) is resolved at the choke
point; explicit values ride verbatim; a missing ``--ghc-src``
fails closed with main's own message.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper
import run_upstream_runtests as runner


def _facts():
    return {
        "platform": "aarch64-apple-darwin", "os": "darwin",
        "arch": "aarch64", "wordsize": "64", "windows": False,
        "darwin": True, "have_ncg": True, "have_interp": True,
        "unregisterised": False, "have_rts_linker": True,
        "ghc_dynamic": True, "compiler_profiled": False,
        "compiler_debugged": False, "debug_rts": True,
        "threaded_rts": True, "dynamic_rts": True,
        "target_has_smp": True, "tables_next_to_code": True,
        "leading_underscore": True, "libdir": "/tmp/fake-lib",
        "stage": "2",
    }


def _tools():
    return {"ghc_pkg": "/tmp/fake-ghc-pkg",
            "timeout_prog": sys.executable, "cross": False,
            "target_wrapper": "", "haddock": "", "hp2ps": "",
            "hpc": "", "gs": "", "have_gdb": False,
            "have_readelf": False, "have_fast_bignum": False}


def _args(ghc_src="/tmp/fake-ghc-src", way="normal", **overrides):
    namespace = SimpleNamespace(
        ghc_src=ghc_src, top=None, rootdir=[], only=[],
        python="python3", way=way, threads=8,
        junit="/tmp/j.xml", summary_file="/tmp/s.txt",
        config_file=None, always_flags="",
        timeout=None, speed=None, local=False, hc="/tmp/fake-hc",
        target="temurin-jar")
    for key, value in overrides.items():
        setattr(namespace, key, value)
    return namespace


class ConfigFileDefaultRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes, now resolved or refused."""

    def test_regression_unset_config_file_derives_ghc_src_default(self):
        # Failing-first reproducer: parse_args leaves --config-file
        # unset (None, the legacy direct-caller shape); before the fix
        # the argv carried a None element so " ".join raised
        # TypeError.  Now the exact default main applies is resolved.
        args = _args()
        argv = runner.build_argv(args, _facts(), _tools())
        self.assertNotIn(None, argv)
        joined = " ".join(argv)  # must not raise
        hit = argv.index("--config-file") + 1
        self.assertEqual(
            argv[hit], "/tmp/fake-ghc-src/testsuite/config/ghc")
        self.assertIn("--config-file /tmp/fake-ghc-src/testsuite/config/ghc",
                      joined)

    def test_regression_missing_config_file_attr_derives_default(self):
        # A namespace without the attribute at all (hand-built legacy
        # callers) resolves identically instead of AttributeError.
        args = _args()
        del args.config_file
        argv = runner.build_argv(args, _facts(), _tools())
        hit = argv.index("--config-file") + 1
        self.assertEqual(
            argv[hit], "/tmp/fake-ghc-src/testsuite/config/ghc")

    def test_regression_missing_ghc_src_fails_closed(self):
        # Failing-first reproducer: no source tree used to die in
        # Path(None) with TypeError; now main's own message.
        for missing in (None, ""):
            with self.subTest(missing=missing):
                with self.assertRaises(SystemExit) as caught:
                    runner.build_argv(
                        _args(ghc_src=missing), _facts(), _tools())
        self.assertIn("--ghc-src", str(caught.exception))


class ConfigFilePositiveTest(unittest.TestCase):
    """Positive (+): valid callers keep byte-identical argv, plus the O2 gate."""

    def test_explicit_config_file_rides_verbatim(self):
        # Explicit selections (every in-repo direct caller that sets
        # one, and every main flow) are untouched by the default.
        args = _args(config_file="/nix/store/abc/testsuite/config/ghc")
        argv = runner.build_argv(args, _facts(), _tools())
        hit = argv.index("--config-file") + 1
        self.assertEqual(argv[hit], "/nix/store/abc/testsuite/config/ghc")

    def test_derived_default_matches_main_spelling(self):
        # The choke-point default is byte-identical to main's
        # composition, including a trailing-slash source spelling.
        argv = runner.build_argv(_args(ghc_src="/tmp/src/"), _facts(),
                                 _tools())
        hit = argv.index("--config-file") + 1
        self.assertEqual(argv[hit], "/tmp/src/testsuite/config/ghc")

    def test_o2_opt_flag_survives_shared_channel_gate(self):
        # The O2 lane's trailing " -O2" must pass the shared-channel
        # gate (capital-O never matches the "-o" output-dir family);
        # a glued "-o<file>" output token must still refuse.  This is
        # why the O2 level reaches the driver instead of failing the
        # whole lane closed at build_argv.
        self.assertIn(
            "-O2",
            runner.validate_always_flags_for_multimod(
                "-dcore-lint -O2").split(" "))
        with self.assertRaises(SystemExit) as caught:
            runner.validate_always_flags_for_multimod("-dcore-lint -ofoo.o")
        self.assertIn("multimod_compile", str(caught.exception))

    def test_argv_stays_fully_joined(self):
        # The whole assembled argv joins: no element is None or
        # non-string after the fix, for both normal and O2 spellings.
        for way in ("normal", "O2"):
            with self.subTest(way=way):
                argv = runner.build_argv(
                    _args(way=way), _facts(), _tools())
                self.assertTrue(all(isinstance(token, str)
                                    for token in argv))
                " ".join(argv)


class WrapperAdapterConsistencyTest(unittest.TestCase):
    """Positive (+): the wrapper-vs-adapter check outcome, locked in.

    Each of these passes on the pre-fix tree too: they record the
    w258-06 consistency audit (no divergence found) so a future seam
    change that introduces one fails loudly here.
    """

    def test_heap_default_and_grammar_match_across_seams(self):
        # Same knob name, same -Xmx4g default, same refusal shape on
        # garbage input on both seams.
        import ghc_testsuite_compiler_adapter as adapter
        self.assertEqual(adapter.RESIDENT_WORKER_HEAP_ENV,
                         wrapper.TARGET_JVM_HEAP_ENV)
        self.assertEqual(wrapper.target_heap({}), "-Xmx4g")
        self.assertEqual(adapter.resident_worker_heap({}), "-Xmx4g")
        self.assertEqual(wrapper.target_heap({}),
                         adapter.resident_worker_heap({}))
        with self.assertRaises(wrapper.Refused):
            wrapper.target_heap(
                {wrapper.TARGET_JVM_HEAP_ENV: "--heap=yes"})
        with self.assertRaises(adapter.AdapterError):
            adapter.resident_worker_heap(
                {adapter.RESIDENT_WORKER_HEAP_ENV: "--heap=yes"})

    def test_n2_dropped_while_n4_still_refused(self):
        # The acknowledged-and-dropped capability hint (-N2, SMP is
        # inherent) vs the fail-closed boundary: -N4 must keep
        # refusing (pinned), never silently run with fewer caps.
        opts, rest = wrapper.translate_rts_args(["+RTS", "-N2", "-RTS"])
        self.assertEqual((opts, rest), ([], []))
        with self.assertRaises(wrapper.Refused):
            wrapper.translate_rts_args(["+RTS", "-N4", "-RTS"])

    def test_ghcrts_channel_preserved_but_refused_downstream(self):
        # The wrapper keeps the GHCRTS semantic channel in the child
        # env (it is refused at exec, never executed); every other
        # injection carrier is stripped.
        env = {"BENIGN_KEEP": "kept", "GHCRTS": "-M32m",
               "JAVA_TOOL_OPTIONS": "-evil", "LD_PRELOAD": "evil"}
        self.assertEqual(wrapper.child_environment(env),
                         {"BENIGN_KEEP": "kept", "GHCRTS": "-M32m"})
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments([], {"GHCRTS": "-M32m"})


if __name__ == "__main__":
    unittest.main()
