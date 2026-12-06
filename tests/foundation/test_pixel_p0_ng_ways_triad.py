#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel P0 ng/ncg/llvm ways (Lane pixel-ghc-ng-ncg-llvm-ways).

Covers ``scripts/run_upstream_runtests.py`` routing for the six lane
facets (``stock``, ``stock-stable-ghc``, ``ghc-ng-ncg``,
``ghc-ng-llvm``, ``temurin-ncg``, ``temurin-llvm``): per-target
``config.have_llvm`` derivation, the upstream ``optllvm`` way, ``--shard``
partition invariants, and fail-closed refusal of invalid oracle combos.

Defect repaired (see Note [Pixel P0 ng ways: LLVM-backend variant keys]
in the runner): ``build_argv`` hardcoded ``config.have_llvm=False`` on
every target, so upstream ``testsuite/config/ghc`` -- which enables its
``optllvm`` way exactly under ``not config.unregisterised and
config.have_llvm`` -- could never enable ``optllvm`` on the LLVM-backend
facets, and ``optllvm`` was not even an accepted ``--way`` token.  The
lanes that exist to exercise LLVM silently lost all LLVM-way coverage.

* regression: LLVM facets now emit ``config.have_llvm=True`` (NCG/stock
  facets keep ``False``); the upstream gate enables ``optllvm`` on the
  built ``-e`` tail for LLVM facets only; ``optllvm`` validates;
* positive (``+``): all six facets validate, build wrapper-free native
  argv for every lane way, shard slices partition deterministically, and
  the foreign-testsuite guard passes the release-exact ``9.14.1`` tree
  on every facet with no override (the major.minor facets additionally
  admit a neighboring ``9.14.2`` tree);
* negative (``-``): unknown ways, shard misuse, invalid oracle
  combos (unknown targets, ``--source-way`` without ``--ingest-into``,
  ``--ingest-into`` with ``--speed 2``), and a patch-mismatched
  ``9.14.2`` tree under the exact-discipline facets fail closed
  deterministically (with the ``allow_foreign`` override recorded,
  never silent).

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003) or benchmark kernels (INV-TEST-004): argv-level and
guard-level checks only, never executing the real driver.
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

# The six facets owned by this lane.
LANE_FACETS = (
    "stock", "stock-stable-ghc", "ghc-ng-ncg",
    "ghc-ng-llvm", "temurin-ncg", "temurin-llvm",
)

LLVM_FACETS = ("ghc-ng-llvm", "temurin-llvm")
NCG_FACETS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "temurin-ncg")

# Upstream ``testsuite/config/ghc`` LLVM gate (verbatim logic): the
# ``optllvm`` way exists exactly when the toolchain reports LLVM support.
UPSTREAM_LLVM_GATE = (
    "if not config.unregisterised and config.have_llvm:\n"
    "    config.compile_ways.append('optllvm')\n"
    "    config.run_ways.append('optllvm')\n"
)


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


def _have_llvm_payload(target):
    argv = runner.build_argv(_args(target), _facts(), _tools())
    hits = [p for p in _e_payloads(argv) if p.startswith("config.have_llvm=")]
    assert len(hits) == 1, "expected exactly one have_llvm payload"
    return hits[0]


def _run_upstream_llvm_gate(target):
    """Emulate the upstream driver startup gate over the built ``-e`` tail."""
    argv = runner.build_argv(_args(target), _facts(), _tools())
    namespace = {"config": SimpleNamespace(
        unregisterised=False, compile_ways=["normal"],
        run_ways=["normal"])}
    for payload in _e_payloads(argv):
        exec(payload, namespace)
    exec(UPSTREAM_LLVM_GATE, namespace)
    return namespace["config"]


class LlvmRoutingRegressionTest(unittest.TestCase):
    """Regression: LLVM facets honestly report LLVM capability."""

    def test_llvm_facets_emit_have_llvm_true(self):
        # Failing-first shape: before the fix every target emitted
        # ``config.have_llvm=False``, so the LLVM lanes could never
        # exercise their own backend way.
        for target in LLVM_FACETS:
            with self.subTest(target=target):
                self.assertEqual(_have_llvm_payload(target),
                                 "config.have_llvm=True")

    def test_ncg_facets_keep_have_llvm_false(self):
        # No capability invented where none exists: NCG/stock facets
        # keep the historical ``False``.
        for target in NCG_FACETS:
            with self.subTest(target=target):
                self.assertEqual(_have_llvm_payload(target),
                                 "config.have_llvm=False")

    def test_upstream_gate_enables_optllvm_on_llvm_facets_only(self):
        # End-to-end through the upstream gate logic: the built ``-e``
        # tail enables ``optllvm`` exactly on LLVM backends (before the
        # fix the gate silently skipped it everywhere).
        for target in LLVM_FACETS:
            with self.subTest(target=target):
                config = _run_upstream_llvm_gate(target)
                self.assertIn("optllvm", config.run_ways)
                self.assertIn("optllvm", config.compile_ways)
        for target in NCG_FACETS:
            with self.subTest(target=target):
                config = _run_upstream_llvm_gate(target)
                self.assertNotIn("optllvm", config.run_ways)
                self.assertNotIn("optllvm", config.compile_ways)

    def test_optllvm_way_validates(self):
        # The upstream LLVM optimized way is an accepted ``--way``
        # token (before the fix it was refused fail-closed as unknown).
        self.assertEqual(runner.validate_way("optllvm"), "optllvm")
        self.assertIn("optllvm", runner.KNOWN_WAYS)

    def test_absent_target_keeps_historical_default(self):
        # Callers without a target attribute (legacy direct
        # ``build_argv`` use) keep the historical ``False``: never
        # claim an LLVM toolchain the variant does not own.
        self.assertFalse(runner.have_llvm_for_target(""))
        self.assertFalse(runner.have_llvm_for_target(None))
        namespace_args = _args("ghc-ng-llvm")
        del namespace_args.target
        argv = runner.build_argv(namespace_args, _facts(), _tools())
        payloads = [p for p in _e_payloads(argv)
                    if p.startswith("config.have_llvm=")]
        self.assertEqual(payloads, ["config.have_llvm=False"])


class LaneWaysPositiveTest(unittest.TestCase):
    """Positive (+): six facets route, slice, and guard cleanly."""

    def test_all_lane_facets_are_known_targets(self):
        # Every lane facet validates as a routable matrix target
        # (canonical registry keys, never unknown/stale labels).
        for target in LANE_FACETS:
            with self.subTest(target=target):
                self.assertEqual(
                    runner.validate_variant_target(target), target)

    def test_all_lane_facets_build_wrapper_free_native_argv(self):
        # Valid boundary corpus: every facet builds a direct-execution
        # driver argv for every lane way -- the six facets are native
        # runs (no ``-o <exe>`` launcher hacks on any target).
        for target in LANE_FACETS:
            for way in ("normal", "opt", "O2", "optllvm", "threaded2"):
                with self.subTest(target=target, way=way):
                    argv = runner.build_argv(
                        _args(target, way), _facts(), _tools())
                    self.assertIn("--way", argv)
                    self.assertIn(way, argv)
                    joined = " ".join(argv)
                    self.assertNotIn("--target-wrapper", argv)
                    self.assertNotIn("target_wrapper=", joined)

    def test_shard_slices_partition_deterministically(self):
        # Valid slicing corpus: K/N shards over a selection are
        # disjoint, jointly complete, sorted-stable, and repeatable.
        selection = ["T9", "T10582", "T3", "T42", "T7",
                     "T1", "T5", "T2", "T8", "T4"]
        slices = [runner.apply_shard(selection, "%d/3" % k)
                  for k in (1, 2, 3)]
        self.assertEqual(sorted(sum(slices, [])), sorted(selection))
        seen = [item for part in slices for item in part]
        self.assertEqual(len(seen), len(set(seen)))
        for part in slices:
            self.assertEqual(part, sorted(part))
            self.assertTrue(part)
        self.assertEqual(
            slices, [runner.apply_shard(selection, "%d/3" % k)
                     for k in (1, 2, 3)])
        (single,) = [runner.apply_shard(selection, "1/1")]
        self.assertEqual(single, sorted(selection))

    def test_shard_spec_boundaries(self):
        # Boundary corpus: 1-based indexing holds at the edges.
        self.assertEqual(runner.parse_shard("1/1"), (1, 1))
        self.assertEqual(runner.parse_shard(" 2 / 3 "), (2, 3))
        items = ["a", "b", "c"]
        self.assertEqual(runner.apply_shard(items, "3/3"), ["c"])

    # Note [Pixel P0 ng ways: exact-patch foreign-tree guard]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ``PINNED_NATIVE_EXACT_TARGETS`` (``stock``,
    # ``stock-ghc-oracle``, ``stock-stable-ghc``) demand the exact
    # patch release: a ``9.14.2`` tree under a ``9.14.1`` compiler
    # is foreign and refuses without ``--allow-foreign-testsuite``
    # (the Lane 113 discipline). The remaining lane facets
    # (``ghc-ng-*``, ``temurin-*``) demand only the same
    # major.minor. (See Note [Pixel P0 ng ways: exact-patch
    # foreign-tree guard]: the fake trees below name the GHC
    # project exactly like upstream
    # (``AC_INIT([The Glorious Glasgow ...])``) because the guard
    # only trusts a ``glasgow``-naming ``AC_INIT`` and otherwise
    # fails closed on an unidentifiable tree.)
    def _fake_tree(self, tmp, version):
        src = Path(tmp) / "ghc-src"
        src.mkdir(parents=True)
        (src / "configure.ac").write_text(
            "AC_INIT([The Glorious Glasgow Haskell Compilation "
            "System], [%s],\n"
            "        [glasgow-haskell-bugs@haskell.org], [ghc])\n"
            % version,
            encoding="utf-8")
        (src / "testsuite" / "driver").mkdir(parents=True)
        (src / "testsuite" / "driver" / "runtests.py").write_text(
            "# driver\n", encoding="utf-8")
        return str(src)

    def test_foreign_guard_passes_matched_ng_trees(self):
        # Every lane facet passes with no override on its own
        # release-exact ``9.14.1`` tree.
        import tempfile
        for target in ("stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                       "temurin-ncg", "temurin-llvm"):
            with self.subTest(target=target), \
                    tempfile.TemporaryDirectory() as tmp:
                src = self._fake_tree(tmp, "9.14.1")
                record = runner.verify_testsuite_tree_matches_compiler(
                    "/tmp/fake-hc", src, target,
                    facts={"ghc_numeric_version": "9.14.1",
                           "project_version": "9.14.1",
                           "project_commit": ""})
                self.assertFalse(record["foreign_testsuite_override"])

    def test_foreign_guard_refuses_patch_mismatched_exact_tree(self):
        # (See Note [Pixel P0 ng ways: exact-patch foreign-tree
        # guard]: the negative mismatch case.) A ``9.14.2`` tree
        # under the ``9.14.1`` compiler is foreign for the exact
        # discipline (``stock-stable-ghc``): it refuses fail-closed
        # with the actionable override hint, while the
        # major.minor facets (``ghc-ng-*``, ``temurin-*``) still
        # pass -- and the explicit ``allow_foreign`` opt-in
        # records ``foreign_testsuite_override=True`` instead of
        # refusing.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._fake_tree(tmp, "9.14.2")
            facts = {"ghc_numeric_version": "9.14.1",
                     "project_version": "9.14.1",
                     "project_commit": ""}
            with self.assertRaises(SystemExit) as ctx:
                runner.verify_testsuite_tree_matches_compiler(
                    "/tmp/fake-hc", src, "stock-stable-ghc",
                    facts=dict(facts))
            self.assertIn("allow-foreign-testsuite", str(ctx.exception))
            for target in ("ghc-ng-ncg", "ghc-ng-llvm",
                           "temurin-ncg", "temurin-llvm"):
                with self.subTest(target=target):
                    record = runner.verify_testsuite_tree_matches_compiler(
                        "/tmp/fake-hc", src, target,
                        facts=dict(facts))
                    self.assertFalse(
                        record["foreign_testsuite_override"])
            record = runner.verify_testsuite_tree_matches_compiler(
                "/tmp/fake-hc", src, "stock-stable-ghc",
                allow_foreign=True, facts=dict(facts))
            self.assertTrue(record["foreign_testsuite_override"])


class LaneWaysNegativeTest(unittest.TestCase):
    """Negative (-): bad ways, shards, and oracle combos refuse."""

    def test_unknown_ways_refused(self):
        # Adversarial tokens -- including real upstream ``way_flags``
        # keys outside the wired lanes (``hpc``) -- fail closed instead
        # of warn-and-run-nothing ingesting an all-``NOT_RUN`` row.
        for bad in ("hpc", "optllvm2", "OPTLLVM", "O3", "",
                    "threaded2_O3", "llvm-opt"):
            with self.subTest(way=bad), self.assertRaises(SystemExit):
                runner.validate_way(bad)

    def test_malformed_shard_specs_refused(self):
        # Out-of-contract shard selectors refuse before anything runs.
        for bad in ("0/2", "3/2", "0/0", "1/0", "K/N", "", "1/", "/2",
                    "1/2/3", "-1/2"):
            with self.subTest(spec=bad), self.assertRaises(ValueError):
                runner.parse_shard(bad)

    def test_empty_shard_slice_refused(self):
        # Resuming an empty shard would ingest a zero-entry run: the
        # slice fails closed instead.
        with self.assertRaises(ValueError):
            runner.apply_shard(["only-one-test"], "2/2")

    def test_shard_without_selection_refused(self):
        # ``--shard`` needs something to slice (mirrors the main-entry
        # refusal without probing any compiler).
        with self.assertRaises(SystemExit) as ctx:
            runner.main(["--ghc-src", "/tmp/x", "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-pkg",
                         "--shard", "1/2", "--dry-run"])
        self.assertIn("--shard requires --only", str(ctx.exception))

    def test_unknown_and_stale_targets_refused(self):
        # Invalid oracle combos never ingest under a non-comparable
        # label: unknown keys and stale pre-canonical matrix labels
        # refuse with the actionable vocabulary.
        for bad in ("bogus-variant-xyz", "jvm-temurin25", "temurin",
                    "ghc-ng-wasm", ""):
            with self.subTest(target=bad), \
                    self.assertRaises(SystemExit) as ctx:
                runner.validate_variant_target(bad)
            self.assertIn("unknown --target", str(ctx.exception))

    def test_source_way_without_ingest_refused(self):
        with self.assertRaises(SystemExit) as ctx:
            runner.main(["--ghc-src", "/tmp/x", "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-pkg",
                         "--source-way", "normal", "--dry-run"])
        self.assertIn("--source-way requires --ingest-into",
                      str(ctx.exception))

    def test_ingest_with_fast_speed_refused(self):
        # ``--speed 2`` runs the alternate branch of conditional
        # duplicates, which ingest maps to the default-speed branch:
        # ingesting it would silently misattribute a real verdict.
        with self.assertRaises(SystemExit) as ctx:
            runner.main(["--ghc-src", "/tmp/x", "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-pkg",
                         "--ingest-into", "/tmp/runs.json",
                         "--speed", "2", "--dry-run"])
        self.assertIn("--ingest-into refuses --speed 2",
                      str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
