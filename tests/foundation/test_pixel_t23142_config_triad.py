#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: T23142 config-fact fidelity (stock ``normal`` P0).

P0 finding (stock 9.14.1 ``normal``, 8,861 / 8,863 after the
``annth_compunits`` fix): ``rts:T23142`` is the ONLY remaining failure,
and it genuinely belongs there -- it must keep failing, never be
skipped or normalized (INV-TEST-003).

The full causal chain, verified against the pinned tree and the live
stock bindist:

* upstream ``testsuite/tests/rts/all.T`` gates T23142 on
  ``[req_target_debug_rts, req_interp]`` (no ``req_c``): the driver
  skips only when ``config.debug_rts`` is False.  ``req_interp`` merely
  marks expect-fail, never skips.
* the recipe (``testsuite/tests/rts/Makefile`` ``T23142:`` target) runs
  ``"$(TEST_HC)" ... --run ... +RTS -Di -RTS``: ``-Di`` is
  ``DEBUG_BUILD_ONLY`` (``rts/RtsFlags.c``), so only a DEBUG-linked
  TEST_HC *binary* accepts it.
* stock 9.14.1 reports ``("Debug on","NO")`` (non-debug binary) while
  its ``RTS ways`` carry the bare ``debug`` token (debug RTS
  *libraries* ship): ``config.debug_rts=True`` lets the test run, then
  the binary refuses ``-Di`` (recipe rc 1, ``[bad exit code (2)]``).
  Upstream fails identically on the same toolchain.
* ``scripts/run_upstream_runtests.py::probe_compiler`` reproduces the
  upstream ``test.mk``/``ghc-config`` detection exactly (``ghc-config.hs``
  reads ``GhcDebugAssertions`` from ``"Debug on"`` and ``GhcRTSWays``
  from ``"RTS ways"``; ``test.mk`` applies whole-word ``filter debug``
  and ``GhcDebugAssertions == YES``): ``compiler_debugged`` from
  ``"Debug on"``, ``debug_rts`` from whole-word ``"debug"`` membership,
  both forwarded verbatim via ``-e config.compiler_debugged=...`` /
  ``-e config.debug_rts=...``.  No hardcoding, no omission.
* the in-tree Hadrian spelling (``RunTest.hs``: ``"debug" isInfixOf
  rtsWay``) is substring where ``test.mk`` is whole-word; the two agree
  whenever the bare ``debug`` token is present (the stock shape), so the
  runner correctly follows the ``test.mk`` lane stock runs use.

Triad map (INV-QUAL-007):

* regression: the exact stock fact triple
  (``compiler_debugged=False``, ``debug_rts=True``,
  ``have_ncg=True``) is pinned against a hermetic fake ``ghc --info``
  and, when available, the live stock bindist; the upstream gate text
  (``req_target_debug_rts``, no ``req_c``) and the ``-Di`` recipe line
  are pinned against the pinned tree;
* positive (``+``): a debug-linked compiler yields both facts True, the
  whole-word ``debug`` matching follows ``test.mk`` on boundary ways
  strings, and the driver argv carries all three ``-e`` facts;
* negative (``-``): corrupt ``--info`` output fails closed with
  ``SystemExit`` (never a silently wrong config), and a binary that
  ships debug *libraries* yet refuses ``-D`` sessions is reported
  ``False`` by the fail-open probe -- the exact library-vs-binary
  distinction behind the T23142 failure.

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003): the oracles are canned ``--info`` pairs, fake
compiler scripts, and read-only greps of the pinned tree.
"""

from __future__ import annotations

import importlib.util
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

# The exact refusal fragment a non-debug binary prints for ``-D`` RTS
# flags (same marker the runner warns on; matched as substring only).
_REFUSAL = "requires the program to be built with -debug"

# Hermetic stock-shaped ``ghc --info`` pairs: non-debug binary
# (``Debug on`` = ``NO``) that ships debug RTS libraries (bare
# ``debug`` token in ``RTS ways``).
_STOCK_INFO = {
    "Target platform": "aarch64-apple-darwin",
    "target os string": "darwin",
    "target arch string": "aarch64",
    "target word size in bits": "64",
    "target word size": "8",
    "Have native code generator": "YES",
    "Have interpreter": "YES",
    "Unregisterised": "NO",
    "target has RTS linker": "YES",
    "GHC Dynamic": "YES",
    "GHC Profiled": "NO",
    "Debug on": "NO",
    "RTS ways": ("v thr thr_debug thr_debug_p thr_debug_p_dyn "
                 "thr_debug_dyn thr_p thr_p_dyn thr_dyn debug "
                 "debug_p debug_p_dyn debug_dyn p p_dyn dyn"),
    "Support SMP": "YES",
    "Tables next to code": "YES",
    "Leading underscore": "NO",
    "LibDir": "/tmp/fake-lib",
    "Stage": "2",
    "Project version": "9.14.1",
    "Project Git commit id": "",
}


def _info_text(pairs):
    """Render canned pairs in the ``ghc --info`` list-of-pairs shape."""
    return ("[" + ",".join('("%s","%s")' % (k, v)
                            for k, v in pairs.items()) + "]")


_FAKE_HC = """\
#!/bin/sh
if [ "$1" = "--info" ]; then
  printf '%s' "$FAKE_INFO"
  exit "$FAKE_INFO_RC"
fi
if [ "$1" = "--numeric-version" ]; then
  printf '%s' "$FAKE_VERSION"
  exit 0
fi
if [ "$1" = "--print-libdir" ]; then
  printf '%s' "/tmp/fake-lib"
  exit 0
fi
if [ "$1" = "--run" ]; then
  printf '%s\\n' "$FAKE_RUN_OUT" >&2
  exit "$FAKE_RUN_RC"
fi
exit 1
"""


def _fake_hc(root, info=None, version="9.14.1",
             run_rc=0, run_out="fake-ok", info_rc=0):
    """Executable fake ``ghc`` answering probe calls from the environment."""
    hc = root / "fake-ghc"
    hc.write_text(_FAKE_HC, encoding="utf-8")
    hc.chmod(hc.stat().st_mode | stat.S_IEXEC
             | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    env = {
        "FAKE_INFO": _info_text(_STOCK_INFO if info is None else info),
        "FAKE_INFO_RC": str(info_rc),
        "FAKE_VERSION": version,
        "FAKE_RUN_RC": str(run_rc),
        "FAKE_RUN_OUT": run_out,
    }
    return str(hc), env


def _probe(hc, env):
    """Run ``probe_compiler`` with a scrubbed environment plus fake data."""
    full = dict(os.environ)
    full.update(env)
    # NOTE: ``old`` must be a copy, never an alias of ``os.environ``:
    # aliasing wipes the whole process environment (including PATH) in
    # the ``finally`` below and breaks every later test in the process.
    old = dict(os.environ)
    try:
        os.environ.clear()
        os.environ.update(full)
        return runner.probe_compiler(hc)
    finally:
        os.environ.clear()
        os.environ.update(old)


def _pinned_tree():
    """Pinned GHC source tree, or ``None`` when not materialized here."""
    candidates = []
    env_src = os.environ.get("GHC_SRC", "")
    if env_src:
        candidates.append(Path(env_src))
    candidates.append(
        Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
    for cand in candidates:
        if (cand / "testsuite" / "driver" / "testlib.py").is_file():
            return cand
    return None


def _live_stock_ghc():
    """A live stock 9.14 ``ghc`` binary, or ``None``."""
    env_hc = os.environ.get("TEST_HC", "")
    if env_hc and Path(env_hc).is_file() and os.access(env_hc, os.X_OK):
        return env_hc
    for cand in sorted(Path("/nix/store").glob("*-ghc-9.14*/bin/ghc")):
        if os.access(str(cand), os.X_OK):
            return str(cand)
    return None


class StockFactTripleRegressionTest(unittest.TestCase):
    """Regression: stock shape lets T23142 run, then fail, by the book."""

    def test_fake_stock_info_yields_exact_triple(self):
        """``Debug on=NO`` + bare ``debug`` way: the T23142 combination."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-triple-") as tmp:
            hc, env = _fake_hc(Path(tmp))
            facts = _probe(hc, env)
        self.assertIs(facts["compiler_debugged"], False)
        self.assertIs(facts["debug_rts"], True)
        self.assertIs(facts["have_ncg"], True)
        self.assertEqual(facts["wordsize"], "64")
        self.assertEqual(facts["ghc_numeric_version"], "9.14.1")

    def test_live_stock_bindist_reports_same_triple(self):
        """Live receipt: the real stock bindist answers the same triple."""
        hc = _live_stock_ghc()
        if hc is None:
            raise unittest.SkipTest("no stock 9.14 ghc available")
        facts = runner.probe_compiler(hc)
        self.assertIs(facts["compiler_debugged"], False)
        self.assertIs(facts["debug_rts"], True)
        self.assertIs(facts["have_ncg"], True)

    def test_upstream_gate_text_pins_req_target_debug_rts(self):
        """``all.T`` gates T23142 on ``req_target_debug_rts`` (no req_c)."""
        tree = _pinned_tree()
        if tree is None:
            raise unittest.SkipTest("pinned GHC tree not materialized")
        line = ""
        for raw in (tree / "testsuite" / "tests" / "rts" / "all.T"
                    ).read_text(encoding="utf-8").splitlines():
            if "T23142" in raw and raw.lstrip().startswith("test("):
                line = raw
                break
        self.assertIn("req_target_debug_rts", line)
        self.assertIn("req_interp", line)
        self.assertNotIn("req_c", line)

    def test_upstream_recipe_runs_interpreter_with_Di(self):
        """The recipe needs a DEBUG-linked TEST_HC binary (``-Di``)."""
        tree = _pinned_tree()
        if tree is None:
            raise unittest.SkipTest("pinned GHC tree not materialized")
        text = (tree / "testsuite" / "tests" / "rts" / "Makefile"
                ).read_text(encoding="utf-8")
        self.assertIn("+RTS -Di -RTS", text)
        self.assertIn("--run", text)

    def test_upstream_predicate_reads_config_debug_rts(self):
        """``req_target_debug_rts`` skips exactly on ``debug_rts=False``."""
        tree = _pinned_tree()
        if tree is None:
            raise unittest.SkipTest("pinned GHC tree not materialized")
        text = (tree / "testsuite" / "driver" / "testlib.py"
                ).read_text(encoding="utf-8")
        start = text.find("def req_target_debug_rts")
        self.assertNotEqual(start, -1)
        body = text[start:start + 400]
        self.assertIn("config.debug_rts", body)


class DebugFactPositiveTest(unittest.TestCase):
    """Positive (``+``): debug builds, boundary ways, driver emission."""

    def test_debug_linked_compiler_sets_both_facts(self):
        """``Debug on=YES`` yields ``compiler_debugged=True``."""
        info = dict(_STOCK_INFO)
        info["Debug on"] = "YES"
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-debug-") as tmp:
            hc, env = _fake_hc(Path(tmp), info=info)
            facts = _probe(hc, env)
        self.assertIs(facts["compiler_debugged"], True)
        self.assertIs(facts["debug_rts"], True)

    def test_whole_word_debug_matching_follows_test_mk(self):
        """Only the bare ``debug`` token counts (``test.mk`` ``filter``)."""
        info = dict(_STOCK_INFO)
        info["RTS ways"] = "v thr thr_debug debug_p dyn"
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-word-") as tmp:
            hc, env = _fake_hc(Path(tmp), info=info)
            facts = _probe(hc, env)
        self.assertIs(facts["debug_rts"], False)
        info["RTS ways"] = "v thr debug dyn"
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-word-") as tmp:
            hc, env = _fake_hc(Path(tmp), info=info)
            facts = _probe(hc, env)
        self.assertIs(facts["debug_rts"], True)

    def test_case_insensitive_yes_spellings(self):
        """``yes``/``Yes`` count like ``YES`` for boolean ``--info`` keys."""
        info = dict(_STOCK_INFO)
        info["Debug on"] = "yes"
        info["Have native code generator"] = "Yes"
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-case-") as tmp:
            hc, env = _fake_hc(Path(tmp), info=info)
            facts = _probe(hc, env)
        self.assertIs(facts["compiler_debugged"], True)
        self.assertIs(facts["have_ncg"], True)

    def test_driver_argv_carries_debug_facts_verbatim(self):
        """The upstream driver receives both facts via ``-e`` (no loss)."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-argv-") as tmp:
            root = Path(tmp)
            src = root / "ghc-src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            (src / "testsuite" / "tests").mkdir(parents=True)
            hc, env = _fake_hc(root)
            facts = _probe(hc, env)
            args = runner.parse_args([
                "--ghc-src", str(src),
                "--config-file", str(src / "testsuite" / "config" / "ghc"),
                "--hc", hc,
                "--way", "normal",
                "--junit", str(root / "j.xml"),
                "--summary-file", str(root / "s.txt"),
            ])
            tools = {
                "ghc_pkg": str(root / "ghc-pkg"),
                "haddock": "", "hpc": "", "hp2ps": "", "gs": "",
                "unlit": "", "timeout_prog": sys.executable,
                "have_fast_bignum": "False",
                "have_gdb": "False", "have_readelf": "False",
                "runtests": str(src / "testsuite" / "driver"
                                / "runtests.py"),
                "config_file": str(src / "testsuite" / "config" / "ghc"),
                "rootdirs": [str(src / "testsuite" / "tests")],
            }
            argv = runner.build_argv(args, facts, tools)
        flat = " ".join(argv)
        self.assertIn("config.compiler_debugged=False", flat)
        self.assertIn("config.debug_rts=True", flat)
        self.assertIn("ghc_with_native_codegen=True", flat)


class ConfigFactNegativeTest(unittest.TestCase):
    """Negative (``-``): corrupt probes fail closed; libraries != binary."""

    def test_garbage_info_fails_closed(self):
        """Unparseable ``--info`` never yields a silently wrong config."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-neg-") as tmp:
            hc, env = _fake_hc(Path(tmp), info={})
            env["FAKE_INFO"] = "this is not ghc --info output\n"
            with self.assertRaises(SystemExit) as ctx:
                _probe(hc, env)
        self.assertIn("cannot parse", str(ctx.exception))

    def test_nonzero_info_fails_closed(self):
        """A failing ``--info`` probe refuses the compiler loudly."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-neg-") as tmp:
            hc, env = _fake_hc(Path(tmp), info_rc=1)
            with self.assertRaises(SystemExit) as ctx:
                _probe(hc, env)
        self.assertIn("cannot probe compiler", str(ctx.exception))

    def test_missing_wordsize_fails_closed(self):
        """No word size in ``--info`` is a hard error, not a default."""
        info = dict(_STOCK_INFO)
        del info["target word size in bits"]
        del info["target word size"]
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-neg-") as tmp:
            hc, env = _fake_hc(Path(tmp), info=info)
            with self.assertRaises(SystemExit) as ctx:
                _probe(hc, env)
        self.assertIn("word size", str(ctx.exception))

    def test_unparseable_version_fails_closed(self):
        """A bogus ``--numeric-version`` never slips into the identity."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-neg-") as tmp:
            hc, env = _fake_hc(Path(tmp), version="not-a-version")
            env["FAKE_INFO"] = _info_text(
                {k: v for k, v in _STOCK_INFO.items()
                 if k != "Project version"})
            with self.assertRaises(SystemExit) as ctx:
                _probe(hc, env)
        self.assertIn("--numeric-version", str(ctx.exception))

    def test_debug_libraries_but_non_debug_binary(self):
        """``debug_rts=True`` with a refusing binary: the T23142 shape."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-t23142-neg-") as tmp:
            root = Path(tmp)
            hc, env = _fake_hc(
                root, run_rc=1,
                run_out="T23142t: the flag -Di %s" % _REFUSAL)
            facts = _probe(hc, env)
            self.assertIs(facts["debug_rts"], True)
            self.assertIs(facts["compiler_debugged"], False)
            full = dict(os.environ)
            full.update(env)
            # NOTE: copy, never alias ``os.environ`` (see _probe).
            old = dict(os.environ)
            try:
                os.environ.clear()
                os.environ.update(full)
                self.assertFalse(
                    runner.compiler_binary_has_debug_rts(hc))
            finally:
                os.environ.clear()
                os.environ.update(old)


if __name__ == "__main__":
    unittest.main()
