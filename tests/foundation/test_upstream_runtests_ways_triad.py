#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: multi-way ``-e`` config vars for run_upstream_runtests.

Covers ``scripts/run_upstream_runtests.py`` ``build_argv`` multi-way
coverage: the driver ``exec``s every ``-e`` payload and then the tree's
``testsuite/config/ghc`` at startup, so any top-level name the config
reads must arrive via ``-e`` (the driver only pre-inits
``windows``/``darwin``).  Older config revisions gate threaded ways on
the bare names ``ghc_with_threaded_rts``/``ghc_with_smp`` (a missing
name is a startup ``NameError`` — the live ``stock-stable-ghc``
``--way threaded2`` failure), while newer ones read the
``config.``-qualified spellings (a missing ``-e`` silently disables
``threaded2``).  The runner therefore emits both spellings from the
same probed facts, with zero new CLI flags:

* regression: ``build_argv`` emits all four threaded/SMP ``-e``
  payloads, and the pre-fix config-only tail demonstrably raises
  ``NameError`` against the old-style top-level gating (the exact
  live failure, pinned so it cannot regress);
* positive (``+``): both config styles (old top-level and new
  ``config.``-qualified) enable exactly the threaded ways the probed
  RTS supports across the threaded/no-SMP/unthreaded boundary, every
  supported way validates, and omitted ``--ghc-pkg`` still
  auto-resolves via the oracle host bindir;
* negative (``-``): unknown ways, and a missing/non-executable
  explicit ``--ghc-pkg`` (flag or ``$GHC_PKG``), fail closed with
  actionable errors instead of running tests against a broken tool.
"""

import ast
import importlib.util
import os
import tempfile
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

# Every way the standalone runner forwards.  The inventory universe from
# upstream ``config/ghc`` ``way_flags`` additionally names ``hpc``, but
# the runner's allowlist deliberately stops at these twelve (no hpc lane
# is wired through ingest/viewer); driver startup is way-independent
# either way, so the ``hpc`` lane needs no extra startup globals and one
# ``-e`` tail covers every lane.
SUPPORTED_WAYS = (
    "normal", "opt", "optasm", "O2",
    "threaded1", "threaded2", "threaded2_O2",
    "ghci", "ghci-opt",
    "prof", "profasm", "profthreaded",
)

# Old-style threaded gating (bare top-level names), the shape that
# raised ``NameError: name 'ghc_with_threaded_rts' is not defined``
# on the live ``stock-stable-ghc`` tree.
OLD_STYLE_GATING = (
    "if ghc_with_threaded_rts:\n"
    "    config.run_ways.append('threaded1')\n"
    "    if ghc_with_smp:\n"
    "        config.run_ways.append('threaded2')\n"
)

# New-style threaded gating, verbatim from
# ``vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/config/ghc``
# lines 49-55 (``config.``-qualified spellings).
NEW_STYLE_GATING = (
    "if config.ghc_with_threaded_rts:\n"
    "    config.run_ways.append('threaded1')\n"
    "    if config.target_has_smp:\n"
    "        config.run_ways.append('threaded2')\n"
)

# Pinned upstream source carrying the new-style ``config/ghc``; the
# AST inventory test reads the real file when present.
VXM_CONFIG_GHC = ("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
                  "/testsuite/config/ghc")


def _facts(threaded=True, smp=True):
    return {
        "platform": "aarch64-apple-darwin", "os": "darwin",
        "arch": "aarch64", "wordsize": "64", "windows": False,
        "darwin": True, "have_ncg": True, "have_interp": True,
        "unregisterised": False, "have_rts_linker": True,
        "ghc_dynamic": False, "compiler_profiled": False,
        "compiler_debugged": False, "debug_rts": False,
        "threaded_rts": threaded, "dynamic_rts": False,
        "target_has_smp": smp, "tables_next_to_code": True,
        "leading_underscore": True,
        "libdir": "/tmp/fake-lib", "stage": "2",
    }


def _tools():
    return {
        "target_wrapper": "", "test_hc": "/tmp/fake-hc",
        "ghc_pkg": "/tmp/fake-ghc-pkg", "haddock": "",
        "hp2ps": "", "hpc": "", "gs": "",
        "timeout_prog": "/tmp/fake-timeout",
        "have_fast_bignum": False, "have_gdb": False,
        "have_readelf": False, "cross": False,
    }


def _args(way="threaded2"):
    return SimpleNamespace(
        ghc_src="/tmp/fake-ghc-src", top=None, rootdir=[],
        only=[], python="python3", way=way, threads=8,
        junit="/tmp/j.xml", summary_file="/tmp/s.txt",
        config_file="/tmp/fake-config", always_flags="",
        timeout=None, speed=None, local=False, hc="/tmp/fake-hc")


def _e_payloads(argv):
    """``-e`` exec payloads in order from a built driver argv."""
    out = []
    for i, token in enumerate(argv):
        if token == "-e":
            out.append(argv[i + 1])
    return out


def _driver_namespace():
    """Fresh driver namespace: pre-inits plus a bare ``config`` stub.

    Mirrors ``driver/runtests.py`` startup (``windows``/``darwin`` bound
    before any ``-e`` runs) with a ``config`` stub carrying no
    threaded/SMP facts, so the ``-e`` tail alone must supply them —
    exactly the live driver's requirement.
    """
    return {"windows": False, "darwin": False,
            "config": SimpleNamespace(run_ways=["normal"])}


class DualStyleEmissionsRegressionTest(unittest.TestCase):
    """Regression: both config styles arrive from one probed fact set."""

    def test_build_argv_emits_dual_threaded_and_smp_facts(self):
        # Failing-first shape: before the fix the top-level pair was
        # absent and old-style trees died with ``NameError`` at startup.
        argv = runner.build_argv(_args(), _facts(), _tools())
        payloads = _e_payloads(argv)
        for entry in ("ghc_with_threaded_rts=True",
                      "config.ghc_with_threaded_rts=True",
                      "ghc_with_smp=True",
                      "config.target_has_smp=True"):
            self.assertIn(entry, payloads)

    def test_prefixed_tail_breaks_old_style_gating(self):
        # The exact live failure: the pre-fix config-only ``-e`` tail
        # leaves ``ghc_with_threaded_rts`` unbound, so the old-style
        # top-level gate raises ``NameError`` during driver startup.
        argv = runner.build_argv(_args(), _facts(), _tools())
        old_payloads = [p for p in _e_payloads(argv)
                        if not p.startswith("ghc_with_threaded_rts=")
                        and not p.startswith("ghc_with_smp=")]
        ns = _driver_namespace()
        for payload in old_payloads:
            exec(payload, ns)
        with self.assertRaises(NameError) as ctx:
            exec(OLD_STYLE_GATING, ns)
        self.assertIn("ghc_with_threaded_rts", str(ctx.exception))


class DualStylePositiveTest(unittest.TestCase):
    """Positive (+): both styles enable exactly the supported ways."""

    def _run_gating(self, gating, threaded, smp):
        argv = runner.build_argv(_args(), _facts(threaded, smp), _tools())
        ns = _driver_namespace()
        for payload in _e_payloads(argv):
            exec(payload, ns)
        exec(gating, ns)
        return ns

    def test_both_styles_enable_threaded1_and_threaded2(self):
        for gating in (OLD_STYLE_GATING, NEW_STYLE_GATING):
            with self.subTest(gating=gating.splitlines()[0]):
                ns = self._run_gating(gating, True, True)
                self.assertIn("threaded1", ns["config"].run_ways)
                self.assertIn("threaded2", ns["config"].run_ways)

    def test_both_styles_withhold_threaded2_without_smp(self):
        # Boundary: threaded RTS without SMP support enables
        # ``threaded1`` only — ``threaded2`` must stay off on both
        # config styles (no silent over-enabling of ways).
        for gating in (OLD_STYLE_GATING, NEW_STYLE_GATING):
            with self.subTest(gating=gating.splitlines()[0]):
                ns = self._run_gating(gating, True, False)
                self.assertIn("threaded1", ns["config"].run_ways)
                self.assertNotIn("threaded2", ns["config"].run_ways)

    def test_both_styles_quiet_without_threaded_rts(self):
        # Boundary: an unthreaded RTS enables neither threaded way.
        for gating in (OLD_STYLE_GATING, NEW_STYLE_GATING):
            with self.subTest(gating=gating.splitlines()[0]):
                ns = self._run_gating(gating, False, True)
                self.assertNotIn("threaded1", ns["config"].run_ways)
                self.assertNotIn("threaded2", ns["config"].run_ways)

    def test_all_supported_ways_validate(self):
        for way in SUPPORTED_WAYS:
            with self.subTest(way=way):
                self.assertEqual(runner.validate_way(way), way)
        for spelling in ("-O", "-O1", "O1", "opt"):
            self.assertEqual(runner.normalize_way(spelling), "opt")

    def test_omitted_ghc_pkg_auto_resolves_oracle_host_bindir(self):
        # Complement: with no explicit selection the oracle-split
        # layout still resolves without manual flags.
        old = dict(os.environ)
        try:
            os.environ.pop("GHC_PKG", None)
            with tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                hc = root / "bin" / "hc"
                hc.parent.mkdir(parents=True)
                hc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
                pkg = root / "e4-host-ghc" / "bin" / "ghc-pkg"
                pkg.parent.mkdir(parents=True)
                pkg.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
                pkg.chmod(0o755)
                self.assertEqual(
                    runner.resolve_ghc_pkg(str(hc), None,
                                           "stock-stable-ghc", "/tmp/lib"),
                    str(pkg))
        finally:
            os.environ.clear()
            os.environ.update(old)

    @unittest.skipUnless(os.path.isfile(VXM_CONFIG_GHC),
                         "needs the pinned upstream source checkout")
    def test_real_config_top_level_names_all_supplied(self):
        # Inventory enforcement against the real pinned
        # ``testsuite/config/ghc``: every top-level ``ghc_with_*`` /
        # compiler-flags name the config reads must be bound by the
        # driver pre-inits or the built ``-e`` tail — the missing one
        # is exactly what failed live at driver startup.
        tree = ast.parse(Path(VXM_CONFIG_GHC).read_text(encoding="utf-8"))
        wanted = set()
        for node in ast.walk(tree):
            if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Load):
                if node.id in ("ghc_compiler_always_flags", "windows",
                                "darwin") or node.id.startswith("ghc_with_"):
                    wanted.add(node.id)
        self.assertTrue(wanted, "expected top-level config names")
        ns = _driver_namespace()
        argv = runner.build_argv(_args(), _facts(), _tools())
        for payload in _e_payloads(argv):
            exec(payload, ns)
        for name in sorted(wanted):
            with self.subTest(name=name):
                self.assertIn(name, ns, "unbound top-level name %r" % name)


class DualStyleNegativeTest(unittest.TestCase):
    """Negative (-): bad ways and bad tools fail closed, never silent."""

    def test_unknown_way_refused(self):
        # ``hpc`` is a real upstream ``way_flags`` key but outside the
        # runner's wired lanes, so it stays refused with the unknown
        # tokens (no silent warn-and-run-nothing ingest).
        for bad in ("threaded2_O3", "ghci-profiling", "", "THREADDED2",
                    "hpc"):
            with self.subTest(way=bad), self.assertRaises(SystemExit):
                runner.validate_way(bad)

    def test_missing_explicit_ghc_pkg_refused(self):
        # Fail-closed: a nonexistent explicit ``--ghc-pkg`` names the
        # path instead of dying opaquely per-test (T7037/T7040_ghci).
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "no-such-ghc-pkg")
            with self.assertRaises(SystemExit) as ctx:
                runner.resolve_ghc_pkg("/tmp/fake-hc", missing,
                                       "stock-stable-ghc", "/tmp/lib")
            self.assertIn("ghc-pkg", str(ctx.exception))
            self.assertIn(missing, str(ctx.exception))

    def test_missing_ghc_pkg_env_refused(self):
        old = dict(os.environ)
        try:
            os.environ["GHC_PKG"] = "/tmp/definitely-no-ghc-pkg-here"
            with self.assertRaises(SystemExit) as ctx:
                runner.resolve_ghc_pkg("/tmp/fake-hc", None,
                                       "stock-stable-ghc", "/tmp/lib")
            self.assertIn("ghc-pkg", str(ctx.exception))
        finally:
            os.environ.clear()
            os.environ.update(old)

    def test_non_executable_explicit_ghc_pkg_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "ghc-pkg"
            tool.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.resolve_ghc_pkg("/tmp/fake-hc", str(tool),
                                       "stock-stable-ghc", "/tmp/lib")
            self.assertIn("ghc-pkg", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
