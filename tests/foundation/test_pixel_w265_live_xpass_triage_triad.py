# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w265-03): live temurin-jar XPASS config mismatch.

Master ``pixel-out/temurin-jar/junit.xml``: 473 rows
``failure type="unexpected pass"``, incl. ``ann01``, ``annfail01..13``,
``th/T10306|T10596|T10638``. Cause (9.14.1 testlib): ``req_th`` ->
``req_interp`` sets ``expect='fail'`` when ``config.have_interp`` is
false; the jar adapter reports ``Have interpreter=NO`` (no GHCi), so
genuinely passing req_th tests (ann01 compiles; annfail01 correctly
fails to compile; th/ dir-wide ``setTestOpts(req_th)``) go XPASS and
failing ones are masked as expected failures. Regression: pristine
replica XPASSes all live shapes; fixed runner classifies them PASS.
Positive (+): ``config.have_th=True`` emitted only for jar targets;
staged driver ``req_th`` rewritten to consult it (w255 semantics);
``have_interp`` stays false. Negative (-): ``expect_broken`` still
forces fail; native targets unchanged; mangled driver refused.
"""
from __future__ import annotations
import importlib.util as _ilu
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]


def _load(name, rel):
    spec = _ilu.spec_from_file_location(name, str(ROOT / rel))
    mod = _ilu.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod


runner = _load("w265_runner", "scripts/run_upstream_runtests.py")
PRISTINE = '''
def req_interp(name, opts):
    if not config.have_interp:
        opts.expect = 'fail'
def normal(name, opts):
    return
def _omit_ways(name, opts, ways):
    opts.omit_ways = ways
def js_arch():
    return config.arch == "javascript"
def ghc_dynamic():
    return config.ghc_dynamic
def req_th(name, opts):
    if js_arch():
        return normal;

    req_interp(name, opts);
    if ghc_dynamic():
        return _omit_ways(name, opts, ['profasm'])
def expect_broken(bug):
    def helper(name, opts):
        opts.expect = 'fail'
    return helper
'''
FACTS = {"windows": False, "darwin": False, "compiler_debugged": False,
         "debug_rts": False, "have_ncg": False, "have_interp": False,
         "have_rts_linker": False, "compiler_profiled": False,
         "unregisterised": False, "tables_next_to_code": False,
         "dynamic_rts": False, "threaded_rts": False, "target_has_smp": False,
         "ghc_dynamic": False, "leading_underscore": False, "wordsize": "64",
         "os": "java", "arch": "jvm", "platform": "jvm-unknown-java25",
         "stage": "0", "libdir": ""}
TOOLS = {"ghc_pkg": "/pkg", "haddock": "/h", "hp2ps": "/hp2ps", "hpc": "/hpc",
         "gs": "/gs", "timeout_prog": "/to", "have_fast_bignum": False,
         "have_gdb": False, "have_readelf": False, "cross": True,
         "test_hc": "/hc"}
def _argv(target):
    a = SimpleNamespace(ghc_src="/fake/ghc", top="/fake/ghc/testsuite",
                        rootdir=["/fake/tests"], python="python3",
                        config_file="/fake/cfg", driver_way="normal",
                        way="normal", threads=1, junit="/tmp/j.xml",
                        summary_file="/tmp/s.txt", skip_perf_tests=False,
                        metrics_file=None, only=[], always_flags=None,
                        local=False, timeout=None, speed=None,
                        target=target, hc="/hc")
    return runner.build_argv(a, dict(FACTS), dict(TOOLS))
def _ns(text, **cfg):
    ns = {"config": SimpleNamespace(have_interp=False, arch="jvm",
                                    ghc_dynamic=False, **cfg)}
    exec(text, ns); return ns


def _classify(setup, passed):
    o = SimpleNamespace(expect="pass", expect_fail_for=[])
    setup("t", o)
    return ("PASS" if o.expect == "pass" else "XPASS") if passed else \
        ("XFAIL" if o.expect != "pass" else "FAIL")


def _staged(text):
    d = Path(tempfile.mkdtemp()) / "testsuite"; (d / "driver").mkdir(parents=True)
    (d / "driver" / "testlib.py").write_text(text); return d


def _fixed_ns(text=PRISTINE, **cfg):
    top = _staged(text); runner.apply_have_th_gate_to_staged_driver(top)
    return _ns((top / "driver" / "testlib.py").read_text(), **cfg)


class Regression(unittest.TestCase):
    def test_live_xpass_shapes_flip_to_pass_only_via_fix(self):
        old = _ns(PRISTINE)  # pre-fix driver: have_interp=False
        self.assertEqual(_classify(old["req_th"], True), "XPASS")   # ann01/T10306 pass
        self.assertEqual(_classify(old["req_th"], False), "XFAIL")  # masked failure
        new = _fixed_ns(have_th=True)  # fixed runner lane
        self.assertEqual(_classify(new["req_th"], True), "PASS")    # ann01, annfail01*, T10306
        self.assertEqual(_classify(new["req_th"], False), "FAIL")   # unmasked, loud
        self.assertIn("config.have_th=True", _argv("temurin-jar"))


class Positive(unittest.TestCase):
    def test_jar_only_emission_interp_unchanged(self):
        for t in ("temurin-jar", "graal-jar", "jvm"):
            self.assertIn("config.have_th=True", _argv(t), t)
            self.assertIn("config.have_interp=False", _argv(t), t)
        for t in ("stock", "temurin-ncg", "ghc-ng-llvm"):
            self.assertNotIn("config.have_th=True", _argv(t), t)

    def test_rewrite_idempotent_legacy_equivalent(self):
        top = _staged(PRISTINE)
        self.assertEqual(runner.apply_have_th_gate_to_staged_driver(top), 1)
        self.assertEqual(runner.apply_have_th_gate_to_staged_driver(top), 0)
        ns = _ns((top / "driver" / "testlib.py").read_text())  # have_th unset
        self.assertEqual(_classify(ns["req_th"], True), "XPASS")


class Negative(unittest.TestCase):
    def test_expect_broken_never_suppressed(self):
        ns = _fixed_ns(have_th=True)
        b = ns["expect_broken"](10306)
        self.assertEqual((_classify(b, True), _classify(b, False)),
                         ("XPASS", "XFAIL"))

    def test_have_th_false_and_mangled_driver_refused(self):
        ns = _fixed_ns(have_th=False)
        self.assertEqual(_classify(ns["req_th"], True), "XPASS")
        bad = "def req_th(name, opts):\n    pass\n"
        top = _staged(bad)
        self.assertEqual(runner.apply_have_th_gate_to_staged_driver(top), 0)
        self.assertEqual((top / "driver" / "testlib.py").read_text(), bad)


if __name__ == "__main__":
    unittest.main()
