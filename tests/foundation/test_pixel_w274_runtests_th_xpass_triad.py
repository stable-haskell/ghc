#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w274-s2c: executed driver must be the staged driver.

Regression: ``main`` stages a writable top and rewrites its
``driver/testlib.py`` (have_th gate for ``th/``/``annotations/``
``req_th`` XPASS such as ``ClosedFam1TH``/``CodeQ_HKD``; recipe gate
routing ``{compiler} -c`` through the native shim so
``size_hello_obj.o`` exists for stats), but ``build_argv`` exec'd the
PRISTINE ``<ghc-src>/testsuite/driver/runtests.py``. Python puts that
script's dir on ``sys.path``, so the pristine ``testlib.py`` loaded
and both gates stayed inert in direct runs: ~367 stale-req_th
UNEXPECTED_PASS plus the ``size_hello_obj`` missing-.o stats error,
however often the staged copy was rewritten.
* Positive (+): unstaged/top-less runs keep the ``ghc_src`` driver;
  a top without ``driver/`` falls back to it (never raises here).
* Negative (-): pristine ``testlib.py`` stays byte-identical (the
  gates rewrite only the staged copy); pristine ``req_th`` still
  funnels to ``expect='fail'`` without an interpreter.
"""
from __future__ import annotations
import importlib.util, os, shlex, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
spec = importlib.util.spec_from_file_location("w274_runner",
    ROOT / "scripts/run_upstream_runtests.py")
r = importlib.util.module_from_spec(spec); spec.loader.exec_module(r)

PRISTINE = ("import os\ndef js_arch(): return False\n"
  "def ghc_dynamic(): return False\n"
  "def _omit_ways(n, o, w): pass\ndef normal(n, o): pass\n"
  "class Cfg: have_interp = False\n"
  "config = Cfg()\n"
  "def req_interp(name, opts):\n"
  "    if not config.have_interp: opts.expect = 'fail'\n"
  "def req_th(name, opts):\n" + r._HAVE_TH_PRISTINE_ANCHOR +
  "    if ghc_dynamic():\n        return _omit_ways(name, opts, ['profasm'])\n"
  "def fmt(cmd):\n    " + r._RECIPE_COMPILER_PRISTINE_ANCHOR + "\n    return cmd\n")
MINI_DRIVER = ("import os, shlex, subprocess, sys\n"
  "sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))\n"
  "import testlib\n"
  "testlib.config.have_th = True\n"
  "testlib.config.__dict__['compiler'] = 'ADAPTER'\n"
  "import types; o = types.SimpleNamespace(expect='pass')\n"
  "testlib.req_th('ClosedFam1TH', o); print('EXPECT', o.expect)\n"
  "cmd = testlib.fmt('{compiler} -c size_hello_obj.hs'); print('CMD', cmd)\n"
  "sys.exit(subprocess.run(shlex.split(cmd)).returncode)\n")
FACTS = {"platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
  "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
  "have_interp": False, "unregisterised": False, "have_rts_linker": True,
  "ghc_dynamic": False, "compiler_profiled": False, "compiler_debugged": False,
  "debug_rts": False, "threaded_rts": True, "dynamic_rts": False,
  "target_has_smp": True, "tables_next_to_code": True, "leading_underscore": True,
  "libdir": "/tmp/fake-lib", "stage": "2"}
TOOLS = {"target_wrapper": "", "test_hc": "/tmp/fake-hc", "ghc_pkg": "/tmp/fake-pkg",
  "haddock": "", "hp2ps": "", "hpc": "", "gs": "", "timeout_prog": "/tmp/fake-to",
  "have_fast_bignum": False, "have_gdb": False, "have_readelf": False, "cross": False}


def _args(src, top):
    return SimpleNamespace(ghc_src=str(src), top=top, rootdir=[], only=[],
        python=sys.executable, way="normal", threads=1, junit="/tmp/j.xml",
        summary_file="/tmp/s.txt", config_file="/tmp/fake-config",
        always_flags="", timeout=None, speed=None, local=False,
        hc="/tmp/fake-hc", target="temurin-jar", driver_way="normal",
        skip_perf_tests=False, metrics_file=None)


def _tree(root):
    src, staged_root = root / "src", root / "staged"
    for top in (src / "testsuite", staged_root / "testsuite"):
        (top / "driver").mkdir(parents=True)
        (top / "driver" / "testlib.py").write_text(PRISTINE)
        (top / "driver" / "runtests.py").write_text(MINI_DRIVER)
    driver = staged_root / "testsuite"
    assert r.apply_have_th_gate_to_staged_driver(str(driver)) == 1
    assert r.apply_recipe_compiler_gate_to_staged_driver(str(driver)) == 1
    return src, driver


def _shim(root):
    adapter = root / "adapter.py"
    adapter.write_text("import sys; sys.exit(2)\n")
    native = root / "native_ghc.sh"
    native.write_text("#!/bin/sh\nfor a in \"$@\"; do case \"$a\" in "
                      "*.hs) touch \"${a%.hs}.o\";; esac; done\n")
    native.chmod(0o755)
    return r.test_hc_shim_for_make(
        shlex.join([sys.executable, "-B", str(adapter)]), str(native))


class StagedDriverTest(unittest.TestCase):
    def test_regression_argv_execs_staged_driver_and_gates_land(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src, staged = _tree(root)
            argv = r.build_argv(_args(src, str(staged)), FACTS, TOOLS)
            self.assertEqual(argv[3], str(staged / "driver" / "runtests.py"))
            env = dict(os.environ, **{r.RECIPE_COMPILER_SHIM_ENV: _shim(root)})
            proc = subprocess.run(r.build_driver_launch_argv(argv), env=env,
                cwd=root, capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("EXPECT pass", proc.stdout)  # no req_th XPASS
            self.assertTrue((root / "size_hello_obj.o").is_file())

    def test_positive_unstaged_and_driverless_top_fall_back(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); src, staged = _tree(root)
            want = str(src / "testsuite" / "driver" / "runtests.py")
            self.assertEqual(r.build_argv(_args(src, None), FACTS, TOOLS)[3], want)
            bare = root / "bare-top"; bare.mkdir()
            self.assertEqual(r.build_argv(_args(src, str(bare)), FACTS,
                                          TOOLS)[3], want)

    def test_negative_pristine_tree_untouched_and_still_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            src, _ = _tree(Path(tmp))
            text = (src / "testsuite/driver/testlib.py").read_text()
            self.assertEqual(text, PRISTINE)
            ns = {}
            exec(text, ns)
            o = ns["o"] = type("O", (), {"expect": "pass"})()
            ns["req_th"]("ann01", o)
            self.assertEqual(o.expect, "fail")  # pristine: no have_th gate


if __name__ == "__main__":
    unittest.main()
