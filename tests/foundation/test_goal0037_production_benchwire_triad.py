#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 benchwire triad: --use-exe-ghc production-boot routing (mock).

Regression: both --use-exe-ghc callers built ``ExeGhcDriver(entry="main")``
with no production choice, ignoring ``GHC_JVM_PRODUCTION_BOOT_JAR`` even
when provided. Positive (+): with it set, ``run_nofib.compile_jvm``
(exe-ghc route) and ``run_native_vs_jvm_bench.compile_cell``
(``jvm-full-backend`` + ``use_exe_ghc=True``) construct the driver with
``entry="main"`` and ``production_boot_jar=<env path>``; the mocked
compile result flows through each caller unchanged. Negative (-): env
unset/empty refuses (``CompileRefused`` or ``missing-prerequisite``
naming the variable) before any mocked compile.

Only ``start``/``compile`` are mocked: a recording subclass wraps the
real constructor, so refusal may come from caller or driver. The mock
writes an empty ZIP container (so caller stat/footprint code runs) and
reports ``mock-exe-ghc-fixture`` provenance: routing only, never a
claim of real compilation or qualification.
"""
from __future__ import annotations
import importlib.util, os, sys, tempfile, unittest, zipfile
from contextlib import contextmanager
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "benchmarks/harness"))
import compile_adapters as ca  # noqa: E402
ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"

def _load(name, rel):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod

nofib = _load("routewire39_run_nofib", "scripts/run_nofib.py")
bench = _load("routewire39_run_native_vs_jvm_bench", "scripts/run_native_vs_jvm_bench.py")

class RecordingDriver(ca.ExeGhcDriver):
    """Real constructor (records routing); mocked start/compile only."""
    instances = []
    def __init__(self, *args, **kwargs):
        names = ("exe_ghc", "build_root", "entry", "production_boot_jar")
        self.rec = dict(zip(names, args)); self.rec.update(kwargs)
        self.starts = 0; self.compiles = []
        type(self).instances.append(self)
        super().__init__(*args, **kwargs)
    def start(self, *args, **kwargs):
        self.starts += 1; return {}
    def compile(self, sources, output, *args, **kwargs):
        self.compiles.append((list(sources), Path(output)))
        Path(output).parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(output, "w"): pass
        return {"status": "ok", "provenance": {
            "compiler": "mock-exe-ghc-fixture",
            "production_boot_jar": str(self.rec.get("production_boot_jar"))}}

class BenchwireTriadTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="routewire39-")
        self.addCleanup(self._tmp.cleanup); self.work = Path(self._tmp.name)
        self.hs = self.work / "Main.hs"
        self.hs.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    @contextmanager
    def boot_env(self, value):
        with mock.patch.dict(os.environ):
            if value is None: os.environ.pop(ENV, None)
            else: os.environ[ENV] = value
            yield
    def run_nofib(self, work):
        plan = {"main": self.hs, "hs_files": [self.hs], "roots": [str(work)]}
        with mock.patch.object(nofib, "ExeGhcDriver", RecordingDriver), \
                mock.patch.object(nofib, "_USE_EXE_GHC", True):
            return nofib.compile_jvm(None, "routewire39", plan, [], work,
                                     work / "nofib-prog.jar", 10.0)
    def run_bench(self, work):
        cell = {"id": "routewire39-cell", "variant": "backend"}
        with mock.patch.object(bench, "ExeGhcDriver", RecordingDriver), \
                mock.patch.object(bench, "resolve_cell_source", lambda c, b: self.hs), \
                mock.patch.object(bench, "_stage_full_backend_sources",
                                  lambda c, b: (b, [self.hs], [])):
            return bench.compile_cell(
                cell, compiler="jvm-full-backend", use_exe_ghc=True, opt="O1",
                out_dir=work, repo_root=ROOT, native_ghc=None, stage1=None,
                stage2_jar=None, java="java", artifact="app", profile="native",
                timeout_s=10.0)
    def invoke(self, kind):
        RecordingDriver.instances = []
        work = self.work / kind; work.mkdir(parents=True, exist_ok=True)
        try:
            return ("return", (self.run_nofib if kind == "nofib" else self.run_bench)(work))
        except ca.CompileRefused as exc:
            return ("refused", str(exc))
    def assert_refusal(self, outcome):
        shape, payload = outcome
        if shape == "refused": self.assertIn(ENV, payload)
        else:
            self.assertEqual(payload["status"], "missing-prerequisite", payload)
            self.assertIn(ENV, payload.get("note", ""))
    def test_regression_env_set_must_reach_driver(self):
        boot = self.work / "fixture-boot.jar"; boot.write_bytes(b"fixture")
        for kind in ("nofib", "bench"):
            with self.subTest(caller=kind), self.boot_env(str(boot)):
                shape, _ = self.invoke(kind); self.assertEqual(shape, "return")
                self.assertEqual(len(RecordingDriver.instances), 1)
                rec = RecordingDriver.instances[0].rec
                self.assertEqual(str(rec.get("entry")), "main", rec)
                self.assertEqual(str(rec.get("production_boot_jar")), str(boot), rec)
    def test_positive_both_callers_route_and_mock_compile(self):
        boot = self.work / "other-boot.jar"; boot.write_bytes(b"fixture")
        for kind, jar in (("nofib", "nofib-prog.jar"), ("bench", "program.jar")):
            with self.subTest(caller=kind), self.boot_env(str(boot)):
                shape, result = self.invoke(kind)
                self.assertEqual(shape, "return")
                self.assertEqual(result["status"], "ok", result)
                self.assertEqual(result["provenance"]["compiler"],
                                 "mock-exe-ghc-fixture", result)
                drv = RecordingDriver.instances[0]
                self.assertEqual(len(drv.compiles), 1)
                sources, output = drv.compiles[0]
                self.assertEqual([Path(s) for s in sources], [self.hs])
                self.assertEqual(output.name, jar)
    def test_negative_missing_env_refuses_before_compile(self):
        for value in (None, ""):
            for kind in ("nofib", "bench"):
                with self.subTest(caller=kind, env=value), self.boot_env(value):
                    self.assert_refusal(self.invoke(kind))
                    compiles = [c for d in RecordingDriver.instances for c in d.compiles]
                    self.assertEqual(compiles, [])

if __name__ == "__main__":
    unittest.main()
