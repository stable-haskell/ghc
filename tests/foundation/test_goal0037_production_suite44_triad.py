#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 suite44 triad: .hs JVM default is the production exe:ghc door.

Regression: a normal ``.hs`` JVM cell (``jvm-full-backend`` with no
explicit switch) took the legacy warm Java batch route, and the
production branch silently dropped companion ``.c`` sources.
Positive (+): with no explicit switch and the production boot env set,
``compile_cell`` constructs ``ExeGhcDriver(entry="main",
production_boot_jar=<env>)`` and the boot/stage1 provenance flows into
the record; the CLI parser default resolves production-on.
Negative (-): companion C refuses by name before any compile, a
missing boot env refuses naming the variable, and only an expressly
selected legacy route (``use_exe_ghc=False`` / ``--no-use-exe-ghc``)
starts the batch driver. Mocked driver only: no real compilation.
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

bench = _load("suite44_run_native_vs_jvm_bench", "scripts/run_native_vs_jvm_bench.py")

class RecordingDriver(ca.ExeGhcDriver):
    instances = []
    def __init__(self, *args, **kwargs):
        names = ("exe_ghc", "build_root", "entry", "production_boot_jar")
        self.rec = dict(zip(names, args)); self.rec.update(kwargs)
        self.compiles = []
        type(self).instances.append(self)
        super().__init__(*args, **kwargs)
    def start(self, *args, **kwargs):
        return {"exe_ghc": "/stage1/ghc", "exe_ghc_sha256": "s1"}
    def compile(self, sources, output, *args, **kwargs):
        self.compiles.append((list(sources), Path(output)))
        Path(output).parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(output, "w"): pass
        boot = str(self.rec.get("production_boot_jar"))
        return {"status": "ok", "provenance": {
            "compiler": "jvm-exe-ghc", "exe_ghc": "/stage1/ghc",
            "exe_ghc_sha256": "s1", "production_boot_jar": boot,
            "production_boot_sha256": "b00t"}}

class Suite44TriadTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="suite44-")
        self.addCleanup(self._tmp.cleanup); self.work = Path(self._tmp.name)
        self.hs = self.work / "Main.hs"
        self.hs.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        self.boot = self.work / "production-boot.jar"
        self.boot.write_bytes(b"fixture-boot")
        self.c_src = self.work / "ffi_helper.c"; self.c_src.write_text("int x;\n")
    @contextmanager
    def env(self, boot=True):
        with mock.patch.dict(os.environ):
            os.environ.pop("GHC_JVM_USE_EXE_GHC", None)
            if boot: os.environ[ENV] = str(self.boot)
            else: os.environ.pop(ENV, None)
            yield
    def run_cell(self, c_files=(), use_exe_ghc=None):
        RecordingDriver.instances = []
        cell = {"id": "suite44-cell", "variant": "backend"}
        with mock.patch.object(bench, "ExeGhcDriver", RecordingDriver), \
                mock.patch.object(bench, "resolve_cell_source", lambda c, b: self.hs), \
                mock.patch.object(bench, "_stage_full_backend_sources",
                                  lambda c, b: (b, [self.hs], list(c_files))):
            return bench.compile_cell(
                cell, compiler="jvm-full-backend", use_exe_ghc=use_exe_ghc,
                opt="O1", out_dir=self.work, repo_root=ROOT, native_ghc=None,
                stage1=None, stage2_jar=None, java="java", artifact="app",
                profile="native", timeout_s=10.0)
    def test_regression_default_routes_to_production(self):
        with self.env():
            rec = self.run_cell()  # no explicit switch: was legacy batch
        self.assertEqual(rec["status"], "ok", rec)
        self.assertEqual(rec["compiler"], "jvm-exe-ghc", rec)
        self.assertEqual(len(RecordingDriver.instances), 1)
        drv = RecordingDriver.instances[0]
        self.assertEqual(str(drv.rec.get("entry")), "main", drv.rec)
        self.assertEqual(str(drv.rec.get("production_boot_jar")), str(self.boot))
        self.assertEqual(len(drv.compiles), 1)
    def test_positive_provenance_and_cli_default(self):
        with self.env():
            rec = self.run_cell(use_exe_ghc=True)
            self.assertEqual(rec["production_boot_jar"], str(self.boot), rec)
            self.assertEqual(rec["production_boot_jar_sha256"], "b00t", rec)
            self.assertEqual(rec["exe_ghc"], "/stage1/ghc", rec)
            self.assertEqual(rec["exe_ghc_sha256"], "s1", rec)
            args = bench.build_parser().parse_args(["--out", str(self.work)])
            self.assertTrue(bench.hs_exe_ghc_selected(args.use_exe_ghc))
            args = bench.build_parser().parse_args(
                ["--out", str(self.work), "--no-use-exe-ghc"])
            self.assertFalse(bench.hs_exe_ghc_selected(args.use_exe_ghc))
    def test_negative_c_sources_refuse_never_dropped(self):
        with self.env():
            rec = self.run_cell(c_files=[self.c_src])
        self.assertEqual(rec["status"], "missing-prerequisite", rec)
        self.assertIn("ffi_helper.c", rec["note"], rec)
        self.assertIn("refusing instead of dropping", rec["note"], rec)
        compiles = [c for d in RecordingDriver.instances for c in d.compiles]
        self.assertEqual(compiles, [])
    def test_negative_missing_boot_and_env_optout(self):
        with self.env(boot=False):
            rec = self.run_cell()
        self.assertEqual(rec["status"], "missing-prerequisite", rec)
        self.assertIn(ENV, rec["note"], rec)
        with mock.patch.dict(os.environ, {"GHC_JVM_USE_EXE_GHC": "0"}):
            self.assertFalse(bench.hs_exe_ghc_selected(None))
    def test_positive_explicit_legacy_diagnostic_preserved(self):
        calls = []; fake = object()
        with mock.patch.object(bench, "get_full_backend_driver",
                               lambda java, compiler_java_opts=(): calls.append(java) or fake), \
                mock.patch.object(bench, "build_full_backend_program",
                                  lambda cell, opt, build_dir, out_jar, driver: {}), \
                mock.patch.object(bench, "ExeGhcDriver", RecordingDriver), \
                mock.patch.object(bench, "resolve_cell_source", lambda c, b: self.hs):
            RecordingDriver.instances = []
            rec = bench.compile_cell(
                {"id": "suite44-cell", "variant": "backend"},
                compiler="jvm-full-backend", use_exe_ghc=False, opt="O1",
                out_dir=self.work, repo_root=ROOT, native_ghc=None,
                stage1=None, stage2_jar=None, java="java", artifact="app",
                profile="native", timeout_s=10.0)
            self.assertEqual(rec["status"], "ok", rec)
            self.assertEqual(calls, ["java"], calls)
            self.assertEqual(RecordingDriver.instances, [])
            with mock.patch.dict(os.environ):
                os.environ.pop("GHC_JVM_USE_EXE_GHC", None)
                bench.warm_persistent_compilers(
                    out=self.work, repo_root=ROOT, stage1=None, java="java",
                    want_ghcd=False)
            self.assertEqual(calls, ["java"], calls)
            bench.warm_persistent_compilers(
                out=self.work, repo_root=ROOT, stage1=None, java="java",
                want_ghcd=False, use_exe_ghc=False)
            self.assertEqual(calls, ["java", "java"], calls)

if __name__ == "__main__":
    unittest.main()
