# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""The staged driver formats {compiler} for ordinary tests and setup alike."""
import importlib.util
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
spec = importlib.util.spec_from_file_location("pixel_runner", SCRIPTS / "run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec)
spec.loader.exec_module(runner)


class ProductionDriver(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.path = Path(tmp.name)
        self.host = self.path / "native"
        self.host.write_text('#!/bin/sh\necho native\nexit 0\n')
        self.host.chmod(0o700)
        self.adapter = self.path / "adapter"
        self.adapter.write_text('#!/bin/sh\nprintf "%s\\n" adapter "$@"\nexit "${RESULT:-0}"\n')
        self.adapter.chmod(0o700)
        self.command = shlex.join([str(self.adapter), "-B"])

    def invoke(self, *args, rc=0, production=True):
        driver = "exe-ghc" if production else ""
        with patch.dict(os.environ, {"GHC_JVM_BACKEND_DRIVER": driver}), \
                patch.object(tempfile, "tempdir", str(self.path)):
            shim = runner.test_hc_shim_for_make(self.command, str(self.host))
            p = subprocess.run([shim, *args], cwd=self.path, timeout=10,
                               env={"RESULT": str(rc)}, text=True, capture_output=True)
        return p.returncode, p.stdout.splitlines()

    def test_regression_simple_build_compile_only(self):
        argv = ["-c", "T19984.hs", "-dcore-lint", "-dstg-lint", "-O0"]
        self.assertEqual(self.invoke(*argv), (0, ["adapter", "-B", *argv]))

    def test_positive_link_literate_and_separate_shim_cache(self):
        for argv in (["Main.hs", "-o", "Main"], ["-c", "Foo.lhs"], ["--make", "-c", "Foo.hs"]):
            self.assertEqual(self.invoke(*argv), (0, ["adapter", "-B", *argv]))
        self.assertEqual(self.invoke("-c", "Foo.hs", production=False), (0, ["native"]))
        self.assertEqual(self.invoke("-c", "Foo.hs"), (0, ["adapter", "-B", "-c", "Foo.hs"]))

    def test_negative_refusals_survive_without_native_retry(self):
        for argv in (["-c", "Invalid.hs"], ["-c", "Foo.lhs", "input.o"],
                     ["-c", "helper.c", "Root"], ["@response", "input.o"]):
            self.assertEqual(self.invoke(*argv, rc=2), (2, ["adapter", "-B", *argv]))
