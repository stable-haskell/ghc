# SPDX-License-Identifier: Apache-2.0
"""Focused tests for the recorded frontend tool PATH seam.

The installed frontend shells a bare `clang`; under a minimal ambient
PATH that lookup fails (observed rc1). Setup records the declared
NIX_CC/bin dir, the install ships it, and the driver prepends it to
the frontend child's PATH automatically. No JVM, no network; one test
mocks the step boundary, the rest are pure.
"""
from __future__ import annotations

import argparse
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402


class Record(unittest.TestCase):
    def setUp(self) -> None:
        self.lib = Path(tempfile.mkdtemp(prefix="fetools-"))
        self.addCleanup(shutil.rmtree, self.lib, True)

    def write(self, text: str) -> None:
        (self.lib / "frontend-tools-path.txt").write_text(text, encoding="utf-8")

    def test_valid_single_dir(self) -> None:
        self.write(f"{self.lib}\n")
        dirs, err = ghc_jvm.read_frontend_tools(self.lib)
        self.assertIsNone(err)
        self.assertEqual(dirs, [str(self.lib)])

    def test_missing_file(self) -> None:
        _, err = ghc_jvm.read_frontend_tools(self.lib)
        self.assertIsNotNone(err)

    def test_empty_record(self) -> None:
        self.write("\n")
        _, err = ghc_jvm.read_frontend_tools(self.lib)
        self.assertIsNotNone(err)

    def test_relative_entry_refused(self) -> None:
        self.write("rel/bin\n")
        _, err = ghc_jvm.read_frontend_tools(self.lib)
        self.assertIsNotNone(err)

    def test_missing_dir_refused(self) -> None:
        self.write(f"{self.lib}/nope\n")
        _, err = ghc_jvm.read_frontend_tools(self.lib)
        self.assertIsNotNone(err)


class Env(unittest.TestCase):
    def test_recorded_prepended_before_ambient(self) -> None:
        lib = Path(tempfile.mkdtemp(prefix="fetools-"))
        self.addCleanup(shutil.rmtree, lib, True)
        (lib / "frontend-tools-path.txt").write_text(f"{lib}\n", encoding="utf-8")
        tools = {"frontend_tools": lib / "frontend-tools-path.txt"}
        with mock.patch.object(ghc_jvm, "build_env", return_value={"PATH": "/usr/bin:/bin"}):
            env = ghc_jvm.frontend_env(tools)
        self.assertEqual(env["PATH"], f"{lib}:/usr/bin:/bin")

    def test_malformed_raises(self) -> None:
        lib = Path(tempfile.mkdtemp(prefix="fetools-"))
        self.addCleanup(shutil.rmtree, lib, True)
        tools = {"frontend_tools": lib / "frontend-tools-path.txt"}
        with mock.patch.object(ghc_jvm, "build_env", return_value={}):
            with self.assertRaises(ValueError):
                ghc_jvm.frontend_env(tools)


class Wiring(unittest.TestCase):
    def test_frontend_step_gets_recorded_path(self) -> None:
        work = Path(tempfile.mkdtemp(prefix="fewire-"))
        self.addCleanup(shutil.rmtree, work, True)
        lib = work / "lib"
        lib.mkdir()
        (lib / "frontend-tools-path.txt").write_text(f"{lib}\n", encoding="utf-8")
        src = work / "Main.hs"
        src.write_text("module Main where\n", encoding="utf-8")
        tools = {"frontend": work / "frontend",
                 "validator_home": work,
                 "frontend_tools": lib / "frontend-tools-path.txt"}
        args = argparse.Namespace(source=str(src), output=str(work / "Main.jar"),
                                  opt="-O1", timeout=60.0)
        calls: list[tuple] = []
        real_env = ghc_jvm.frontend_env

        def record(name, argv, cwd, timeout, env=None):
            calls.append((name, argv, env))
            return subprocess.CompletedProcess(argv, 0, "", "")

        with mock.patch.object(ghc_jvm, "executable_step", side_effect=record):
            rc = ghc_jvm.executable_build(args, tools, [], "java")
        self.assertEqual(rc, 1)  # no JSTG produced by the stubbed step
        self.assertEqual(calls[0][0], "frontend")
        self.assertTrue(calls[0][2]["PATH"].startswith(f"{lib}{__import__('os').pathsep}"),
                        calls[0][2]["PATH"])

    def test_discovery_requires_record(self) -> None:
        home = Path(tempfile.mkdtemp(prefix="fedisc-"))
        self.addCleanup(shutil.rmtree, home, True)
        _, err = ghc_jvm.discover_executable_tools(home)
        assert err is not None
        self.assertIn("frontend_tools", err)


if __name__ == "__main__":
    unittest.main()
