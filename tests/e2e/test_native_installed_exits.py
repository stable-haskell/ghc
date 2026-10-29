# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh installed-native programs preserve Haskell process exits.

These legs use the maintained native-installed CLI prologue and frozen
compiler/run helpers. They compile a fresh Main.hs, copy only the resulting
JAR to an unrelated directory, then run that copy under the install-recorded
JDK and deny-default sandbox. Real execution requires the admitted native
plan lease; without it each leg skips and is not acceptance.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "helpers_for_native_installed_exits",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py",
)
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)

demo = basics.demo
_prologue = basics._prologue
_compile = basics._compile
_place_only_jar = basics._place_only_jar
_run_jar = basics._run_jar
_stable_files = basics._stable_files
_record_inputs = basics._record_inputs
_assert_file_bindings = basics._assert_file_bindings
_file_binding = basics._file_binding

IO_ERROR_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import System.IO.Error (ioError, userError)

main :: IO ()
main = ioError (userError "native-exit-boom")
"""

EXIT_7_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import System.Exit (ExitCode (..), exitWith)

main :: IO ()
main = exitWith (ExitFailure 7)
"""


class NativeInstalledExitStatus(unittest.TestCase):
    """Exit and uncaught-error behavior through the installed command path."""

    maxDiff = 4096

    def _compile_and_run(self, tag: str, source: str):
        pro = _prologue(self, f"native-exit-{tag}")
        logdir = pro.logdir
        work = demo.fresh_work(self, f"native-exit-{tag}-build-")
        source_path = work / "Main.hs"
        jar = work / "Main.jar"
        source_path.write_text(source, encoding="utf-8")
        self.assertEqual(source_path.read_text(encoding="utf-8"), source)
        run_dir = demo.fresh_work(self, f"native-exit-{tag}-run-")
        copied_jar = run_dir / jar.name
        commands = {
            "installed_compile": [str(pro.cli), "Main.hs", "-o", str(jar)],
            "standalone_run": [str(pro.java), "-jar", str(copied_jar)],
        }
        bindings = _record_inputs(
            self,
            logdir,
            files={**_stable_files(pro), "source": source_path},
            commands=commands,
        )
        compiled = _compile(self, pro, f"{tag}-compile", commands["installed_compile"], work)
        demo.retain_build(logdir, f"{tag}-compile", source_path, jar)
        self.assertEqual(compiled.returncode, 0, f"compile failed; log: {logdir}")
        self.assertTrue(jar.is_file(), f"compiler did not create Main.jar; log: {logdir}")
        # Place only the standalone artifact after compile; the run directory
        # was created separately and is outside the install prefix.
        _place_only_jar(self, pro, jar, copied_jar)
        demo.retain_build(logdir, f"{tag}-copied", source_path, copied_jar)
        result = _run_jar(self, pro, f"{tag}-run", commands["standalone_run"], run_dir)
        _assert_file_bindings(self, bindings)
        return result

    def test_uncaught_user_error_exits_one_with_diagnostic(self) -> None:
        result = self._compile_and_run("user-error", IO_ERROR_SOURCE)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stdout, b"")
        self.assertIn(b"native-exit-boom", result.stderr)

    def test_exit_failure_seven_propagates_without_output(self) -> None:
        result = self._compile_and_run("exit-seven", EXIT_7_SOURCE)
        self.assertEqual(result.returncode, 7)
        self.assertEqual(result.stdout, b"")
        self.assertEqual(result.stderr, b"")


class ExitInputRecordControl(unittest.TestCase):
    """Pin the path-to-binding contract without invoking a compiler."""

    def test_record_inputs_hashes_source_paths(self) -> None:
        with tempfile.TemporaryDirectory(prefix="native-exits-inputs-") as raw:
            root = Path(raw)
            logdir = root / "log"
            logdir.mkdir()
            source = root / "Main.hs"
            source.write_text(IO_ERROR_SOURCE, encoding="utf-8")
            commands = {"compile": ["/installed/native-cli", "Main.hs"]}
            bindings = _record_inputs(
                self,
                logdir,
                files={"source": source, "test": Path(__file__)},
                commands=commands,
            )
            recorded = json.loads((logdir / "inputs.json").read_text(encoding="utf-8"))
            self.assertEqual(bindings["source"], _file_binding(source))
            self.assertEqual(recorded["files"]["source"], _file_binding(source))
            self.assertEqual(recorded["commands"]["compile"], commands["compile"])


if __name__ == "__main__":
    unittest.main(verbosity=2)
