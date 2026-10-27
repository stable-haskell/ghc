#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Target-wrapper acceptance controls: pure/mock, fixture-driven.

Run with the pinned Python: python3 -B tests/e2e/test_ghc_testsuite_wrapper_acceptance.py -v

No Java, no sandbox-exec, no child process, no filesystem writes, and no
pinned runtests.py run. Every control executes against in-memory setup
witnesses (tests/ghc-testsuite/fixtures/jvm-wrapper/*.json) and a mock
execve. The 227-entry planning inventory denominator is unchanged: this file
executes 0 of those cases, and unsupported/fail/pass remain distinct
upstream outcomes. The first actual milestone remains a fresh covered
compile_and_run case through pinned upstream runtests.py, the installed
native compiler and this wrapper under an admitted outer
resource/sandbox controller.
"""
from __future__ import annotations

import ast
import io
import json
from contextlib import ExitStack, redirect_stderr, redirect_stdout
from pathlib import Path
import sys
from types import SimpleNamespace
import unittest
from unittest import mock
import zipfile

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests" / "ghc-testsuite" / "fixtures" / "jvm-wrapper"
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402

REAL_ZIP = zipfile.ZipFile
COMPILER = "/selected/bin/jvm-unknown-java25-ghc"
RECORD = "/selected/libexec/ghc-jvm/jdk-home.txt"
JAVA = "/recorded-jdk/bin/java"
PROFILE = "/owned/runtime.sb"
TARGET = "./T6026"  # Upstream compile_and_run uses ./name, not name.jar.
MANIFEST = ("Manifest-Version: 1.0\r\n"
            "Main-Class: ghcjvm.rts.JarMain\r\n"
            "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")
OTHER_MANIFEST = "Manifest-Version: 1.0\r\nMain-Class: Other\r\n\r\n"


def load_fixture(name: str) -> dict:
    with (FIXTURES / name).open("r", encoding="utf-8") as handle:
        return json.load(handle)


def jar_bytes(manifest: str = MANIFEST) -> bytes:
    result = io.BytesIO()
    with REAL_ZIP(result, "w") as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest.encode("utf-8"))
    return result.getvalue()


class Files:
    """Mock just read/stat boundaries. A write request is a test failure."""

    def __init__(self) -> None:
        self.files = {
            COMPILER: b"\xcf\xfa\xed\xfe\0native-not-executed",
            RECORD: b"/recorded-jdk\n",
            "/recorded-jdk/release": b'JAVA_VERSION="25.0.2"\n',
            JAVA: b"java-not-executed", PROFILE: b"(deny default)\n",
            wrapper.SANDBOX_EXEC: b"sandbox-not-executed",
            str(Path(TARGET)): jar_bytes(),
        }
        self.executables = {COMPILER, JAVA, wrapper.SANDBOX_EXEC}
        self.owner = wrapper.os.getuid()
        self.env = {wrapper.COMPILER_ENV: COMPILER, wrapper.PROFILE_ENV: PROFILE,
                    "HOME": "/owned/home", "TMPDIR": "/owned/tmp",
                    "PATH": "/benign/test/bin", "LC_ALL": "C"}
        self.stack = ExitStack()

    def open(self, path, mode="r", *args, **kwargs):
        if mode != "rb":
            raise AssertionError(f"unexpected file mode: {mode}")
        try:
            return io.BytesIO(self.files[str(path)])
        except KeyError as exc:
            raise FileNotFoundError(str(path)) from exc

    def zip(self, target, *args, **kwargs):
        return REAL_ZIP(io.BytesIO(self.files[str(Path(target))]), *args, **kwargs)

    def __enter__(self):
        self.stack.enter_context(mock.patch.object(Path, "open", lambda p, *a, **k: self.open(p, *a, **k)))
        self.stack.enter_context(mock.patch.object(Path, "resolve", lambda p, **k: p))
        self.stack.enter_context(mock.patch.object(Path, "is_file", lambda p: str(p) in self.files))
        self.stack.enter_context(mock.patch.object(Path, "stat", lambda p: SimpleNamespace(st_uid=self.owner)))
        self.stack.enter_context(mock.patch.object(wrapper.os, "access",
                                                  lambda p, mode: str(p) in self.executables))
        self.stack.enter_context(mock.patch.object(wrapper.zipfile, "ZipFile", self.zip))
        self.stack.enter_context(mock.patch.object(wrapper.sys, "platform", "darwin"))
        return self

    def __exit__(self, *args):
        return self.stack.__exit__(*args)


class ExecWitness(BaseException):
    """Successful mock exec never returns through main's failure path."""


def wrapper_calls() -> list[str]:
    tree = ast.parse((ROOT / "scripts/ghc_testsuite_target_wrapper.py").read_text(encoding="utf-8"))
    return [node.func.attr for node in ast.walk(tree)
            if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)]


class FixtureShapeTests(unittest.TestCase):
    EXPECTED = ("args.json", "stdio.json", "status_signal.json",
                "installed_resource.json", "negative.json", "failure_atomicity.json")

    def test_all_contract_fixtures_present_and_shaped(self):
        for name in self.EXPECTED:
            with self.subTest(fixture=name):
                data = load_fixture(name)
                self.assertIsInstance(data, dict)
                self.assertTrue(data["_note"])

    def test_fixture_binding_constants_match_wrapper(self):
        resource = load_fixture("installed_resource.json")
        self.assertEqual(resource["compiler_env"], wrapper.COMPILER_ENV)
        self.assertEqual(resource["compiler_name"], wrapper.COMPILER_NAME)
        self.assertEqual(resource["profile_env"], wrapper.PROFILE_ENV)
        self.assertEqual(resource["sandbox_exec"], wrapper.SANDBOX_EXEC)
        self.assertEqual(resource["fixed_jvm_caps"],
                         ["-Xmx1g", "-XX:ActiveProcessorCount=4"])


class ArgvTests(unittest.TestCase):
    def test_passthrough_vectors_reach_jar_byte_identical_and_in_order(self):
        vectors = load_fixture("args.json")["passthrough_vectors"]
        self.assertGreaterEqual(len(vectors), 4)
        with Files() as files, ExitStack() as stack:
            execute = stack.enter_context(
                mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness))
            for argv in vectors:
                with self.subTest(argv=argv):
                    stdout, stderr = io.StringIO(), io.StringIO()
                    with redirect_stdout(stdout), redirect_stderr(stderr), \
                            self.assertRaises(ExecWitness):
                        wrapper.main(list(argv), files.env)
                    target, *program_args = argv
                    execute.assert_called_with(
                        wrapper.SANDBOX_EXEC,
                        [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                         "-XX:ActiveProcessorCount=4", "-jar", target, *program_args],
                        files.env)
                    self.assertEqual((stdout.getvalue(), stderr.getvalue()), ("", ""))
            self.assertEqual(execute.call_count, len(vectors))

    def test_refused_vectors_never_exec(self):
        vectors = load_fixture("args.json")["refused_vectors"]
        self.assertGreaterEqual(len(vectors), 4)
        with Files() as files, mock.patch.object(wrapper.os, "execve") as execute:
            for argv in vectors:
                with self.subTest(argv=argv):
                    stderr, stdout = io.StringIO(), io.StringIO()
                    with redirect_stderr(stderr), redirect_stdout(stdout):
                        self.assertEqual(wrapper.main(list(argv), files.env), 2)
                    self.assertIn("UNSUPPORTED:", stderr.getvalue())
                    self.assertEqual(stdout.getvalue(), "")
            execute.assert_not_called()


class StdioTests(unittest.TestCase):
    def test_wrapper_neither_reads_stdin_nor_touches_streams(self):
        contract = load_fixture("stdio.json")
        for key in ("stdin_examples", "preserved", "wrapper_never"):
            self.assertTrue(contract[key])
        with Files() as files, ExitStack() as stack:
            stack.enter_context(
                mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness))
            for name in ("dup", "dup2", "pipe", "fork"):
                stack.enter_context(mock.patch.object(
                    wrapper.os, name, side_effect=AssertionError(name)))
            stack.enter_context(mock.patch.object(
                sys.stdin, "read", side_effect=AssertionError("stdin read")))
            stdout, stderr = io.StringIO(), io.StringIO()
            with redirect_stdout(stdout), redirect_stderr(stderr), \
                    self.assertRaises(ExecWitness):
                wrapper.main([TARGET, "hello"], files.env)
            self.assertEqual((stdout.getvalue(), stderr.getvalue()), ("", ""))


class StatusSignalTests(unittest.TestCase):
    def test_single_execve_and_no_status_rewrite(self):
        contract = load_fixture("status_signal.json")
        calls = wrapper_calls()
        self.assertEqual(calls.count("execve"), 1)
        for banned in contract["wrapper_never"]:
            with self.subTest(call=banned):
                self.assertNotIn(banned, calls)
        self.assertEqual(contract["wrapper_status_codes"],
                         {"refusal": 2, "exec_failure": 2})

    def test_only_stdlib_ignored_signals_restored(self):
        with ExitStack() as stack:
            numbers = {"SIGPIPE": 101, "SIGXFZ": 102, "SIGXFSZ": 103}
            for name, number in numbers.items():
                stack.enter_context(mock.patch.object(
                    wrapper.signal, name, number, create=True))
            handler = lambda *_: None  # noqa: E731
            stack.enter_context(mock.patch.object(
                wrapper.signal, "getsignal",
                side_effect=lambda n: wrapper.signal.SIG_IGN if n != 102 else handler))
            set_signal = stack.enter_context(mock.patch.object(wrapper.signal, "signal"))
            wrapper.restore_python_signals()
            self.assertEqual(set_signal.call_args_list,
                             [mock.call(101, wrapper.signal.SIG_DFL),
                              mock.call(103, wrapper.signal.SIG_DFL)])


class InstalledResourceTests(unittest.TestCase):
    def test_recorded_jdk_binding_ignores_ambient(self):
        resource = load_fixture("installed_resource.json")
        self.assertEqual(resource["java_major"], 25)
        with Files() as files:
            files.env.update(JAVA_HOME="/ambient-wrong", PATH="/ambient-wrong/bin")
            self.assertEqual(wrapper.resolve_java(files.env), Path(JAVA))

    def test_exact_packaged_entry_with_recorded_grant(self):
        with Files() as files:
            wrapper.check_target(TARGET)
            files.files[str(Path(TARGET))] = jar_bytes(OTHER_MANIFEST)
            with self.assertRaises(wrapper.Refused):
                wrapper.check_target(TARGET)
            files.files[str(Path(TARGET))] = b"#!/bin/sh\nexit 0\n"
            with self.assertRaises(wrapper.Refused):
                wrapper.check_target(TARGET)


class NegativeTests(unittest.TestCase):
    def test_fixture_refusals_are_atomic_nonzero(self):
        doc = load_fixture("negative.json")
        self.assertEqual(doc["expected_status"], 2)
        self.assertTrue(doc["cases"])
        with Files() as files, ExitStack() as stack:
            execute = stack.enter_context(mock.patch.object(wrapper.os, "execve"))
            restore = stack.enter_context(
                mock.patch.object(wrapper, "restore_python_signals"))
            for case in doc["cases"]:
                with self.subTest(case=case["name"]):
                    env = dict(files.env)
                    env.update(case.get("env", {}))
                    for key in case.get("drop_env", []):
                        env.pop(key, None)
                    marker = case.get("target_bytes")
                    if marker == "script":
                        files.files[str(Path(TARGET))] = b"#!/bin/sh\nexit 0\n"
                    elif marker == "other-entry":
                        files.files[str(Path(TARGET))] = jar_bytes(OTHER_MANIFEST)
                    else:
                        files.files[str(Path(TARGET))] = jar_bytes()
                    stderr, stdout = io.StringIO(), io.StringIO()
                    with redirect_stderr(stderr), redirect_stdout(stdout):
                        self.assertEqual(wrapper.main(list(case["argv"]), env), 2)
                    self.assertIn(doc["expected_stderr_marker"], stderr.getvalue())
                    self.assertEqual(stdout.getvalue(), "")
            execute.assert_not_called()
            restore.assert_not_called()


class CompilerQuerySeamTests(unittest.TestCase):
    def test_query_flags_are_ordinary_program_arguments(self):
        # Lane-A seam: SUPPORTED_QUERIES ('--numeric-version', '--version',
        # '--info') are answered by adapter delegation; every other compiler
        # query is refused there. The wrapper never interprets, answers, or
        # invents compiler flags: as target-program arguments these names pass
        # through byte-identical to `java -jar TARGET`.
        with Files() as files, mock.patch.object(
                wrapper.os, "execve", side_effect=ExecWitness) as execute:
            with self.assertRaises(ExecWitness):
                wrapper.main([TARGET, "--numeric-version", "--version", "--info"],
                             files.env)
            execute.assert_called_once_with(
                wrapper.SANDBOX_EXEC,
                [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                 "-XX:ActiveProcessorCount=4", "-jar", TARGET,
                 "--numeric-version", "--version", "--info"], files.env)

    def test_fixed_jvm_caps_cannot_be_overridden_by_program_args(self):
        with Files() as files, mock.patch.object(
                wrapper.os, "execve", side_effect=ExecWitness) as execute:
            with self.assertRaises(ExecWitness):
                wrapper.main([TARGET, "-Xmx8g", "-XX:ActiveProcessorCount=32"],
                             files.env)
            argv = execute.call_args[0][1]
            self.assertEqual(argv[:7],
                             [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                              "-XX:ActiveProcessorCount=4", "-jar"])
            self.assertEqual(argv[7], TARGET)
            self.assertEqual(argv[8:], ["-Xmx8g", "-XX:ActiveProcessorCount=32"])


class FailureAtomicityTests(unittest.TestCase):
    def test_banned_execution_and_write_calls_absent(self):
        doc = load_fixture("failure_atomicity.json")
        self.assertTrue(doc["invariants"])
        calls = wrapper_calls()
        for banned in doc["banned_calls"]:
            with self.subTest(call=banned):
                self.assertNotIn(banned, calls)
        self.assertNotIn("execvpe", calls)

    def test_exec_failure_returns_nonzero_without_partial_pass(self):
        with Files() as files, mock.patch.object(wrapper, "restore_python_signals"), \
                mock.patch.object(wrapper.os, "execve",
                                  side_effect=OSError(8, "Exec format error")) as execute:
            stderr = io.StringIO()
            with redirect_stderr(stderr):
                self.assertEqual(wrapper.main([TARGET], files.env), 2)
            execute.assert_called_once()
            self.assertIn("UNSUPPORTED:", stderr.getvalue())


if __name__ == "__main__":
    unittest.main()
