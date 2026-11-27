#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pure target-wrapper controls: no Java, sandbox, child or filesystem writes.

Run with the pinned Python: python3 -B tests/e2e/test_ghc_testsuite_target_wrapper.py -v
All files/JARs below are in-memory setup witnesses, not compiled programs or
runtime acceptance. The first actual milestone remains a fresh covered
compile_and_run case through pinned upstream runtests.py, the installed native
compiler and this wrapper under an admitted outer resource/sandbox controller.
"""
from __future__ import annotations

import ast
from contextlib import ExitStack, redirect_stderr, redirect_stdout
import errno
import io
from pathlib import Path
import shlex
import sys
from types import SimpleNamespace
import unittest
from unittest import mock
import warnings
import zipfile

ROOT = Path(__file__).resolve().parents[2]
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


def jar_bytes(manifest: str = MANIFEST, *, duplicate: bool = False) -> bytes:
    result = io.BytesIO()
    with REAL_ZIP(result, "w") as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest.encode("utf-8"))
        if duplicate:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", UserWarning)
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


class SetupTests(unittest.TestCase):
    def test_recorded_jdk_and_native_64bit_compiler_only(self):
        with Files() as files:
            files.env.update(JAVA_HOME="/ambient-wrong", PATH="/ambient-wrong/bin")
            self.assertEqual(wrapper.resolve_java(files.env), Path(JAVA))
            files.files[COMPILER] = b"\x7fELF\x02native-not-executed"
            self.assertEqual(wrapper.resolve_java(files.env), Path(JAVA))

    def test_missing_relative_and_wrong_compiler_names_refused(self):
        with Files() as files:
            for value in ("", "bin/jvm-unknown-java25-ghc", "/selected/bin/ghc",
                          COMPILER + "-native", "/selected/other/jvm-unknown-java25-ghc", "\0"):
                with self.subTest(value=value), self.assertRaises((wrapper.Refused, OSError)):
                    wrapper.resolve_java({**files.env, wrapper.COMPILER_ENV: value})

    def test_compiler_script_32bit_and_missing_executable_refused(self):
        with Files() as files:
            for raw in (b"#!/bin/sh\n", b"\x7fELF\x01", b"", b"\xce\xfa\xed\xfe"):
                files.files[COMPILER] = raw
                with self.subTest(raw=raw), self.assertRaises(wrapper.Refused):
                    wrapper.resolve_java(files.env)
            files.executables.remove(COMPILER)
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(files.env)

    def test_bad_jdk_records_refused_without_ambient_fallback(self):
        with Files() as files:
            files.env["JAVA_HOME"] = "/recorded-jdk"
            for raw in (b"", b"relative\n", b"/one\n/two\n", b"/jdk\0", b"\xff", b"x" * 8193):
                files.files[RECORD] = raw
                with self.subTest(raw=raw[:20]), self.assertRaises((wrapper.Refused, UnicodeError)):
                    wrapper.resolve_java(files.env)
            del files.files[RECORD]
            with self.assertRaises(OSError):
                wrapper.resolve_java(files.env)

    def test_java_must_exist_and_be_executable(self):
        with Files() as files:
            files.executables.remove(JAVA)
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(files.env)
            del files.files[JAVA]
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(files.env)

    def test_java25_exact_major_and_unique_release_attribute(self):
        with Files() as files:
            for version in ("25", "25.0.2", "25.0.2+10"):
                files.files["/recorded-jdk/release"] = f'JAVA_VERSION="{version}"\r\n'.encode()
                self.assertEqual(wrapper.resolve_java(files.env), Path(JAVA))
            for raw in (b'JAVA_VERSION="24.0.2"\n', b'JAVA_VERSION="250"\n',
                        b'JAVA_VERSION="125"\n', b'JAVA_VERSION="25wrong"\n',
                        b'JAVA_VERSION="25"\nJAVA_VERSION="25"\n', b"no version\n",
                        b"x" * 65537, b"\xff"):
                files.files["/recorded-jdk/release"] = raw
                with self.subTest(raw=raw[:50]), self.assertRaises((wrapper.Refused, UnicodeError)):
                    wrapper.resolve_java(files.env)

    def test_runtime_profile_is_required_absolute_owned_and_supported(self):
        with Files() as files:
            self.assertEqual(wrapper.runtime_profile(files.env), PROFILE)
            for value in ("", "runtime.sb", "/missing/runtime.sb", "\0"):
                with self.subTest(value=value), self.assertRaises(wrapper.Refused):
                    wrapper.runtime_profile({**files.env, wrapper.PROFILE_ENV: value})
            files.owner += 1
            with self.assertRaises(wrapper.Refused):
                wrapper.runtime_profile(files.env)
            files.owner -= 1
            with mock.patch.object(wrapper.sys, "platform", "linux"), self.assertRaises(wrapper.Refused):
                wrapper.runtime_profile(files.env)

    def test_missing_sandbox_has_no_unsandboxed_fallback(self):
        with Files() as files:
            files.executables.remove(wrapper.SANDBOX_EXEC)
            with self.assertRaises(wrapper.Refused):
                wrapper.runtime_profile(files.env)


class TargetTests(unittest.TestCase):
    def test_exact_extensionless_or_space_named_target(self):
        with Files() as files:
            wrapper.check_target(TARGET)
            files.files["named target.jar"] = files.files[str(Path(TARGET))]
            wrapper.check_target("./named target.jar")

    def test_no_guessed_jar_sibling_or_shell_action(self):
        with Files() as files:
            files.files["missing.jar"] = files.files[str(Path(TARGET))]
            for target in ("./missing", "make all", "", "\0"):
                with self.subTest(target=target), self.assertRaises(wrapper.Refused):
                    wrapper.check_target(target)

    def test_nonjar_and_other_entry_refused(self):
        with Files() as files:
            for raw in (b"#!/bin/sh\nexit 0\n", b"", jar_bytes("Main-Class: Other\n\n"),
                        jar_bytes(MANIFEST.replace("ghcjvm.rts.JarMain", "Other")),
                        jar_bytes(MANIFEST.replace("Enable-Native-Access: ALL-UNNAMED\r\n", ""))):
                files.files[str(Path(TARGET))] = raw
                with self.subTest(raw=raw[:20]), self.assertRaises(wrapper.Refused):
                    wrapper.check_target(TARGET)

    def test_duplicate_manifest_or_launch_attribute_refused(self):
        with Files() as files:
            for raw in (jar_bytes(duplicate=True),
                        jar_bytes(MANIFEST.replace("\r\n\r\n", "\r\nmain-class: Other\r\n\r\n")),
                        jar_bytes("Broken attribute\r\n" + MANIFEST)):
                files.files[str(Path(TARGET))] = raw
                with self.assertRaises(wrapper.Refused):
                    wrapper.check_target(TARGET)

    def test_manifest_folding_main_section_and_size_boundary(self):
        with Files() as files:
            folded = MANIFEST.replace("ghcjvm.rts.JarMain", "ghcjvm.rts.Jar\r\n Main")
            files.files[str(Path(TARGET))] = jar_bytes(folded + "Name: ignored\r\nMain-Class: Other\r\n\r\n")
            wrapper.check_target(TARGET)
            # A second section never supplies a missing main-section entry.
            files.files[str(Path(TARGET))] = jar_bytes("Manifest-Version: 1.0\r\n\r\n" + MANIFEST)
            with self.assertRaises(wrapper.Refused):
                wrapper.check_target(TARGET)
            for size in (16384, 16385):
                text = MANIFEST.replace("\r\n\r\n", "\r\nX: " + "x" * (size - len(MANIFEST) - 5) + "\r\n\r\n")
                self.assertEqual(len(text), size)
                files.files[str(Path(TARGET))] = jar_bytes(text)
                if size == 16384:
                    wrapper.check_target(TARGET)
                else:
                    with self.assertRaises(wrapper.Refused):
                        wrapper.check_target(TARGET)


class ArgumentsAndEnvironmentTests(unittest.TestCase):
    def test_effective_rts_markers_refused_at_every_position(self):
        # Bare markers never execute: the translation layer (which owns
        # every +RTS/-RTS shape since profiling controls were honored)
        # fails them closed exactly like the old argument check did.
        for marker in ("+RTS", "-RTS", "--RTS"):
            for args in ([marker], ["ordinary", marker], [marker, "--", "literal"]):
                with self.subTest(args=args), self.assertRaises(wrapper.Refused):
                    wrapper.translate_rts_args(args)

    def test_profiling_bracket_maps_to_launch_properties(self):
        # CCS Slice 7+1: the prof/profthreaded run lanes translate onto
        # the launch properties the RTS honors, and the consumed bracket
        # never reaches the program (getArgs parity with the oracle).
        jvm_opts, prog_args = wrapper.translate_rts_args(
            ["+RTS", "-p", "-RTS"])
        self.assertEqual(jvm_opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(prog_args, [])
        jvm_opts, prog_args = wrapper.translate_rts_args(
            ["boom", "+RTS", "-p", "-N2", "-RTS"])
        self.assertEqual(jvm_opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(prog_args, ["boom"])
        jvm_opts, prog_args = wrapper.translate_rts_args(
            ["+RTS", "-xc", "-RTS"])
        self.assertEqual(jvm_opts, ["-Dghcjvm.rts.xc=true"])
        self.assertEqual(prog_args, [])
        jvm_opts, prog_args = wrapper.translate_rts_args(
            ["+RTS", "-p", "-po", "mine.prof", "-RTS"])
        self.assertIn("-Dghcjvm.rts.profOutput=mine.prof", jvm_opts)
        self.assertEqual(prog_args, [])

    def test_heap_census_and_unknown_rts_refused(self):
        # Heap-census flags have no JVM execution; unknown -p... tokens,
        # foreign -N shapes, stray controls, and empty -po paths fail
        # closed deterministically (never silent, never a crash).
        for args in (["+RTS", "-hb", "-RTS"], ["+RTS", "-hr", "-RTS"],
                     ["+RTS", "-hy", "-RTS"], ["+RTS", "-hc", "-RTS"],
                     ["+RTS", "-pzzt", "-RTS"], ["+RTS", "-N4", "-RTS"],
                     ["+RTS", "-T", "-RTS"], ["+RTS", "-p"],
                     ["+RTS", "-po", "-RTS"], ["+RTS", "-po", "", "-RTS"]):
            with self.subTest(args=args), self.assertRaises(wrapper.Refused):
                wrapper.translate_rts_args(args)

    def test_double_dash_keeps_literal_markers_and_all_arguments(self):
        # Pinned RtsFlags.c783–808 preserves '--' and disables later scanning.
        args = ["", "quotes'\"", "semi;colon", "white space", "\n", "λ", "--",
                "+RTS", "-N2", "-RTS", "--RTS", "--", "-Xmx8g"]
        before = list(args)
        wrapper.check_arguments(args, {})
        self.assertEqual(args, before)
        wrapper.check_arguments(["+RTSish", "-RTSish", "--RTSish"], {})

    def test_ghcrts_empty_positive_and_nonempty_refusals(self):
        wrapper.check_arguments([], {"GHCRTS": ""})
        for value in ("-N2", " ", "\n"):
            with self.subTest(value=value), self.assertRaises(wrapper.Refused):
                wrapper.check_arguments(["--", "+RTS"], {"GHCRTS": value})

    def test_invalid_argument_encoding_refused(self):
        for value in ("has\0nul", "\udcff", "\ud800"):
            with self.subTest(value=repr(value)), self.assertRaises(wrapper.Refused):
                wrapper.check_arguments(["--", value], {})

    def test_benign_environment_preserved_without_whole_allowlist(self):
        benign = {"TEST_CUSTOM": "value\nλ", "HC": "/adapter", "HC_OPTS": "-O0",
                  "HOME": "/owned/home", "TMPDIR": "/owned/tmp", "TZ": "UTC",
                  "LANG": "C.UTF-8", "LC_NUMERIC": "C", "TERM": "vt100",
                  "PATH": "/test/bin", "GHCRTS": "", wrapper.COMPILER_ENV: COMPILER,
                  wrapper.PROFILE_ENV: PROFILE}
        before = dict(benign)
        self.assertEqual(wrapper.child_environment(benign), benign)
        self.assertEqual(benign, before)

    def test_credentials_and_java_loader_injection_removed(self):
        sensitive = {key: "do-not-inherit" for key in (
            "OPENAI_API_KEY", "GITHUB_TOKEN", "AWS_SESSION_TOKEN", "SSH_AUTH_SOCK",
            "SIGNING_PRIVATE_KEY", "PASSWORD", "NIX_USER_CONF_FILES", "NIX_CONFIG",
            "NIX_REMOTE", "NPM_TOKEN", "CARGO_REGISTRY_TOKEN", "CARGO_REGISTRIES_PRIVATE_TOKEN",
            "JAVA_HOME", "JRE_HOME", "CLASSPATH", "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS",
            "_JAVA_OPTIONS", "JAVA_OPTIONS", "JDK_ALTERNATE_VM", "_JAVA_SR_SIGNUM",
            "_JAVA_LAUNCHER_DEBUG", "DYLD_INSERT_LIBRARIES", "DYLD_LIBRARY_PATH",
            "LD_PRELOAD", "LD_AUDIT", "LD_TRACE_LOADED_OBJECTS", "ld_library_path")}
        env = {"BENIGN_TEST": "kept", **sensitive}
        self.assertEqual(wrapper.child_environment(env), {"BENIGN_TEST": "kept"})
        self.assertEqual(env, {"BENIGN_TEST": "kept", **sensitive})


class BoundaryTests(unittest.TestCase):
    def test_exact_single_exec_inherits_streams_cwd_group_and_argument_order(self):
        args = ["", "space value", "'quoted'", "λ", "semi;colon", "-Xmx8g",
                "-XX:ActiveProcessorCount=32", "--", "+RTS", "-RTS"]
        # This is the actual pinned simple_run command-prefix convention.
        upstream_command = " ".join(["wrapper", TARGET, "", "", shlex.join(args)])
        self.assertEqual(shlex.split(upstream_command), ["wrapper", TARGET, *args])
        with Files() as files, ExitStack() as stack:
            for name in ("chdir", "dup", "dup2", "fork", "setsid", "setpgid"):
                stack.enter_context(mock.patch.object(wrapper.os, name, side_effect=AssertionError(name)))
            stack.enter_context(mock.patch.object(sys.stdin, "read", side_effect=AssertionError("stdin read")))
            events = []
            stack.enter_context(mock.patch.object(wrapper, "restore_python_signals", side_effect=lambda: events.append("restore")))
            execute = stack.enter_context(mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness))
            stdout, stderr = io.StringIO(), io.StringIO()
            with redirect_stdout(stdout), redirect_stderr(stderr), self.assertRaises(ExecWitness):
                wrapper.main([TARGET, *args], files.env)
            execute.assert_called_once_with(wrapper.SANDBOX_EXEC,
                [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                 "-XX:ActiveProcessorCount=4", "-jar", TARGET, *args], files.env)
            self.assertEqual(events, ["restore"])
            self.assertEqual((stdout.getvalue(), stderr.getvalue()), ("", ""))

    def test_only_known_python_ignored_signals_restored(self):
        with ExitStack() as stack:
            numbers = {"SIGPIPE": 101, "SIGXFZ": 102, "SIGXFSZ": 103}
            for name, number in numbers.items():
                stack.enter_context(mock.patch.object(wrapper.signal, name, number, create=True))
            handler = lambda *_: None
            stack.enter_context(mock.patch.object(wrapper.signal, "getsignal", side_effect=lambda n:
                                                  wrapper.signal.SIG_IGN if n != 102 else handler))
            set_signal = stack.enter_context(mock.patch.object(wrapper.signal, "signal"))
            wrapper.restore_python_signals()
            self.assertEqual(set_signal.call_args_list,
                             [mock.call(101, wrapper.signal.SIG_DFL), mock.call(103, wrapper.signal.SIG_DFL)])

    def test_refusal_never_execs_or_changes_signals_and_is_nonzero(self):
        with Files() as files, mock.patch.object(wrapper.os, "execve") as execute, \
                mock.patch.object(wrapper, "restore_python_signals") as restore:
            # +RTS -N2 -RTS now translates (acknowledged SMP); the refusal
            # legs carry shapes the packaged runtime cannot honor (-N4,
            # heap census) plus the legacy malformed targets.
            for argv in ([], [TARGET, "+RTS", "-N4", "-RTS"],
                         [TARGET, "+RTS", "-hb", "-RTS"], ["not-produced"]):
                stderr, stdout = io.StringIO(), io.StringIO()
                with redirect_stderr(stderr), redirect_stdout(stdout):
                    status = wrapper.main(argv, files.env)
                self.assertEqual(status, 2)
                self.assertIn("UNSUPPORTED:", stderr.getvalue())
                self.assertEqual(stdout.getvalue(), "")
            execute.assert_not_called()
            restore.assert_not_called()

    def test_missing_profile_main_refuses_without_fallback(self):
        with Files() as files, mock.patch.object(wrapper.os, "execve") as execute:
            del files.env[wrapper.PROFILE_ENV]
            with redirect_stderr(io.StringIO()):
                self.assertEqual(wrapper.main([TARGET], files.env), 2)
            execute.assert_not_called()

    def test_exec_failure_is_nonzero_and_not_a_partial_pass(self):
        with Files() as files, mock.patch.object(wrapper, "restore_python_signals"), \
                mock.patch.object(wrapper.os, "execve", side_effect=OSError(errno.ENOEXEC, "bad image")) as execute:
            stderr = io.StringIO()
            with redirect_stderr(stderr):
                self.assertEqual(wrapper.main([TARGET], files.env), 2)
            execute.assert_called_once()
            self.assertIn("bad image", stderr.getvalue())

    def test_source_has_no_child_wait_status_rewrite_or_dynamic_sandbox(self):
        tree = ast.parse((ROOT / "scripts/ghc_testsuite_target_wrapper.py").read_text())
        calls = [node.func.attr for node in ast.walk(tree)
                 if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)]
        self.assertEqual(calls.count("execve"), 1)
        self.assertFalse(set(calls) & {"Popen", "run", "wait", "waitpid", "communicate",
                                           "setrlimit", "fork", "setsid", "chdir", "write_text"})


if __name__ == "__main__":
    unittest.main()
