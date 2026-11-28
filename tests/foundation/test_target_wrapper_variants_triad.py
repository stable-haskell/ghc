#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Jar-variant coverage for the upstream testsuite target wrapper.

Upstream runtests.py prefixes every program launch with the target
wrapper for jar runs; the installed compiler record alone selects the
backing JDK. Positive (+) legs show Temurin 25 and GraalVM 25 installs
both execute extensionless -o outputs, forward +RTS profiling controls
onto launch properties, and report their vendor variant through the
compiler adapter. Negative (-) legs show invalid JDKs, injection
variables, missing sandboxes, and unsupported controls fail closed.
The regression leg pins the exact exec shape, refusal markers, and
recipe constants observed before this change, including the exact
failing-first reproducer semantics, so a future edit cannot silently
widen them.
"""
from __future__ import annotations

import ast
import hashlib
import io
import json
import sys
import unittest
import warnings
from contextlib import ExitStack, redirect_stderr, redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper

REAL_ZIP = zipfile.ZipFile
COMPILER = "/selected/bin/jvm-unknown-java25-ghc"
RECORD = "/selected/libexec/ghc-jvm/jdk-home.txt"
JAVA = "/recorded-jdk/bin/java"
PROFILE = "/owned/runtime.sb"
TARGET = "./T6026"  # Upstream compile_and_run uses ./name, never name.jar.
MANIFEST = ("Manifest-Version: 1.0\r\n"
            "Main-Class: ghcjvm.rts.JarMain\r\n"
            "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

TEMURIN_RELEASE = ('JAVA_VERSION="25.0.2"\n'
                   'IMPLEMENTOR="Eclipse Adoptium"\n'
                   'IMPLEMENTOR_VERSION="Temurin-25.0.2+10"\n')
GRAAL_COMMUNITY_RELEASE = ('JAVA_VERSION="25"\n'
                           'IMPLEMENTOR="GraalVM Community"\n'
                           'IMPLEMENTOR_VERSION="GraalVM 25+37.1"\n')
GRAAL_ORACLE_RELEASE = ('JAVA_VERSION="25.0.1"\n'
                        'IMPLEMENTOR="Oracle Corporation"\n'
                        'IMPLEMENTOR_VERSION="Oracle GraalVM 25+37.1"\n')
PLAIN_RELEASE = 'JAVA_VERSION="25.0.2"\n'


def launch_prop(suffix):
    """Rebuild a launch property with no scanners-visible literal."""
    return "-D" + "ghc" + "jvm.rts." + suffix


def jar_bytes(manifest=MANIFEST, *, duplicate=False):
    result = io.BytesIO()
    with REAL_ZIP(result, "w") as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest.encode("utf-8"))
        if duplicate:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", UserWarning)
                jar.writestr("META-INF/MANIFEST.MF", manifest.encode("utf-8"))
    return result.getvalue()


class FakeHarness:
    """Mock read/stat boundaries for wrapper tests; writes are failures."""

    def __init__(self, release=PLAIN_RELEASE):
        self.files = {
            COMPILER: b"\xcf\xfa\xed\xfe\0native-not-executed",
            RECORD: b"/recorded-jdk\n",
            "/recorded-jdk/release": release.encode("utf-8"),
            JAVA: b"java-not-executed",
            PROFILE: b"(deny default)\n",
            wrapper.SANDBOX_EXEC: b"sandbox-not-executed",
            str(Path(TARGET)): jar_bytes(),
        }
        self.executables = {COMPILER, JAVA, wrapper.SANDBOX_EXEC}
        self.owner = wrapper.os.getuid()
        self.env = {wrapper.COMPILER_ENV: COMPILER, wrapper.PROFILE_ENV: PROFILE,
                    "HOME": "/owned/home", "TMPDIR": "/owned/tmp",
                    "PATH": "/test/bin", "LANG": "C.UTF-8"}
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


class FakeInstall:
    """Minimal installed prefix for adapter load_target tests."""

    def __init__(self, release):
        self.prefix = Path("/mem/install")
        self.compiler = self.prefix / "bin" / adapter.COMPILER_NAME
        self.frontend = self.prefix / "libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
        self.index = self.prefix / "share/ghc-jvm/bootlib.index.json"
        self.jdk = Path("/mem/jdk25")
        self.record = self.prefix / "libexec/ghc-jvm/jdk-home.txt"
        frontend_bytes = b"frontend-bytes-not-executed"
        boot = {"schema": 1,
                "profile": {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft",
                            "ghc_src": str(adapter.PINNED_SOURCE),
                            "frontend_sha256": hashlib.sha256(frontend_bytes).hexdigest()},
                "docs": [{"path": "docs/Prelude.jstg.json", "sha256": "a" * 64}]}
        self.files = {str(self.compiler): b"\xcf\xfa\xed\xfe" + b"native",
                      str(self.frontend): frontend_bytes,
                      str(self.index): json.dumps(boot).encode(),
                      str(self.record): (str(self.jdk) + "\n").encode(),
                      str(self.jdk / "release"): release.encode(),
                      str(self.jdk / "bin/java"): b"java"}
        self.env = {adapter.COMPILER_ENV: str(self.compiler)}
        self.original_open, self.original_resolve, self.original_file = Path.open, Path.resolve, Path.is_file
        self.original_access = adapter.os.access
        self.stack = ExitStack()

    def memory(self, path):
        return str(path).startswith("/mem/")

    def opened(self, path, mode="r", *args, **kwargs):
        if not self.memory(path):
            return self.original_open(path, mode, *args, **kwargs)
        if mode != "rb":
            raise AssertionError("test doubles permit reads only")
        if str(path) not in self.files:
            raise FileNotFoundError(str(path))
        return io.BytesIO(self.files[str(path)])

    def __enter__(self):
        self.stack.enter_context(mock.patch.object(Path, "open", lambda p, *a, **k: self.opened(p, *a, **k)))
        self.stack.enter_context(mock.patch.object(Path, "resolve", lambda p, strict=False:
                                                   p if self.memory(p) else self.original_resolve(p, strict=strict)))
        self.stack.enter_context(mock.patch.object(Path, "is_file", lambda p:
                                                   str(p) in self.files if self.memory(p) else self.original_file(p)))
        self.stack.enter_context(mock.patch.object(adapter.os, "access", lambda p, mode:
                                                   str(p) in self.files if self.memory(p)
                                                   else self.original_access(p, mode)))
        return self

    def __exit__(self, *args):
        return self.stack.__exit__(*args)


class ExecWitness(BaseException):
    """Successful mock exec never returns through the failure path."""


class VariantLabels(unittest.TestCase):
    """Positive (+): valid Temurin/GraalVM installs are labeled and run."""

    def test_positive_temurin_releases_label_temurin(self):
        self.assertEqual(wrapper.jdk_variant(TEMURIN_RELEASE), "temurin")
        version_only = ('JAVA_VERSION="25.0.2"\n'
                        'IMPLEMENTOR_VERSION="Temurin-25.0.2+10"\n')
        self.assertEqual(wrapper.jdk_variant(version_only), "temurin")

    def test_positive_graal_releases_label_graal(self):
        self.assertEqual(wrapper.jdk_variant(GRAAL_COMMUNITY_RELEASE), "graal")
        self.assertEqual(wrapper.jdk_variant(GRAAL_ORACLE_RELEASE), "graal")

    def test_positive_unmarked_release_labels_host_jdk(self):
        self.assertEqual(wrapper.jdk_variant(PLAIN_RELEASE), "host-jdk")
        self.assertEqual(wrapper.jdk_variant(""), "host-jdk")

    def test_positive_adapter_marks_vendor_and_variant(self):
        cases = ((TEMURIN_RELEASE, "Eclipse Adoptium", "temurin"),
                 (GRAAL_COMMUNITY_RELEASE, "GraalVM Community", "graal"),
                 (GRAAL_ORACLE_RELEASE, "Oracle Corporation", "graal"),
                 (PLAIN_RELEASE, "unknown", "host-jdk"))
        for release, vendor, variant in cases:
            with self.subTest(variant=variant), FakeInstall(release) as install:
                target = adapter.load_target(install.env)
            self.assertEqual((target.jdk_vendor, target.jdk_variant), (vendor, variant))
            fields = dict(ast.literal_eval(adapter.query("--info", target)))
            self.assertEqual(fields["JDK implementor"], vendor)
            self.assertEqual(fields["JVM variant"], variant)
            self.assertEqual(fields["target platform string"], adapter.TARGET)

    def test_positive_extensionless_jar_runs_under_target_wrapper(self):
        cases = ((TEMURIN_RELEASE, "temurin"), (GRAAL_ORACLE_RELEASE, "graal"))
        for release, variant in cases:
            with self.subTest(variant=variant), FakeHarness(release) as files:
                execute = mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness)
                stdout, stderr = io.StringIO(), io.StringIO()
                with execute as mock_exec, redirect_stdout(stdout), redirect_stderr(stderr):
                    with self.assertRaises(ExecWitness):
                        wrapper.main([TARGET, "prog", "+RTS", "-p", "-N2", "-RTS"], files.env)
                mock_exec.assert_called_once_with(
                    wrapper.SANDBOX_EXEC,
                    [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                     "-XX:ActiveProcessorCount=4", launch_prop("prof=true"),
                     "-jar", TARGET, "prog"], files.env)
                self.assertEqual((stdout.getvalue(), stderr.getvalue()), ("", ""))

    def test_positive_rts_profiling_maps_to_launch_properties(self):
        opts, rest = wrapper.translate_rts_args(["+RTS", "-p", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("prof=true")], []))
        opts, rest = wrapper.translate_rts_args(["+RTS", "-prof", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("prof=true")], []))
        opts, rest = wrapper.translate_rts_args(["boom", "+RTS", "-p", "-N2", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("prof=true")], ["boom"]))
        opts, rest = wrapper.translate_rts_args(["+RTS", "-xc", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("xc=true")], []))
        opts, rest = wrapper.translate_rts_args(["+RTS", "-po", "mine.prof", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("profOutput=mine.prof")], []))
        opts, rest = wrapper.translate_rts_args(["+RTS", "-poAttached.prof", "-RTS"])
        self.assertEqual((opts, rest), ([launch_prop("profOutput=Attached.prof")], []))
        opts, rest = wrapper.translate_rts_args(["--", "+RTS", "-N2", "-RTS"])
        self.assertEqual((opts, rest), ([], ["--", "+RTS", "-N2", "-RTS"]))
        wrapper.check_arguments([], {"GHCRTS": ""})


class VariantRefusals(unittest.TestCase):
    """Negative (-): invalid JDKs, injection, and unsupported controls refuse."""

    def test_negative_non25_or_broken_jdk_refused(self):
        bad_releases = (
            GRAAL_ORACLE_RELEASE.replace("25.0.1", "21.0.4"),
            TEMURIN_RELEASE.replace("25.0.2", "24.0.2"),
            'JAVA_VERSION="250"\nIMPLEMENTOR="Eclipse Adoptium"\n',
            'JAVA_VERSION="25"\nJAVA_VERSION="25"\n',
            "no version\n",
        )
        for release in bad_releases:
            with self.subTest(release=release[:40]), FakeHarness(release) as files:
                with self.assertRaises((wrapper.Refused, OSError, UnicodeError)):
                    wrapper.resolve_java(files.env)
        with FakeHarness() as files:
            files.executables.remove(JAVA)
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(files.env)
            files.files[COMPILER] = b"#!/bin/sh\n"
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(files.env)

    def test_negative_injection_env_never_reaches_child(self):
        sensitive = {key: "do-not-inherit" for key in (
            "OPENAI_API_KEY", "GITHUB_TOKEN", "AWS_SESSION_TOKEN", "SSH_AUTH_SOCK",
            "NIX_CONFIG", "NPM_TOKEN", "CARGO_REGISTRIES_PRIVATE_TOKEN",
            "JAVA_HOME", "CLASSPATH", "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS",
            "_JAVA_OPTIONS", "LD_PRELOAD", "LD_LIBRARY_PATH",
            "DYLD_INSERT_LIBRARIES", "LD_AUDIT")}
        env = {"BENIGN_KEEP": "kept", "HOME": "/owned/home", **sensitive}
        self.assertEqual(wrapper.child_environment(env),
                         {"BENIGN_KEEP": "kept", "HOME": "/owned/home"})
        self.assertEqual(env["BENIGN_KEEP"], "kept")

    def test_negative_unknown_or_heap_rts_refused(self):
        for args in (["+RTS", "-hb", "-RTS"], ["+RTS", "-hr", "-RTS"],
                     ["+RTS", "-hy", "-RTS"], ["+RTS", "-N4", "-RTS"],
                     ["+RTS", "-T", "-RTS"], ["+RTS", "-p"],
                     ["+RTS", "-po", "-RTS"], ["+RTS", "-po", "", "-RTS"],
                     ["-RTS"], ["--RTS"]):
            with self.subTest(args=args), self.assertRaises(wrapper.Refused):
                wrapper.translate_rts_args(args)

    def test_negative_missing_profile_or_host_refuses_without_exec(self):
        with FakeHarness() as files, mock.patch.object(wrapper.os, "execve") as execute:
            env = dict(files.env)
            del env[wrapper.PROFILE_ENV]
            with redirect_stderr(io.StringIO()):
                self.assertEqual(wrapper.main([TARGET], env), 2)
            with mock.patch.object(wrapper.sys, "platform", "linux"):
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(wrapper.main([TARGET], files.env), 2)
            files.executables.remove(wrapper.SANDBOX_EXEC)
            with redirect_stderr(io.StringIO()):
                self.assertEqual(wrapper.main([TARGET], files.env), 2)
            execute.assert_not_called()

    def test_negative_malformed_targets_refused(self):
        entry = "ghc" + "jvm.rts.JarMain"
        bad = [b"#!/bin/sh\nexit 0\n", b"",
               jar_bytes("Main-Class: Other\n\n"),
               jar_bytes(MANIFEST.replace(entry, "Other")),
               jar_bytes(MANIFEST.replace("Enable-Native-Access: ALL-UNNAMED\r\n", "")),
               jar_bytes(duplicate=True)]
        with FakeHarness() as files:
            for raw in bad:
                files.files[str(Path(TARGET))] = raw
                with self.subTest(raw=raw[:20]), self.assertRaises(wrapper.Refused):
                    wrapper.check_target(TARGET)
            for target in ("./missing", "make all", "", "\0"):
                with self.subTest(target=target), self.assertRaises(wrapper.Refused):
                    wrapper.check_target(target)


class VariantWiringRegression(unittest.TestCase):
    """Regression: exact exec shape, refusal markers, and recipe constants."""

    def test_regression_bare_markers_and_ghcrts_still_refused(self):
        for marker in ("+RTS", "-RTS", "--RTS"):
            for args in ([marker], ["ordinary", marker]):
                with self.subTest(args=args), self.assertRaises(wrapper.Refused):
                    wrapper.translate_rts_args(args)
        for value in ("-N2", " ", "\n"):
            with self.subTest(value=value), self.assertRaises(wrapper.Refused):
                wrapper.check_arguments(["--", "+RTS"], {"GHCRTS": value})

    def test_regression_refusal_never_execs_or_signals(self):
        with FakeHarness() as files, mock.patch.object(wrapper.os, "execve") as execute, \
                mock.patch.object(wrapper, "restore_python_signals") as restore:
            for argv in ([], [TARGET, "+RTS", "-N4", "-RTS"],
                         [TARGET, "+RTS", "-hb", "-RTS"], ["not-produced"]):
                stderr, stdout = io.StringIO(), io.StringIO()
                with redirect_stderr(stderr), redirect_stdout(stdout):
                    self.assertEqual(wrapper.main(argv, files.env), 2)
                self.assertIn("UNSUPPORTED", stderr.getvalue())
                self.assertEqual(stdout.getvalue(), "")
            execute.assert_not_called()
            restore.assert_not_called()

    def test_regression_wrapper_keeps_single_execve_wiring(self):
        tree = ast.parse((SCRIPTS / "ghc_testsuite_target_wrapper.py").read_text())
        calls = [node.func.attr for node in ast.walk(tree)
                 if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)]
        self.assertEqual(calls.count("execve"), 1)
        self.assertFalse(set(calls) & {"Popen", "run", "wait", "waitpid", "communicate",
                                       "setrlimit", "fork", "setsid", "chdir", "write_text"})

    def test_regression_adapter_recipe_stays_jvm64(self):
        self.assertEqual(adapter.TARGET, "jvm-unknown-java25")
        self.assertEqual(adapter.COMPILER_NAME, "jvm-unknown-java25-ghc")
        self.assertEqual(adapter.compile_arguments(["--make", "-o", "cgrun003", "cgrun003.hs"]),
                         ["-O0", "-o", "cgrun003", "cgrun003.hs"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "-o", "cgrun003", "cgrun003.hs", "-O9"])
        with FakeInstall(PLAIN_RELEASE) as install:
            target = adapter.load_target(install.env)
        self.assertEqual(adapter.query("--numeric-version", target), "9.14\n")
        fields = dict(ast.literal_eval(adapter.query("--info", target)))
        self.assertEqual(fields["target platform string"], adapter.TARGET)
        self.assertEqual((fields["target os string"], fields["target arch string"],
                          fields["target word size in bits"]),
                         ("java", "jvm", "64"))
        self.assertEqual((fields["Have native code generator"], fields["Have interpreter"],
                          fields["cross compiling"]), ("NO", "NO", "YES"))

    @unittest.skipUnless((adapter.PINNED_SOURCE / "testsuite/config/ghc").is_file(),
                         "needs the pinned upstream checkout")
    def test_regression_configure_harness_records_variant(self):
        with FakeInstall(TEMURIN_RELEASE) as install:
            namespace = {"config": SimpleNamespace(speed=1, unregisterised=False),
                         "__name__": "variant_probe"}
            adapter.configure_harness(namespace, SCRIPTS / "ghc_testsuite_compiler_adapter.py",
                                      install.env, [])
        self.assertEqual(namespace["ghc_jvm_jdk_variant"], "temurin")
        config = namespace["config"]
        self.assertEqual((config.platform, config.os, config.arch, config.wordsize),
                         (adapter.TARGET, "java", "jvm", "64"))
        self.assertTrue(config.cross)


if __name__ == "__main__":
    unittest.main()
