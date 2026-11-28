#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: run-entry ways (normal/opt/O2) and harness variants.

Covers the ``--way`` / ``--target`` / ``--threads`` wiring across
``scripts/ghc_testsuite_run.py`` (way/target selection, jar-wrapper vs
direct-native driver channels), ``scripts/ghc_testsuite_compiler_adapter.py``
(way validation, variant selection, native-cross installed-binary probing,
probe-safe query surface), and ``scripts/ghc_testsuite_target_wrapper.py``
(jar-only route guard) for the temurin-jar, graal-jar, and
ghc-ng-*/temurin-ncg/temurin-llvm native-cross lanes:

* regression: the exact failing-first reproducer (optasm on this seam must
  refuse with opt guidance instead of falling through to a generic
  unsupported-way message); legacy pins (normal/-O0 default, unset variant
  keeps the jar-wrapper route, queries need no profile and never exec,
  LibDir/package-db queries still refuse, single execve in the wrapper);
  jar-install/JDK mismatch and native-under-wrapper miswiring refuse;
* positive (+): valid boundary corpus -- every way (normal/opt/O2, both
  argv spellings) configures with its exact default flag; every variant
  binds (jar backends with matching recorded-JDK doubles, native-cross via
  installed-binary probe only); query answers stay parseable by the upstream
  probe reader without touching checkout build outputs; threads and test
  selection forward verbatim;
* negative (-): corrupt or unknown ways, conflicting way selections,
  unknown or malformed variants, out-of-range thread counts, unexecutable
  or script-magic native compilers, refused/ambiguous/oversized probe
  output, injection variables, and malformed wrapper routes all fail closed
  deterministically with zero exec, zero hang, and zero silent misroute.
"""

from __future__ import annotations

import ast
import hashlib
import io
import json
import os
import shlex
import sys
import unittest
from contextlib import ExitStack, redirect_stderr, redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_run as runentry
import ghc_testsuite_target_wrapper as wrapper

import run_upstream_runtests as runner


def _invoke_adapter(args, env):
    """Run one adapter query with exec/signal restoration mocked out."""
    stdout, stderr = io.StringIO(), io.StringIO()
    with redirect_stdout(stdout), redirect_stderr(stderr), \
            mock.patch.object(os, "execve", side_effect=AssertionError("must not exec")) as execute, \
            mock.patch.object(adapter, "restore_python_signals") as restore:
        rc = adapter.main(args, env)
    return rc, stdout.getvalue(), stderr.getvalue(), execute, restore


class _MemoryDoubles:
    """Patch Path/os boundaries for fake installs; real FS elsewhere."""

    def __init__(self, files, executables=(), owner=None):
        self.files = dict(files)
        self.executables = set(executables)
        self.owner = owner if owner is not None else os.geteuid()
        self.stack = ExitStack()
        self.real_open, self.real_resolve = Path.open, Path.resolve
        self.real_is_file, self.real_access = Path.is_file, os.access

    def memory(self, path):
        return str(path).startswith("/__ways_memory__/")

    def opened(self, path, mode="r", *args, **kwargs):
        if not self.memory(path):
            return self.real_open(path, mode, *args, **kwargs)
        if mode != "rb":
            raise AssertionError("test doubles permit reads only")
        try:
            return io.BytesIO(self.files[str(path)])
        except KeyError as exc:
            raise FileNotFoundError(str(path)) from exc

    def __enter__(self):
        self.stack.enter_context(mock.patch.object(
            Path, "open", lambda p, *a, **k: self.opened(p, *a, **k)))
        self.stack.enter_context(mock.patch.object(
            Path, "resolve", lambda p, strict=False:
            p if self.memory(p) else self.real_resolve(p, strict=strict)))
        self.stack.enter_context(mock.patch.object(
            Path, "is_file", lambda p:
            str(p) in self.files if self.memory(p) else self.real_is_file(p)))
        self.stack.enter_context(mock.patch.object(
            os, "access", lambda p, mode:
            str(p) in self.executables if self.memory(p) else self.real_access(p, mode)))
        return self

    def __exit__(self, *args):
        return self.stack.__exit__(*args)


TEMURIN_RELEASE = ('JAVA_VERSION="25.0.2"\n'
                   'IMPLEMENTOR="Eclipse Adoptium"\n'
                   'IMPLEMENTOR_VERSION="Temurin-25.0.2+10"\n')
GRAAL_RELEASE = ('JAVA_VERSION="25.0.1"\n'
                 'IMPLEMENTOR="Oracle Corporation"\n'
                 'IMPLEMENTOR_VERSION="Oracle GraalVM 25+37.1"\n')


def _jvm_files(release):
    prefix = Path("/__ways_memory__/install")
    frontend = prefix / "libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
    frontend_bytes = b"ways-test-frontend-bytes"
    index = prefix / "share/ghc-jvm/bootlib.index.json"
    boot = {"schema": 1,
            "profile": {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft",
                        "ghc_src": str(adapter.PINNED_SOURCE),
                        "frontend_sha256": hashlib.sha256(frontend_bytes).hexdigest()},
            "docs": [{"path": "docs/Prelude.jstg.json", "sha256": "a" * 64}]}
    compiler = prefix / "bin" / adapter.COMPILER_NAME
    jdk = Path("/__ways_memory__/jdk25")
    return {
        str(compiler): b"\xcf\xfa\xed\xfe" + b"ways-test-native",
        str(frontend): frontend_bytes,
        str(index): json.dumps(boot).encode(),
        str(prefix / "libexec/ghc-jvm/jdk-home.txt"): (str(jdk) + "\n").encode(),
        str(jdk / "release"): release.encode(),
        str(jdk / "bin/java"): b"ways-test-java",
    }, prefix


def _jvm_env(prefix, variant=""):
    env = {adapter.COMPILER_ENV: str(prefix / "bin" / adapter.COMPILER_NAME),
           adapter.PROFILE_ENV: str(prefix / "compiler.sb")}
    if variant:
        env[adapter.VARIANT_ENV] = variant
    return env


def _jvm_executables(prefix):
    return {str(prefix / "bin" / adapter.COMPILER_NAME),
            "/__ways_memory__/jdk25/bin/java"}


def _jvm_doubles(release):
    files, prefix = _jvm_files(release)
    return _MemoryDoubles(files, executables=_jvm_executables(prefix)), prefix


NATIVE_INFO = [("Project version", "9.14.1"),
               ("Target platform", "aarch64-apple-darwin"),
               ("target os string", "darwin"),
               ("target arch string", "aarch64"),
               ("target word size in bits", "64"),
               ("LibDir", "/__ways_memory__/native/lib")]


def _native_procs(info_pairs=NATIVE_INFO, version=b"9.14.1\n", rc=0):
    body = ("[" + ",".join('("%s", "%s")' % kv for kv in info_pairs) + "]\n").encode()
    return [SimpleNamespace(returncode=rc, stdout=version, stderr=b""),
            SimpleNamespace(returncode=rc, stdout=body, stderr=b"")]


def _native_files(name="ghc-ng"):
    prefix = Path("/__ways_memory__/native")
    return {str(prefix / "bin" / name): b"\x7fELF\x02" + b"ways-test-native-compiler"}, prefix


def _load_native(prefix, variant, procs):
    compiler = prefix / "bin" / "ghc-ng"
    env = {adapter.COMPILER_ENV: str(compiler), adapter.VARIANT_ENV: variant}
    files, _ = _native_files()
    with _MemoryDoubles(files, executables={str(compiler)}), \
            mock.patch.object(adapter.subprocess, "run", side_effect=list(procs)) as probed:
        target = adapter.load_target(env)
    return target, probed


def _namespace():
    return {"config": SimpleNamespace(speed=1, unregisterised=False),
            "__name__": "ways_probe"}


class RunWaysRegressionTest(unittest.TestCase):
    """Regression: optasm reproducer plus legacy contract pins."""

    def test_regression_optasm_refused_with_opt_guidance(self):
        # Failing-first reproducer: the native-assembly way name must never
        # fall through to a generic message on this seam; it names opt.
        for call in (lambda: adapter.parse_way("optasm"),
                     lambda: adapter.selected_way(["--way", "optasm"]),
                     lambda: adapter.selected_way(["--way=optasm"]),
                     lambda: adapter.common_flags({}, {}, "optasm")):
            with self.subTest(call=call), self.assertRaises(adapter.AdapterError) as ctx:
                call()
        self.assertIn("--way=opt", str(ctx.exception))
        doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
        with doubles:
            namespace = _namespace()
            with self.assertRaises(adapter.AdapterError) as ctx:
                adapter.configure_harness(namespace, SCRIPTS / "ghc_testsuite_compiler_adapter.py",
                                          _jvm_env(prefix, "temurin-jar"), ["--way", "optasm"])
        self.assertIn("--way=opt", str(ctx.exception))

    def test_regression_legacy_defaults_and_route_unchanged(self):
        # Legacy pins: unset variant keeps the exact JVM jar-wrapper recipe.
        self.assertEqual(adapter.select_variant({}), "")
        self.assertTrue(adapter.needs_target_wrapper_for_variant(""))
        self.assertEqual(adapter.selected_way([]), "normal")
        self.assertEqual(runentry.parser().parse_args(["--work-root", "/w"]).way, "normal")
        parsed = runentry.parser().parse_args(["--work-root", "/w"])
        self.assertEqual((parsed.target, parsed.threads), ("temurin-jar", 1))
        self.assertEqual(runentry.validate_threads(1), 1)
        self.assertEqual(runentry.wrapper_channel_argv(False, Path("/py"), Path("/wrap")), [])
        doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
        with doubles:
            target = adapter.load_target(_jvm_env(prefix))
        self.assertIsInstance(target, adapter.InstalledTarget)
        self.assertEqual((target.harness_variant, target.backend), ("", "jar"))

    def test_regression_queries_need_no_profile_and_never_exec(self):
        # Query surface pin: no profile, no exec, no checkout subprocess.
        doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
        query_env = {adapter.COMPILER_ENV: str(prefix / "bin" / adapter.COMPILER_NAME)}
        with doubles, \
                mock.patch.object(adapter.subprocess, "run",
                                  side_effect=AssertionError("queries must not probe")):
            for option in ("--numeric-version", "--version", "--info"):
                rc, out, err, execute, restore = _invoke_adapter([option], query_env)
                self.assertEqual((rc, err), (0, ""))
                execute.assert_not_called()
                restore.assert_not_called()
            self.assertEqual(_invoke_adapter(["--numeric-version"], query_env)[1], "9.14\n")
            version = _invoke_adapter(["--version"], query_env)[1]
            self.assertIn("initial normal/O0 recipe", version)
            fields = dict(ast.literal_eval(_invoke_adapter(["--info"], query_env)[1]))
            self.assertEqual(fields["target platform string"], adapter.TARGET)
            self.assertNotIn("LibDir", fields)
            self.assertNotIn("Global Package DB", fields)
            self.assertNotIn("Host platform", fields)
            # The upstream probe reader parses our pairs shape losslessly.
            self.assertEqual(runner._parse_info(_invoke_adapter(["--info"], query_env)[1]),
                             {key: fields[key] for key in fields})
            rc, out, err, execute, _ = _invoke_adapter(["--print-libdir"], query_env)
            self.assertEqual((rc, out), (2, ""))
            self.assertIn("no host package/libdir fallback", err)
            execute.assert_not_called()

    def test_regression_wrapper_keeps_single_execve_wiring(self):
        tree = ast.parse((SCRIPTS / "ghc_testsuite_target_wrapper.py").read_text())
        calls = [node.func.attr for node in ast.walk(tree)
                 if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)]
        self.assertEqual(calls.count("execve"), 1)
        self.assertFalse(set(calls) & {"Popen", "run", "wait", "waitpid", "communicate",
                                       "setrlimit", "fork", "setsid", "chdir", "write_text", "system"})

    def test_regression_jar_jdk_mismatch_refused(self):
        # A temurin-jar selection over a Graal install (and vice versa) must
        # refuse: the recorded JDK alone backs the run, so a cross-wired
        # selection can never silently execute under the wrong runtime.
        for release, variant in ((GRAAL_RELEASE, "temurin-jar"),
                                 (TEMURIN_RELEASE, "graal-jar")):
            with self.subTest(variant=variant):
                doubles, prefix = _jvm_doubles(release)
                with doubles, self.assertRaises(adapter.AdapterError):
                    adapter.load_target(_jvm_env(prefix, variant))

    def test_regression_native_variant_refused_under_wrapper(self):
        # Miswiring pin: native-cross test binaries must never be launched
        # as java -jar; the wrapper fails closed before touching IO.
        for variant in sorted(adapter.NATIVE_BACKEND_VARIANTS):
            env = {wrapper.VARIANT_ENV: variant}
            with self.subTest(variant=variant), \
                    self.assertRaises(wrapper.Refused) as ctx:
                wrapper.check_variant_route(env)
            self.assertIn("directly", str(ctx.exception))
            with mock.patch.object(wrapper.os, "execve") as execute:
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(wrapper.main(["./prog"], env), 2)
            execute.assert_not_called()

    def test_regression_module_sets_agree_across_seam(self):
        # The wrapper mirrors the adapter variant sets without importing it
        # (launcher stays dependency-free); drift between them refuses here.
        self.assertEqual(set(wrapper.NATIVE_BACKEND_VARIANTS),
                         set(adapter.NATIVE_BACKEND_VARIANTS))
        self.assertEqual(set(runentry.TARGET_CHOICES), set(adapter.HARNESS_VARIANTS))
        self.assertEqual(set(runentry.WAY_CHOICES), set(adapter.HARNESS_WAYS))
        self.assertEqual(adapter.HARNESS_WAYS, {"normal": "-O0", "opt": "-O1", "O2": "-O2"})


@unittest.skipUnless((adapter.PINNED_SOURCE / "testsuite/config/ghc").is_file(),
                     "needs the pinned upstream checkout")
class RunWaysPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary corpus across all ways and variants."""

    ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"

    def test_positive_all_ways_configure_with_exact_default_flag(self):
        # Every supported way on both argv spellings selects its exact
        # default flag first, keeps the way on all three way lists, and
        # records the way for matrix attribution.
        for way, flag in (("normal", "-O0"), ("opt", "-O1"), ("O2", "-O2")):
            for argv in (["--way", way], ["--way=" + way], [] if way == "normal" else ["--way", way]):
                doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
                with self.subTest(way=way, argv=argv), doubles:
                    namespace = _namespace()
                    adapter.configure_harness(namespace, self.ADAPTER_PATH,
                                              _jvm_env(prefix, "temurin-jar"), argv)
                config = namespace["config"]
                self.assertEqual((config.compile_ways, config.run_ways, config.cmdline_ways),
                                 ([way], [way], [way]))
                self.assertEqual(namespace["ghc_jvm_way"], way)
                self.assertEqual(namespace["ghc_jvm_harness_variant"], "temurin-jar")
                self.assertEqual(namespace["ghc_jvm_backend"], "jar")
                self.assertTrue(namespace["config"].cross)
                self.assertEqual(config.compiler_always_flags[0], flag)
                self.assertEqual(config.platform, adapter.TARGET)

    def test_positive_all_variants_bind_with_wrapper_routing(self):
        # Valid installs bind per variant: jar backends carry the recorded
        # JDK facts and need the wrapper; native-cross lanes carry probed
        # facts and run direct.
        cases = (("temurin-jar", TEMURIN_RELEASE, True, "jar"),
                 ("graal-jar", GRAAL_RELEASE, True, "jar"))
        for variant, release, needs_wrapper, backend in cases:
            doubles, prefix = _jvm_doubles(release)
            with self.subTest(variant=variant), doubles:
                target = adapter.load_target(_jvm_env(prefix, variant))
            self.assertIsInstance(target, adapter.InstalledTarget)
            self.assertEqual((target.harness_variant, target.backend),
                             (variant, backend))
            self.assertEqual(adapter.needs_target_wrapper_for_variant(variant), needs_wrapper)
            fields = dict(ast.literal_eval(adapter.query("--info", target)))
            self.assertEqual(fields["Harness variant"], variant)
        for variant, backend in (("ghc-ng-ncg", "ncg"), ("ghc-ng-llvm", "llvm"),
                                 ("temurin-ncg", "ncg"), ("temurin-llvm", "llvm")):
            files, prefix = _native_files()
            with self.subTest(variant=variant):
                target, _ = _load_native(prefix, variant, _native_procs())
            self.assertIsInstance(target, adapter.NativeTarget)
            self.assertEqual((target.harness_variant, target.backend,
                              target.platform, target.wordsize),
                             (variant, backend, "aarch64-apple-darwin", "64"))
            self.assertFalse(adapter.needs_target_wrapper_for_variant(variant))
            fields = dict(ast.literal_eval(adapter.query("--info", target)))
            self.assertEqual((fields["Target platform"], fields["LibDir"]),
                             ("aarch64-apple-darwin", "/__ways_memory__/native/lib"))
            self.assertEqual(runner._parse_info(adapter.query("--info", target))["Target platform"],
                             "aarch64-apple-darwin")

    def test_positive_native_queries_and_libdir_answer_from_probe(self):
        files, prefix = _native_files()
        with _MemoryDoubles(files, executables={str(prefix / "bin" / "ghc-ng")}), \
                mock.patch.object(adapter.subprocess, "run",
                                  side_effect=_native_procs() * 6):
            env = {adapter.COMPILER_ENV: str(prefix / "bin" / "ghc-ng"),
                   adapter.VARIANT_ENV: "ghc-ng-llvm"}
            target = adapter.load_target(env)
            for option, needle in (("--numeric-version", "9.14.1\n"),
                                   ("--version", "native-cross"),
                                   ("--info", "ghc-ng-llvm")):
                rc, out, err, execute, restore = _invoke_adapter([option], env)
                self.assertEqual((rc, err), (0, ""))
                self.assertIn(needle, out)
                execute.assert_not_called()
                restore.assert_not_called()
            rc, out, err, execute, _ = _invoke_adapter(["--print-libdir"], env)
            self.assertEqual((rc, err, out), (0, "", "/__ways_memory__/native/lib\n"))
            execute.assert_not_called()
        self.assertEqual(target.ghc_version, "9.14.1")

    def test_positive_native_probe_uses_bounded_argv_only(self):
        # The native-cross probe runs only the caller-bound binary with a
        # bounded argv, a minimal environment, no shell, and a timeout; it
        # never consults checkout build outputs.
        files, prefix = _native_files()
        with _MemoryDoubles(files, executables={str(prefix / "bin" / "ghc-ng")}), \
                mock.patch.object(adapter.subprocess, "run",
                                  side_effect=_native_procs()) as probed:
            adapter.load_target({adapter.COMPILER_ENV: str(prefix / "bin" / "ghc-ng"),
                                 adapter.VARIANT_ENV: "temurin-ncg"})
        self.assertEqual(probed.call_count, 2)
        for call in probed.call_args_list:
            argv, kwargs = call.args[0], call.kwargs
            self.assertEqual(argv[0], str(prefix / "bin" / "ghc-ng"))
            self.assertNotIn("shell", kwargs)
            self.assertNotIn("cwd", kwargs)
            self.assertEqual(kwargs.get("timeout"), adapter.PROBE_TIMEOUT_SECONDS)
            self.assertFalse(kwargs.get("check", True))
            self.assertEqual(set(kwargs.get("env", {})), {"PATH"})
        self.assertEqual(probed.call_args_list[0].args[0][1], "--numeric-version")
        self.assertEqual(probed.call_args_list[1].args[0][1], "--info")

    def test_positive_wrapper_route_is_way_agnostic_for_jar(self):
        # The launcher needs no run-time switch per way: compile-time
        # optimization is already baked into the JAR, so every way shares
        # the jar-wrapper route on jar backends.
        for variant in ("", "temurin-jar", "graal-jar"):
            with self.subTest(variant=variant or "legacy"):
                wrapper.check_variant_route({wrapper.VARIANT_ENV: variant} if variant else {})

    def test_positive_threads_only_and_channels_forward_verbatim(self):
        for count in (1, 2, 8):
            self.assertEqual(runentry.validate_threads(count), count)
        parsed = runentry.parser().parse_args(
            ["--work-root", "/w", "--way", "O2", "--target", "graal-jar",
             "--threads", "4", "--only", "T1", "--only", "T2"])
        self.assertEqual((parsed.way, parsed.target, parsed.threads, parsed.only),
                         ("O2", "graal-jar", 4, ["T1", "T2"]))
        fragment = runentry.wrapper_channel_argv(True, Path("/py"), Path("/wrap.py"))
        command = shlex.join(["/py", "-B", "/wrap.py"])
        self.assertEqual(fragment, ["--target-wrapper", command,
                                    "--config", "target_wrapper=" + command])
        self.assertEqual(fragment[1], command)
        self.assertEqual(fragment[3], "target_wrapper=" + command)


class RunWaysNegativeTest(unittest.TestCase):
    """Negative (-): malformed, adversarial, and misrouted inputs refuse."""

    def test_negative_unknown_and_missing_ways_refuse(self):
        for raw in ("O3", "-O1", "", "NORMAL", "normal ", "--way", None, ["-O0"], b"normal"):
            with self.subTest(raw=raw), self.assertRaises(adapter.AdapterError):
                adapter.parse_way(raw)
        for argv in (["--way"], ["--way", "normal", "--way", "O2"],
                     ["--way=normal", "--way=O2"], ["--way", "bogus"]):
            with self.subTest(argv=argv), self.assertRaises(adapter.AdapterError):
                adapter.selected_way(argv)
        doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
        with doubles:
            with self.assertRaises(adapter.AdapterError):
                adapter.configure_harness(_namespace(), SCRIPTS / "ghc_testsuite_compiler_adapter.py",
                                          _jvm_env(prefix), ["--way", "O3"])
            with self.assertRaises(adapter.AdapterError):
                adapter.common_flags({"ghc_compiler_always_flags": "-O2"}, {}, "O3")

    def test_negative_unknown_variant_malformed_threads_and_cli_refuse(self):
        for raw in ("bogus-variant", "jvm-temurin25", "temurin", "-", "../evil", 7, ["temurin-jar"]):
            with self.subTest(raw=raw), self.assertRaises(adapter.AdapterError):
                adapter.select_variant({adapter.VARIANT_ENV: raw})
        for raw in (0, 9, -1, "4", 4.0, True, None, [1]):
            with self.subTest(raw=raw), self.assertRaises(runentry.Refused):
                runentry.validate_threads(raw)
        base = ["--work-root", "/w"]
        for extra in (["--way", "optasm"], ["--way", "O3"],
                      ["--target", "bogus-variant"], ["--target", "stock"]):
            with self.subTest(extra=extra), self.assertRaises(SystemExit):
                with redirect_stderr(io.StringIO()):
                    runentry.parser().parse_args(base + extra)

    def test_negative_native_binding_and_probe_failures_refuse(self):
        prefix = Path("/__ways_memory__/native")
        compiler = prefix / "bin" / "ghc-ng"
        good = {str(compiler): b"\x7fELF\x02" + b"native"}
        env = {adapter.COMPILER_ENV: str(compiler), adapter.VARIANT_ENV: "ghc-ng-ncg"}

        def attempt(files, procs, environ=env, executables=(str(compiler),)):
            with _MemoryDoubles(files, executables=set(executables)), \
                    mock.patch.object(adapter.subprocess, "run", side_effect=list(procs)):
                adapter.load_target(environ)

        # Relative compiler path, script magic, and missing executable refuse
        # before any probe runs.
        with self.assertRaises(adapter.AdapterError):
            attempt(good, _native_procs(), {**env, adapter.COMPILER_ENV: "bin/ghc-ng"})
        with self.assertRaises(adapter.AdapterError):
            attempt({str(compiler): b"#!/bin/sh\nexec ghc\n"}, _native_procs())
        with self.assertRaises(adapter.AdapterError):
            attempt(good, _native_procs(), executables=())
        # Corrupt probe surface: nonzero status, wrong version, missing or
        # adversarial info keys, bad word size, and oversized output refuse.
        bad_versions = [SimpleNamespace(returncode=1, stdout=b"9.14.1\n", stderr=b""),
                        SimpleNamespace(returncode=0, stdout=b"", stderr=b"")]
        for procs in (bad_versions,
                      [SimpleNamespace(returncode=0, stdout=b"9.12.2\n", stderr=b""),
                       SimpleNamespace(returncode=0, stdout=b"[]\n", stderr=b"")]):
            with self.subTest(procs="rc/version"), self.assertRaises(adapter.AdapterError):
                attempt(good, procs)
        for pairs in ([("Target platform", "aarch64-apple-darwin")],
                      [pair for pair in NATIVE_INFO if pair[0] != "LibDir"],
                      [pair for pair in NATIVE_INFO if pair[0] != "Target platform"] +
                      [("Target platform", "")],
                      [(k, v) for k, v in NATIVE_INFO if k != "target word size in bits"] +
                      [("target word size in bits", "128")]):
            with self.subTest(pairs="keys"), self.assertRaises(adapter.AdapterError):
                attempt(good, _native_procs(info_pairs=pairs))
        with self.assertRaises(adapter.AdapterError):
            attempt(good, _native_procs(version=b"9.14.1\n" + b"x" * (adapter.MAX_PROBE_BYTES + 1)))

    def test_negative_injection_variables_never_reach_child_env(self):
        sensitive = {"OPENAI_API_KEY": "s3cret", "NPM_TOKEN": "tok",
                     "CARGO_REGISTRIES_PRIVATE_TOKEN": "tok",
                     "JAVA_TOOL_OPTIONS": "-evil", "JDK_JAVA_OPTIONS": "-evil",
                     "_JAVA_OPTIONS": "-evil", "CLASSPATH": "evil",
                     "LD_PRELOAD": "evil", "DYLD_INSERT_LIBRARIES": "evil",
                     "GHCRTS": "-evil", "NIX_CONFIG": "evil"}
        doubles, prefix = _jvm_doubles(TEMURIN_RELEASE)
        with doubles:
            jvm = adapter.load_target(_jvm_env(prefix, "temurin-jar"))
        native, _ = _load_native(Path("/__ways_memory__/native"), "ghc-ng-ncg",
                                 _native_procs())
        env = {"BENIGN_KEEP": "kept", "HOME": "/owned/home",
               adapter.COMPILER_ENV: "c", adapter.PROFILE_ENV: "p",
               adapter.VARIANT_ENV: "temurin-jar", **sensitive}
        for target in (jvm, native):
            clean = adapter.compiler_environment(env, target)
            self.assertEqual({k: v for k, v in clean.items() if k in env},
                             {"BENIGN_KEEP": "kept", "HOME": "/owned/home"})
            self.assertEqual(env["BENIGN_KEEP"], "kept")
        home_key = "GHC_" + "JVM_HOME"
        self.assertNotIn(home_key, adapter.compiler_environment(env, native))
        self.assertIn(home_key, adapter.compiler_environment(env, jvm))
        # The wrapper deliberately preserves the GHCRTS semantic channel (it
        # is refused downstream by check_arguments, never executed); every
        # other injection carrier is stripped.
        kept = wrapper.child_environment({"BENIGN_KEEP": "kept", **sensitive})
        self.assertEqual(kept, {"BENIGN_KEEP": "kept", "GHCRTS": "-evil"})
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments([], {"GHCRTS": "-evil"})

    def test_negative_malformed_variant_routes_refuse_without_exec(self):
        for variant in ("../evil", "-jar", "jar\x00x", "/abs/path"):
            with self.subTest(variant=variant), \
                    self.assertRaises(wrapper.Refused):
                wrapper.check_variant_route({wrapper.VARIANT_ENV: variant})
        with mock.patch.object(wrapper.os, "execve") as execute:
            env = {wrapper.COMPILER_ENV: "/__ways_memory__/install/bin/" + wrapper.COMPILER_NAME,
                   wrapper.PROFILE_ENV: "/owned/runtime.sb",
                   wrapper.VARIANT_ENV: "ghc-ng-llvm"}
            with redirect_stderr(io.StringIO()):
                self.assertEqual(wrapper.main(["./prog"], env), 2)
            execute.assert_not_called()


if __name__ == "__main__":
    unittest.main()

