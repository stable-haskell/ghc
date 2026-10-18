#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native CLI -v0 acceptance using the original Hello source and oracle.

Pure selector (no children/writes):
  python3 -B tests/e2e/test_native_cli_verbosity.py PureVerbosity -v
Actual opt-in, under the existing admitted outer resource controller:
  GHC_JVM_NATIVE_CLI_VERBOSITY=1 GHC_JVM_NATIVE_PLAN_LEASED=1 \
    GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_native_cli_verbosity.py NativeCliVerbosity.test_auto_timed_quiet NativeCliVerbosity.test_invalid_flags -v
Each auto mode has its own selector: test_auto_default, test_auto_quiet,
test_auto_timed_default and test_auto_timed_quiet. Corresponding test_prune_*
selectors additionally require
GHC_JVM_NATIVE_CLI_VERBOSITY_PRUNE=1 and an install qualified for --prune:
  ... python3 -B tests/e2e/test_native_cli_verbosity.py NativeCliVerbosity.test_prune_timed_quiet -v
NativeCliVerbosity.test_invalid_flags checks parser refusals without a build.

Each mode selector builds the unchanged Hello fixture with fresh pinned GHC
-O1 once, then compiles one fresh copy through the selected installed native
command. The original four modes remain default, -v0, --timings and
-v0 --timings. Every produced JAR is copied alone
and launched twice. Raw stdout/stderr/status are asserted, never filtered.
Timing END is an observation of return, not evidence of successful compilation.
Syntax failures retain complete diagnostics; deterministic identity/argument
refusals additionally compare default/quiet diagnostics byte-for-byte.

Source dependency: native CLI verbosity c4e86ea40a65607744a03b379c4f9375a2ccc0a1.
All actual GHC/native/JVM/sandbox execution is UNRUN under the resource HOLD.
Lease/env markers are prerequisites, not resource admission. Existing helpers
own process-group/sandbox/asset cleanup; compile children receive CPU60 and
native RTS384MiB, Java receives the established 1GiB/four-processor caps.
Every compiler/refusal child enters the caller-bound compiler profile once;
the trusted controller stays outside it. Root must bind this profile's bytes,
allowed owned paths and complete tool closure in the actual admission.
procgroup's 16MiB stream cap is an integrity check, not a hard memory bound;
the outer controller must enforce whole-tree CPU/RSS/process/log/wall limits.
Completion capture cannot establish when individual progress lines flushed.
Flushed harness messages report actual child boundaries on controller stdout;
they neither alter captured child streams nor replace the outer no-output cap.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import unittest
import uuid
import zipfile
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree = _load("tree_helpers_for_cli_verbosity", ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
shared = tree.shared
demo, plan_mvp, jvm_sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
_limited, _binding, _assert_bindings = shared._limited, shared._file_binding, shared._assert_file_bindings
PINNED_GHC, PINNED_GHC_SHA256 = shared.PINNED_GHC, shared.PINNED_GHC_SHA256
FIXTURE = demo.FIXTURES / "hello/Main.hs"
ENABLED = "GHC_JVM_NATIVE_CLI_VERBOSITY"
PRUNE_ENABLED = "GHC_JVM_NATIVE_CLI_VERBOSITY_PRUNE"
PROFILE_ENV = "GHC_JVM_TEST_COMPILER_PROFILE"
COMPILE_TIMEOUT = 300
MODES = (("default", False, False), ("quiet", True, False),
         ("timed-default", False, True), ("timed-quiet", True, True))
INVALID_FLAGS = ("-v", "-v1", "-v2", "-v00", "-v0=0", "--verbosity", "--verbosity=0")
PHASES = frozenset(("schema-binding", "source-digest", "jdk-probe", "resource-digests",
                    "frontend", "native-full-validation", "native-sibling-validation",
                    "jstg-publication", "jvm-emission", "jvm-re-emission", "archive-binding",
                    "assembly", "pruning", "publication"))


def _compile_argv(cli, output, *, quiet=False, timings=False, prune=False):
    return [str(cli), "+RTS", "-M384m", "-RTS", "-O1",
            *(["--prune"] if prune else []), *(["-v0"] if quiet else []),
            *(["--timings"] if timings else []), "Main.hs", "-o", str(output)]


def _compiler_profile(test):
    value = os.environ.get(PROFILE_ENV, "")
    test.assertTrue(value and Path(value).is_absolute()
                    and not any(c in value for c in "\0\r\n"),
                    "absolute caller-bound compiler profile required")
    profile = Path(value).resolve(strict=True)
    test.assertTrue(profile.is_file(), "compiler profile must be a file")
    return profile


def _progress(message):
    print("[native-cli-verbosity] " + message, flush=True)


def _run_compiler(test, log, label, argv, cwd, timeout, env, profile):
    # The CPU shell execs this one sandbox; the trusted controller remains out.
    command = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *argv]
    _progress(label + ": starting compiler child")
    result = demo.run_child(test, log, label, _limited(command), cwd, timeout, env)
    _progress(label + ": compiler child returned")
    return result


def _timing_phases(test, stderr, *, prune):
    """Validate all bytes, ordered BEGIN/END pairs and independent durations."""
    test.assertTrue(stderr.endswith(b"\n"), "timings must end in LF")
    stack, phases, previous = [], [], -1
    for line in stderr[:-1].decode("utf-8", errors="strict").split("\n"):
        begin = re.fullmatch(r"timing: BEGIN ([a-z-]+) monotonic_ns=([0-9]+)", line)
        end = re.fullmatch(r"timing: END ([a-z-]+) monotonic_ns=([0-9]+) elapsed_ns=([0-9]+) outcome=(returned|exception)", line)
        test.assertTrue(begin or end, "unexpected timing stderr/diagnostic bytes")
        match = begin or end
        phase, now = match[1], int(match[2])
        test.assertIn(phase, PHASES)
        test.assertLessEqual(now, 2**64 - 1)
        test.assertGreaterEqual(now, previous)
        previous = now
        if begin:
            stack.append((phase, now))
            phases.append(phase)
        else:
            test.assertTrue(stack, "timing END without BEGIN")
            opened, start = stack.pop()
            test.assertEqual(phase, opened)
            test.assertEqual(int(end[3]), now - start)
            test.assertEqual(end[4], "returned")
    test.assertEqual(stack, [], "incomplete timing interval")
    test.assertTrue(phases and phases[0] == "schema-binding")
    test.assertTrue({"jdk-probe", "resource-digests", "frontend", "native-full-validation",
                     "assembly", "publication"}.issubset(phases))
    if prune:
        test.assertIn("pruning", phases)
    return phases


def _compile_result(test, result, *, quiet, timings, prune, output):
    # Timers never substitute for the process result or a freshly created JAR.
    test.assertEqual(result.returncode, 0, "installed compilation failed")
    expected = b"" if quiet else f"Compiling Main.hs\nLinking {Path(output).name}\n".encode()
    test.assertEqual(result.stdout, expected, "routine stdout changed or was not suppressed")
    if timings:
        _timing_phases(test, result.stderr, prune=prune)
    else:
        test.assertEqual(result.stderr, b"", "unexpected compiler diagnostics")


def _need_install(test, *, prune=False):
    if os.environ.get(ENABLED) != "1":
        test.skipTest(f"NOT ACCEPTANCE: {ENABLED}=1 and an admitted leased batch required")
    if prune and os.environ.get(PRUNE_ENABLED) != "1":
        test.skipTest(f"NOT ACCEPTANCE: {PRUNE_ENABLED}=1 requires qualified prune setup")
    test.assertEqual(sys.platform, "darwin", "this acceptance uses the declared Darwin sandbox profile")
    chosen = plan_mvp.need_leased(test)
    explicit = os.environ.get("GHC_JVM_DEMO_CMD", "")
    test.assertTrue(explicit and Path(explicit).is_absolute(), "select an absolute installed native CLI")
    cli = Path(chosen).resolve(strict=True)
    test.assertEqual(cli, Path(explicit).resolve(strict=True))
    test.assertEqual((cli.parent.name, cli.name), ("bin", "jvm-unknown-java25-ghc"))
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    prefix = cli.parent.parent
    lib = prefix / "libexec/ghc-jvm"
    paths = {"cli": cli, "compiler_profile": _compiler_profile(test),
             "boot_index": prefix / "share/ghc-jvm/bootlib.index.json",
             "jdk_record": lib / "jdk-home.txt", "frontend_tools": lib / "frontend-tools-path.txt",
             "schema": lib / "schemas/jstg-v2.schema.json", "frontend": lib / "frontend/bin/ghc-jvm-frontend",
             "compiler_jar": lib / "jvm/ghc-jvm-compiler.jar", "rts_jar": lib / "jvm/ghc-jvm-rts.jar",
             "provider": lib / "deps/bcprov-jdk18on-1.83.jar", "native_manifest": lib / "native/native.json"}
    for name, record in (("supervisor", "supervisor-path.txt"), ("sha256sum", "sha256sum-path.txt")):
        path = lib / record
        value = path.read_text(encoding="utf-8").strip()
        test.assertTrue(value and Path(value).is_absolute() and not any(c in value for c in "\0\r\n"))
        paths[name + "_record"], paths[name] = path, Path(value)
        test.assertTrue(Path(value).is_file() and os.access(value, os.X_OK))
    home = paths["jdk_record"].read_text(encoding="utf-8").strip()
    test.assertTrue(home and Path(home).is_absolute() and not any(c in home for c in "\0\r\n"))
    jdk = Path(home).resolve(strict=True)
    java = jdk / "bin/java"
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    test.assertRegex((jdk / "release").read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    paths.update(java=java, jdk_release=jdk / "release")
    return cli, prefix, jdk, paths


def _bindings(paths):
    return {name: _binding(path) for name, path in paths.items()}


def _clean(test, tmp, before):
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(tmp) - before), [], "owned scratch leaked")


def _copied_runs(test, log, label, jar, java, native_stdout, env, tmp, home, prefix):
    copy_dir = demo.fresh_work(test, "verbosity-copy-")
    copied = copy_dir / f"verbosity-{uuid.uuid4().hex}.jar"
    test.assertFalse(copied.is_relative_to(prefix))
    shutil.copy2(jar, copied)
    expected = _binding(jar)["sha256"]
    test.assertEqual(_binding(copied)["sha256"], expected)
    test.assertEqual(list(copy_dir.iterdir()), [copied], "copy only the actual produced JAR")
    with zipfile.ZipFile(copied) as archive:
        names = archive.namelist()
        test.assertEqual(len(names), len(set(names)))
        test.assertTrue(shared._same_typed_json(tree._json(archive.read(tree.ENTRY_PATH)), tree.EXPECTED_ENTRY))
        test.assertIn(b"Main-Class: ghcjvm.rts.JarMain\r\n", archive.read("META-INF/MANIFEST.MF"))
    _progress(label + ": starting copied JAR launch pair")
    shared._check_process_probe(test, copied.name, copy_dir, env)
    for number in (1, 2):
        before, home_before = demo.snapshot_tree(tmp), demo.snapshot_tree(home)
        declared = [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
        # Select the JDK from this install's bound record, with no ambient
        # fallback or extra, uncapped java.home probe. Reuse the maintained
        # deny-default profile rules and owned HOME/TMPDIR/process helpers.
        profile = log / f"{label}-jar-{number}.sb"
        profile.write_text(jvm_sandbox.profile(work=tmp.resolve(), executable=java.resolve(),
            readable=[copied.resolve()], jdk=java.parent.parent.resolve(), literals=(copy_dir.resolve(),)))
        sandboxed = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *declared]
        _progress(f"{label}: starting copied JAR launch {number}")
        result = demo.run_child(test, log, f"{label}-jar-{number}", _limited(sandboxed),
                                copy_dir, demo.RUN_TIMEOUT, env)
        _progress(f"{label}: copied JAR launch {number} returned")
        test.assertEqual((result.returncode, result.stdout, result.stderr), (0, native_stdout, b""))
        test.assertEqual(result.stdout, demo.HELLO_OUT)
        _clean(test, tmp, before)
        test.assertEqual(demo.snapshot_tree(home) - home_before, set())
        ok, owned = demo.pgrep_marker(copied.name)
        test.assertTrue(ok, f"owned process census unavailable: {owned}")
        test.assertEqual(owned, [])
        test.assertEqual(_binding(copied)["sha256"], expected)
        test.assertEqual(_binding(jar)["sha256"], expected)
        test.assertEqual(list(copy_dir.iterdir()), [copied])
    _progress(label + ": copied JAR pair checks complete")


def _run_route(test, *, prune, modes):
    test.assertEqual(len(modes), 1, "select exactly one original mode per acceptance case")
    test.assertIn(modes[0], MODES, "only the original frozen modes are selectable")
    # Require the original fixture even before selectors/lease; never synthesize a replacement.
    source = FIXTURE.read_bytes()
    test.assertEqual(source, demo.HELLO_SRC.encode())
    cli, prefix, jdk, paths = _need_install(test, prune=prune)
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_binding(PINNED_GHC)["sha256"], PINNED_GHC_SHA256)
    log = demo.case_log(test)
    native_dir = demo.fresh_work(test, "verbosity-native-")
    tmp, home = demo.fresh_work(test, "verbosity-tmp-"), demo.fresh_work(test, "verbosity-home-")
    env = demo.clean_env(tmpdir=tmp, homedir=home)
    test.assertNotIn("GHCRTS", env)
    (native_dir / "Main.hs").write_bytes(source)
    paths.update(fixture=FIXTURE, native_ghc=PINNED_GHC, native_source=native_dir / "Main.hs",
                 test=Path(__file__), tree_helper=Path(tree.__file__), shared_helper=Path(shared.__file__),
                 demo_helper=Path(demo.__file__), lease_helper=Path(plan_mvp.__file__),
                 sandbox_helper=ROOT / "scripts/jvm_sandbox.py", procgroup_helper=ROOT / "scripts/procgroup.py",
                 env_helper=ROOT / "scripts/agent_env.py")
    for name in ("otool", "pgrep", "bash"):
        tool = shutil.which(name)
        test.assertIsNotNone(tool, f"declared existing helper tool missing: {name}")
        paths[name] = Path(tool)
    paths.update(cpu_shell=Path("/bin/sh"), control_sleep=Path("/bin/sleep"),
                 sandbox_exec=Path(jvm_sandbox.SANDBOX_EXEC))
    bindings = _bindings(paths)
    native_bin = native_dir / "hello-native"
    native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    built = _run_compiler(test, log, "native-build", native_argv, native_dir, COMPILE_TIMEOUT, env,
                          paths["compiler_profile"])
    demo.retain_build(log, "native", native_dir / "Main.hs", native_bin)
    test.assertEqual(built.returncode, 0)
    test.assertTrue(native_bin.is_file())
    bindings["native_binary"] = _binding(native_bin)
    native_command = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    _progress("native-oracle: starting native guest")
    native = jvm_sandbox.launch(native_command, readable=jvm_sandbox.native_inputs(native_bin),
        jdk=None, timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(home)})
    _progress("native-oracle: native guest returned")
    demo.write_run_log(log, "native-run", argv=native_command, cwd=native_dir,
                       returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    test.assertIsNone(native.ended)
    test.assertEqual((native.status, native.stdout, native.stderr), (0, demo.HELLO_OUT, b""))
    commands = {"native_compile": native_argv, "native_run": native_command}
    record = {"route": "prune" if prune else "auto", "modes": [m[0] for m in modes],
              "planned_copied_jar_launches": 2 * len(modes), "verified_copied_jar_launches": 0,
              "files": bindings, "commands": commands, "fresh_native_sha256": _binding(native_bin)["sha256"],
              "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60,
              "lease_marker": os.environ.get(plan_mvp.LEASE_VAR), "runtime_qualification": "attempt in progress"}
    record_path = log / "verbosity-inputs.json"
    def save():
        record_path.write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
    save()
    for label, quiet, timings in modes:
        work = demo.fresh_work(test, "verbosity-" + label + "-")
        test.assertFalse(work.is_relative_to(prefix))
        demo.install_fixture(test, FIXTURE, work / "Main.hs", demo.HELLO_SRC)
        jar = work / "program.jar"
        test.assertFalse(jar.exists())
        commands[label] = _compile_argv(cli, jar, quiet=quiet, timings=timings, prune=prune)
        bindings[label + "_source"] = _binding(work / "Main.hs")
        save()
        before = demo.snapshot_tree(tmp)
        compiled = _run_compiler(test, log, label + "-compile", commands[label], work, COMPILE_TIMEOUT, env,
                                 paths["compiler_profile"])
        demo.retain_build(log, label, work / "Main.hs", jar)
        _compile_result(test, compiled, quiet=quiet, timings=timings, prune=prune, output=jar)
        test.assertTrue(jar.is_file(), "fresh successful compile must publish the requested JAR")
        _clean(test, tmp, before)
        record[label + "_jar"] = _binding(jar)
        save()
        _copied_runs(test, log, label, jar, jdk / "bin/java", native.stdout, env, tmp, home, prefix)
        _assert_bindings(test, bindings)
        record["verified_copied_jar_launches"] += 2
        save()

    # Frontend syntax failure: unchanged original reproducer, complete diagnostics
    # retained. Random stage paths can occur in these bytes, so never normalize
    # them or assert an invented deterministic full diagnostic golden.
    bad = demo.fresh_work(test, "verbosity-bad-")
    (bad / "Main.hs").write_text(demo.BAD_SRC, encoding="utf-8")
    bindings["bad_source"] = _binding(bad / "Main.hs")
    failures = []
    for quiet in (False, True):
        label = "failure-quiet" if quiet else "failure-default"
        before = demo.snapshot_tree(tmp)
        commands[label] = _compile_argv(cli, bad / "failed.jar", quiet=quiet, prune=prune)
        save()
        result = _run_compiler(test, log, label, commands[label], bad, COMPILE_TIMEOUT, env,
                               paths["compiler_profile"])
        test.assertEqual(result.returncode, 1)
        test.assertEqual(result.stdout, b"" if quiet else b"Compiling Main.hs\n")
        test.assertIn(b"source-to-jar refused: frontend failed:", result.stderr)
        test.assertIn(b"--- stderr ---", result.stderr)
        test.assertIn(b"Main.hs", result.stderr)
        test.assertEqual(demo.snapshot_tree(bad), {"Main.hs"})
        _clean(test, tmp, before)
        failures.append(result.returncode)
    test.assertEqual(failures, [1, 1])
    _progress("syntax-failure: both mode checks complete")

    # A deterministic preflight refusal must keep the original source and exact
    # diagnostic bytes. It does not need a frontend compile to prove parity.
    identity = demo.fresh_work(test, "verbosity-identity-")
    demo.install_fixture(test, FIXTURE, identity / "Main.hs", demo.HELLO_SRC)
    bindings["identity_source"] = _binding(identity / "Main.hs")
    refused = []
    for quiet in (False, True):
        before = demo.snapshot_tree(tmp)
        label = "identity-" + str(quiet)
        commands[label] = _compile_argv(cli, identity / "Main.hs", quiet=quiet, prune=prune)
        save()
        result = _run_compiler(test, log, label, commands[label], identity, COMPILE_TIMEOUT, env,
                               paths["compiler_profile"])
        test.assertEqual((result.returncode, result.stdout), (1, b""))
        test.assertIn(b"output is the source file", result.stderr)
        test.assertEqual((identity / "Main.hs").read_bytes(), source)
        test.assertEqual(demo.snapshot_tree(identity), {"Main.hs"})
        _clean(test, tmp, before)
        refused.append(result.stderr)
    test.assertEqual(refused[0], refused[1])
    _assert_bindings(test, bindings)
    _progress("source-identity refusal: both mode checks complete")
    record["runtime_qualification"] = ("passed selected route, modes=" + ",".join(record["modes"])
        + ", " + str(record["verified_copied_jar_launches"]) + " verified copied launches; failure checks complete")
    save()


class NativeCliVerbosity(unittest.TestCase):
    def test_auto_default(self):
        _run_route(self, prune=False, modes=(MODES[0],))

    def test_auto_quiet(self):
        _run_route(self, prune=False, modes=(MODES[1],))

    def test_auto_timed_default(self):
        _run_route(self, prune=False, modes=(MODES[2],))

    def test_auto_timed_quiet(self):
        _run_route(self, prune=False, modes=(MODES[3],))

    def test_prune_default(self):
        _run_route(self, prune=True, modes=(MODES[0],))

    def test_prune_quiet(self):
        _run_route(self, prune=True, modes=(MODES[1],))

    def test_prune_timed_default(self):
        _run_route(self, prune=True, modes=(MODES[2],))

    def test_prune_timed_quiet(self):
        _run_route(self, prune=True, modes=(MODES[3],))

    def test_invalid_flags(self):
        cli, _prefix, _jdk, paths = _need_install(self)
        log = demo.case_log(self)
        work = demo.fresh_work(self, "verbosity-parser-")
        tmp, home = demo.fresh_work(self, "verbosity-parser-tmp-"), demo.fresh_work(self, "verbosity-parser-home-")
        demo.install_fixture(self, FIXTURE, work / "Main.hs", demo.HELLO_SRC)
        env, bindings = demo.clean_env(tmpdir=tmp, homedir=home), _bindings(paths)
        _progress("parser: starting invalid-flag and missing-source checks")
        for flag in INVALID_FLAGS:
            pair = []
            for quiet in (False, True):
                argv = [str(cli), *(["-v0"] if quiet else []), flag, "Main.hs", "-o", "refused.jar"]
                result = _run_compiler(self, log, "invalid-" + str(INVALID_FLAGS.index(flag)) + "-" + str(quiet),
                                       argv, work, 30, env, paths["compiler_profile"])
                self.assertEqual((result.returncode, result.stdout), (2, b""))
                self.assertIn(("unknown or incomplete flag: " + flag).encode(), result.stderr)
                self.assertFalse((work / "refused.jar").exists())
                pair.append(result.stderr)
            self.assertEqual(*pair)
        missing = []
        for quiet in (False, True):
            result = _run_compiler(self, log, "missing-source-" + str(quiet),
                [str(cli), *(["-v0"] if quiet else [])], work, 30, env, paths["compiler_profile"])
            self.assertEqual((result.returncode, result.stdout), (2, b""))
            self.assertIn(b"missing source file", result.stderr)
            missing.append(result.stderr)
        self.assertEqual(*missing)
        self.assertEqual(demo.snapshot_tree(work), {"Main.hs"})
        self.assertEqual(demo.snapshot_tree(tmp), set())
        _assert_bindings(self, bindings)
        _progress("parser: invalid-flag and missing-source checks complete")


class PureVerbosity(unittest.TestCase):
    def test_original_fixture_and_oracle_are_reused(self):
        self.assertEqual(FIXTURE.read_bytes(), demo.HELLO_SRC.encode())
        self.assertEqual(len(demo.HELLO_OUT), 11)

    def test_each_explicit_selector_dispatches_only_its_original_mode(self):
        rows = (("default", ("default", False, False)), ("quiet", ("quiet", True, False)),
                ("timed_default", ("timed-default", False, True)),
                ("timed_quiet", ("timed-quiet", True, True)))
        names = []
        for route, prune in (("auto", False), ("prune", True)):
            for suffix, mode in rows:
                name = "test_" + route + "_" + suffix
                names.append(name)
                case = NativeCliVerbosity(name)
                with self.subTest(selector=name), mock.patch.object(sys.modules[__name__], "_run_route") as run:
                    getattr(case, name)()
                    run.assert_called_once_with(case, prune=prune, modes=(mode,))
        self.assertEqual(sorted(unittest.defaultTestLoader.getTestCaseNames(NativeCliVerbosity)),
                         sorted(names + ["test_invalid_flags"]))

    def test_aggregate_or_invented_selection_refuses_before_fixture_io(self):
        for modes in ((), MODES, (("invented", False, False),), (("default", True, True),)):
            with self.subTest(modes=modes), mock.patch.object(Path, "read_bytes") as read:
                with self.assertRaises(AssertionError):
                    _run_route(self, prune=False, modes=modes)
                read.assert_not_called()

    def test_compiler_profile_required_and_resolved(self):
        for value in ("", "relative.sb", "/owned/bad\n.sb", "/owned/bad\r.sb", "/owned/bad\0.sb"):
            with self.subTest(value=value), mock.patch.object(os, "environ", {PROFILE_ENV: value}), \
                    mock.patch.object(Path, "resolve") as resolve:
                with self.assertRaises(AssertionError):
                    _compiler_profile(self)
                resolve.assert_not_called()
        canonical = Path("/owned/canonical/compiler.sb")
        with mock.patch.dict(os.environ, {PROFILE_ENV: "/owned/compiler.sb"}, clear=True), \
                mock.patch.object(Path, "resolve", return_value=canonical) as resolve, \
                mock.patch.object(Path, "is_file", return_value=True):
            self.assertEqual(_compiler_profile(self), canonical)
            resolve.assert_called_once_with(strict=True)
        with mock.patch.dict(os.environ, {PROFILE_ENV: "/owned/compiler.sb"}, clear=True), \
                mock.patch.object(Path, "resolve", return_value=canonical), \
                mock.patch.object(Path, "is_file", return_value=False), self.assertRaises(AssertionError):
            _compiler_profile(self)

    def test_compiler_boundary_preserves_commands_caps_and_result(self):
        commands = [[str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", "/owned/native"],
                    ["/installed/cli"], ["/installed/cli", "-v0"]]
        commands += [_compile_argv("/installed/cli", "/owned/program.jar", quiet=q, timings=t, prune=p)
                     for p in (False, True) for _, q, t in MODES]
        commands += [["/installed/cli", *(["-v0"] if q else []), flag, "Main.hs", "-o", "refused.jar"]
                     for q in (False, True) for flag in INVALID_FLAGS]
        env, profile, cwd, log = {"TMPDIR": "/owned/tmp"}, Path("/owned/compiler.sb"), Path("/owned/work"), Path("/owned/log")
        sentinel = object()
        for command in commands:
            original = list(command)
            events = []
            with self.subTest(command=command), \
                    mock.patch.object(demo, "run_child", side_effect=lambda *args: events.append("child") or sentinel) as child, \
                    mock.patch.object(sys.modules[__name__], "_progress", side_effect=events.append):
                self.assertIs(_run_compiler(self, log, "compile", command, cwd, 37, env, profile), sentinel)
                self.assertEqual(events, ["compile: starting compiler child", "child", "compile: compiler child returned"])
                child.assert_called_once()
                test, actual_log, label, argv, actual_cwd, timeout, actual_env = child.call_args.args
                self.assertIs(test, self)
                self.assertEqual((actual_log, label, actual_cwd, timeout), (log, "compile", cwd, 37))
                self.assertIs(actual_env, env)
                self.assertEqual(child.call_args.kwargs, {})
                self.assertEqual(argv[:5], ["/bin/sh", "-c", 'ulimit -t "$1" || exit 125; shift; exec "$@"',
                                           "sized-int-predicate-cpu-limit", "60"])
                self.assertEqual(argv[5:], [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *original])
                self.assertEqual(argv.count(jvm_sandbox.SANDBOX_EXEC), 1)
                self.assertEqual(command, original)

    def test_progress_is_flushed_without_inventing_child_completion(self):
        with mock.patch("builtins.print") as output:
            _progress("native-build: starting compiler child")
            output.assert_called_once_with("[native-cli-verbosity] native-build: starting compiler child", flush=True)
        with mock.patch.object(demo, "run_child", side_effect=RuntimeError("child failed to return")), \
                mock.patch.object(sys.modules[__name__], "_progress") as progress:
            with self.assertRaisesRegex(RuntimeError, "child failed to return"):
                _run_compiler(self, Path("/log"), "compile", ["/compiler"], Path("/work"), 37, {}, Path("/compiler.sb"))
            progress.assert_called_once_with("compile: starting compiler child")

    def test_all_compiler_sites_use_the_sandbox_boundary(self):
        # A direct run_child call around /bin/sh bypasses its Java-only SB rule.
        # Keep native compilation, success, syntax, identity and parser refusals
        # behind the tested boundary; only copied guest JARs own another one.
        functions = [node for node in ast.walk(ast.parse(Path(__file__).read_text()))
                     if isinstance(node, ast.FunctionDef)]
        direct, compiler = {}, {}
        for function in functions:
            calls = [node for node in ast.walk(function) if isinstance(node, ast.Call)]
            sites = [node.lineno for node in calls if isinstance(node.func, ast.Attribute)
                     and isinstance(node.func.value, ast.Name) and node.func.value.id == "demo"
                     and node.func.attr == "run_child"]
            if sites:
                direct[function.name] = len(sites)
            sites = [node for node in calls if isinstance(node.func, ast.Name) and node.func.id == "_run_compiler"]
            if function.name in ("_run_route", "test_invalid_flags"):
                compiler[function.name] = len(sites)
        self.assertEqual(direct, {"_run_compiler": 1, "_copied_runs": 1})
        self.assertEqual(compiler, {"_run_route": 4, "test_invalid_flags": 2})

    def test_command_matrix_preserves_explicit_flags_and_output(self):
        self.assertEqual(len(MODES), 4)
        self.assertEqual({(quiet, timing) for _, quiet, timing in MODES}, {(False, False), (True, False), (False, True), (True, True)})
        for prune in (False, True):
            for _, quiet, timing in MODES:
                argv = _compile_argv("/native/cli", "/owned/program.jar", quiet=quiet, timings=timing, prune=prune)
                self.assertEqual(argv[:6], ["/native/cli", "+RTS", "-M384m", "-RTS", "-O1", *( ["--prune"] if prune else ["-v0"] if quiet else ["--timings"] if timing else ["Main.hs"])])
                self.assertEqual(argv.count("-v0"), int(quiet))
                self.assertEqual(argv.count("--timings"), int(timing))
                self.assertEqual(argv.count("--prune"), int(prune))
                self.assertEqual(argv[-3:], ["Main.hs", "-o", "/owned/program.jar"])

    @staticmethod
    def timing(prune=False):
        phases = ["schema-binding", "jdk-probe", "resource-digests", "frontend",
                  "native-full-validation", "assembly", *(["pruning"] if prune else []), "publication"]
        return "".join(f"timing: BEGIN {p} monotonic_ns={n * 10}\n"
                       f"timing: END {p} monotonic_ns={n * 10 + 3} elapsed_ns=3 outcome=returned\n"
                       for n, p in enumerate(phases)).encode()

    def test_raw_stdout_and_independent_timing_positive_matrix(self):
        for prune in (False, True):
            for _, quiet, timed in MODES:
                stdout = b"" if quiet else b"Compiling Main.hs\nLinking program.jar\n"
                result = subprocess.CompletedProcess([], 0, stdout, self.timing(prune) if timed else b"")
                _compile_result(self, result, quiet=quiet, timings=timed, prune=prune, output="program.jar")

    def test_diagnostics_and_progress_are_never_filtered(self):
        for stdout, stderr, quiet, timed in ((b"Compiling Main.hs\n", b"", True, False),
                (b"", b"", False, False), (b"", b"a real diagnostic\n", True, False),
                (b"", self.timing() + b"fatal diagnostic\n", True, True)):
            with self.subTest(stdout=stdout, stderr=stderr[-40:]), self.assertRaises(AssertionError):
                _compile_result(self, subprocess.CompletedProcess([], 0, stdout, stderr), quiet=quiet,
                                timings=timed, prune=False, output="program.jar")

    def test_returned_end_never_makes_failed_compile_pass(self):
        with self.assertRaises(AssertionError):
            _compile_result(self, subprocess.CompletedProcess([], 1, b"", self.timing()),
                            quiet=True, timings=True, prune=False, output="program.jar")

    def test_timing_pair_duration_lane_and_boundary_mutants(self):
        good = self.timing()
        mutants = (good.replace(b"elapsed_ns=3", b"elapsed_ns=2", 1),
                   good.replace(b"outcome=returned", b"outcome=exception", 1),
                   good.replace(b"schema-binding", b"invented-phase", 1),
                   good.replace(b"monotonic_ns=0", b"monotonic_ns=18446744073709551616", 1),
                   good.split(b"\n", 1)[1], good[:-1], b"", good.replace(b"elapsed_ns=3", b"elapsed_ns=3.0", 1))
        for value in mutants:
            with self.subTest(value=value[:80]), self.assertRaises(AssertionError):
                _timing_phases(self, value, prune=False)
        with self.assertRaises(AssertionError):
            _timing_phases(self, good, prune=True)

    def test_timing_line_separators_are_not_normalized(self):
        good = self.timing()
        _timing_phases(self, good, prune=False)
        for separator in (b"\r\n", b"\r", b"\v", b"\f", b"\x1c", b"\x1d", b"\x1e",
                          "\x85".encode(), "\u2028".encode(), "\u2029".encode()):
            # Retain final LF so it cannot be the sole reason for refusal.
            changed = good[:-1].replace(b"\n", separator) + b"\n"
            with self.subTest(separator=separator), self.assertRaises(AssertionError):
                _timing_phases(self, changed, prune=False)

    def test_word64_timing_boundary_independently(self):
        def shifted(offset):
            return re.sub(rb"monotonic_ns=([0-9]+)",
                          lambda match: b"monotonic_ns=" + str(int(match[1]) + offset).encode(),
                          self.timing())
        maximum = 2**64 - 1
        last = max(int(value) for value in re.findall(rb"monotonic_ns=([0-9]+)", self.timing()))
        # All events stay ordered and every duration remains three: only
        # the Word64 bound distinguishes the overflowing final observation.
        _timing_phases(self, shifted(maximum - last), prune=False)
        with self.assertRaises(AssertionError):
            _timing_phases(self, shifted(maximum - last + 1), prune=False)

    def test_unselected_runtime_cannot_launch_or_write(self):
        with mock.patch.dict(os.environ, {}, clear=True), mock.patch.object(plan_mvp, "need_leased", side_effect=AssertionError("lease queried")), \
                mock.patch.object(demo, "run_child", side_effect=AssertionError("child launched")):
            with self.assertRaises(unittest.SkipTest):
                _need_install(self)
            with self.assertRaises(unittest.SkipTest):
                _need_install(self, prune=True)


if __name__ == "__main__":
    unittest.main()
