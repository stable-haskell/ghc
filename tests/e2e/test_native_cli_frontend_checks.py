#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Three exact pinned-GHC lint options through the existing public native CLI.

Pure selector (no children/writes):
  python3 -B tests/e2e/test_native_cli_frontend_checks.py PureFrontendChecks -v
Actual selector, ONLY under the existing admitted outer resource controller:
  GHC_JVM_NATIVE_CLI_FRONTEND_CHECKS=1 GHC_JVM_NATIVE_PLAN_LEASED=1 \
    GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_native_cli_frontend_checks.py NativeCliFrontendChecks.test_auto -v
test_prune additionally requires GHC_JVM_NATIVE_CLI_FRONTEND_CHECKS_PRUNE=1
and a prefix qualified for pruning. Each selector is ONE unchanged Hello
source: fresh pinned native GHC -O0 oracle, fresh installed CLI with all three
options, and only its copied JAR launched twice. No worker/plan claim is made.

The separate compiled parser/pipelineRequest check binds exact ordered frontend
argv. This acceptance observes the public option/result path; it does not
pretend successful Hello detects deliberately corrupted Core/STG/Cmm. Cmm lint
checks GHC's oracle-native Cmm, not JVM lowering. No --jstg-only switch is used.

Compiler children receive the caller-bound compiler profile exactly once;
native and JVM guests use existing deny-default sandbox helpers separately.
Profile existence and lease markers are prerequisites, NOT admission proof.
Root must bind the whole install/tool closure and allowed owned test paths,
enforce full-tree CPU/RSS/process/log/wall/network limits, and record cleanup.
Local per-child bounds retain CPU60, native RTS384MiB and Java1GiB/four cores.
All actual compiler/native/JVM acceptance is UNRUN under resource HOLD.
"""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import shutil
from types import SimpleNamespace
import sys
import unittest
import uuid
import zipfile

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree = _load("tree_helpers_for_cli_frontend_checks", ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
shared = tree.shared
demo, plan_mvp, sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
FIXTURE = demo.FIXTURES / "hello/Main.hs"
FLAGS = ("-dcore-lint", "-dstg-lint", "-dcmm-lint")
ENABLED = "GHC_JVM_NATIVE_CLI_FRONTEND_CHECKS"
PRUNE_ENABLED = ENABLED + "_PRUNE"
PROFILE_ENV = "GHC_JVM_TEST_COMPILER_PROFILE"
COMPILE_TIMEOUT = 300


def _compile_argv(cli, jar, *, prune=False, checks=FLAGS):
    return [str(cli), "+RTS", "-M384m", "-RTS", "-O0", *checks,
            *(["--prune"] if prune else []), "Main.hs", "-o", str(jar)]


def _compiler_child(profile, command):
    # The outer trusted controller stays outside SB; upstream compiler stages
    # inherit this one sandbox. This function builds argv, not another runner.
    return [sandbox.SANDBOX_EXEC, "-f", str(profile), *command]


def _compiled(test, result, jar):
    test.assertEqual(result.returncode, 0, "fresh installed compilation failed")
    test.assertEqual(result.stdout, f"Compiling Main.hs\nLinking {Path(jar).name}\n".encode())
    test.assertEqual(result.stderr, b"", "unexpected compiler diagnostics")


def _syntax_refused(test, result):
    test.assertEqual(result.returncode, 1)
    test.assertEqual(result.stdout, b"Compiling Main.hs\n")
    test.assertIn(b"source-to-jar refused: frontend failed:", result.stderr)
    test.assertIn(b"--- stderr ---", result.stderr)
    test.assertIn(b"Main.hs", result.stderr)


def _setup(test, prune):
    if os.environ.get(ENABLED) != "1":
        test.skipTest(f"NOT ACCEPTANCE: {ENABLED}=1 and actual outer admission required")
    if prune and os.environ.get(PRUNE_ENABLED) != "1":
        test.skipTest(f"NOT ACCEPTANCE: {PRUNE_ENABLED}=1 and qualified prune prefix required")
    chosen = plan_mvp.need_leased(test)
    explicit = os.environ.get("GHC_JVM_DEMO_CMD", "")
    test.assertTrue(explicit and Path(explicit).is_absolute(), "select an absolute installed native CLI")
    cli = Path(explicit).resolve(strict=True)
    test.assertEqual(cli, Path(chosen).resolve(strict=True))
    test.assertEqual((cli.parent.name, cli.name), ("bin", "jvm-unknown-java25-ghc"))
    test.assertTrue(os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    profile_text = os.environ.get(PROFILE_ENV, "")
    test.assertTrue(profile_text and Path(profile_text).is_absolute(), "caller-bound compiler profile required")
    profile = Path(profile_text).resolve(strict=True)
    test.assertTrue(profile.is_file())
    prefix = cli.parent.parent
    lib = prefix / "libexec/ghc-jvm"
    paths = {"cli": cli, "compiler_profile": profile, "fixture": FIXTURE,
             "boot_index": prefix / "share/ghc-jvm/bootlib.index.json",
             "schema": lib / "schemas/jstg-v2.schema.json", "jdk_record": lib / "jdk-home.txt",
             "frontend_tools": lib / "frontend-tools-path.txt", "frontend": lib / "frontend/bin/ghc-jvm-frontend",
             "compiler_jar": lib / "jvm/ghc-jvm-compiler.jar", "rts_jar": lib / "jvm/ghc-jvm-rts.jar",
             "provider": lib / "deps/bcprov-jdk18on-1.83.jar", "native_manifest": lib / "native/native.json"}
    for name, record in (("supervisor", "supervisor-path.txt"), ("sha256sum", "sha256sum-path.txt")):
        value = (lib / record).read_text(encoding="utf-8").strip()
        test.assertTrue(value and Path(value).is_absolute() and not any(c in value for c in "\0\r\n"))
        test.assertTrue(Path(value).is_file() and os.access(value, os.X_OK))
        paths[name], paths[name + "_record"] = Path(value), lib / record
    home = paths["jdk_record"].read_text(encoding="utf-8").strip()
    test.assertTrue(home and Path(home).is_absolute() and not any(c in home for c in "\0\r\n"))
    jdk = Path(home).resolve(strict=True)
    test.assertRegex((jdk / "release").read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    test.assertTrue((jdk / "bin/java").is_file() and os.access(jdk / "bin/java", os.X_OK))
    paths.update(java=jdk / "bin/java", jdk_release=jdk / "release", native_ghc=shared.PINNED_GHC,
                 sandbox_exec=Path(sandbox.SANDBOX_EXEC), cpu_shell=Path("/bin/sh"), sleep=Path("/bin/sleep"),
                 test=Path(__file__), tree_helper=Path(tree.__file__), shared_helper=Path(shared.__file__),
                 demo_helper=Path(demo.__file__), lease_helper=Path(plan_mvp.__file__),
                 sandbox_helper=ROOT / "scripts/jvm_sandbox.py", procgroup_helper=ROOT / "scripts/procgroup.py",
                 env_helper=ROOT / "scripts/agent_env.py")
    test.assertEqual(shared._file_binding(shared.PINNED_GHC)["sha256"], shared.PINNED_GHC_SHA256)
    for name in ("otool", "pgrep", "bash"):
        tool = shutil.which(name)
        test.assertIsNotNone(tool, f"existing helper tool unavailable: {name}")
        paths[name] = Path(tool)
    return cli, prefix, jdk, profile, paths


def _clean(test, tmp, before):
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(tmp) - before), [], "owned scratch leaked")


def _run(test, prune):
    source = FIXTURE.read_bytes()
    test.assertEqual(source, demo.HELLO_SRC.encode())
    cli, prefix, jdk, profile, paths = _setup(test, prune)
    log = demo.case_log(test)
    native_work = demo.fresh_work(test, "frontend-checks-native-")
    work = demo.fresh_work(test, "frontend-checks-cli-")
    tmp, home = demo.fresh_work(test, "frontend-checks-tmp-"), demo.fresh_work(test, "frontend-checks-home-")
    env = demo.clean_env(tmpdir=tmp, homedir=home)
    test.assertNotIn("GHCRTS", env)
    for directory in (native_work, work):
        demo.install_fixture(test, FIXTURE, directory / "Main.hs", demo.HELLO_SRC)
    paths.update(native_source=native_work / "Main.hs", cli_source=work / "Main.hs")
    bindings = {name: shared._file_binding(path) for name, path in paths.items()}
    commands = {}
    record = {"route": "prune" if prune else "auto", "selected_sources": 1,
              "checks": list(FLAGS), "files": bindings, "commands": commands,
              "scope": "public options and independent Hello result; not JVM Cmm validation",
              "lease_marker": os.environ.get(plan_mvp.LEASE_VAR), "status": "in progress"}
    def save():
        (log / "frontend-checks-inputs.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
    save()
    binary = native_work / "hello-native"
    commands["native_build"] = _compiler_child(profile, [str(shared.PINNED_GHC), "+RTS", "-M384m", "-RTS",
        "-O0", "-rtsopts", "Main.hs", "-o", str(binary)])
    save()
    built = demo.run_child(test, log, "native-build", shared._limited(commands["native_build"]), native_work, COMPILE_TIMEOUT, env)
    demo.retain_build(log, "native", native_work / "Main.hs", binary)
    test.assertEqual(built.returncode, 0)
    bindings["native_binary"] = shared._file_binding(binary)
    commands["native_run"] = [str(binary), "+RTS", "-M384m", "-RTS"]
    save()
    native = sandbox.launch(commands["native_run"], readable=sandbox.native_inputs(binary), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(home)})
    demo.write_run_log(log, "native-run", argv=commands["native_run"], cwd=native_work,
        returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    test.assertIsNone(native.ended)
    test.assertEqual((native.status, native.stdout, native.stderr), (0, demo.HELLO_OUT, b""))
    jar = work / "program.jar"
    commands["installed_build"] = _compiler_child(profile, _compile_argv(cli, jar, prune=prune))
    save()
    before = demo.snapshot_tree(tmp)
    compiled = demo.run_child(test, log, "installed-build", shared._limited(commands["installed_build"]), work, COMPILE_TIMEOUT, env)
    demo.retain_build(log, "installed", work / "Main.hs", jar)
    _compiled(test, compiled, jar)
    test.assertTrue(jar.is_file())
    test.assertEqual(demo.snapshot_tree(work), {"Main.hs", "program.jar"})
    _clean(test, tmp, before)
    bindings["produced_jar"] = shared._file_binding(jar)
    copy_dir = demo.fresh_work(test, "frontend-checks-copy-")
    copied = copy_dir / f"lint-{uuid.uuid4().hex}.jar"
    test.assertFalse(copy_dir.is_relative_to(prefix))
    shutil.copy2(jar, copied)
    test.assertEqual(list(copy_dir.iterdir()), [copied])
    test.assertEqual(shared._file_binding(copied)["sha256"], bindings["produced_jar"]["sha256"])
    bindings["copied_jar"] = shared._file_binding(copied)
    with zipfile.ZipFile(copied) as archive:
        test.assertEqual(len(archive.namelist()), len(set(archive.namelist())))
        test.assertTrue(shared._same_typed_json(tree._json(archive.read(tree.ENTRY_PATH)), tree.EXPECTED_ENTRY))
        test.assertIn(b"Main-Class: ghcjvm.rts.JarMain\r\n", archive.read("META-INF/MANIFEST.MF"))
    shared._check_process_probe(test, copied.name, copy_dir, env)
    for number in (1, 2):
        before, home_before = demo.snapshot_tree(tmp), demo.snapshot_tree(home)
        guest_profile = log / f"jar-{number}.sb"
        guest_profile.write_text(sandbox.profile(work=tmp.resolve(), executable=(jdk / "bin/java").resolve(),
            readable=[copied.resolve()], jdk=jdk, literals=(copy_dir.resolve(),)))
        command = [sandbox.SANDBOX_EXEC, "-f", str(guest_profile), str(jdk / "bin/java"),
                   "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
        commands[f"jar_{number}"] = command
        save()
        ran = demo.run_child(test, log, f"jar-{number}", shared._limited(command), copy_dir, demo.RUN_TIMEOUT, env)
        test.assertEqual((ran.returncode, ran.stdout, ran.stderr), (0, native.stdout, b""))
        _clean(test, tmp, before)
        test.assertEqual(demo.snapshot_tree(home) - home_before, set())
        ok, owned = demo.pgrep_marker(copied.name)
        test.assertTrue(ok, f"owned process query unavailable: {owned}")
        test.assertEqual(owned, [])
        shared._assert_file_bindings(test, bindings)
    # Existing syntax-error fixture is independent. Preserve its raw diagnostics,
    # without normalizing random stage paths or inventing a lint-failure golden.
    bad = demo.fresh_work(test, "frontend-checks-bad-")
    (bad / "Main.hs").write_text(demo.BAD_SRC, encoding="utf-8")
    bindings["bad_source"] = shared._file_binding(bad / "Main.hs")
    commands["syntax_failure"] = _compiler_child(profile, _compile_argv(cli, bad / "failed.jar", prune=prune))
    save()
    before = demo.snapshot_tree(tmp)
    failed = demo.run_child(test, log, "syntax-failure", shared._limited(commands["syntax_failure"]), bad, COMPILE_TIMEOUT, env)
    _syntax_refused(test, failed)
    test.assertEqual(demo.snapshot_tree(bad), {"Main.hs"})
    _clean(test, tmp, before)
    shared._assert_file_bindings(test, bindings)
    record["status"] = "passed selected route, native oracle, copied JAR twice, syntax refusal"
    save()


class NativeCliFrontendChecks(unittest.TestCase):
    def test_auto(self):
        _run(self, False)

    def test_prune(self):
        _run(self, True)


class PureFrontendChecks(unittest.TestCase):
    def test_original_source_and_oracle(self):
        self.assertEqual(FIXTURE.read_bytes(), demo.HELLO_SRC.encode())
        self.assertEqual(len(demo.HELLO_OUT), 11)

    def test_exact_public_commands(self):
        for prune in (False, True):
            argv = _compile_argv("/owned/cli", "/owned/extensionless", prune=prune)
            self.assertEqual(argv[:8], ["/owned/cli", "+RTS", "-M384m", "-RTS", "-O0", *FLAGS])
            self.assertEqual(argv[-3:], ["Main.hs", "-o", "/owned/extensionless"])
            self.assertEqual(argv.count("--prune"), int(prune))
            self.assertNotIn("--jstg-only", argv)

    def test_repeats_and_order_not_normalized(self):
        flags = ("-dstg-lint", "-dcore-lint", "-dstg-lint")
        self.assertEqual(_compile_argv("/cli", "/out", checks=flags)[5:8], list(flags))

    def test_compiler_sandbox_exactly_once(self):
        command = _compiler_child("/owned/compiler.sb", _compile_argv("/cli", "/out"))
        self.assertEqual(command[:4], [sandbox.SANDBOX_EXEC, "-f", "/owned/compiler.sb", "/cli"])
        self.assertEqual(command.count(sandbox.SANDBOX_EXEC), 1)

    def test_success_requires_complete_exact_observation(self):
        good = SimpleNamespace(returncode=0, stdout=b"Compiling Main.hs\nLinking program.jar\n", stderr=b"")
        _compiled(self, good, "/owned/program.jar")
        for mutated in (dict(returncode=1), dict(stdout=b""), dict(stdout=good.stdout + b"ignored\n"), dict(stderr=b"diagnostic")):
            with self.assertRaises(AssertionError):
                _compiled(self, SimpleNamespace(**(vars(good) | mutated)), "/owned/program.jar")

    def test_failure_keeps_raw_diagnostic_requirement(self):
        good = SimpleNamespace(returncode=1, stdout=b"Compiling Main.hs\n",
            stderr=b"source-to-jar refused: frontend failed: ProcExit 1\n--- stderr ---\nMain.hs: parse error\n")
        _syntax_refused(self, good)
        for mutated in (dict(returncode=0), dict(stdout=b""), dict(stderr=b""), dict(stderr=b"generic failure")):
            with self.assertRaises(AssertionError):
                _syntax_refused(self, SimpleNamespace(**(vars(good) | mutated)))


if __name__ == "__main__":
    unittest.main()
