# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and copied-JAR acceptance for STM thunk restart.

The original fixture is compiled and run by pinned native GHC at both -O0 and
-O1 before the installed target command is used. The native runs are the
independent output oracle. The installed compile receives ordinary source
options only: it does not force a worker, plan, or fallback. Only its JAR is
copied to an unrelated working directory and launched twice. Exact fixture,
tool, profile, helper, argv, status, and output bindings are recorded.

Selector (requires the normal admitted controller, installed CLI, and caller
compiler profile; missing admission is a failure, never acceptance):
  python3 -B -m unittest \
    test_native_async_stm_thunk_pipeline.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk -v

The pipeline body reads its acceptance case from ``self.CASE``. The default
case below preserves the original D002 contract exactly (same fixture, hash,
expectations, commands, and limits); a maintained wrapper subclasses with
one frozen fixture/hash/expectation set (see
test_native_stm_or_else_parent_write_pipeline.py for D029). Differential
agreement (native O0 == O1 == JAR) always holds; only the static expectation
shape differs per case (full-bytes versus ok-lines).

Actual GHC, native executable, installed compile, and JVM execution remain
UNRUN until Root grants the normal resource admission.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import sys
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_async_stm_thunk",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
common = basics.common
demo, plan_mvp, jvm_sandbox = basics.demo, basics.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = basics.PINNED_GHC, basics.PINNED_GHC_SHA256
FIXTURE = ROOT / "tests/e2e/fixtures/async_stm_atomically_thunk/Main.hs"
FIXTURE_SHA256 = "ac1e954e75885458f875f2399f822b0fb1a16a0e018be517154778e097ea1edf"
EXPECTED_OUTPUT = (
    b"ok first force reached BlockedOnSTM before cancellation\n"
    b"ok worker caught the delivered ThreadKilled\n"
    b"ok first STM write was aborted\n"
    b"ok same thunk restarted and committed the transaction\n"
    b"ok later force shares without replaying the unsafe IO prefix\n"
)
COMPILE_TIMEOUT = 300


class _Case:
    """Overridable acceptance-case parameters.

    Defaults preserve the original D002 contract exactly. A subclass
    supplies one frozen fixture/hash/expectation set. When
    expected_exact is None, only the static ok lines are asserted
    exactly and the remaining program bytes are pinned purely
    differentially (native O0 == O1 == JAR).
    """

    label = "async-stm-thunk"
    fixture = FIXTURE
    fixture_sha256 = FIXTURE_SHA256
    expected_exact: bytes | None = EXPECTED_OUTPUT
    expected_ok_lines: tuple[bytes, ...] = ()
    required_markers = (
        "ThreadBlocked BlockedOnSTM",
        "worker did not reach BlockedOnSTM; test cancellation not sent",
        "throwTo worker ThreadKilled",
        "startsAfterRestart == 1",
        "startsAfterShare == 1",
    )
    jar_stem = "AsyncStmThunk"
    expected_lines = 5
    lines_noun = "five"
    # File that defines this case; bound into inputs.json and asserted
    # unchanged at the end. None means this very module.
    definition_file: Path | None = None


def _fixture(test: unittest.TestCase, case: type[_Case]) -> bytes:
    test.assertTrue(case.fixture.is_file(), f"missing maintained fixture: {case.fixture}")
    source = case.fixture.read_bytes()
    test.assertEqual(hashlib.sha256(source).hexdigest(), case.fixture_sha256,
                     "the maintained fixture changed")
    text = source.decode("utf-8")
    for required in case.required_markers:
        test.assertIn(required, text)
    return source


def _seal_env(test: unittest.TestCase, tmp: Path, home: Path) -> dict[str, str]:
    env = basics._sealed_env(test, tmp, home)
    test.assertNotIn("GHCRTS", env)
    return env


def _ok_lines(stdout: bytes) -> list:
    return [line for line in stdout.split(b"\n") if line.startswith(b"ok ")]


def _assert_runtime(test: unittest.TestCase, label: str, result,
                    case: type[_Case]) -> None:
    test.assertIsNone(result.ended, f"{label} ended abnormally: {result.ended!r}")
    test.assertEqual(result.status, 0, f"{label} status={result.status}")
    test.assertEqual(result.stderr, b"", f"{label} stderr={result.stderr!r}")
    if case.expected_exact is not None:
        test.assertEqual(result.stdout, case.expected_exact,
                         f"{label} did not produce the five exact acceptance lines")
    else:
        test.assertEqual(_ok_lines(result.stdout), list(case.expected_ok_lines),
                         f"{label} did not produce the expected {case.lines_noun} ok lines")


class NativeAsyncStmThunkPipeline(unittest.TestCase):
    CASE = _Case

    def test_async_stm_atomically_thunk(self) -> None:
        case = self.CASE
        source = _fixture(self, case)
        try:
            pro = basics._prologue(self, case.label)
        except unittest.SkipTest as exc:
            self.fail(f"acceptance prerequisites are missing; refusing skip: {exc}")

        work = {
            name: demo.fresh_work(self, case.label + "-" + name + "-")
            for name in ("native-o0", "native-o1", "installed", "copy", "run",
                         "native-o0-tmp", "native-o0-home", "native-o1-tmp",
                         "native-o1-home")
        }
        for name in ("native-o0", "native-o1", "installed"):
            main = work[name] / "Main.hs"
            main.write_bytes(source)
            self.assertEqual(main.read_bytes(), source)
        self.assertEqual(list(work["copy"].iterdir()), [])
        self.assertEqual(list(work["run"].iterdir()), [])

        native_envs = {
            level: _seal_env(self, work[f"native-{level}-tmp"],
                             work[f"native-{level}-home"])
            for level in ("o0", "o1")
        }
        installed_env = pro.env
        native_bins = {level: work[f"native-{level}"] / case.label
                       for level in ("o0", "o1")}
        jar = work["installed"] / (case.jar_stem + ".jar")
        copied = work["copy"] / (case.jar_stem + "-" + uuid.uuid4().hex + ".jar")
        commands = {
            "native_o0_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O0", "-rtsopts", "Main.hs", "-o",
                                  str(native_bins["o0"])],
            "native_o1_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O1", "-rtsopts", "Main.hs", "-o",
                                  str(native_bins["o1"])],
            "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS",
                                  "-O1", "Main.hs", "-o", str(jar)],
            "native_o0_run": [str(native_bins["o0"]), "+RTS", "-M384m", "-RTS"],
            "native_o1_run": [str(native_bins["o1"]), "+RTS", "-M384m", "-RTS"],
            "java_run_1": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4",
                           "-jar", str(copied)],
            "java_run_2": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4",
                           "-jar", str(copied)],
        }
        helpers = {
            "acceptance_test": Path(__file__),
            "installed_cli_basics": Path(basics.__file__),
            "generic_e2e_helpers": Path(common.__file__),
            "tree_helpers": Path(common.tree_helpers.__file__),
            "canonical_helper": Path(common.canonical.__file__),
            "shared_helpers": Path(common.shared.__file__),
            "demo_helper": Path(demo.__file__),
            "plan_admission_helper": Path(plan_mvp.__file__),
            "sandbox_helper": Path(jvm_sandbox.__file__),
            "procgroup_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "fixture": case.fixture,
            "compiler_profile": pro.profile,
            "pinned_native_ghc": PINNED_GHC,
            "installed_native_cli": pro.cli,
            "installed_java": pro.java,
            "installed_jdk_record": pro.jdk_record,
            "installed_jdk_release": pro.jdk_release,
            "native_o0_source": work["native-o0"] / "Main.hs",
            "native_o1_source": work["native-o1"] / "Main.hs",
            "installed_source": work["installed"] / "Main.hs",
        }
        definition_path = case.definition_file or Path(__file__)
        helpers["case_definition"] = definition_path
        bindings = {name: common._file_binding(path) for name, path in helpers.items()}
        if case.expected_exact is not None:
            expected_bytes = case.expected_exact
        else:
            expected_bytes = b"\n".join(case.expected_ok_lines) + b"\n"
        (pro.logdir / "inputs.json").write_text(json.dumps({
            "files": bindings,
            "commands": commands,
            "fixture_sha256": case.fixture_sha256,
            "expected_stdout_sha256": hashlib.sha256(expected_bytes).hexdigest(),
            "expected_lines": case.expected_lines,
            "native_optimization_levels": ["-O0", "-O1"],
            "installed_selection": "ordinary source compile; no forced worker or plan",
            "jar_copy_rule": "only the compiled jar is copied to the isolated run area",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        native_results = {}
        for level in ("o0", "o1"):
            native_work = work[f"native-{level}"]
            compiled = common._run_compiler(
                self, pro.logdir, f"native-{level}-compile",
                commands[f"native_{level}_compile"], native_work, COMPILE_TIMEOUT,
                native_envs[level], pro.profile)
            demo.retain_build(pro.logdir, f"native-{level}",
                              native_work / "Main.hs", native_bins[level])
            self.assertEqual(compiled.returncode, 0,
                             f"fresh pinned native GHC -{level.upper()} compile failed: {pro.logdir}")
            self.assertTrue(native_bins[level].is_file(), f"native -{level} executable missing")
            run_log = pro.logdir / f"native-{level}-run"
            run_log.mkdir()
            native = common._run_native_oracle(
                self, run_log, commands[f"native_{level}_run"], native_bins[level],
                work[f"native-{level}-home"])
            _assert_runtime(self, f"native -{level}", native, case)
            native_results[level] = native.stdout
        self.assertEqual(native_results["o0"], native_results["o1"],
                         "native GHC optimization levels disagree")

        installed = basics._compile(self, pro, "installed-compile",
                                     commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / "Main.hs", jar)
        self.assertEqual(installed.returncode, 0,
                         f"fresh installed target compile failed: {pro.logdir}")
        self.assertTrue(jar.is_file(), f"installed compiler did not emit the JAR: {pro.logdir}")
        self.assertFalse(copied.is_relative_to(pro.cli.parent.parent),
                         "copied JAR must be outside the installed prefix")
        shutil.copy2(jar, copied)
        jar_sha256 = hashlib.sha256(jar.read_bytes()).hexdigest()
        self.assertEqual(hashlib.sha256(copied.read_bytes()).hexdigest(), jar_sha256)
        self.assertEqual(list(work["copy"].iterdir()), [copied],
                         "the run area must contain only the copied JAR")

        jar_outputs = []
        for number in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            argv = demo.sandboxed_argv(self, pro.logdir, f"jar-run-{number}",
                                       commands[f"java_run_{number}"], work["run"],
                                       installed_env)
            result = demo.run_child(self, pro.logdir, f"jar-run-{number}",
                                    common._limited(argv), work["run"],
                                    demo.RUN_TIMEOUT, installed_env)
            self.assertEqual(result.returncode, 0,
                             f"copied JAR run {number} status={result.returncode}")
            self.assertEqual(result.stderr, b"",
                             f"copied JAR run {number} stderr={result.stderr!r}")
            if case.expected_exact is not None:
                self.assertEqual(result.stdout, case.expected_exact,
                                 f"copied JAR run {number} must produce all five exact lines")
            else:
                self.assertEqual(_ok_lines(result.stdout), list(case.expected_ok_lines),
                                 f"copied JAR run {number} must produce the expected"
                                 f" {case.lines_noun} ok lines")
            self.assertEqual(result.stdout, native_results["o0"],
                             f"copied JAR run {number} differs from native GHC")
            self.assertEqual(result.stdout, native_results["o1"],
                             f"copied JAR run {number} differs from native GHC -O1")
            jar_outputs.append(result.stdout)
            self.assertEqual(demo.snapshot_tree(pro.tmp), before_tmp,
                             f"copied JAR run {number} left owned TMPDIR residue")
            self.assertEqual(demo.snapshot_tree(pro.home), before_home,
                             f"copied JAR run {number} left owned HOME residue")
        self.assertEqual(jar_outputs[0], jar_outputs[1])
        self.assertEqual(list(work["run"].iterdir()), [],
                         "copied JAR launches must leave the unrelated cwd empty")
        self.assertEqual(hashlib.sha256(case.fixture.read_bytes()).hexdigest(), case.fixture_sha256)
        common._assert_file_bindings(self, bindings)
        self.assertEqual(list(work["copy"].iterdir()), [copied])


if __name__ == "__main__":
    unittest.main()
