# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Historical optional whole-CLI denial fixture.

The operator's 2026-10-30 practical acceptance decision supersedes this
extra-denial requirement for Goal 0029. Retain its original assertions and
platform failures as historical evidence; do not rerun it as a completion gate.
See goals/0029-minimal-jdk-haskell-backend.md, current acceptance decision.

Fresh installed-CLI build with recorded Python execution and reads denied.

Select under the existing admitted compiler controller with:
  python3 -B -m unittest -v test_native_no_python_pipeline.NativeNoPythonPipeline.test_fresh_source_without_python

The trusted Python test harness stays outside the compiler sandbox. Acceptance
requires the returned compiler launcher to apply the caller-bound profile plus
exact denies for the interpreter, its recorded Nix runtime/library closure,
installed validator modules, and installed Python helpers. The shared native
CLI runner restores direct argv for the leased CLI (used by the basics legs),
so this leg invokes the recorded restricted launcher directly over the same
bounded run_child path — no change to that runner, no new sandbox — and the
witness below refuses any direct or wrong-profile launcher with
"profile not applied". A counterfactual invocation of the recorded
interpreter must also be denied by the derived profile before the compiler
runs. This covers the normal fresh-source path only; metadata pruning and the
optional --prune route are outside this test (staged in the prune-transport
lane), as is boot/Java validation (staged in the boot-validator lanes).
Native-only copies may bind GHC_JVM_NATIVE_ONLY_FIXTURE: its exact inventory
authenticates absent legacy assets while the retained receipt still supplies
Python provenance. The fixture is rechecked after the test, including failure.
Actual no-Python qualification is owed to the admitted heavy window.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
import subprocess
import sys
import unittest
from unittest import mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASICS_SPEC = importlib.util.spec_from_file_location(
    "native_cli_basics_for_no_python", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert BASICS_SPEC is not None and BASICS_SPEC.loader is not None
basics = importlib.util.module_from_spec(BASICS_SPEC)
sys.modules[BASICS_SPEC.name] = basics
BASICS_SPEC.loader.exec_module(basics)
common, demo, jvm_sandbox = basics.common, basics.demo, basics.common.jvm_sandbox
ASSETS_SPEC = importlib.util.spec_from_file_location(
    "native_only_assets_for_no_python", ROOT / "tests/e2e/test_native_without_python_assets.py")
assert ASSETS_SPEC is not None and ASSETS_SPEC.loader is not None
assets = importlib.util.module_from_spec(ASSETS_SPEC)
sys.modules[ASSETS_SPEC.name] = assets
ASSETS_SPEC.loader.exec_module(assets)

SOURCE = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "No Python in compiler child"\n'
)
EXPECTED = b"No Python in compiler child\n"


class PythonBindings:
    def __init__(self, prefix: Path, receipt: Path, interpreter: Path,
                 deny_rules: list[str], files: dict[str, Path], roots: tuple[Path, ...],
                 helpers: tuple[Path, ...], executables: tuple[Path, ...]):
        self.prefix = prefix
        self.receipt = receipt
        self.interpreter = interpreter
        self.deny_rules = deny_rules
        self.files = files
        self.roots = roots
        self.helpers = helpers
        self.executables = executables


def _safe_literal(path: Path) -> str:
    text = str(path)
    if not path.is_absolute() or any(ch in text for ch in '"\\\n\r\0'):
        raise AssertionError(f"unsafe absolute sandbox path: {text!r}")
    return text


def _store_root(path: Path) -> Path:
    resolved = path.resolve(strict=True)
    store = Path("/nix/store")
    if not resolved.is_relative_to(store):
        raise AssertionError(f"recorded Python dependency is outside /nix/store: {resolved}")
    relative = resolved.relative_to(store)
    if len(relative.parts) < 2:
        raise AssertionError(f"recorded Python path has no store derivation: {resolved}")
    return store / relative.parts[0]


def _python_bindings(prefix: Path, clean_path: str, *,
                     native_only_record: Path | None = None,
                     native_only_cli: Path | None = None) -> PythonBindings:
    """Bind recorded Python denies; absent assets require an authenticated copy.

    The native-only inventory proves absence before and after execution. It
    does not replace interpreter/library provenance or any sandbox control.
    """
    native_only = native_only_record is not None
    if native_only:
        if native_only_cli is None or native_only_cli.parent.parent != prefix:
            raise AssertionError("native-only fixture must bind this exact installed CLI")
        assets.verify_native_only_fixture(native_only_record, native_only_cli)
    lib = prefix / "libexec/ghc-jvm"
    share = prefix / "share/ghc-jvm"
    receipt_path = share / "validation-receipt.json"
    index_path = share / "bootlib.index.json"
    pythonpath_path = lib / "validator-pythonpath.txt"
    frontend_tools_path = lib / "frontend-tools-path.txt"
    for path in (receipt_path, index_path, frontend_tools_path,
                 *(() if native_only else (pythonpath_path,))):
        if not path.is_file():
            raise AssertionError(f"installed Python provenance is missing: {path}")

    receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
    if not isinstance(receipt, dict) or type(receipt.get("schema")) is not int or receipt["schema"] != 1:
        raise AssertionError("installed validation receipt has an unknown schema")
    if receipt.get("index_sha256") != basics._sha(index_path.read_bytes()):
        raise AssertionError("installed validation receipt does not match the current boot-library index")
    interpreter_binding = receipt.get("interpreter")
    if not isinstance(interpreter_binding, dict):
        raise AssertionError("receipt has no Python interpreter binding")
    interpreter_value = interpreter_binding.get("executable")
    if not isinstance(interpreter_value, str) or not Path(interpreter_value).is_absolute():
        raise AssertionError("receipt does not bind an absolute Python interpreter")
    interpreter = Path(interpreter_value).resolve(strict=True)
    python_roots = {_store_root(interpreter)}

    jsonschema = receipt.get("jsonschema")
    if not isinstance(jsonschema, dict):
        raise AssertionError("receipt has no recorded Python library closure")
    origins: list[str] = []
    module = jsonschema.get("module")
    closure = jsonschema.get("closure")
    if not isinstance(module, str) or not isinstance(closure, list):
        raise AssertionError("receipt Python library closure is malformed")
    origins.append(module)
    for item in closure:
        if not isinstance(item, dict) or not isinstance(item.get("origin"), str):
            raise AssertionError("receipt Python dependency origin is malformed")
        origins.append(item["origin"])
    for origin in origins:
        python_roots.add(_store_root(Path(origin)))

    recorded_paths = (pythonpath_path.read_text(encoding="utf-8").strip()
                      if pythonpath_path.is_file() else "")
    python_paths = [Path(value).resolve(strict=True) for value in recorded_paths.split(os.pathsep) if value]
    if not python_paths and not native_only:
        raise AssertionError("installed Python import-path record is empty")
    for path in python_paths:
        python_roots.add(_store_root(path))

    # Deny exact Python executables exposed by the receipt or the clean child
    # PATH. Candidate enumeration is bounded to conventional interpreter names
    # in those already-recorded PATH directories; there is no store scan.
    python_bins = {interpreter}
    names = ("python", "python2", "python2.7", "python3", *(f"python3.{n}" for n in range(8, 16)))
    frontend_tools = [Path(value) for value in frontend_tools_path.read_text(encoding="utf-8").strip().split(os.pathsep) if value]
    for directory in [*(Path(part) for part in clean_path.split(os.pathsep) if part), *frontend_tools]:
        if not directory.is_absolute():
            raise AssertionError(f"recorded Python search path is not absolute: {directory}")
        if not directory.is_dir():
            raise AssertionError(f"recorded Python search directory is missing: {directory}")
        for name in names:
            candidate = directory / name
            if candidate.is_file() and os.access(candidate, os.X_OK):
                python_bins.add(candidate.resolve(strict=True))
                python_bins.add(candidate)

    deny_rules = [f'(deny process-exec (literal "{_safe_literal(path)}"))'
                  for path in sorted(python_bins, key=str)]
    deny_rules += [f'(deny file-read* (subpath "{_safe_literal(path)}"))'
                   for path in sorted(python_roots, key=str)]

    helpers: set[Path] = set()
    validator_package = lib / "jstg2"
    if not validator_package.is_dir() and not native_only:
        raise AssertionError(f"installed legacy validator package is missing: {validator_package}")
    helpers.add(validator_package.resolve(strict=not native_only))
    if native_only:
        helpers.update(lib / name for name in
                       ("ghc_jvm.py", "procgroup.py", "agent_env.py",
                        "prune_executable_metadata.py"))
    for path in lib.rglob("*.py"):
        if path.is_file():
            helpers.add(path.resolve(strict=True))
    checkout_validator = ROOT / "jstg2"
    for path in checkout_validator.rglob("*.py"):
        if path.is_file():
            helpers.add(path.resolve(strict=True))
    checkout_helpers = [
        checkout_validator,
        ROOT / "scripts/ghc_jvm.py",
        ROOT / "scripts/procgroup.py",
        ROOT / "scripts/agent_env.py",
        ROOT / "scripts/demo_bootlib_index.py",
        ROOT / "scripts/prune_executable_metadata.py",
    ]
    for path in checkout_helpers:
        if not path.exists():
            raise AssertionError(f"protected Python helper source is missing: {path}")
        helpers.add(path.resolve(strict=True))
    for helper in sorted(helpers, key=str):
        if helper == validator_package or helper.is_dir():
            deny_rules.append(f'(deny file-read* (subpath "{_safe_literal(helper)}"))')
        else:
            deny_rules.append(f'(deny file-read* (literal "{_safe_literal(helper)}"))')
    # The path record itself is only legacy Python launch configuration.
    deny_rules.append(f'(deny file-read* (literal "{_safe_literal(pythonpath_path.resolve(strict=not native_only))}"))')

    files: dict[str, Path] = {
        "python_validation_receipt": receipt_path,
        "bootlib_index": index_path,
        "frontend_tools_path": frontend_tools_path,
    }
    if native_only:
        assert native_only_record is not None
        files["native_only_fixture"] = native_only_record
        files["native_only_fixture_helper"] = Path(assets.__file__).resolve(strict=True)
    else:
        files["validator_pythonpath"] = pythonpath_path
    for number, executable in enumerate(sorted(python_bins, key=str)):
        if executable.is_file():
            files[f"python_executable_{number}"] = executable
    for number, helper in enumerate(sorted(helpers, key=str)):
        if helper.is_file():
            files[f"python_helper_{number}"] = helper
    return PythonBindings(prefix, receipt_path, interpreter, deny_rules, files,
                          tuple(sorted(python_roots, key=str)), tuple(sorted(helpers, key=str)),
                          tuple(sorted(python_bins, key=str)))


def _restricted_profile(test: unittest.TestCase, base: Path, output: Path,
                        rules: list[str]) -> Path:
    text = base.read_text(encoding="utf-8")
    test.assertIn("(deny default)", text, "caller profile must retain deny-default policy")
    output.write_text(text.rstrip() + "\n" + "\n".join(rules) + "\n", encoding="utf-8")
    return output


def _assert_compiler_profile_applied(test: unittest.TestCase, result,
                                     restricted: Path, compile_argv: list[str]) -> None:
    """Check the returned effective launcher, not a planned profile binding.

    demo.run_child returns procgroup's CompletedProcess with the actual argv;
    its run log retains those same arguments, including any direct bypass.
    """
    expected = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted),
                               *compile_argv])
    actual = getattr(result, "args", None)
    test.assertIsInstance(actual, list,
                          "profile not applied: compiler launcher args unavailable or invalid")
    test.assertTrue(all(isinstance(arg, str) for arg in actual),
                    "profile not applied: compiler launcher args must be strings")
    test.assertEqual(actual, expected,
                     "profile not applied: actual compiler launcher differs from the required restricted launcher")


class NativeNoPythonPipeline(unittest.TestCase):
    def test_fresh_source_without_python(self) -> None:
        pro = basics._prologue(self, "no-python")
        work = demo.fresh_work(self, "native-no-python-")
        source = work / "Main.hs"
        source.write_text(SOURCE, encoding="utf-8")
        raw_fixture = os.environ.get("GHC_JVM_NATIVE_ONLY_FIXTURE")
        native_only_record = Path(raw_fixture) if raw_fixture else None
        python = _python_bindings(pro.cli.parent.parent, pro.env.get("PATH", ""),
                                  native_only_record=native_only_record,
                                  native_only_cli=pro.cli if native_only_record else None)
        if native_only_record is not None:
            # Admission also runs on failure: assets introduced during a run
            # cannot disappear from the result merely because compilation failed.
            self.addCleanup(assets.verify_native_only_fixture, native_only_record, pro.cli)
        restricted = _restricted_profile(self, pro.profile, work / "no-python.sb", python.deny_rules)
        parent_profile = pro.profile
        pro.profile = restricted

        # Separate destinations are created before compilation to make each
        # copied-only run command auditable in the retained inputs.
        elsewhere_a = demo.fresh_work(self, "native-no-python-run-a-")
        elsewhere_b = demo.fresh_work(self, "native-no-python-run-b-")
        copied_a, copied_b = elsewhere_a / "Main.jar", elsewhere_b / "Main.jar"
        probe_code = "print('must-run')"
        commands = {
            "python_base_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(parent_profile),
                                    str(python.interpreter), "-B", "-c", probe_code],
            "python_denied_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted),
                                      str(python.interpreter), "-B", "-c", probe_code],
            "compile": [str(pro.cli), "Main.hs"],
            "run_a": [str(pro.java), "-jar", str(copied_a)],
            "run_b": [str(pro.java), "-jar", str(copied_b)],
        }
        commands["required_compile_launcher"] = basics._limited(
            [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted), *commands["compile"]])
        files = basics._stable_files(pro)
        files["no_python_test_module"] = Path(__file__).resolve(strict=True)
        files["generated_main_source"] = source
        files["parent_compiler_profile"] = parent_profile
        files["no_python_profile"] = restricted
        files.update(python.files)
        bindings = basics._record_inputs(self, pro.logdir, files=files, commands=commands)
        (pro.logdir / "no-python-policy.json").write_text(json.dumps({
            "scope": "normal fresh-source installed CLI path only",
            "python_exec_denied": [str(path) for path in python.executables],
            "python_runtime_and_recorded_library_roots_denied": [str(path) for path in python.roots],
            "installed_and_checkout_python_helpers_denied": [str(path) for path in python.helpers],
            "authenticated_native_only_fixture": str(native_only_record) if native_only_record else None,
            "counterfactual": "same recorded interpreter and code must succeed under caller profile and fail under derived no-Python profile",
            "metadata_pruning": "outside this test",
            "validator_boot_routes": "tests/e2e/test_native_boot_java_installed_hello_pipeline.py and tests/e2e/test_boot_validator_java_readonly_pipeline.py (not this test)",
            "prune_route": "tests/e2e/test_native_metadata_prune_transport.py (not this test)",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        # Establish that this exact interpreter, code, cwd and environment work
        # under the caller policy before testing the appended denial.
        base_probe = demo.run_child(self, pro.logdir, "python-base-control",
                                    basics._limited(commands["python_base_control"]), work, 30, pro.env,
                                    tee_output=True)
        self.assertEqual(base_probe.returncode, 0,
                         f"recorded Python interpreter did not run under caller profile\n"
                         f"stderr={base_probe.stderr!r}\nlog: {pro.logdir}")
        self.assertEqual(base_probe.stdout, b"must-run\n")
        self.assertEqual(base_probe.stderr, b"")

        # This intentionally failing invocation is the profile control: the
        # same interpreter and code must not execute after the exact denies.
        probe = demo.run_child(self, pro.logdir, "python-denied-control",
                               basics._limited(commands["python_denied_control"]), work, 30, pro.env,
                               tee_output=True)
        self.assertNotEqual(probe.returncode, 0,
                            "recorded Python interpreter unexpectedly ran in no-Python profile")
        self.assertNotIn(b"must-run\n", probe.stdout,
                         "counterfactual Python code executed despite profile denies")

        tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        # Actual outer policy application: invoke the recorded restricted
        # launcher directly. The shared _run_compiler boundary restores the
        # direct admitted-CLI argv for leased commands (required by the
        # basics legs); routing this leg through it would bypass the derived
        # denies and fail the witness below without testing anything. The
        # direct launcher keeps every other oracle identical: caller-bound
        # derived profile file, _limited cpu bound, same env/cwd/timeout,
        # and procgroup supervision via demo.run_child. No new sandbox.
        compile_result = demo.run_child(
            self, pro.logdir, "compile-no-python",
            commands["required_compile_launcher"],
            work, common.COMPILE_TIMEOUT, pro.env, tee_output=True)
        demo.retain_build(pro.logdir, "compile-no-python", source, work / "Main.jar")
        _assert_compiler_profile_applied(self, compile_result, restricted, commands["compile"])
        self.assertEqual(compile_result.returncode, 0,
                         f"native compile failed with Python denied; Python may be a real dependency\n"
                         f"stderr={compile_result.stderr!r}\nlog: {pro.logdir}")
        compile_partials = sorted(path for path in demo.snapshot_tree(work)
                                  if path.endswith(".building") or ".staging-" in path
                                  or "scratch" in path.lower())
        self.assertEqual(compile_partials, [],
                         f"compile left owned partials: {compile_partials!r}\nlog: {pro.logdir}")
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(pro.home) - home_before)
        self.assertEqual((tmp_delta, home_delta), ([], []),
                         f"compile left temp/home files: {(tmp_delta, home_delta)!r}\nlog: {pro.logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"native compiler did not produce Main.jar\nlog: {pro.logdir}")
        for label, copied, elsewhere in (("run-a", copied_a, elsewhere_a),
                                         ("run-b", copied_b, elsewhere_b)):
            basics._place_only_jar(self, pro, jar, copied)
            copied_before = demo.snapshot_tree(elsewhere)
            tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            result = basics._run_jar(self, pro, label, commands[label.replace("-", "_")], elsewhere)
            self.assertEqual(result.returncode, 0, f"{label} status={result.returncode}\nlog: {pro.logdir}")
            self.assertEqual(result.stdout, EXPECTED, f"{label} stdout={result.stdout!r}\nlog: {pro.logdir}")
            self.assertEqual(result.stderr, b"", f"{label} stderr={result.stderr!r}\nlog: {pro.logdir}")
            self.assertEqual(demo.snapshot_tree(elsewhere), copied_before,
                             f"{label} changed its copied-only directory\nlog: {pro.logdir}")
            tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
            home_delta = sorted(demo.snapshot_tree(pro.home) - home_before)
            self.assertEqual((tmp_delta, home_delta), ([], []),
                             f"{label} left temp/home files: {(tmp_delta, home_delta)!r}\nlog: {pro.logdir}")
        basics._assert_file_bindings(self, bindings)


class NoPythonPureControls(unittest.TestCase):
    def test_exact_protected_launcher_is_accepted(self) -> None:
        profile = Path("/owned/no-python.sb")
        compiler = ["/installed/bin/native-cli", "Main.hs"]
        launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *compiler])
        result = subprocess.CompletedProcess(launcher, 0, b"", b"")
        _assert_compiler_profile_applied(self, result, profile, compiler)

    def test_direct_native_bypass_is_refused_even_after_success(self) -> None:
        compiler = ["/installed/bin/native-cli", "Main.hs"]
        result = subprocess.CompletedProcess(basics._limited(compiler), 0, b"", b"")
        with self.assertRaisesRegex(AssertionError, "profile not applied"):
            _assert_compiler_profile_applied(self, result, Path("/owned/no-python.sb"), compiler)

    def test_wrong_profile_is_refused(self) -> None:
        compiler = ["/installed/bin/native-cli", "Main.hs"]
        launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", "/owned/parent.sb", *compiler])
        with self.assertRaisesRegex(AssertionError, "profile not applied"):
            _assert_compiler_profile_applied(self, subprocess.CompletedProcess(launcher, 0),
                                             Path("/owned/no-python.sb"), compiler)

    def test_altered_compiler_argv_is_refused(self) -> None:
        profile = Path("/owned/no-python.sb")
        compiler = ["/installed/bin/native-cli", "Main.hs"]
        for altered in (["/other/bin/native-cli", "Main.hs"],
                        [compiler[0], "Other.hs"], [*compiler, "--prune"]):
            with self.subTest(altered=altered):
                launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *altered])
                with self.assertRaisesRegex(AssertionError, "profile not applied"):
                    _assert_compiler_profile_applied(self, subprocess.CompletedProcess(launcher, 0),
                                                     profile, compiler)

    def test_unavailable_or_invalid_launcher_args_are_refused(self) -> None:
        compiler = ["/installed/bin/native-cli", "Main.hs"]
        for result in (object(), subprocess.CompletedProcess(None, 0),
                       subprocess.CompletedProcess("sandbox-exec -f no-python.sb", 0),
                       subprocess.CompletedProcess([], 0),
                       subprocess.CompletedProcess([b"/usr/bin/sandbox-exec"], 0),
                       subprocess.CompletedProcess([1], 0)):
            with self.subTest(result=result):
                with self.assertRaisesRegex(AssertionError, "profile not applied"):
                    _assert_compiler_profile_applied(self, result, Path("/owned/no-python.sb"), compiler)

    def test_profile_builder_keeps_counterfactual_denial_and_scope(self) -> None:
        tree = ast.parse(Path(__file__).read_text(encoding="utf-8"))
        target = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                      and node.name == "NativeNoPythonPipeline")
        method = next(node for node in target.body if isinstance(node, ast.FunctionDef)
                      and node.name == "test_fresh_source_without_python")
        source = ast.get_source_segment(Path(__file__).read_text(encoding="utf-8"), method)
        assert source is not None
        self.assertIn("python-denied-control", source)
        self.assertIn("python-base-control", source)
        self.assertIn("base_probe.stdout, b\"must-run\\n\"", source)
        self.assertIn("_restricted_profile", source)
        self.assertIn("_python_bindings", source)
        self.assertIn('files["no_python_test_module"]', source)
        self.assertIn('files["generated_main_source"]', source)
        self.assertIn("commands[\"required_compile_launcher\"]", source)
        self.assertIn("demo.run_child", source)
        self.assertIn("_assert_compiler_profile_applied", source)
        self.assertIn("basics._run_jar", source)
        self.assertIn("metadata_pruning", source)

    def test_restricted_profile_appends_denies_without_mutating_caller_profile(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="no-python-profile-check-") as raw:
            root = Path(raw)
            base = root / "parent.sb"
            output = root / "no-python.sb"
            original = "(version 1)\n(deny default)\n(allow process-exec (literal \"/bin/example\"))\n"
            base.write_text(original, encoding="utf-8")
            denies = ['(deny process-exec (literal \"/nix/store/python\"))',
                      '(deny file-read* (subpath \"/nix/store/python\"))']
            _restricted_profile(self, base, output, denies)
            self.assertEqual(base.read_text(encoding="utf-8"), original)
            self.assertTrue(output.read_text(encoding="utf-8").endswith("\n".join(denies) + "\n"))

    def test_denial_builder_uses_exact_bindings_not_store_scan(self) -> None:
        source = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(source)
        fn = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                  and node.name == "_python_bindings")
        segment = ast.get_source_segment(source, fn)
        assert segment is not None
        self.assertIn("validation-receipt.json", segment)
        self.assertIn("validator-pythonpath.txt", segment)
        self.assertIn("_store_root", segment)
        self.assertNotIn("/nix/store/*", segment)
        self.assertNotIn("rglob", segment.split("# Deny exact Python executables")[0])



class NativeOnlyPythonBindingsControls(unittest.TestCase):
    def setUp(self) -> None:
        import tempfile
        temporary = tempfile.TemporaryDirectory(prefix="native-only-python-denies-")
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name).resolve(strict=True)
        self.prefix = self.root / "install"
        self.lib = self.prefix / "libexec/ghc-jvm"
        share = self.prefix / "share/ghc-jvm"
        self.lib.mkdir(parents=True)
        share.mkdir(parents=True)
        self.cli = self.prefix / "bin/native"
        self.record = self.root / "fixture.json"
        self.record.write_text("{}", encoding="utf-8")
        self.tools = self.root / "tools"
        self.tools.mkdir()
        index = b'{"fixture":"bound-index"}'
        (share / "bootlib.index.json").write_bytes(index)
        receipt = {"schema": 1, "index_sha256": basics._sha(index),
                   "interpreter": {"executable": sys.executable},
                   "jsonschema": {"module": json.__file__, "closure": []}}
        (share / "validation-receipt.json").write_text(json.dumps(receipt), encoding="utf-8")
        (self.lib / "frontend-tools-path.txt").write_text(str(self.tools), encoding="utf-8")

    def test_absent_assets_without_fixture_still_refuse(self) -> None:
        with self.assertRaisesRegex(AssertionError, "installed Python provenance is missing"):
            _python_bindings(self.prefix, str(self.tools))

    def test_invalid_fixture_cannot_waive_missing_assets(self) -> None:
        with mock.patch.object(assets, "verify_native_only_fixture",
                               side_effect=ValueError("unbound fixture")) as verify:
            with self.assertRaisesRegex(ValueError, "unbound fixture"):
                _python_bindings(self.prefix, str(self.tools),
                                 native_only_record=self.record, native_only_cli=self.cli)
            verify.assert_called_once_with(self.record, self.cli)

    def test_authenticated_native_only_keeps_provenance_and_absent_path_denies(self) -> None:
        with mock.patch.object(assets, "verify_native_only_fixture", return_value={}) as verify:
            bound = _python_bindings(self.prefix, str(self.tools),
                                     native_only_record=self.record, native_only_cli=self.cli)
            verify.assert_called_once_with(self.record, self.cli)
        self.assertEqual(bound.interpreter, Path(sys.executable).resolve(strict=True))
        self.assertTrue(bound.roots)
        self.assertEqual(bound.files["native_only_fixture"], self.record)
        self.assertNotIn("validator_pythonpath", bound.files)
        self.assertIn(f'(deny file-read* (subpath "{self.lib / "jstg2"}"))', bound.deny_rules)
        for name in ("validator-pythonpath.txt", "ghc_jvm.py"):
            self.assertIn(f'(deny file-read* (literal "{self.lib / name}"))', bound.deny_rules)
        self.assertTrue(any("deny process-exec" in rule for rule in bound.deny_rules))

    def test_fixture_cannot_authenticate_another_prefix(self) -> None:
        with mock.patch.object(assets, "verify_native_only_fixture") as verify:
            with self.assertRaisesRegex(AssertionError, "exact installed CLI"):
                _python_bindings(self.prefix, str(self.tools), native_only_record=self.record,
                                 native_only_cli=self.root / "other/bin/native")
            verify.assert_not_called()

    def test_legacy_path_keeps_its_records_and_package_requirements(self) -> None:
        pythonpath = self.lib / "validator-pythonpath.txt"
        pythonpath.write_text(str(Path(json.__file__).parent), encoding="utf-8")
        with self.assertRaisesRegex(AssertionError, "legacy validator package is missing"):
            _python_bindings(self.prefix, str(self.tools))
        (self.lib / "jstg2").mkdir()
        with mock.patch.object(assets, "verify_native_only_fixture") as verify:
            bound = _python_bindings(self.prefix, str(self.tools))
            verify.assert_not_called()
        self.assertEqual(bound.files["validator_pythonpath"], pythonpath)
        self.assertNotIn("native_only_fixture", bound.files)


if __name__ == "__main__":
    unittest.main()
