# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Historical optional whole-CLI denial fixture.

The operator's 2026-10-30 practical acceptance decision supersedes this
extra-denial requirement for Goal 0029. Retain its original assertions and
platform failures as historical evidence; do not rerun it as a completion gate.
See goals/0029-minimal-jdk-haskell-backend.md, current acceptance decision.

Installed --prune with global Python exclusion (acceptance, UNRUN here).

Select under the existing admitted compiler controller with:
  python3 -B -m unittest -v test_native_prune_no_python_pipeline.NativePruneNoPythonPipeline.test_prune_no_python_fresh_changed
  python3 -B -m unittest -v test_native_prune_no_python_pipeline.NativePruneNoPythonPipeline.test_prune_no_python_failure_atomicity

Acceptance for the installed `--prune` no-Python gap: the INSTALLED native
compiler's `--prune` path compiles a fresh Main.hs plus a fresh local
Greeting module OUTSIDE the checkout while every recorded Python
executable AND Python library/helper read within the actual compiler
subtree is denied by a derived no-Python sandbox profile; ONLY the
produced JAR is copied to an unrelated dir; two clean-environment
`java -jar` launches print the exact expected bytes with empty runtime
stderr and exit 0. A changed greeting recompiles in place: the changed
jar bytes must differ AND the changed RUN OUTPUT bytes are asserted (not
just jar bytes). Failed fresh builds leave no jar/partials and failed
rebuilds preserve the prior artifact bytes, which still run.

Exact commands (cwd noted per leg):

  compile:  <cli> +RTS -M384m -RTS -O1 --prune Main.hs -o Main.jar
              (cwd = fresh work dir holding the fresh Main.hs + Greeting.hs)
  run:      java -jar Main.jar
              (cwd = separate run dir holding ONLY the copied jar)

The trusted Python test harness stays outside the compiler sandbox: the
unittest process, the demo/basics runners and their `python3 -B`
invocations never enter a compiler child profile. PATH is retained, not
cleared: exclusion is by sandbox-profile denies, never by PATH
manipulation, and a PATH-only change would prove nothing here.

Admission (mirrors the `native-*-pipeline-check` Makefile guard): every
heavy leg requires `GHC_JVM_NATIVE_PLAN_LEASED=1` plus the installed
native CLI (`GHC_JVM_DEMO_CMD`) and the caller-bound compiler profile
(`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg SKIPS LOUDLY, and a
skip is NOT acceptance. The lease marker alone is never admission proof.

Native-only setup: deriving the no-Python profile must NOT require
legacy Python assets (`ghc_jvm.py`, `jstg2/`, `validator-pythonpath.txt`)
in the installed prefix. The installed validation receipt and boot index
still bind the prefix; a recorded interpreter is denied when the receipt
binds one and is simply absent otherwise. Legacy-asset presence is
recorded in the policy log, never required.

Declared native planner: before any compiler child runs, the test
declares the installed fixed planner resources
(`libexec/ghc-jvm/metadata-planner`, native executable, plus its
`metadata-planner.sha256` 64-lowercase-hex record binding the exact
bytes). `--prune` has no fallback graph; the installed route refuses it
when those resources are absent. The planner binary itself is never
executed directly by this test; the installed CLI uses it during the
`--prune` compiles, and a successful `--prune` compile with the declared
bytes is the planner admission for this lane.

Scope: installed `--prune` fresh/changed/failure legs only. The normal
non-prune fresh-source path is
tests/e2e/test_native_no_python_pipeline.py (not this test); S1-only
planning/transport is
tests/e2e/test_native_metadata_prune_transport.py (not duplicated here);
asset-only selection is
tests/e2e/test_native_without_python_assets.py; boot/Java validation is
staged in the boot-validator lanes. Actual no-Python qualification is
UNRUN here and owed to the admitted heavy window owned by Root.

No cached Hello: every leg writes fresh sources into owned tmp dirs and
compiles them; no jar from another leg, fixture, or earlier run is ever
reused. There is exactly one compiler call site (`_prune_compile`
through the recorded restricted launcher); no second pipeline exists.
"""
from __future__ import annotations

import ast
import hashlib
import importlib.util
import json
import os
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASICS_SPEC = importlib.util.spec_from_file_location(
    "native_prune_no_python_basics",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert BASICS_SPEC is not None and BASICS_SPEC.loader is not None
basics = importlib.util.module_from_spec(BASICS_SPEC)
sys.modules[BASICS_SPEC.name] = basics
BASICS_SPEC.loader.exec_module(basics)
common, demo, jvm_sandbox = basics.common, basics.demo, basics.common.jvm_sandbox

MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Greeting (greeting)\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)
GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello JVM!"\n'
)
CHANGED_GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello Again!"\n'
)
BAD_SRC = "module Main where\nmain = \n"
EXPECTED = b"Hello JVM!\n"
CHANGED_OUT = b"Hello Again!\n"
assert len(EXPECTED) == 11
assert len(CHANGED_OUT) == 13

PLANNER_REL = Path("libexec/ghc-jvm/metadata-planner")
PLANNER_SHA_REL = Path("libexec/ghc-jvm/metadata-planner.sha256")

PRUNE_COMPILE_TIMEOUT = 1800
PROBE_TIMEOUT = 30
PROBE_CODE = "print('must-run')"
PROBE_OUT = b"must-run\n"

PYTHON_EXE_NAMES = ("python", "python2", "python2.7", "python3",
                    *(f"python3.{n}" for n in range(8, 16)))


class PythonBindings:
    def __init__(self, prefix: Path, receipt: Path, interpreter: Path | None,
                 deny_rules: list[str], files: dict[str, Path], roots: tuple[Path, ...],
                 helpers: tuple[Path, ...], executables: tuple[Path, ...],
                 non_store: tuple[str, ...] = ()):
        self.prefix = prefix
        self.receipt = receipt
        self.interpreter = interpreter
        self.deny_rules = deny_rules
        self.files = files
        self.roots = roots
        self.helpers = helpers
        self.executables = executables
        # Recorded interpreters outside /nix/store: exec-denied and
        # binary-read-denied exactly, with no derivable library root.
        self.non_store = non_store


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


def _python_bindings(prefix: Path, clean_path: str) -> PythonBindings:
    """Derive denies from install records and PATH only; no store scan.

    Native-only setup proof: legacy Python assets (`ghc_jvm.py`,
    `jstg2/`, `validator-pythonpath.txt`) are NOT required. The
    validation receipt and boot index still bind the prefix; a recorded
    interpreter is denied when bound, and simply absent otherwise.
    """
    lib = prefix / "libexec/ghc-jvm"
    share = prefix / "share/ghc-jvm"
    receipt_path = share / "validation-receipt.json"
    index_path = share / "bootlib.index.json"
    for path in (receipt_path, index_path):
        if not path.is_file():
            raise AssertionError(f"installed Python provenance is missing: {path}")

    receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
    if not isinstance(receipt, dict) or type(receipt.get("schema")) is not int or receipt["schema"] != 1:
        raise AssertionError("installed validation receipt has an unknown schema")
    if receipt.get("index_sha256") != basics._sha(index_path.read_bytes()):
        raise AssertionError("installed validation receipt does not match the current boot-library index")

    python_roots: set[Path] = set()
    interpreter: Path | None = None
    interpreter_binding = receipt.get("interpreter")
    if isinstance(interpreter_binding, dict):
        interpreter_value = interpreter_binding.get("executable")
        if not isinstance(interpreter_value, str) or not Path(interpreter_value).is_absolute():
            raise AssertionError("receipt does not bind an absolute Python interpreter")
        interpreter = Path(interpreter_value).resolve(strict=True)
        python_roots.add(_store_root(interpreter))

    closure_binding = receipt.get("jsonschema")
    if isinstance(closure_binding, dict):
        origins: list[str] = []
        module = closure_binding.get("module")
        closure = closure_binding.get("closure")
        if not isinstance(module, str) or not isinstance(closure, list):
            raise AssertionError("receipt Python library closure is malformed")
        origins.append(module)
        for item in closure:
            if not isinstance(item, dict) or not isinstance(item.get("origin"), str):
                raise AssertionError("receipt Python dependency origin is malformed")
            origins.append(item["origin"])
        for origin in origins:
            python_roots.add(_store_root(Path(origin)))

    pythonpath_path = lib / "validator-pythonpath.txt"
    recorded_paths: list[Path] = []
    if pythonpath_path.is_file():
        recorded = pythonpath_path.read_text(encoding="utf-8").strip()
        recorded_paths = [Path(value).resolve(strict=True) for value in recorded.split(os.pathsep) if value]
        if not recorded_paths:
            raise AssertionError("installed Python import-path record is empty")
        for path in recorded_paths:
            python_roots.add(_store_root(path))

    # Deny exact Python executables exposed by the receipt or the clean child
    # PATH. Candidate enumeration is bounded to conventional interpreter names
    # in those already-recorded PATH directories; there is no store scan.
    python_bins: set[Path] = set()
    if interpreter is not None:
        python_bins.add(interpreter)
    frontend_tools_path = lib / "frontend-tools-path.txt"
    frontend_tools = [Path(value) for value in frontend_tools_path.read_text(encoding="utf-8").strip().split(os.pathsep)
                      if value] if frontend_tools_path.is_file() else []
    for directory in [*(Path(part) for part in clean_path.split(os.pathsep) if part), *frontend_tools]:
        if not directory.is_absolute():
            raise AssertionError(f"recorded Python search path is not absolute: {directory}")
        if not directory.is_dir():
            raise AssertionError(f"recorded Python search directory is missing: {directory}")
        for name in PYTHON_EXE_NAMES:
            candidate = directory / name
            if candidate.is_file() and os.access(candidate, os.X_OK):
                python_bins.add(candidate.resolve(strict=True))
                python_bins.add(candidate)

    # Every recorded interpreter executable contributes its resolved store
    # runtime/library root to the file-read denies, so the claimed
    # library-read exclusion holds for PATH-enumerated interpreters too,
    # not just the receipt-bound interpreter and recorded import paths.
    # Exact bound per recorded path; there is no store-wide scan here.
    # A recorded executable outside /nix/store has no derivable
    # library root: it stays exec-denied (above) and gains an exact
    # binary read-deny, with its path recorded below so the policy
    # scopes the claim instead of failing the whole setup on host
    # hygiene.
    non_store: list[Path] = []
    for executable in sorted(python_bins, key=str):
        resolved = executable.resolve(strict=True)
        try:
            python_roots.add(_store_root(resolved))
        except AssertionError:
            non_store.append(resolved)

    deny_rules = [f'(deny process-exec (literal "{_safe_literal(path)}"))'
                  for path in sorted(python_bins, key=str)]
    deny_rules += [f'(deny file-read* (subpath "{_safe_literal(path)}"))'
                   for path in sorted(python_roots, key=str)]
    deny_rules += [f'(deny file-read* (literal "{_safe_literal(path)}"))'
                   for path in sorted(non_store, key=str)]

    helpers: set[Path] = set()
    if lib.is_dir():
        for path in sorted(lib.rglob("*.py")):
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
        if helper.is_dir():
            deny_rules.append(f'(deny file-read* (subpath "{_safe_literal(helper)}"))')
        else:
            deny_rules.append(f'(deny file-read* (literal "{_safe_literal(helper)}"))')
    if pythonpath_path.is_file():
        deny_rules.append(f'(deny file-read* (literal "{_safe_literal(pythonpath_path.resolve(strict=True))}"))')

    files: dict[str, Path] = {
        "python_validation_receipt": receipt_path,
        "bootlib_index": index_path,
        "frontend_tools_path": frontend_tools_path,
    }
    if pythonpath_path.is_file():
        files["validator_pythonpath"] = pythonpath_path
    for number, executable in enumerate(sorted(python_bins, key=str)):
        if executable.is_file():
            files[f"python_executable_{number}"] = executable
    for number, helper in enumerate(sorted(helpers, key=str)):
        if helper.is_file():
            files[f"python_helper_{number}"] = helper
    return PythonBindings(prefix, receipt_path, interpreter, deny_rules, files,
                          tuple(sorted(python_roots, key=str)), tuple(sorted(helpers, key=str)),
                          tuple(sorted(python_bins, key=str)),
                          tuple(str(path) for path in sorted(non_store, key=str)))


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


def _parse_planner_digest(text: str) -> str:
    """The installed planner digest record: 64 lowercase hex plus newline."""
    if re.fullmatch(r"[0-9a-f]{64}\n", text) is None:
        raise ValueError("metadata planner digest record must be 64 lowercase hex digits plus a newline")
    return text[:-1]


def _require_prune_planner(test: unittest.TestCase, cli: Path, logdir: Path) -> tuple[Path, str]:
    """Declare the installed fixed --prune planner resources (file checks only).

    No child runs here: the planner binary is asserted native/executable,
    its digest record is asserted to bind the exact installed bytes, and
    both go to the case log plus the inputs receipt. A missing or
    mismatched planner record FAILS before any compiler child runs.
    """
    prefix = cli.parent.parent
    planner = prefix / PLANNER_REL
    sha_record = prefix / PLANNER_SHA_REL
    test.assertTrue(planner.is_file() and os.access(planner, os.X_OK),
                    f"installed --prune planner is not executable: {planner}")
    with planner.open("rb") as stream:
        magic = stream.read(4)
    test.assertIn(magic, basics.NATIVE_MAGICS,
                  f"installed --prune planner must be a native executable, got magic {magic.hex()}: {planner}")
    test.assertTrue(sha_record.is_file(),
                    f"installed --prune planner digest record is missing: {sha_record}")
    digest = _parse_planner_digest(sha_record.read_text(encoding="utf-8"))
    actual = hashlib.sha256(planner.read_bytes()).hexdigest()
    test.assertEqual(digest, actual,
                    f"installed --prune planner digest does not bind the installed bytes: {planner}")
    (logdir / "planner.provenance.txt").write_text(
        f"planner={planner}\nresolved={planner.resolve(strict=True)}\n"
        f"magic={magic.hex()}\nexecutable=True\ndigest={digest}\n",
        encoding="utf-8")
    return planner, digest


def _prune_compile(test: unittest.TestCase, pro, logdir: Path, label: str,
                   restricted: Path, compile_argv: list[str], work: Path):
    """The ONLY compiler call site in this file: the recorded restricted
    launcher directly over the same bounded run_child path — no change to
    the shared runner, no new sandbox.

    Routing this leg through the shared `_compile` boundary would restore
    the direct admitted-CLI argv for leased commands and bypass the
    derived denies; the witness below refuses exactly that bypass.
    """
    launcher = basics._limited(
        [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted), *compile_argv])
    result = demo.run_child(test, logdir, label, launcher, work,
                            PRUNE_COMPILE_TIMEOUT, pro.env, tee_output=True)
    _assert_compiler_profile_applied(test, result, restricted, compile_argv)
    return result


def _require_lease_before_logging(test: unittest.TestCase) -> None:
    """Lease pre-gate ahead of any stdout-printing setup.

    `basics._prologue` logs to stdout via the case log before the shared
    lease gate runs, so an unleased direct run would pollute stdout. Mirror
    the Makefile admission guard here so the leg skips loudly (stderr) and
    stays silent (stdout) before anything prints. The shared prologue
    re-verifies the lease and CLI below; every refusal still precedes every
    child, so no refusal order changes.
    """
    leased = os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") == "1"
    cli_bound = bool(os.environ.get("GHC_JVM_DEMO_CMD"))
    profile_bound = bool(os.environ.get("GHC_JVM_TEST_COMPILER_PROFILE"))
    if not (leased and cli_bound and profile_bound):
        test.skipTest(
            "NOT ACCEPTANCE: leased prune no-Python batch only "
            "(GHC_JVM_NATIVE_PLAN_LEASED=1, GHC_JVM_DEMO_CMD and "
            "GHC_JVM_TEST_COMPILER_PROFILE required); legs are OWED")


def _admitted_setup(test: unittest.TestCase, tag: str):
    """Admitted-controller setup shared by every heavy leg, in refusal order.

    Lease pre-gate (silent stdout, loud stderr skip), then case log, lease
    + native-CLI gate, declared --prune planner gate, caller-bound compiler
    profile, derived no-Python profile, owned tmp/home + sealed env,
    installed-java record + probe. The java probe is the first child; every
    refusal above precedes it.
    """
    _require_lease_before_logging(test)
    pro = basics._prologue(test, f"prune-no-python-{tag}")
    logdir = pro.logdir
    planner, digest = _require_prune_planner(test, pro.cli, logdir)
    python = _python_bindings(pro.cli.parent.parent, pro.env.get("PATH", ""))
    restricted = _restricted_profile(test, pro.profile,
                                     demo.fresh_work(test, "native-prune-no-python-profile-") / "no-python-prune.sb",
                                     python.deny_rules)
    parent_profile = pro.profile
    pro.profile = restricted
    return pro, parent_profile, restricted, python, planner, digest


def _prune_evidence_files(stable: dict[str, Path], test_module: Path,
                          parent_profile: Path, restricted: Path,
                          planner: Path, sources: list[Path],
                          python_files: dict[str, Path]) -> dict[str, Path]:
    """Pure evidence-files-dict construction for `_record_prune_inputs`.

    `frontend_tools_path` is bound ONLY when that file exists, so
    native-only setup without the legacy tools record still hashes; when
    it exists the resulting dict is identical to the previous inline
    construction. Every other binding is unconditional.
    """
    files = dict(stable)
    files["no_python_prune_test_module"] = test_module
    files["parent_compiler_profile"] = parent_profile
    files["no_python_prune_profile"] = restricted
    files["installed_prune_planner"] = planner
    files["installed_prune_planner_sha256"] = planner.parent / PLANNER_SHA_REL.name
    for number, source in enumerate(sources):
        files[f"generated_source_{number}"] = source
    for name, path in python_files.items():
        if name == "frontend_tools_path" and not path.is_file():
            continue
        files[name] = path
    return files


def _record_prune_inputs(test: unittest.TestCase, pro, logdir: Path, planner: Path,
                         digest: str, python: PythonBindings, parent_profile: Path,
                         restricted: Path, commands: dict[str, list[str]],
                         sources: list[Path]) -> dict:
    files = _prune_evidence_files(
        basics._stable_files(pro), Path(__file__).resolve(strict=True),
        parent_profile, restricted, planner, sources, python.files)
    legacy = sorted(str(path.relative_to(python.prefix))
                    for path in (python.prefix / "libexec/ghc-jvm").rglob("*.py")
                    if path.is_file()) if (python.prefix / "libexec/ghc-jvm").is_dir() else []
    bindings = basics._record_inputs(test, logdir, files=files, commands=commands)
    (logdir / "no-python-prune-policy.json").write_text(json.dumps({
        "scope": "installed --prune path only",
        "prune_planner_digest": digest,
        "python_exec_denied": [str(path) for path in python.executables],
        "python_runtime_and_recorded_library_roots_denied": [str(path) for path in python.roots],
        "non_store_interpreters_exec_and_binary_denied_only": list(python.non_store),
        "installed_and_checkout_python_helpers_denied": [str(path) for path in python.helpers],
        "legacy_python_assets_in_prefix": legacy,
        "legacy_assets_required_for_proof": False,
        "recorded_interpreter": str(python.interpreter) if python.interpreter is not None else None,
        "path_clearing": "PATH retained; exclusion is by sandbox profile denies, never by PATH manipulation",
        "counterfactual": "same recorded interpreter and code must succeed under caller profile and fail under derived no-Python profile",
        "metadata_pruning_transport_S1": "tests/e2e/test_native_metadata_prune_transport.py (not this test)",
        "normal_non_prune_path": "tests/e2e/test_native_no_python_pipeline.py (not this test)",
        "asset_only_selection": "tests/e2e/test_native_without_python_assets.py (not this test)",
        "validator_boot_routes": "boot-validator lanes (not this test)",
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    return bindings


def _deny_witness(test: unittest.TestCase, pro, logdir: Path, work: Path,
                  parent_profile: Path, restricted: Path,
                  python: PythonBindings) -> None:
    """Witnessed counterfactual denial: the recorded interpreter (or, when
    the native-only receipt binds none, every PATH-exposed interpreter)
    must run under the caller profile and must NOT run under the derived
    no-Python profile. A PATH-only manipulation would prove nothing and is
    never claimed here.

    The library-READ side is pinned by exact per-recorded-path file-read
    denies (each recorded executable's store root, each recorded helper),
    checked below. There is no bound file-reader binary among the recorded
    inputs, so no behavioral read child can isolate read denial from exec
    denial here; the counterfactual child above witnesses exec denial
    behaviorally, while the probe below pins the read-rule coverage.
    Scope is recorded roots/helpers only: no global read exclusion beyond
    these denies is claimed."""
    test.assertTrue(python.executables,
                    f"no Python executables recorded for denial\nlog: {logdir}")
    interpreter = python.interpreter if python.interpreter is not None else sorted(python.executables)[0]
    base = demo.run_child(test, logdir, "python-base-control",
                          basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(parent_profile),
                                           str(interpreter), "-B", "-c", PROBE_CODE]),
                          work, PROBE_TIMEOUT, pro.env, tee_output=True)
    test.assertEqual(base.returncode, 0,
                     f"recorded Python interpreter did not run under caller profile\n"
                     f"stderr={base.stderr!r}\nlog: {logdir}")
    test.assertEqual(base.stdout, PROBE_OUT)
    test.assertEqual(base.stderr, b"")
    probe = demo.run_child(test, logdir, "python-denied-control",
                           basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted),
                                            str(interpreter), "-B", "-c", PROBE_CODE]),
                           work, PROBE_TIMEOUT, pro.env, tee_output=True)
    test.assertNotEqual(probe.returncode, 0,
                        "recorded Python interpreter unexpectedly ran in no-Python profile")
    test.assertNotIn(PROBE_OUT, probe.stdout,
                     "counterfactual Python code executed despite profile denies")
    # Library-READ coverage probe for the same recorded interpreter: a
    # store-backed interpreter's resolved store root must be covered by
    # an exact file-read subpath deny in the derived profile, while an
    # interpreter outside /nix/store carries an exact binary read-deny
    # (no derivable library root exists for it). Every recorded helper
    # must appear in a file-read deny. Static rule coverage, not a
    # behavioral read child: no bound file-reader binary exists among
    # the recorded inputs (see docstring), and the scope stays at
    # recorded roots/helpers only.
    witness_resolved = interpreter.resolve(strict=True)
    if str(witness_resolved) in python.non_store:
        test.assertIn(f'(deny file-read* (literal "{_safe_literal(witness_resolved)}"))',
                      python.deny_rules,
                      "non-store interpreter binary lacks a file-read deny\n"
                      f"log: {logdir}")
    else:
        witness_root = _store_root(witness_resolved)
        test.assertIn(witness_root, python.roots,
                      f"recorded interpreter library root is not denied: {witness_root}\nlog: {logdir}")
        test.assertIn(f'(deny file-read* (subpath "{_safe_literal(witness_root)}"))',
                      python.deny_rules,
                      "recorded interpreter library root lacks a file-read deny\n"
                      f"log: {logdir}")
    read_rules = [rule for rule in python.deny_rules if rule.startswith("(deny file-read*")]
    for helper in python.helpers:
        with test.subTest(helper=str(helper)):
            test.assertTrue(any(str(helper) in rule for rule in read_rules),
                            f"recorded Python helper lacks a file-read deny: {helper}\nlog: {logdir}")


def _check_clean_launch(test: unittest.TestCase, pro, logdir: Path, label: str,
                        copied: Path, elsewhere: Path, expected: bytes) -> None:
    tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
    copied_before = demo.snapshot_tree(elsewhere)
    result = basics._run_jar(test, pro, label,
                             [str(pro.java), "-jar", str(copied)], elsewhere)
    test.assertEqual(result.returncode, 0, f"{label} status={result.returncode}\nlog: {logdir}")
    test.assertEqual(result.stdout, expected, f"{label} stdout={result.stdout!r}\nlog: {logdir}")
    test.assertEqual(len(result.stdout), len(expected), f"{label} stdout length drift\nlog: {logdir}")
    test.assertEqual(result.stderr, b"", f"{label} stderr={result.stderr!r}\nlog: {logdir}")
    test.assertEqual(demo.snapshot_tree(elsewhere), copied_before,
                     f"{label} changed its copied-only directory\nlog: {logdir}")
    tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
    home_delta = sorted(demo.snapshot_tree(pro.home) - home_before)
    test.assertEqual((tmp_delta, home_delta), ([], []),
                     f"{label} left temp/home files: {(tmp_delta, home_delta)!r}\nlog: {logdir}")


class NativePruneNoPythonPipeline(unittest.TestCase):
    def test_prune_no_python_fresh_changed(self) -> None:
        pro, parent_profile, restricted, python, planner, digest = _admitted_setup(self, "fresh")
        logdir = pro.logdir
        self.assertTrue(python.executables,
                        f"no Python executables recorded for denial\nlog: {logdir}")
        work = demo.fresh_work(self, "native-prune-no-python-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        self.assertEqual(main_source.read_text(encoding="utf-8"), MAIN_SRC)
        self.assertEqual(greeting_source.read_text(encoding="utf-8"), GREETING_SRC)

        elsewhere_a = demo.fresh_work(self, "native-prune-no-python-run-a-")
        elsewhere_b = demo.fresh_work(self, "native-prune-no-python-run-b-")
        elsewhere_c = demo.fresh_work(self, "native-prune-no-python-run-c-")
        copied_a, copied_b, copied_c = elsewhere_a / "Main.jar", elsewhere_b / "Main.jar", elsewhere_c / "Main.jar"
        compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1",
                        "--prune", "Main.hs", "-o", "Main.jar"]
        commands = {
            "python_base_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(parent_profile),
                                    str(python.interpreter or sorted(python.executables)[0]),
                                    "-B", "-c", PROBE_CODE],
            "python_denied_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted),
                                      str(python.interpreter or sorted(python.executables)[0]),
                                      "-B", "-c", PROBE_CODE],
            "compile": compile_argv,
            "run_a": [str(pro.java), "-jar", str(copied_a)],
            "run_b": [str(pro.java), "-jar", str(copied_b)],
            "compile_changed": compile_argv,
            "run_changed": [str(pro.java), "-jar", str(copied_c)],
        }
        commands["required_compile_launcher"] = basics._limited(
            [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted), *compile_argv])
        # Mutable build inputs are deliberately unbound here: the greeting
        # source is rewritten mid-leg, and a binding would trip on the
        # rewrite. Evidence is preserved via retain_build instead.
        bindings = _record_prune_inputs(self, pro, logdir, planner, digest, python,
                                        parent_profile, restricted, commands, [])

        _deny_witness(self, pro, logdir, work, parent_profile, restricted, python)

        tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        compile_result = _prune_compile(self, pro, logdir, "compile-no-python-prune",
                                        restricted, compile_argv, work)
        demo.retain_build(logdir, "compile-no-python-prune", main_source, greeting_source, work / "Main.jar")
        self.assertEqual(compile_result.returncode, 0,
                         f"native --prune compile failed with Python denied; Python may be a real dependency\n"
                         f"stderr={compile_result.stderr!r}\nlog: {logdir}")
        compile_partials = sorted(path for path in demo.snapshot_tree(work)
                                  if path.endswith(".building") or ".staging-" in path
                                  or "scratch" in path.lower())
        self.assertEqual(compile_partials, [],
                         f"compile left owned partials: {compile_partials!r}\nlog: {logdir}")
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(pro.home) - home_before)
        self.assertEqual((tmp_delta, home_delta), ([], []),
                         f"compile left temp/home files: {(tmp_delta, home_delta)!r}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"native compiler did not produce Main.jar\nlog: {logdir}")
        first_bytes = jar.read_bytes()

        for label, copied, elsewhere in (("run_a", copied_a, elsewhere_a),
                                         ("run_b", copied_b, elsewhere_b)):
            basics._place_only_jar(self, pro, jar, copied)
            _check_clean_launch(self, pro, logdir, label, copied, elsewhere, EXPECTED)

        greeting_source.write_text(CHANGED_GREETING_SRC, encoding="utf-8")
        changed_result = _prune_compile(self, pro, logdir, "compile-no-python-prune-changed",
                                        restricted, compile_argv, work)
        demo.retain_build(logdir, "compile-no-python-prune-changed",
                          main_source, greeting_source, work / "Main.jar")
        self.assertEqual(changed_result.returncode, 0,
                         f"changed --prune recompile rc={changed_result.returncode}\nlog: {logdir}")
        second_bytes = jar.read_bytes()
        self.assertNotEqual(first_bytes, second_bytes,
                            f"recompile did not change jar bytes\nlog: {logdir}")
        basics._place_only_jar(self, pro, jar, copied_c)
        _check_clean_launch(self, pro, logdir, "run_changed", copied_c, elsewhere_c, CHANGED_OUT)
        basics._assert_file_bindings(self, bindings)

    def test_prune_no_python_failure_atomicity(self) -> None:
        pro, parent_profile, restricted, python, planner, digest = _admitted_setup(self, "atomicity")
        logdir = pro.logdir
        self.assertTrue(python.executables,
                        f"no Python executables recorded for denial\nlog: {logdir}")
        compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1",
                        "--prune", "Main.hs", "-o", "Main.jar"]

        bad_work = demo.fresh_work(self, "native-prune-no-python-bad-")
        (bad_work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        witness_argv = str(python.interpreter or sorted(python.executables)[0])
        bad_commands: dict[str, list[str]] = {
            "python_base_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(parent_profile),
                                    witness_argv, "-B", "-c", PROBE_CODE],
            "python_denied_control": [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted),
                                      witness_argv, "-B", "-c", PROBE_CODE],
            "compile_bad_fresh": compile_argv,
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
        }
        bad_commands["required_compile_launcher"] = basics._limited(
            [jvm_sandbox.SANDBOX_EXEC, "-f", str(restricted), *compile_argv])
        # The bad-fresh source is never rewritten, so binding it is stable.
        bad_bindings = _record_prune_inputs(self, pro, logdir, planner, digest, python,
                                            parent_profile, restricted, bad_commands,
                                            [bad_work / "Main.hs"])
        _deny_witness(self, pro, logdir, bad_work, parent_profile, restricted, python)
        tmp_before = demo.snapshot_tree(pro.tmp)
        bad_fresh = _prune_compile(self, pro, logdir, "compile-bad-fresh",
                                   restricted, compile_argv, bad_work)
        demo.retain_build(logdir, "compile-bad-fresh", bad_work / "Main.hs", bad_work / "Main.jar")
        self.assertNotEqual(bad_fresh.returncode, 0, "bad source must fail")
        self.assertFalse((bad_work / "Main.jar").exists(),
                         f"failed fresh --prune build left Main.jar\nlog: {logdir}")
        self.assertFalse((bad_work / "Main.jar.building").exists(),
                         f"failed fresh --prune build left Main.jar.building\nlog: {logdir}")
        leftovers = sorted(p for p in demo.snapshot_tree(bad_work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "bad-work-listing.txt").write_text(
            "\n".join(sorted(demo.snapshot_tree(bad_work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed fresh --prune build left partials: {leftovers}\nlog: {logdir}")
        tmp_new = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
        self.assertEqual(tmp_new, [],
                         f"failed fresh --prune build left owned-TMPDIR entries: {tmp_new}\nlog: {logdir}")

        work = demo.fresh_work(self, "native-prune-no-python-neg-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "native-prune-no-python-neg-run-")
        copied = elsewhere / "Main.jar"
        neg_commands: dict[str, list[str]] = {
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
            "run_preserved": [str(pro.java), "-jar", str(copied)],
        }
        neg_commands["required_compile_launcher"] = bad_commands["required_compile_launcher"]
        # Mutable build inputs are deliberately unbound here: Main.hs is
        # rewritten to BAD_SRC mid-leg. Evidence is preserved via retain_build.
        neg_bindings = _record_prune_inputs(self, pro, logdir, planner, digest, python,
                                            parent_profile, restricted, neg_commands, [])
        ok = _prune_compile(self, pro, logdir, "compile-ok", restricted, compile_argv, work)
        demo.retain_build(logdir, "compile-ok", main_source, greeting_source, work / "Main.jar")
        self.assertEqual(ok.returncode, 0, f"compile-ok rc={ok.returncode}\nlog: {logdir}")
        good = (work / "Main.jar").read_bytes()
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        main_source.write_text(BAD_SRC, encoding="utf-8")
        bad = _prune_compile(self, pro, logdir, "compile-bad-rebuild",
                             restricted, compile_argv, work)
        demo.retain_build(logdir, "compile-bad-rebuild", main_source, greeting_source, work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0, "bad source must fail")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed --prune rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        _check_clean_launch(self, pro, logdir, "run_preserved", copied, elsewhere, EXPECTED)
        basics._assert_file_bindings(self, bad_bindings)
        basics._assert_file_bindings(self, neg_bindings)


class PruneNoPythonPureControls(unittest.TestCase):
    def test_exact_protected_launcher_is_accepted(self) -> None:
        profile = Path("/owned/no-python-prune.sb")
        compiler = ["/installed/bin/native-cli", "+RTS", "-M384m", "-RTS", "-O1",
                    "--prune", "Main.hs", "-o", "Main.jar"]
        launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *compiler])
        result = subprocess.CompletedProcess(launcher, 0, b"", b"")
        _assert_compiler_profile_applied(self, result, profile, compiler)

    def test_direct_native_bypass_is_refused_even_after_success(self) -> None:
        compiler = ["/installed/bin/native-cli", "+RTS", "-M384m", "-RTS", "-O1",
                    "--prune", "Main.hs", "-o", "Main.jar"]
        result = subprocess.CompletedProcess(basics._limited(compiler), 0, b"", b"")
        with self.assertRaisesRegex(AssertionError, "profile not applied"):
            _assert_compiler_profile_applied(self, result, Path("/owned/no-python-prune.sb"), compiler)

    def test_wrong_profile_is_refused(self) -> None:
        compiler = ["/installed/bin/native-cli", "+RTS", "-M384m", "-RTS", "-O1",
                    "--prune", "Main.hs", "-o", "Main.jar"]
        launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", "/owned/parent.sb", *compiler])
        with self.assertRaisesRegex(AssertionError, "profile not applied"):
            _assert_compiler_profile_applied(self, subprocess.CompletedProcess(launcher, 0),
                                             Path("/owned/no-python-prune.sb"), compiler)

    def test_altered_compiler_argv_is_refused(self) -> None:
        profile = Path("/owned/no-python-prune.sb")
        compiler = ["/installed/bin/native-cli", "+RTS", "-M384m", "-RTS", "-O1",
                    "--prune", "Main.hs", "-o", "Main.jar"]
        altered_variants = [
            ["/other/bin/native-cli", *compiler[1:]],
            [compiler[0], *compiler[1:5], "Main.hs", "-o", "Main.jar"],
            [*compiler, "--prune"],
            [compiler[0], "Main.hs"],
        ]
        for altered in altered_variants:
            with self.subTest(altered=altered):
                launcher = basics._limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *altered])
                with self.assertRaisesRegex(AssertionError, "profile not applied"):
                    _assert_compiler_profile_applied(self, subprocess.CompletedProcess(launcher, 0),
                                                     profile, compiler)

    def test_unavailable_or_invalid_launcher_args_are_refused(self) -> None:
        compiler = ["/installed/bin/native-cli", "--prune", "Main.hs"]
        for result in (object(), subprocess.CompletedProcess(None, 0),
                       subprocess.CompletedProcess("sandbox-exec -f no-python-prune.sb", 0),
                       subprocess.CompletedProcess([], 0),
                       subprocess.CompletedProcess([b"/usr/bin/sandbox-exec"], 0),
                       subprocess.CompletedProcess([1], 0)):
            with self.subTest(result=result):
                with self.assertRaisesRegex(AssertionError, "profile not applied"):
                    _assert_compiler_profile_applied(self, result, Path("/owned/no-python-prune.sb"), compiler)

    def test_profile_builder_keeps_counterfactual_denial_and_scope(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        heavy = {node.name: node for node in tree.body if isinstance(node, ast.ClassDef)
                 and node.name == "NativePruneNoPythonPipeline"}
        assert heavy, "heavy pipeline class missing"
        methods = {node.name: ast.get_source_segment(text, node)
                   for node in heavy["NativePruneNoPythonPipeline"].body
                   if isinstance(node, ast.FunctionDef)}
        for name, source in methods.items():
            assert source is not None
            self.assertIn("_admitted_setup", source, name)
            self.assertIn("_deny_witness", source, name)
            self.assertIn("_prune_compile", source, name)
            self.assertIn("required_compile_launcher", source, name)
            self.assertIn("--prune", source, name)
            self.assertTrue("basics._run_jar" in source or "_check_clean_launch" in source,
                            f"{name}: copied jars must run through the deny-default jar runner")
            self.assertNotIn("demo.run_child", source,
                             f"{name}: children run only through _prune_compile/_deny_witness/_check_clean_launch")
            self.assertNotIn("basics._compile(", source,
                             f"{name}: must not route through the bypass-restoring _compile boundary")
            self.assertNotIn("fixtures", source, name)
        setup = ast.get_source_segment(
            text, next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                       and node.name == "_admitted_setup"))
        assert setup is not None
        for marker in ("basics._prologue", "_require_prune_planner",
                       "_python_bindings", "_restricted_profile"):
            self.assertIn(marker, setup)
        witness = ast.get_source_segment(
            text, next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                       and node.name == "_deny_witness"))
        assert witness is not None
        for marker in ("python-denied-control", "python-base-control", "PROBE_OUT"):
            self.assertIn(marker, witness)
        self.assertIn("metadata_pruning_transport_S1", text)

    def test_restricted_profile_appends_denies_without_mutating_caller_profile(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="prune-no-python-profile-check-") as raw:
            root = Path(raw)
            base = root / "parent.sb"
            output = root / "no-python-prune.sb"
            original = "(version 1)\n(deny default)\n(allow process-exec (literal \"/bin/example\"))\n"
            base.write_text(original, encoding="utf-8")
            denies = ['(deny process-exec (literal "/nix/store/python"))',
                      '(deny file-read* (subpath "/nix/store/python"))']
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
        self.assertIn("_store_root", segment)
        self.assertNotIn("/nix/store/*", segment)
        self.assertNotIn("rglob(\"*python*\")", segment)


if __name__ == "__main__":
    unittest.main()
