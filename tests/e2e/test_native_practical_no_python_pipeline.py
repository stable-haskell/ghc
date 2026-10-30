# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed --prune practical no-production-Python acceptance (leased heavy).

Current acceptance decision (2026-10-30, Root 57fcc0aab): practical
no-production-Python dependency acceptance replaces the whole-CLI
nested-sandbox exclusion proof. The old nested failures are historical
platform evidence, never passes, and no longer gate Goal 0029. Global
OS-level Python execution/read prohibition is NOT required.

This is the ONE maintained practical case. It decorates the existing
installed --prune assets-absent legs rather than duplicating the
compiler pipeline, supervisor, or oracle:

* Authenticated copied installation with Python driver/helper assets
  ABSENT (same native-only fixture record + ``verify_native_only_fixture``
  gate as ``test_native_prune_without_python_assets``; same installed
  ``--prune`` planner gate, same fresh Main+Greeting sources, same
  failed-fresh/failed-rebuild atomicity, same copied-only JAR launches
  with exact bytes, empty stderr, exit 0).
* NEW practical coverage only: failing invocation-recording
  ``python``/``python3``/versioned shims FIRST on PATH (owned test env,
  never a Nix-store or global replacement), plus inspection of bound
  executable/dependency records and OBSERVED harness-level outer-command
  records for ABSOLUTE interpreters. PATH shims alone are insufficient;
  absolute paths bypass PATH, so absolute interpreters are checked by
  basename-exact argv[0] scan of every bound command, by exact-string
  absence of the receipt-bound interpreter in every bound command, and
  by a general absolute-interpreter token scan of every observed
  ``*.command.txt``, not by interception.
* Already-valid assets-absence/prune/publication/JAR evidence is carried
  by exact binding (fixture record, component lineage, scoped admitted
  runs below); this file adds only the missing shim/absolute-command
  evidence. Cases and recipes are not conflated when inputs change: the
  heavy legs reuse the exact ``pipe`` sources/argv, asserted byte-equal
  in the pure controls.

Scope and limits (practical, not proof): shim traps cover bare PATH
names only; absolute-interpreter coverage is by bound-record plus
observed outer-command inspection. Observed ``*.command.txt`` records
are harness-level outer commands ONLY (the direct CLI/java children the
harness spawned: compile argv, installed-java probe, ``java -jar``
launches); they do NOT cover inner descendant argv of the native driver
binary. Product callgraph review (native-hs/native-driver/SourceToJar):
the installed CLI is a native Mach-O binary (not a script); its known
descendants are the frontend executable, the assembler/clang exec chain,
the native prune planner, the supervisor, and install-bound java --
bound as executable records (native_cli, java) plus the receipt-bound
provenance interpreter, never launched through a python name. Remaining
observation limit: inner descendant argv is not captured by harness
records, and no tracer is added (out of scope: no new
tracer/policy-framework/universal-proof or production telemetry). The
harness Python running this unittest file is independent test tooling,
never a production dependency, and is kept out of every bound
production command. No universal interception or zero-missed-process
claim; no new deny-policy framework. Product stage hermeticity is not
altered to set traps: the pinned stage env may derive its own PATH, so
bound commands are inspected as well.

Carried exact bindings (not re-executed here):

* fixture
  ``/private/tmp/jvm-ghc-0029-admitted/shell-tmp/native-only-pruning-6a064-assets/fixture.json``
* installed CLI
  ``.../native-only-pruning-6a064-assets/install/bin/jvm-unknown-java25-ghc``
* caller-bound compiler profile
  ``/private/tmp/jvm-ghc-0029-admitted/compiler-fp-native-reference-3.sb``
* component lineage ``component-lineage.json`` in the fixture dir:
  compiler ``92b00f346db164319cef9c3b07bee730d3ec8454``,
  planner ``6a0642b9b`` /
  ``e09fa51150a2cd722f12fdb7c5cc49f24e0b3a575e2900723d264966a94db0bb``
  (authentic ``planner_sha256`` read off that file; see
  ``LINEAGE_PLANNER_SHA256``)
* scoped admitted runs ``/private/tmp/jvm-ghc-pruning-6a064-fresh-changed-1``
  (211.264s) and ``-atomicity-1`` (137.426s); ordinary asset absence
  ``/private/tmp/jvm-ghc-native-only-assets-92b0-1`` (166.169s).

The ONE maintained focused heavy selector (fresh+changed, ~211s) for
Root's Make wiring::

  python3 -B -m unittest -v \
    test_native_practical_no_python_pipeline.PracticalNoPythonPipeline.test_practical_fresh_changed

The atomicity leg stays optional and is NOT part of the maintained
selector: its exact-bound already-PASS (137.426s failed-fresh/rebuild
preservation) is reused by binding rather than rerun, so both heavy
legs are never run together past the work cap. Keep the atomicity case
for diagnosis; do not make repeated unchanged broad checks gate.

All heavy execution (GHC/javac/java/JVM/sandbox/install/frontend/native
oracle) stays under the Root-owned admitted lease; a skip is loud and is
NOT acceptance.
"""
from __future__ import annotations

# Authentic planner binding, read off the fixture's component-lineage.json
# (planner_sha256). Kept as a literal so unleased pure controls can cite
# it without the admitted paths; test_carried_bindings_are_exact checks it
# against that file whenever the admitted fixture is present.
LINEAGE_PLANNER_SHA256 = (
    "e09fa51150a2cd722f12fdb7c5cc49f24e0b3a575e2900723d264966a94db0bb"
)
import ast
import hashlib
import importlib.util
import json
import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, relative: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / relative)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


assets = _load("practical_no_python_assets",
               "tests/e2e/test_native_without_python_assets.py")
pipe = _load("practical_no_python_prune_conventions",
             "tests/e2e/test_native_prune_no_python_pipeline.py")
helpers, demo = pipe.basics, pipe.demo
evidence = _load("practical_no_python_evidence",
                 "tests/e2e/practical_no_python_evidence.py")


def _timing_helpers():
    spec = importlib.util.spec_from_file_location(
        "practical_no_python_timings",
        ROOT / "tests/e2e/test_native_installed_cli_timings.py")
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


MAIN_SRC = pipe.MAIN_SRC
GREETING_SRC = pipe.GREETING_SRC
CHANGED_GREETING_SRC = pipe.CHANGED_GREETING_SRC
BAD_SRC = pipe.BAD_SRC
EXPECTED = pipe.EXPECTED
CHANGED_OUT = pipe.CHANGED_OUT

COMPILE_ARGV_TAIL = ["+RTS", "-M384m", "-RTS", "-O1",
                     "--timings", "--prune", "Main.hs", "-o", "Main.jar"]

CARRIED = {
    "fixture": ("/private/tmp/jvm-ghc-0029-admitted/shell-tmp/"
                "native-only-pruning-6a064-assets/fixture.json"),
    "installed_cli_relative": "install/bin/jvm-unknown-java25-ghc",
    "compiler_profile": "/private/tmp/jvm-ghc-0029-admitted/compiler-fp-native-reference-3.sb",
    "component_lineage": ("component-lineage.json in the fixture dir: "
                          "compiler 92b00f346db164319cef9c3b07bee730d3ec8454, "
                          "planner 6a0642b9b / planner_sha256 "
                          + LINEAGE_PLANNER_SHA256),
    "scoped_fresh_changed_run": "/private/tmp/jvm-ghc-pruning-6a064-fresh-changed-1",
    "scoped_atomicity_run": "/private/tmp/jvm-ghc-pruning-6a064-atomicity-1",
    "ordinary_asset_absence_run": "/private/tmp/jvm-ghc-native-only-assets-92b0-1",
    "acceptance_decision": "Root 57fcc0aab (2026-10-30 practical no-Python acceptance)",
}


def _compile_argv(cli: Path) -> list[str]:
    """The single exact --prune compile argv, direct trusted CLI, unwrapped."""
    return [str(cli), *COMPILE_ARGV_TAIL]


def _admitted(test: unittest.TestCase, tag: str):
    """Refusal-ordered admission: lease, native-only record, CLI, planner.

    Same order as the retained assets-absent lane: lease + installed-CLI
    + caller-profile gate (loud skip, NOT acceptance), native-only
    fixture record gate (the legacy record is REFUSED here), case log +
    sealed env + installed-java probe via the shared prologue, declared
    --prune planner gate. The java probe is the first child; every
    refusal above precedes it. No sandbox wrapper is introduced.
    """
    if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
        test.skipTest("NOT ACCEPTANCE: admitted native controller required")
    raw_legacy = os.environ.get(assets.LEGACY_FIXTURE_ENV, "")
    raw_native_only = os.environ.get(assets.NATIVE_ONLY_FIXTURE_ENV, "")
    test.assertFalse(bool(raw_legacy),
                     f"this lane requires the native-only record: refusing legacy {assets.LEGACY_FIXTURE_ENV}")
    test.assertTrue(bool(raw_native_only) and Path(raw_native_only).is_absolute(),
                    f"leased run requires Root-bound {assets.NATIVE_ONLY_FIXTURE_ENV}")
    configured = os.environ.get("GHC_JVM_DEMO_CMD", "")
    test.assertTrue(configured and Path(configured).is_absolute(),
                    "Root must bind the prepared copied native CLI before admission")
    record, cli = Path(raw_native_only), Path(configured)
    snapshot = assets.verify_native_only_fixture(record, cli)
    pro = helpers._prologue(test, f"practical-no-python-{tag}")
    test.assertEqual(pro.cli, cli)
    for key in ("GHC_JVM_HOME", "PYTHONPATH"):
        test.assertNotIn(key, pro.env)
    planner, digest = pipe._require_prune_planner(test, pro.cli, pro.logdir)
    return record, cli, snapshot, pro, planner, digest


def _install_shims_and_probe(test: unittest.TestCase, pro, logdir: Path):
    """Owned failing shims FIRST on PATH; negative self-probe; clean log.

    The probe runs the owned ``python3`` shim directly (a test-owned
    shell child, not a product stage) and must fail with the shim exit
    code while recording exactly one invocation; the log is then cleared
    so any later hit is production traffic. The harness Python running
    this file is independent test tooling and is never consulted here.
    """
    shim_dir = demo.fresh_work(test, "practical-no-python-shims-")
    log_path = evidence.install_recording_shims(shim_dir)
    pro.env = evidence.shim_env(pro.env, shim_dir, log_path)
    test.assertTrue(str(shim_dir) in pro.env["PATH"].split(os.pathsep)[0:1],
                    "owned shims must be FIRST on PATH")
    result = evidence.probe_shim_records_and_fails(shim_dir, log_path, pro.env)
    test.assertEqual(result.returncode, evidence.SHIM_EXIT_CODE)
    test.assertNotIn(b"must-run", result.stdout.encode()
                     if isinstance(result.stdout, str) else result.stdout)
    evidence.clear_shim_log(log_path)
    evidence.assert_no_shim_hits(test, log_path, "post-probe")
    (logdir / "shim.probe.txt").write_text(
        f"shim_dir={shim_dir}\nexit={result.returncode}\ncleared=True\n",
        encoding="utf-8")
    return shim_dir, log_path


def _shim_script_files(shim_dir: Path) -> dict[str, Path]:
    """Immutable per-shim script files for input binding.

    Binds each installed shim SCRIPT (immutable after install) by its own
    path: ``helpers._record_inputs`` hashes every bound path with
    ``_file_binding`` (read_bytes), so the shim DIRECTORY itself and the
    MUTABLE invocation log must never be bound -- the directory raises
    IsADirectoryError and the log changes on every hit. The log is an
    observed output: it is preserved into the case log and asserted empty
    by ``_assert_no_production_python`` instead.
    """
    return {f"shim_{name}": Path(shim_dir) / name
            for name in evidence.SHIM_NAMES}


def _receipt_interpreter(prefix: Path) -> str | None:
    """Return the receipt-bound absolute interpreter path, if any.

    The installed validation receipt may bind a build-time Python
    interpreter as provenance (a record role). That binding is exactly
    what absolute-path inspection must cover: the path is returned so
    callers can assert its absence from every bound and observed
    production command.
    """
    receipt_path = prefix / "share/ghc-jvm/validation-receipt.json"
    if not receipt_path.is_file():
        return None
    try:
        receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
    except (ValueError, OSError):
        return None
    if not isinstance(receipt, dict):
        return None
    binding = receipt.get("interpreter")
    if not isinstance(binding, dict):
        return None
    value = binding.get("executable")
    if not isinstance(value, str) or not value.startswith("/"):
        return None
    return value


def _observed_command_texts(logdir: Path) -> list[tuple[str, str]]:
    """Owned observed child-command records (``*.command.txt``) in the log."""
    texts: list[tuple[str, str]] = []
    for path in sorted(logdir.glob("*.command.txt")):
        try:
            texts.append((path.name, path.read_text(encoding="utf-8", errors="replace")))
        except OSError:
            continue
    return texts


def _assert_no_production_python(test: unittest.TestCase, prefix: Path,
                                 commands: dict[str, list[str]],
                                 logdir: Path, shim_log: Path,
                                 label: str) -> dict:
    """Practical absolute-interpreter inspection (no interception claim).

    * PATH-shim log must be empty: no production child resolved a bare
      ``python*`` name through the owned shims. The raw log is preserved
      into the case log as evidence alongside the assertion.
    * No bound production command may name an absolute Python
      interpreter as its executable (argv[0] basename-exact scan; never
      substring matching on filenames or source strings).
    * The receipt-bound absolute interpreter (a provenance record, not
      an invocation) must appear in NO bound command and NO observed
      outer-command record.
    * Observed ``*.command.txt`` records must be NONEMPTY (otherwise the
      scan below is vacuous) and must name NO absolute Python
      interpreter executable anywhere in their text -- a general token
      scan, not just the receipt-bound path, since wrapper argv can
      contain absolutes. These records are harness-level outer commands
      only (direct CLI/java children); they do not cover inner driver
      descendant argv (see module docstring for that limit).
    * The installed asset scan must report absent Python
      driver/helper assets.
    Returns the asset report plus the receipt interpreter for the log.
    """
    evidence.assert_no_shim_hits(test, shim_log, f"{label} shim log")
    try:
        raw_log = shim_log.read_text(encoding="utf-8", errors="replace")
    except OSError:
        raw_log = ""
    (logdir / f"shim.invocations.{label}.txt").write_text(raw_log, encoding="utf-8")
    evidence.assert_no_absolute_python_in_commands(test, commands, label)
    interpreter = _receipt_interpreter(prefix)
    bound_argv = [part for argv in commands.values() for part in argv]
    if interpreter is not None:
        test.assertTrue(Path(interpreter).is_absolute(),
                        f"receipt interpreter binding must be absolute: {interpreter!r}")
        test.assertNotIn(interpreter, bound_argv,
                         f"{label}: receipt-bound interpreter in bound commands: {interpreter}")
    observed = _observed_command_texts(logdir)
    test.assertTrue(observed,
                    f"{label}: no observed *.command.txt records; "
                    "absolute-interpreter inspection would be vacuous")
    evidence.assert_no_absolute_python_in_texts(test, observed, label)
    if interpreter is not None:
        for name, text in observed:
            test.assertNotIn(interpreter, text,
                             f"{label}: receipt-bound interpreter in observed {name}")
    asset_report = evidence.scan_install_for_python_assets(prefix)
    test.assertEqual(asset_report["py_files"], [],
                     f"{label}: installed Python helpers present: {asset_report['py_files']}")
    test.assertFalse(asset_report["validator_pythonpath_exists"],
                     f"{label}: validator-pythonpath record present")
    test.assertFalse(asset_report["jstg2_exists"],
                     f"{label}: installed jstg2 helper package present")
    test.assertEqual(asset_report["shebang_python_hits"], [],
                     f"{label}: python-shebang executables: {asset_report['shebang_python_hits']}")
    harness = sys.executable
    test.assertNotIn(harness, bound_argv,
                     "harness Python must not appear in bound production commands")
    return {"asset_report": asset_report, "receipt_interpreter": interpreter,
            "observed_command_files": [name for name, _ in observed]}


def _check_native_boot_binding(test: unittest.TestCase, prefix: Path,
                               logdir: Path, label: str) -> str | None:
    """Bind the installed native boot validation receipt (file check only).

    The ``boot-native-receipt.json`` + ``.sha256`` pair binds the same
    copied prefix the CLI runs from; the digest must match the receipt
    bytes. No execution: the installed-java probe in the prologue is
    the runtime half of boot validation/reuse, and the successful
    --prune compiles below reuse that same validated prefix.
    """
    receipt = prefix / "share/ghc-jvm/boot-native-receipt.json"
    digest_record = prefix / "share/ghc-jvm/boot-native-receipt.json.sha256"
    test.assertEqual(receipt.is_file(), digest_record.is_file(),
                     "boot-native receipt and digest record must appear together")
    if not receipt.is_file():
        (logdir / f"boot-native.{label}.txt").write_text("absent\n", encoding="utf-8")
        return None
    receipt_bytes = receipt.read_bytes()
    digest = hashlib.sha256(receipt_bytes).hexdigest()
    test.assertEqual(digest_record.read_text(encoding="utf-8"), digest + "\n",
                     "boot-native receipt digest does not match its bytes")
    (logdir / f"boot-native.{label}.txt").write_text(
        f"digest={digest}\n", encoding="utf-8")
    return digest


def _assert_traversal(test: unittest.TestCase, timings, result, label: str) -> None:
    """Timing completeness only; not a lowering-backend identification."""
    record = timings._parse_timings(result.stderr)
    test.assertTrue(record["events"], f"{label} compile emitted no timing events")
    test.assertEqual(record["issues"], [],
                     f"{label} compile timing stream is incomplete or malformed")


def _assert_no_partials(test: unittest.TestCase, work: Path, label: str) -> None:
    partials = sorted(path for path in demo.snapshot_tree(work)
                      if path.endswith(".building") or ".staging-" in path
                      or "scratch" in path.lower())
    test.assertEqual(partials, [], f"{label} left owned partials: {partials!r}")


class PracticalNoPythonPipeline(unittest.TestCase):
    def test_practical_fresh_changed(self) -> None:
        record, cli, snapshot, pro, planner, digest = _admitted(self, "fresh")
        logdir = pro.logdir
        timings = _timing_helpers()

        def _recheck_fixture_snapshot() -> None:
            rechecked = assets.verify_native_only_fixture(record, cli)
            self.assertEqual(rechecked, snapshot)
        self.addCleanup(_recheck_fixture_snapshot)

        shim_dir, shim_log = _install_shims_and_probe(self, pro, logdir)
        prefix = pro.cli.parent.parent
        boot_digest = _check_native_boot_binding(self, prefix, logdir, "fresh")

        work = demo.fresh_work(self, "practical-no-python-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        source_evidence = demo.fresh_work(self, "practical-no-python-inputs-")
        (source_evidence / "Main.hs").write_bytes(MAIN_SRC.encode("utf-8"))
        (source_evidence / "Greeting.hs").write_bytes(GREETING_SRC.encode("utf-8"))
        (source_evidence / "Greeting.changed.hs").write_bytes(CHANGED_GREETING_SRC.encode("utf-8"))

        compile_argv = _compile_argv(pro.cli)
        elsewhere_a = demo.fresh_work(self, "practical-no-python-run-a-")
        elsewhere_b = demo.fresh_work(self, "practical-no-python-run-b-")
        elsewhere_c = demo.fresh_work(self, "practical-no-python-run-c-")
        copied_a, copied_b, copied_c = elsewhere_a / "Main.jar", elsewhere_b / "Main.jar", elsewhere_c / "Main.jar"
        commands = {
            "compile": compile_argv,
            "run_a": [str(pro.java), "-jar", str(copied_a)],
            "run_b": [str(pro.java), "-jar", str(copied_b)],
            "compile_changed": compile_argv,
            "run_changed": [str(pro.java), "-jar", str(copied_c)],
        }
        files = helpers._stable_files(pro)
        files.update({
            "practical_no_python_test": Path(__file__).resolve(),
            "practical_no_python_evidence": Path(evidence.__file__).resolve(strict=True),
            "timings_helper": Path(timings.__file__).resolve(strict=True),
            "prepared_fixture": record,
            "original_native_cli": Path(snapshot["original"]) / snapshot["cli_relative"],
            "installed_prune_planner": planner,
            "installed_prune_planner_sha256": planner.parent / pipe.PLANNER_SHA_REL.name,
            "hello_main_source": source_evidence / "Main.hs",
            "hello_greeting_source": source_evidence / "Greeting.hs",
            "changed_greeting_source": source_evidence / "Greeting.changed.hs",
        })
        files.update(_shim_script_files(shim_dir))
        bindings = helpers._record_inputs(self, logdir, files=files, commands=commands)
        (logdir / "practical-no-python-scope.json").write_text(json.dumps({
            "scope": "installed --prune on native-only copy + failing PATH shims + absolute-interpreter inspection",
            "prune_planner_digest": digest,
            "boot_native_digest": boot_digest,
            "outer_sandbox_wrapper": None,
            "strong_whole_cli_denial": "retired as a gate by the 2026-10-30 decision; historical only",
            "carried": CARRIED,
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        result = helpers._compile(self, pro, "compile-practical-no-python",
                                  compile_argv, work)
        demo.retain_build(logdir, "compile-practical", main_source, greeting_source, work / "Main.jar")
        self.assertEqual(result.returncode, 0,
                         f"fresh copied-prefix --prune compile failed: {result.stderr!r}; {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), "fresh --prune compile did not create Main.jar")
        _assert_no_partials(self, work, "fresh --prune compile")
        self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
        self.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
        first_bytes = jar.read_bytes()
        _assert_traversal(self, timings, result, "fresh --prune")

        for label, copied, elsewhere in (("run_a", copied_a, elsewhere_a),
                                         ("run_b", copied_b, elsewhere_b)):
            helpers._place_only_jar(self, pro, jar, copied)
            pipe._check_clean_launch(self, pro, logdir, label, copied, elsewhere, EXPECTED)

        greeting_source.write_text(CHANGED_GREETING_SRC, encoding="utf-8")
        changed = helpers._compile(self, pro, "compile-practical-no-python-changed",
                                   compile_argv, work)
        demo.retain_build(logdir, "compile-practical-changed",
                          main_source, greeting_source, work / "Main.jar")
        self.assertEqual(changed.returncode, 0,
                         f"changed --prune recompile failed: {changed.stderr!r}; {logdir}")
        second_bytes = jar.read_bytes()
        self.assertNotEqual(first_bytes, second_bytes,
                            "changed source re-used the prior compiled JAR")
        _assert_no_partials(self, work, "changed --prune compile")
        _assert_traversal(self, timings, changed, "changed --prune")
        helpers._place_only_jar(self, pro, jar, copied_c)
        pipe._check_clean_launch(self, pro, logdir, "run_changed", copied_c, elsewhere_c, CHANGED_OUT)

        inspection = _assert_no_production_python(
            self, prefix, commands, logdir, shim_log, "fresh-changed")
        evidence.write_compact_report(
            logdir, scope="installed --prune practical no-production-Python",
            bindings_ref=bindings, commands=commands,
            shim_log=evidence.read_shim_invocations(shim_log),
            asset_report=inspection["asset_report"],
            carried={**CARRIED, "prepared_fixture_sha256": helpers._sha(record.read_bytes())},
            results={"fresh_rc": result.returncode, "changed_rc": changed.returncode,
                     "changed_jar_differs": True, "copied_runs": ["run_a", "run_b", "run_changed"],
                     "receipt_interpreter": inspection["receipt_interpreter"]})

        recheck = assets.verify_native_only_fixture(record, cli)
        self.assertEqual(recheck, snapshot)
        helpers._assert_file_bindings(self, bindings)

    def test_practical_failure_atomicity(self) -> None:
        record, cli, snapshot, pro, planner, digest = _admitted(self, "atomicity")
        logdir = pro.logdir
        compile_argv = _compile_argv(pro.cli)

        def _recheck_fixture_snapshot() -> None:
            rechecked = assets.verify_native_only_fixture(record, cli)
            self.assertEqual(rechecked, snapshot)
        self.addCleanup(_recheck_fixture_snapshot)

        shim_dir, shim_log = _install_shims_and_probe(self, pro, logdir)
        prefix = pro.cli.parent.parent
        _check_native_boot_binding(self, prefix, logdir, "atomicity")

        bad_work = demo.fresh_work(self, "practical-no-python-bad-")
        (bad_work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        bad_commands: dict[str, list[str]] = {
            "compile_bad_fresh": compile_argv,
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
        }
        bad_files = helpers._stable_files(pro)
        bad_files.update({
            "practical_no_python_test": Path(__file__).resolve(),
            "practical_no_python_evidence": Path(evidence.__file__).resolve(strict=True),
            "prepared_fixture": record,
            "installed_prune_planner": planner,
            "bad_source": bad_work / "Main.hs",
        })
        bad_files.update(_shim_script_files(shim_dir))
        bad_bindings = helpers._record_inputs(self, logdir, files=bad_files, commands=bad_commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        bad_fresh = helpers._compile(self, pro, "compile-bad-fresh-practical",
                                     compile_argv, bad_work)
        demo.retain_build(logdir, "compile-bad-fresh-practical",
                          bad_work / "Main.hs", bad_work / "Main.jar")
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
        self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])

        work = demo.fresh_work(self, "practical-no-python-neg-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "practical-no-python-neg-run-")
        copied = elsewhere / "Main.jar"
        neg_commands: dict[str, list[str]] = {
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
            "run_preserved": [str(pro.java), "-jar", str(copied)],
        }
        neg_files = helpers._stable_files(pro)
        neg_files.update({
            "practical_no_python_test": Path(__file__).resolve(),
            "practical_no_python_evidence": Path(evidence.__file__).resolve(strict=True),
            "prepared_fixture": record,
            "installed_prune_planner": planner,
        })
        neg_files.update(_shim_script_files(shim_dir))
        neg_bindings = helpers._record_inputs(self, logdir, files=neg_files, commands=neg_commands)
        ok = helpers._compile(self, pro, "compile-ok-practical", compile_argv, work)
        demo.retain_build(logdir, "compile-ok-practical",
                          main_source, greeting_source, work / "Main.jar")
        self.assertEqual(ok.returncode, 0, f"compile-ok rc={ok.returncode}\nlog: {logdir}")
        good = (work / "Main.jar").read_bytes()
        helpers._place_only_jar(self, pro, work / "Main.jar", copied)
        main_source.write_text(BAD_SRC, encoding="utf-8")
        bad = helpers._compile(self, pro, "compile-bad-rebuild-practical",
                               compile_argv, work)
        demo.retain_build(logdir, "compile-bad-rebuild-practical",
                          main_source, greeting_source, work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0, "bad source must fail")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed --prune rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        pipe._check_clean_launch(self, pro, logdir, "run_preserved", copied, elsewhere, EXPECTED)

        inspection = _assert_no_production_python(
            self, prefix, {**bad_commands, **neg_commands}, logdir, shim_log, "atomicity")
        evidence.write_compact_report(
            logdir, scope="installed --prune practical no-production-Python (atomicity)",
            bindings_ref={"bad": bad_bindings, "neg": neg_bindings},
            commands={**bad_commands, **neg_commands},
            shim_log=evidence.read_shim_invocations(shim_log),
            asset_report=inspection["asset_report"],
            carried={**CARRIED, "prepared_fixture_sha256": helpers._sha(record.read_bytes())},
            results={"bad_fresh_rc": bad_fresh.returncode, "ok_rc": ok.returncode,
                     "bad_rebuild_rc": bad.returncode, "preserved_jar_runs": True,
                     "receipt_interpreter": inspection["receipt_interpreter"]})
        helpers._assert_file_bindings(self, bad_bindings)
        helpers._assert_file_bindings(self, neg_bindings)


class PracticalNoPythonPipelineControls(unittest.TestCase):
    def test_direct_script_reports_two_unleased_skips(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="practical-no-python-unleased-") as raw:
            root = Path(raw)
            result = subprocess.run(
                [sys.executable, "-B", str(Path(__file__).resolve()), "-v"],
                cwd=root,
                env={"HOME": str(root), "LC_ALL": "C"},
                capture_output=True, text=True, timeout=60, check=False,
            )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("test_practical_fresh_changed", result.stderr)
        self.assertIn("test_practical_failure_atomicity", result.stderr)
        self.assertIn("NOT ACCEPTANCE: admitted native controller required", result.stderr)
        self.assertIn("Ran 2 tests in ", result.stderr)
        self.assertIn("OK (skipped=2)", result.stderr)

    def test_prune_argv_is_exact_and_unwrapped(self) -> None:
        argv = _compile_argv(Path("/owned/copy/bin/jvm-unknown-java25-ghc-native"))
        self.assertEqual(argv, ["/owned/copy/bin/jvm-unknown-java25-ghc-native",
                                "+RTS", "-M384m", "-RTS", "-O1",
                                "--timings", "--prune", "Main.hs", "-o", "Main.jar"])
        self.assertEqual(argv.count("--prune"), 1)
        self.assertNotIn("sandbox-exec", argv[0])
        self.assertFalse(Path(argv[0]).name.startswith("sandbox"))

    def test_source_bytes_match_retained_prune_lane(self) -> None:
        self.assertEqual(MAIN_SRC, pipe.MAIN_SRC)
        self.assertEqual(GREETING_SRC, pipe.GREETING_SRC)
        self.assertEqual(CHANGED_GREETING_SRC, pipe.CHANGED_GREETING_SRC)
        self.assertEqual(BAD_SRC, pipe.BAD_SRC)
        self.assertEqual(EXPECTED, pipe.EXPECTED)
        self.assertEqual(CHANGED_OUT, pipe.CHANGED_OUT)
        self.assertEqual(len(EXPECTED), 11)
        self.assertEqual(len(CHANGED_OUT), 13)
        self.assertNotEqual(
            hashlib.sha256(GREETING_SRC.encode("utf-8")).hexdigest(),
            hashlib.sha256(CHANGED_GREETING_SRC.encode("utf-8")).hexdigest())

    def test_planner_record_shape(self) -> None:
        digest = pipe._parse_planner_digest("0" * 64 + "\n")
        self.assertEqual(digest, "0" * 64)
        self.assertEqual(pipe.PLANNER_REL, Path("libexec/ghc-jvm/metadata-planner"))

    def test_carried_bindings_are_exact(self) -> None:
        self.assertIn("native-only-pruning-6a064-assets/fixture.json", CARRIED["fixture"])
        self.assertIn("compiler-fp-native-reference-3.sb", CARRIED["compiler_profile"])
        self.assertIn("92b00f346db164319cef9c3b07bee730d3ec8454", CARRIED["component_lineage"])
        self.assertIn("6a0642b9b", CARRIED["component_lineage"])
        self.assertIn(LINEAGE_PLANNER_SHA256, CARRIED["component_lineage"])
        lineage_path = Path(CARRIED["fixture"]).parent / "component-lineage.json"
        if lineage_path.is_file():
            lineage = json.loads(lineage_path.read_text(encoding="utf-8"))
            self.assertEqual(lineage.get("planner_sha256"), LINEAGE_PLANNER_SHA256,
                             "documented planner binding drifted from authentic lineage")
            self.assertEqual(lineage.get("compiler_source_commit"),
                             "92b00f346db164319cef9c3b07bee730d3ec8454")
        for run, wall in (("fresh-changed", 211.264), ("atomicity", 137.426)):
            result_path = Path(f"/private/tmp/jvm-ghc-pruning-6a064-{run}-1/result.json")
            if result_path.is_file():
                observed = json.loads(result_path.read_text(encoding="utf-8"))["wall_seconds"]
                self.assertAlmostEqual(observed, wall, delta=1.0, msg=run)
        ordinary = Path("/private/tmp/jvm-ghc-native-only-assets-92b0-1/result.json")
        if ordinary.is_file():
            observed = json.loads(ordinary.read_text(encoding="utf-8"))["wall_seconds"]
            self.assertAlmostEqual(observed, 166.169, delta=1.0, msg="ordinary asset absence")

    def _heavy_sources(self) -> dict[str, str]:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                     and node.name == "PracticalNoPythonPipeline")
        methods = {node.name: ast.get_source_segment(text, node)
                   for node in heavy.body if isinstance(node, ast.FunctionDef)
                   and node.name.startswith("test_")}
        self.assertEqual(set(methods), {"test_practical_fresh_changed", "test_practical_failure_atomicity"})
        for source in methods.values():
            assert source is not None
        return methods

    def test_heavy_legs_have_shims_and_no_outer_wrapper(self) -> None:
        for name, source in self._heavy_sources().items():
            for marker in ("_admitted", "helpers._compile", "_place_only_jar",
                           "_check_clean_launch", "_compile_argv",
                           "_install_shims_and_probe", "_shim_script_files",
                           "_assert_no_production_python",
                           "write_compact_report"):
                self.assertIn(marker, source, name)
            for banned in ("sandbox-exec", "SANDBOX_EXEC", "_restricted_profile",
                           "_python_bindings", "_deny_witness", "_prune_compile",
                           "required_compile_launcher", "demo.run_child(",
                           "basics._compile(", "--save-main-jstg",
                           "owned_shim_dir", "shim_invocation_log"):
                self.assertNotIn(banned, source, f"{name}: practical lane must not wrap or deny")

    def test_admission_and_inspection_roles(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        setup = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                     and node.name == "_admitted")
        source = ast.get_source_segment(text, setup)
        assert source is not None
        for marker in ("GHC_JVM_NATIVE_PLAN_LEASED", "LEGACY_FIXTURE_ENV",
                       "NATIVE_ONLY_FIXTURE_ENV", "verify_native_only_fixture",
                       "_prologue", "_require_prune_planner"):
            self.assertIn(marker, source)
        inspection = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                          and node.name == "_assert_no_production_python")
        segment = ast.get_source_segment(text, inspection)
        assert segment is not None
        for marker in ("_receipt_interpreter",
                       "assert_no_absolute_python_in_commands",
                       "assert_no_absolute_python_in_texts",
                       "scan_install_for_python_assets", "*.command.txt"):
            self.assertIn(marker, segment)
        receipt_fn = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                          and node.name == "_receipt_interpreter")
        receipt_segment = ast.get_source_segment(text, receipt_fn)
        assert receipt_segment is not None
        for marker in ("validation-receipt.json", "interpreter"):
            self.assertIn(marker, receipt_segment)

    def test_shim_bindings_are_bound_files(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="practical-no-python-bind-") as raw:
            shim_dir = Path(raw) / "shims"
            log_path = evidence.install_recording_shims(shim_dir)
            bound = _shim_script_files(shim_dir)
            self.assertEqual(sorted(bound),
                             [f"shim_{name}" for name in sorted(evidence.SHIM_NAMES)])
            for name, path in bound.items():
                self.assertTrue(path.is_file(), f"{name} is not a bound file: {path}")
            self.assertNotIn(log_path, list(bound.values()),
                             "mutable invocation log must not be input-bound")
            with self.assertRaises(OSError):
                helpers._file_binding(shim_dir)
            logdir = Path(raw) / "logs"
            logdir.mkdir()
            bindings = helpers._record_inputs(
                self, logdir,
                files={**bound,
                       "evidence_helper": Path(evidence.__file__).resolve(strict=True)},
                commands={"probe": ["python3", "--version"]})
            helpers._assert_file_bindings(self, bindings)

    def test_practical_scope_is_documented(self) -> None:
        doc = ast.get_docstring(ast.parse(Path(__file__).read_text(encoding="utf-8")))
        assert doc is not None
        for marker in ("practical", "57fcc0aab", "PATH shims alone are insufficient",
                       "No universal interception", "harness Python"):
            self.assertIn(marker, doc)


if __name__ == "__main__":
    unittest.main(defaultTest="PracticalNoPythonPipeline")

