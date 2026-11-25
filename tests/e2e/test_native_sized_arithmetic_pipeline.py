# SPDX-License-Identifier: Apache-2.0
"""Differential acceptance for the maintained sized-integer plan lanes.

One leased invocation compiles each committed one-worker Int8, Word8, Int16,
and Int32 plus/subtract/multiply fixture with pinned native GHC -O1 and with
the installed native CLI's default automatic route. It accepts a result only
when the fresh standalone JAR contains the exact typed plan, a compiler
receipt bound to its source/document/class, and link metadata bound to the
single eligible direct-op document identity. The copied JAR then runs twice
as plain ``java -jar`` under the existing deny-default sandbox. Its raw output
must equal the independent native executable bytes exactly.

Missing fixtures or receipt/route evidence fail explicitly; cached binaries,
guessed worker names/labels, Java fallback output, and selected-worker flags
are never evidence. Runtime work requires the existing
GHC_JVM_NATIVE_PLAN_LEASED integration lease. This is source for later
qualification only; no native/frontend/JVM execution is performed by static
checks.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import subprocess
import sys
import time
import unittest
import uuid
import zipfile
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


demo = _load("source_to_jar_demo_for_sized_arithmetic",
             ROOT / "tests/e2e/test_source_to_jar_demo.py")
plan_mvp = _load("native_plan_mvp_for_sized_arithmetic",
                 ROOT / "tests/e2e/test_native_plan_mvp.py")

PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
DOC_PATH = "META-INF/ghcjvm/jstg.json"
RECEIPT_KEYS = frozenset({
    "plan_receipt_schema", "worker", "source_sha256", "plan_sha256",
    "emitted_class", "class_sha256",
})
WORKER_KEYS = frozenset({"unit", "module", "name", "ns"})
ADMISSION_KEYS = frozenset({"worker", "doc_sha256", "source_sha256", "gate"})
PINNED_GHC = plan_mvp.PINNED_GHC
PINNED_GHC_SHA256 = plan_mvp.PINNED_GHC_SHA256


@dataclass(frozen=True)
class SizedCase:
    label: str
    fixture: str
    primop: str
    rep: str
    width: int
    gate: str
    arithmetic: str


_OPERATIONS = (
    ("plus", "ladd"),
    ("sub", "lsub"),
    ("times", "lmul"),
)


def _cases() -> tuple[SizedCase, ...]:
    families = (
        ("int8", "plan-int8-arithmetic", "int8", 8, "native-plan-v1.2"),
        ("word8", "plan-word8-arithmetic", "word8", 8, "native-plan-v1.1"),
        ("int16", "plan-int16-32-arithmetic", "int16", 16, "native-plan-v1.2"),
        ("int32", "plan-int16-32-arithmetic", "int32", 32, "native-plan-v1.2"),
    )
    return tuple(
        SizedCase(
            f"{operation}-{family}",
            f"native-hs/{directory}/fixtures/{operation}-{family}/Main.hs",
            f"{primop}{family.title()}#" if family != "int8" else f"{primop}Int8#",
            rep,
            width,
            gate,
            wire,
        )
        for family, directory, rep, width, gate in families
        for operation, wire in _OPERATIONS
        for primop in ({"plus": "plus", "sub": "sub", "times": "times"}[operation],)
    )


CASES = _cases()


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _expected_code(case: SizedCase) -> list[dict]:
    def getfield() -> dict:
        return {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
                "name": "w", "descriptor": "[J"}

    code = [
        {"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 1}, {"op": "laload"}, {"op": "lstore", "slot": 4},
        {"op": "lload", "slot": 2}, {"op": "lload", "slot": 4},
        {"op": case.arithmetic},
    ]
    if case.rep == "word8":
        code.extend([{"op": "ldc_long", "value": "255"}, {"op": "land"}])
    else:
        shift = 64 - case.width
        code.extend([
            {"op": "ldc_int", "value": shift}, {"op": "lshl"},
            {"op": "ldc_int", "value": shift}, {"op": "lshr"},
        ])
    code.extend([
        {"op": "lstore", "slot": 6},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6},
        {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"},
    ])
    return code


def _is_ordinal(value: object) -> bool:
    if isinstance(value, bool):
        return False
    if isinstance(value, int):
        return value >= 0
    return isinstance(value, str) and re.fullmatch(r"(?:0|[1-9][0-9]*)", value) is not None


def _document_bindings(document: object) -> list[dict]:
    if not isinstance(document, dict) or not isinstance(document.get("bindings"), list):
        return []
    flattened: list[dict] = []
    for entry in document["bindings"]:
        if not isinstance(entry, dict):
            continue
        if entry.get("kind") == "bind":
            group = entry.get("binds")
            if isinstance(group, list):
                flattened.extend(item for item in group if isinstance(item, dict))
        elif "binder" in entry and "rhs" in entry:
            flattened.append(entry)
    return flattened


def _eligible_identities(document: object, case: SizedCase) -> list[dict]:
    """Find all exact closed direct-op candidates without relying on names."""
    matches: list[dict] = []
    for entry in _document_bindings(document):
        binder = entry.get("binder")
        if not isinstance(binder, dict) or binder.get("reps") != ["lifted"]:
            continue
        identity = binder.get("id")
        if (not isinstance(identity, dict)
                or identity.get("entity") != "binding"
                or identity.get("ns") != "v"
                or not all(isinstance(identity.get(key), str)
                           for key in ("unit", "module", "name", "ns"))):
            continue
        rhs = entry.get("rhs")
        if not isinstance(rhs, dict):
            continue
        if (rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("free") != [] or rhs.get("type_reps") != [case.rep]):
            continue
        formals = rhs.get("args")
        if not isinstance(formals, list) or len(formals) != 2:
            continue
        formal_ids = []
        for formal in formals:
            if not isinstance(formal, dict) or formal.get("reps") != [case.rep]:
                break
            formal_id = formal.get("id")
            if (not isinstance(formal_id, dict)
                    or formal_id.get("entity") != "binding"
                    or formal_id.get("ns") != "v"
                    or "unit" in formal_id or "module" in formal_id
                    or not _is_ordinal(formal_id.get("ord"))):
                break
            formal_ids.append(formal_id)
        if len(formal_ids) != 2 or formal_ids[0] == formal_ids[1]:
            continue
        body = rhs.get("body")
        if not isinstance(body, dict):
            continue
        operation = body.get("op")
        if (body.get("e") != "op" or body.get("result_reps") != [case.rep]
                or not isinstance(operation, dict)
                or set(operation) != {"k", "name"}
                or operation.get("k") != "primop"
                or operation.get("name") != case.primop):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(operand, dict) or set(operand) != {"var"}
                       for operand in operands)
                or [operand["var"] for operand in operands] != formal_ids):
            continue
        matches.append(identity)
    return matches


def _check_receipt(test: unittest.TestCase, jar: Path, source: bytes,
                   case: SizedCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for required in (RECEIPT_PATH, PLAN_PATH, DOC_PATH):
            test.assertEqual(names.count(required), 1, f"missing/duplicate {required}")
        receipt = json.loads(archive.read(RECEIPT_PATH))
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = json.loads(plan_bytes)
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), {
            "admission", "code", "descriptor", "doc_sha256", "limits", "method",
            "plan_schema", "profile", "regions", "reserved", "slots", "source_meta",
            "source_sha256", "worker",
        })
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), WORKER_KEYS)
        test.assertEqual(receipt["worker"], worker)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        test.assertEqual(plan.get("limits"),
                         {"max_slots": 16, "max_instructions": 64, "max_labels": 16})
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertEqual(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"},
        ])
        test.assertEqual(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
        ])
        source_hash = _sha(source)
        document_bytes = archive.read(DOC_PATH)
        document_hash = _sha(document_bytes)
        test.assertEqual(plan.get("source_sha256"), source_hash)
        test.assertEqual(plan.get("doc_sha256"), document_hash)
        admission = plan.get("admission")
        test.assertIsInstance(admission, dict)
        test.assertEqual(set(admission), ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), case.gate)
        test.assertEqual(admission.get("worker"), worker)
        test.assertEqual(admission.get("source_sha256"), source_hash)
        test.assertEqual(admission.get("doc_sha256"), document_hash)
        code = plan.get("code")
        test.assertEqual(code, _expected_code(case), "physical plan differs from frozen LONG ABI")

        emitted = receipt.get("emitted_class")
        test.assertIsInstance(emitted, str)
        assert isinstance(emitted, str)
        test.assertTrue(emitted.endswith(".class"))
        test.assertFalse(emitted.startswith("/"))
        test.assertNotIn("..", emitted.split("/"))
        test.assertIn(emitted, names)
        test.assertEqual(receipt["class_sha256"], _sha(archive.read(emitted)))
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method.get("owner"), emitted[:-6])
        method_name = method.get("name")
        test.assertIsInstance(method_name, str)
        assert isinstance(method_name, str)
        test.assertIsNotNone(re.fullmatch(r"b[0-9]+", method_name))

        document = json.loads(document_bytes)
        candidates = _eligible_identities(document, case)
        test.assertEqual(len(candidates), 1,
                         f"expected one eligible {case.primop}/{case.rep} worker")
        selected_identity = candidates[0]
        test.assertTrue(all(selected_identity.get(key) == worker.get(key)
                            for key in WORKER_KEYS))
        link_path = method["owner"] + ".link.json"
        test.assertEqual(names.count(link_path), 1, "missing/duplicate emitted-class link metadata")
        metadata = json.loads(archive.read(link_path))
        test.assertIsInstance(metadata, dict)
        bindings = metadata.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [binding for binding in bindings
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(binding["id"].get(key) == worker.get(key)
                          for key in WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link metadata does not uniquely bind receipt worker")
        test.assertEqual(linked[0].get("id"), selected_identity,
                         "link metadata lost or changed full document identity")
        test.assertEqual(linked[0].get("kind"), "function")
        test.assertNotIn("refusal", linked[0])
        test.assertEqual("b" + str(linked[0].get("label")), method_name)
        return {"receipt": receipt, "selected_document_identity": selected_identity,
                "linked_binding": linked[0], "doc_sha256": document_hash,
                "plan_sha256": _sha(plan_bytes), "method": method}


def _assert_raw_observations(test: unittest.TestCase, output: bytes,
                             case: SizedCase, label: str) -> None:
    test.assertTrue(output.endswith(b"\n"), f"{label}: output lacks final LF")
    test.assertNotIn(b"\r", output, f"{label}: output contains CR")
    rows = output[:-1].split(b"\n")
    test.assertEqual(len(rows), 12, f"{label}: expected twelve observations")
    pattern = (rb"(?:0|[1-9][0-9]*)" if case.rep == "word8"
               else rb"(?:0|-?[1-9][0-9]*)")
    lower = 0 if case.rep == "word8" else -(1 << (case.width - 1))
    upper = (1 << case.width) - 1 if case.rep == "word8" else (1 << (case.width - 1)) - 1
    for index, row in enumerate(rows):
        text = row.decode("ascii")
        test.assertIsNotNone(re.fullmatch(pattern.decode("ascii"), text),
                             f"{label}: noncanonical decimal row {index}")
        value = int(row, 10)
        test.assertGreaterEqual(value, lower, f"{label}: row {index} below {case.rep} range")
        test.assertLessEqual(value, upper, f"{label}: row {index} above {case.rep} range")


def _cpu_limited(argv: list[str]) -> list[str]:
    """Apply a per-child CPU ceiling without shell interpolation of argv."""
    return ["/bin/sh", "-c",
            'ulimit -t "$1" || exit 125; shift; exec "$@"',
            "sized-arithmetic-cpu-limit", "60", *argv]


def _run_case(test: unittest.TestCase, case: SizedCase, cli: str, java: str,
              tools: dict, logdir: Path) -> None:
    fixture = ROOT / case.fixture
    source = fixture.read_bytes()
    test.assertEqual(source.count(b"{-# NOINLINE "), 1,
                     f"{case.label}: fixture must contain one NOINLINE worker")
    native_work = demo.fresh_work(test, f"sized-{case.label}-native-")
    jvm_work = demo.fresh_work(test, f"sized-{case.label}-installed-")
    native_tmp = demo.fresh_work(test, f"sized-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"sized-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"sized-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"sized-{case.label}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (jvm_work / "Main.hs").write_bytes(source)
    (logdir / f"{case.label}.source.sha256").write_text(_sha(source) + "\n", encoding="ascii")
    (logdir / f"{case.label}.inputs.json").write_text(
        json.dumps({"case": case.label, "fixture": case.fixture,
                    "source_sha256": _sha(source), "tools": tools,
                    "native_compile_argv": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                             "-O1", "-rtsopts", "Main.hs", "-o",
                                             f"<owned>/{case.label}-native"],
                    "installed_compile_argv": [cli, "Main.hs", "-o",
                                                f"<owned>/{case.label}.jar"],
                    "runtime_argv": ["java", "-jar", f"<owned-copy>/{case.label}.jar"]},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")

    test.assertEqual(tools["pinned_native_ghc"]["sha256"], PINNED_GHC_SHA256,
                     "pinned native GHC hash changed")
    native_bin = native_work / f"{case.label}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_compile_argv = [
        str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts",
        "Main.hs", "-o", str(native_bin),
    ]
    native_compile = demo.run_child(
        test, logdir, f"{case.label}-native-compile", _cpu_limited(native_compile_argv),
        native_work, demo.COMPILE_TIMEOUT, native_env,
    )
    test.assertEqual(native_compile.returncode, 0,
                     f"{case.label}: pinned GHC -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), f"{case.label}: native executable is missing")
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    native_run = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{case.label}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_run.status,
                       stdout=native_run.stdout, stderr=native_run.stderr)
    test.assertIsNone(native_run.ended, f"{case.label}: native run ended: {native_run.ended}")
    test.assertEqual(native_run.status, 0, f"{case.label}: native run failed")
    test.assertEqual(native_run.stderr, b"", f"{case.label}: native stderr is nonempty")
    _assert_raw_observations(test, native_run.stdout, case, f"{case.label} native")

    jar = jvm_work / f"{case.label}.jar"
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    compile_argv = [cli, "Main.hs", "-o", str(jar)]
    compiled = demo.run_child(
        test, logdir, f"{case.label}-installed-compile", _cpu_limited(compile_argv),
        jvm_work, demo.COMPILE_TIMEOUT, installed_env,
    )
    test.assertEqual(compiled.returncode, 0,
                     f"{case.label}: installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), f"{case.label}: installed CLI did not produce a JAR")
    receipt = _check_receipt(test, jar, source, case)
    (logdir / f"{case.label}.attribution.json").write_text(
        json.dumps({"case": case.label, "source_sha256": _sha(source),
                    "jar_sha256": _sha(jar.read_bytes()), "attribution": receipt,
                    "tools": tools,
                    "native_compile_flags": ["-O1", "-rtsopts", "+RTS -M384m -RTS"]},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")

    copy_dir = demo.fresh_work(test, f"sized-{case.label}-jar-copy-")
    copied_jar = copy_dir / f"{case.label}-{uuid.uuid4().hex}.jar"
    shutil.copy2(jar, copied_jar)
    test.assertEqual(_sha(copied_jar.read_bytes()), _sha(jar.read_bytes()))
    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    java_home = demo.cached_jdk_home(java, logdir, jvm_env)
    test.assertIsNotNone(java_home, "cannot determine Java runtime home")
    assert java_home is not None
    release_path = java_home / "release"
    test.assertTrue(release_path.is_file(), f"JDK release metadata missing: {release_path}")
    release = release_path.read_text(encoding="utf-8")
    test.assertRegex(release, r'(?m)^JAVA_VERSION="25(?:\.|\")')
    runtime_tools = {**tools, "jdk_home": str(java_home),
                     "jdk_release_sha256": _sha(release_path.read_bytes())}
    (logdir / f"{case.label}.inputs.json").write_text(
        json.dumps({"case": case.label, "fixture": case.fixture,
                    "source_sha256": _sha(source), "tools": runtime_tools,
                    "native_compile_argv": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                             "-O1", "-rtsopts", "Main.hs", "-o",
                                             f"<owned>/{case.label}-native"],
                    "installed_compile_argv": [cli, "Main.hs", "-o",
                                                f"<owned>/{case.label}.jar"],
                    "runtime_argv": [java, "-jar", f"<owned-copy>/{case.label}.jar"]},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")
    pgrep = shutil.which("pgrep")
    bash = shutil.which("bash")
    if pgrep is None:
        test.fail("process-cleanup check requires pgrep")
    if bash is None:
        test.fail("process-cleanup positive control requires bash")
    test.assertTrue(Path("/bin/sleep").is_file() and os.access("/bin/sleep", os.X_OK),
                    "process-cleanup positive control needs executable /bin/sleep")
    marker = copied_jar.name
    control = subprocess.Popen(
        [bash, "-c", 'exec -a "$0" /bin/sleep 120', marker + "-control"],
        cwd=copy_dir, env=jvm_env, stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True,
    )
    detected = False
    try:
        deadline = time.monotonic() + 15.0
        while time.monotonic() < deadline:
            probe_ok, matches = demo.pgrep_marker(marker)
            test.assertTrue(probe_ok, f"pgrep positive-control probe failed: {matches}")
            assert isinstance(matches, list)
            if str(control.pid) in matches:
                detected = control.poll() is None
                break
            if control.poll() is not None:
                break
            time.sleep(0.2)
    finally:
        control_status = demo.kill_group_and_reap(control)
    test.assertTrue(detected, "pgrep did not detect the live owned process marker")
    test.assertIsNotNone(control_status, "owned positive-control process was not reaped")
    probe_ok, matches = demo.pgrep_marker(marker)
    test.assertTrue(probe_ok, f"pgrep post-control probe failed: {matches}")
    test.assertEqual(matches, [], "owned positive-control process remains")

    outputs = []
    per_launch = []
    for index in range(2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        java_argv = [java, "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(
            test, logdir, f"{case.label}-java-{index + 1}", java_argv, copy_dir, jvm_env
        )
        run = demo.run_child(
            test, logdir, f"{case.label}-java-{index + 1}", _cpu_limited(sandboxed),
            copy_dir, demo.RUN_TIMEOUT, jvm_env,
        )
        test.assertEqual(run.returncode, 0, f"{case.label}: java -jar failed; log: {logdir}")
        test.assertEqual(run.stderr, b"", f"{case.label}: java -jar stderr nonempty")
        _assert_raw_observations(test, run.stdout, case,
                                 f"{case.label} JAR launch {index + 1}")
        test.assertEqual(run.stdout, native_run.stdout,
                         f"{case.label}: JAR stdout differs from pinned native GHC -O1")
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        per_launch.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"{case.label}: JVM left TMPDIR files {tmp_delta}")
        test.assertEqual(home_delta, [], f"{case.label}: JVM left HOME files {home_delta}")
        outputs.append(run.stdout)
        probe_ok, matches = demo.pgrep_marker(marker)
        test.assertTrue(probe_ok, f"{case.label}: pgrep failed after launch: {matches}")
        test.assertEqual(matches, [], f"{case.label}: owned Java process remains: {matches}")
    test.assertEqual(outputs[0], outputs[1], f"{case.label}: two JAR launches disagree")
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"{case.label}: extracted native assets remain")
    (logdir / f"{case.label}.comparison.json").write_text(
        json.dumps({"case": case.label, "width": case.width,
                    "native_stdout_sha256": _sha(native_run.stdout),
                    "jvm_stdout_sha256": [_sha(output) for output in outputs],
                    "observation_count": len(native_run.stdout.split(b"\n")) - 1,
                    "two_launch_owned_dir_deltas": per_launch,
                    "owned_process_matches_after_runs": matches,
                    "tools": runtime_tools,
                    "extracted_native_asset_dirs": native_assets},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")


class NativeSizedArithmeticPipeline(unittest.TestCase):
    maxDiff = None

    def test_static_matrix_and_frozen_physical_sequences(self) -> None:
        self.assertEqual(len(CASES), 12)
        self.assertEqual(len({case.fixture for case in CASES}), 12)
        self.assertEqual({case.gate for case in CASES}, {"native-plan-v1.1", "native-plan-v1.2"})
        self.assertEqual(len({tuple((op["op"], op.get("value")) for op in _expected_code(case))
                              for case in CASES}), 12)
        for case in CASES:
            self.assertEqual(_expected_code(case)[13]["op"], case.arithmetic)
            self.assertEqual(_expected_code(case)[-1], {"op": "ireturn"})
            if case.rep == "word8":
                self.assertIn({"op": "ldc_long", "value": "255"}, _expected_code(case))
                self.assertIn({"op": "land"}, _expected_code(case))
            else:
                shift = 64 - case.width
                self.assertEqual(_expected_code(case).count({"op": "ldc_int", "value": shift}), 2)

    def test_long_bank_load_matches_frozen_wire_encoder(self) -> None:
        # This committed wire fixture is encoded by PlanModel.OLALoad and
        # protects the distinction between a long-bank load and aaload.
        wire_fixture = ROOT / "native-hs/plan/fixtures/plan-model/accept-mvp.json"
        encoded = json.loads(wire_fixture.read_text(encoding="utf-8"))
        wire_loads = [item for item in encoded["code"] if item.get("op") in {"laload", "aaload"}]
        self.assertTrue(wire_loads)
        self.assertTrue(all(item["op"] == "laload" for item in wire_loads))
        canonical_bank_load = wire_loads[0]["op"]

        for case in CASES:
            code = _expected_code(case)
            bank_loads = [item for item in code if item.get("op") in {"laload", "aaload"}]
            self.assertEqual(len(bank_loads), 2)
            self.assertEqual([item["op"] for item in bank_loads], [canonical_bank_load] * 2)
            mutated = [dict(item) for item in code]
            first = next(index for index, item in enumerate(mutated) if item["op"] == "laload")
            mutated[first] = {"op": "aaload"}
            mutated_loads = [item["op"] for item in mutated if item.get("op") in {"laload", "aaload"}]
            self.assertNotEqual(mutated_loads, [canonical_bank_load] * 2)

    def test_candidate_scanner_requires_one_ordered_full_identity(self) -> None:
        case = next(case for case in CASES if case.label == "plus-int16")
        first = {"entity": "binding", "name": "left", "ns": "v", "ord": 0}
        second = {"entity": "binding", "name": "right", "ns": "v", "ord": 1}
        identity = {"entity": "binding", "unit": "main", "module": "Main",
                    "name": "compiler-selected", "ns": "v", "ord": 7,
                    "parent": "Main"}
        entry = {
            "binder": {"id": identity, "reps": ["lifted"]},
            "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                    "type_reps": ["int16"],
                    "args": [{"id": first, "reps": ["int16"]},
                             {"id": second, "reps": ["int16"]}],
                    "body": {"e": "op", "result_reps": ["int16"],
                             "op": {"k": "primop", "name": "plusInt16#"},
                             "args": [{"var": first}, {"var": second}]}},
        }
        document = {"bindings": [{"kind": "bind", "binds": [entry]}]}
        self.assertEqual(_eligible_identities(document, case), [identity])
        decoy = json.loads(json.dumps(entry))
        decoy["binder"]["id"]["ord"] = 8
        document["bindings"][0]["binds"].append(decoy)
        self.assertEqual(len(_eligible_identities(document, case)), 2)
        self.assertEqual(_eligible_identities(
            {"bindings": [{"kind": "bind", "binds": [
                {**entry, "rhs": {**entry["rhs"], "body": {
                    **entry["rhs"]["body"], "args": [{"var": second}, {"var": first}]
                }}}
            ]}]}, case), [])

    def test_output_controls_keep_raw_decimal_rows_canonical(self) -> None:
        int16 = next(case for case in CASES if case.label == "plus-int16")
        valid = b"-32768\n-1\n0\n1\n32767\n2\n-2\n7\n-7\n8\n-8\n9\n"
        _assert_raw_observations(self, valid, int16, "pure Int16 rows")
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, b"00\n" * 12, int16, "leading zero mutant")
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, b"32768\n" * 12, int16, "oversize mutant")
        word8 = next(case for case in CASES if case.label == "plus-word8")
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, b"-1\n" * 12, word8, "negative Word8 mutant")

    def test_fresh_compiled_native_and_installed_jar_pipeline(self) -> None:
        missing = [case.fixture for case in CASES if not (ROOT / case.fixture).is_file()]
        self.assertEqual(missing, [],
                         "required maintained fixtures are not integrated; no cached fixture/JAR accepted: "
                         + ", ".join(missing))
        cli = plan_mvp.need_leased(self)
        self.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
        native_hash = _sha(PINNED_GHC.read_bytes())
        self.assertEqual(native_hash, PINNED_GHC_SHA256, "pinned native GHC hash changed")
        cli_found = shutil.which(cli) or cli
        cli_candidate = Path(cli_found)
        self.assertTrue(cli_candidate.is_file(), f"installed native CLI is absent: {cli_candidate}")
        cli_path = cli_candidate.resolve(strict=True)
        self.assertTrue(cli_path.is_file() and os.access(cli_path, os.X_OK),
                        f"installed native CLI is not executable: {cli_path}")
        java = demo.resolve_java()
        java_candidate = Path(java)
        if not java_candidate.is_file():
            java_found = shutil.which(java)
            self.assertIsNotNone(java_found, f"Java executable is not available: {java}")
            assert java_found is not None
            java_candidate = Path(java_found)
        java_path = java_candidate.resolve(strict=True)
        self.assertTrue(java_path.is_file() and os.access(java_path, os.X_OK),
                        f"Java executable is not executable: {java_path}")
        tools = {
            "pinned_native_ghc": {"path": str(PINNED_GHC), "sha256": native_hash},
            "installed_native_cli": {"path": str(cli_path),
                                     "sha256": _sha(cli_path.read_bytes())},
            "java_executable": {"path": str(java_path),
                                "sha256": _sha(java_path.read_bytes())},
        }
        logdir = demo.case_log(self)
        for case in CASES:
            with self.subTest(case=case.label):
                _run_case(self, case, cli, java, tools, logdir)


if __name__ == "__main__":
    unittest.main()
