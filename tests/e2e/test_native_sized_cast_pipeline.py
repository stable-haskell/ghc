# SPDX-License-Identifier: Apache-2.0
"""Fresh native differential and installed-JAR acceptance for sized Int/Word casts.

The 12 normal unittest methods each compile one committed raw-worker fixture
with pinned native GHC -O1 and the installed CLI's ordinary automatic route.
Acceptance requires the exact v1.1 unsigned-mask or v1.2 signed-shift LONG
plan, a receipt bound to the fresh source/document/class, and exact identity
binding between the selected document and emitted-class link metadata. A copied
standalone JAR runs twice under the existing deny-default sandbox; canonical
numeric output must byte-match fresh native GHC.

The source itself is not qualification: missing fixtures fail before lease,
while route/receipt evidence is checked only after fresh compilation. No GHC,
frontend, JVM, or JAR execution occurs during static preparation.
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


demo = _load("source_to_jar_demo_for_sized_cast",
             ROOT / "tests/e2e/test_source_to_jar_demo.py")
plan_mvp = _load("native_plan_mvp_for_sized_cast",
                 ROOT / "tests/e2e/test_native_plan_mvp.py")

PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
DOC_PATH = "META-INF/ghcjvm/jstg.json"
RECEIPT_KEYS = frozenset({
    "plan_receipt_schema", "worker", "source_sha256", "plan_sha256",
    "emitted_class", "class_sha256",
})
PLAN_KEYS = frozenset({
    "admission", "code", "descriptor", "doc_sha256", "limits", "method",
    "plan_schema", "profile", "regions", "reserved", "slots", "source_meta",
    "source_sha256", "worker",
})
WORKER_KEYS = frozenset({"unit", "module", "name", "ns"})
ADMISSION_KEYS = frozenset({"worker", "doc_sha256", "source_sha256", "gate"})
PINNED_GHC = plan_mvp.PINNED_GHC
PINNED_GHC_SHA256 = plan_mvp.PINNED_GHC_SHA256
MAX_CANONICAL_ORDINAL = 2_147_483_647
CORPUS_COUNT = 12


class DuplicateJsonKey(ValueError):
    pass


def _unique_json_object(pairs: list[tuple[str, object]]) -> dict[str, object]:
    result: dict[str, object] = {}
    for key, value in pairs:
        if key in result:
            raise DuplicateJsonKey(f"duplicate JSON key: {key}")
        result[key] = value
    return result


def _parse_json(data: bytes) -> object:
    return json.loads(data, object_pairs_hook=_unique_json_object)


def _same_typed_json(left: object, right: object) -> bool:
    """Compare JSON values without Python's bool/int or int/float coercions."""
    if type(left) is not type(right):
        return False
    if isinstance(left, dict):
        return (left.keys() == right.keys()
                and all(_same_typed_json(left[key], right[key]) for key in left))
    if isinstance(left, list):
        return (len(left) == len(right)
                and all(_same_typed_json(a, b) for a, b in zip(left, right)))
    return left == right


@dataclass(frozen=True)
class SizedCastCase:
    label: str
    primitive: str
    input_rep: str
    output_rep: str
    width: int
    signed: bool
    fixture: str
    observation_count: int
    gate: str


def _cases() -> tuple[SizedCastCase, ...]:
    result = []
    for width in (8, 16, 32):
        result.extend((
            SizedCastCase(f"int{width}-to-int", f"int{width}ToInt#",
                f"int{width}", "int", width, True,
                f"native-hs/plan/fixtures/plan-sized-int-cast/int{width}-to-int/Main.hs", 7,
                "native-plan-v1.2"),
            SizedCastCase(f"int-to-int{width}", f"intToInt{width}#",
                "int", f"int{width}", width, True,
                f"native-hs/plan/fixtures/plan-sized-int-cast/int-to-int{width}/Main.hs",
                7 if width == 32 else 9,
                "native-plan-v1.2"),
            SizedCastCase(f"word{width}-to-word", f"word{width}ToWord#",
                f"word{width}", "word", width, False,
                f"native-hs/plan/fixtures/plan-sized-word-cast/word{width}-to-word/Main.hs", 6,
                "native-plan-v1.1"),
            SizedCastCase(f"word-to-word{width}", f"wordToWord{width}#",
                "word", f"word{width}", width, False,
                f"native-hs/plan/fixtures/plan-sized-word-cast/word-to-word{width}/Main.hs", 8,
                "native-plan-v1.1"),
        ))
    return tuple(result)

CASES = _cases()


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _getfield() -> dict[str, object]:
    return {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
            "name": "w", "descriptor": "[J"}


def _expected_code(case: SizedCastCase) -> list[dict[str, object]]:
    code = [
        {"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, _getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2},
    ]
    if case.signed:
        shift = 64 - case.width
        code.extend([
            {"op": "lload", "slot": 2}, {"op": "ldc_int", "value": shift},
            {"op": "lshl"}, {"op": "ldc_int", "value": shift}, {"op": "lshr"},
            {"op": "lstore", "slot": 4},
        ])
    else:
        code.extend([
            {"op": "lload", "slot": 2},
            {"op": "ldc_long", "value": str((1 << case.width) - 1)},
            {"op": "land"}, {"op": "lstore", "slot": 4},
        ])
    code.extend([
        {"op": "aload", "slot": 1}, _getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 4},
        {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"},
    ])
    return code


def _is_ordinal(value: object) -> bool:
    return (type(value) is int
            and 0 <= value <= MAX_CANONICAL_ORDINAL)


def _bindings(document: object) -> list[dict]:
    if not isinstance(document, dict) or not isinstance(document.get("bindings"), list):
        return []
    result: list[dict] = []
    for binding in document["bindings"]:
        if not isinstance(binding, dict):
            continue
        if binding.get("kind") == "bind" and isinstance(binding.get("binds"), list):
            result.extend(item for item in binding["binds"] if isinstance(item, dict))
        elif "binder" in binding and "rhs" in binding:
            result.append(binding)
    return result


def _local_identity(identity: object) -> bool:
    if not isinstance(identity, dict):
        return False
    allowed = {"entity", "name", "ns", "ord"}
    return (set(identity) <= allowed and identity.get("entity") == "binding"
            and identity.get("ns") == "v" and isinstance(identity.get("name"), str)
            and bool(identity["name"]) and "ord" in identity and _is_ordinal(identity["ord"])
            and "unit" not in identity and "module" not in identity)


def _global_value_identity(identity: object) -> bool:
    if not isinstance(identity, dict):
        return False
    allowed = {"entity", "module", "name", "ns", "unit", "ord"}
    return (set(identity) <= allowed and identity.get("entity") == "binding"
            and identity.get("ns") == "v" and isinstance(identity.get("unit"), str)
            and bool(identity["unit"]) and isinstance(identity.get("module"), str)
            and bool(identity["module"]) and isinstance(identity.get("name"), str)
            and bool(identity["name"])
            and ("ord" not in identity or _is_ordinal(identity["ord"])))


def _eligible_identities(document: object, case: SizedCastCase) -> list[dict]:
    """Return exact full identities of direct unary cast workers for this op."""
    result = []
    for entry in _bindings(document):
        binder = entry.get("binder")
        if not isinstance(binder, dict) or binder.get("reps") != ["lifted"]:
            continue
        identity = binder.get("id")
        if not _global_value_identity(identity):
            continue
        rhs = entry.get("rhs")
        if (not isinstance(rhs, dict) or rhs.get("kind") != "closure"
                or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("type_reps") != [case.output_rep]):
            continue
        formals = rhs.get("args")
        if (not isinstance(formals, list) or len(formals) != 1
                or not isinstance(formals[0], dict)
                or formals[0].get("reps") != [case.input_rep]
                or not _local_identity(formals[0].get("id"))):
            continue
        formal_id = formals[0]["id"]
        body = rhs.get("body")
        if (not isinstance(body, dict) or body.get("e") != "op"
                or body.get("result_reps") != [case.output_rep]):
            continue
        operation = body.get("op")
        if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
                or operation.get("k") != "primop" or operation.get("name") != case.primitive):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 1
                or not isinstance(operands[0], dict) or set(operands[0]) != {"var"}
                or not _same_typed_json(operands[0]["var"], formal_id)):
            continue
        result.append(identity)
    return result


def _plan_is_exact(case: SizedCastCase, code: object) -> bool:
    return (isinstance(code, list) and _same_typed_json(code, _expected_code(case))
            and len(code) == (19 if case.signed else 17))


def _same_full_identity(document_identity: object, link_identity: object) -> bool:
    return (isinstance(document_identity, dict)
            and _same_typed_json(link_identity, document_identity))


def _unique_selected_identity(document: object, worker: object,
                              case: SizedCastCase) -> dict | None:
    candidates = _eligible_identities(document, case)
    if len(candidates) != 1 or not isinstance(worker, dict):
        return None
    identity = candidates[0]
    return identity if all(identity.get(key) == worker.get(key) for key in WORKER_KEYS) else None


def _canonical_observations(output: bytes, case: SizedCastCase) -> list[bytes]:
    if not output.endswith(b"\n") or b"\r" in output:
        raise ValueError("output must use canonical LF rows and end with LF")
    rows = output[:-1].split(b"\n")
    if len(rows) != case.observation_count:
        raise ValueError(f"expected {case.observation_count} canonical result rows")
    pattern = rb"(?:0|-[1-9][0-9]*|[1-9][0-9]*)" if case.signed else rb"(?:0|[1-9][0-9]*)"
    lower = -(1 << (case.width - 1)) if case.signed else 0
    upper = (1 << (case.width - 1)) - 1 if case.signed else (1 << case.width) - 1
    for index, row in enumerate(rows):
        if re.fullmatch(pattern, row) is None:
            raise ValueError(f"noncanonical decimal result row {index}")
        value = int(row, 10)
        if not lower <= value <= upper:
            raise ValueError(f"result row {index} is outside the width-{case.width} output range")
    return rows


def _check_receipt(test: unittest.TestCase, jar: Path, source: bytes,
                   case: SizedCastCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (RECEIPT_PATH, PLAN_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        receipt = _parse_json(archive.read(RECEIPT_PATH))
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _parse_json(plan_bytes)
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(key), str) and worker[key]
                            for key in WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertTrue(_same_typed_json(receipt["worker"], worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        test.assertTrue(_same_typed_json(plan.get("limits"),
                         {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
        test.assertTrue(_same_typed_json(plan.get("regions"), []))
        test.assertTrue(_same_typed_json(plan.get("source_meta"), {}))
        test.assertTrue(_same_typed_json(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
        ]))
        test.assertTrue(_same_typed_json(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
        ]))
        source_hash = _sha(source)
        document_bytes = archive.read(DOC_PATH)
        document_hash = _sha(document_bytes)
        test.assertEqual(plan.get("source_sha256"), source_hash)
        test.assertEqual(plan.get("doc_sha256"), document_hash)
        admission = plan.get("admission")
        test.assertIsInstance(admission, dict)
        test.assertEqual(set(admission), ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), case.gate)
        test.assertTrue(_same_typed_json(admission.get("worker"), worker))
        test.assertEqual(admission.get("source_sha256"), source_hash)
        test.assertEqual(admission.get("doc_sha256"), document_hash)
        code = plan.get("code")
        test.assertTrue(_plan_is_exact(case, code), "typed plan differs from frozen sized-cast v1.1/v1.2 ABI")
        assert isinstance(code, list)
        test.assertEqual(sum(item.get("op") == "label" for item in code), 1)
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        assert isinstance(method, dict)
        owner = method.get("owner")
        method_name = method.get("name")
        test.assertIsInstance(owner, str)
        test.assertIsInstance(method_name, str)
        emitted = receipt.get("emitted_class")
        test.assertIsInstance(emitted, str)
        assert isinstance(emitted, str)
        test.assertTrue(emitted.endswith(".class"))
        test.assertFalse(emitted.startswith("/"))
        test.assertNotIn("..", emitted.split("/"))
        test.assertEqual(names.count(emitted), 1, "missing/duplicate emitted class entry")
        test.assertEqual(owner, emitted[:-6])
        assert isinstance(method_name, str)
        test.assertIsNotNone(re.fullmatch(r"b[0-9]+", method_name))
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))

        document = _parse_json(document_bytes)
        selected_identity = _unique_selected_identity(document, worker, case)
        test.assertIsNotNone(selected_identity,
                             f"expected one exact direct {case.primitive} worker with {case.input_rep}->{case.output_rep}")
        assert selected_identity is not None
        link_path = method["owner"] + ".link.json"
        test.assertEqual(names.count(link_path), 1, "missing/duplicate emitted class link metadata")
        metadata = _parse_json(archive.read(link_path))
        test.assertIsInstance(metadata, dict)
        bindings = metadata.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [binding for binding in bindings
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(_same_typed_json(binding["id"].get(key), worker.get(key))
                          for key in WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link metadata does not uniquely bind plan worker")
        test.assertTrue(_same_full_identity(selected_identity, linked[0].get("id")),
                        "link metadata changed the selected document's full identity")
        test.assertTrue(_same_typed_json(linked[0].get("kind"), "function"))
        test.assertNotIn("refusal", linked[0])
        label = linked[0].get("label")
        test.assertTrue(_is_ordinal(label), "link label must be a bounded canonical integer")
        test.assertEqual("b" + str(label), method_name)
        return {"worker": worker, "identity": selected_identity,
                "method": method, "document_sha256": document_hash,
                "plan_sha256": _sha(plan_bytes)}


def _limited(argv: list[str]) -> list[str]:
    return ["/bin/sh", "-c", 'ulimit -t "$1" || exit 125; shift; exec "$@"',
            "sized-cast-cpu-limit", "60", *argv]


def _file_binding(path: Path) -> dict[str, str]:
    resolved = path.resolve(strict=True)
    return {"path": str(resolved), "sha256": _sha(resolved.read_bytes())}


def _assert_file_bindings(test: unittest.TestCase,
                          bindings: dict[str, dict[str, str]]) -> None:
    for name, expected in bindings.items():
        path = Path(expected["path"])
        test.assertTrue(path.is_file(), f"bound {name} disappeared: {path}")
        test.assertEqual(_file_binding(path), expected,
                         f"bound {name} changed during the case")


def _check_process_probe(test: unittest.TestCase, marker: str,
                         cwd: Path, env: dict[str, str]) -> None:
    bash = shutil.which("bash")
    test.assertIsNotNone(bash, "owned process cleanup positive control requires bash")
    assert bash is not None
    sleep = "/bin/sleep"
    test.assertTrue(Path(sleep).is_file() and os.access(sleep, os.X_OK),
                    f"owned process cleanup positive control requires {sleep}")
    control = subprocess.Popen(
        [bash, "-c", 'exec -a "$0" /bin/sleep 120', marker + "-control"],
        cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL, start_new_session=True,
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
    test.assertIsNotNone(control_status, "owned process control was not reaped")
    probe_ok, matches = demo.pgrep_marker(marker)
    test.assertTrue(probe_ok, f"pgrep post-control probe failed: {matches}")
    test.assertEqual(matches, [], "owned process control remains after cleanup")


def _run_case(test: unittest.TestCase, case: SizedCastCase) -> None:
    fixture = ROOT / case.fixture
    test.assertTrue(fixture.is_file(),
                    f"required fresh source fixture is not integrated: {case.fixture}; no cached substitute")
    cli = plan_mvp.need_leased(test)
    cli_found = shutil.which(cli) or cli
    cli_candidate = Path(cli_found)
    test.assertTrue(cli_candidate.is_file(), f"installed native CLI is absent: {cli_candidate}")
    cli_path = cli_candidate.resolve(strict=True)
    test.assertTrue(cli_path.is_file() and os.access(cli_path, os.X_OK),
                    f"installed native CLI is not executable: {cli_path}")
    cli = str(cli_path)
    test.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256,
                     "pinned native GHC hash changed")
    java = demo.resolve_java()
    java_found = shutil.which(java) or java
    java_path = str(Path(java_found).resolve(strict=True))
    source = fixture.read_bytes()
    test.assertEqual(source.count(b"{-# NOINLINE "), 1,
                     f"{case.label}: fixture must have exactly one direct worker")
    logdir = demo.case_log(test)
    native_work = demo.fresh_work(test, f"sized-cast-{case.label}-native-")
    installed_work = demo.fresh_work(test, f"sized-cast-{case.label}-cli-")
    native_tmp = demo.fresh_work(test, f"sized-cast-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"sized-cast-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"sized-cast-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"sized-cast-{case.label}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)

    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    jvm_env.pop("GHCRTS", None)
    jdk_home = demo.cached_jdk_home(java_path, logdir, jvm_env)
    test.assertIsNotNone(jdk_home, "cannot identify runtime JDK")
    assert jdk_home is not None
    release_file = jdk_home / "release"
    test.assertTrue(release_file.is_file(), f"JDK release record is missing: {release_file}")
    test.assertRegex(release_file.read_text(encoding="utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')

    bound_files = {
        "fixture": _file_binding(fixture),
        "native_source_copy": _file_binding(native_work / "Main.hs"),
        "installed_source_copy": _file_binding(installed_work / "Main.hs"),
        "native_ghc": _file_binding(PINNED_GHC),
        "installed_cli": _file_binding(cli_path),
        "java": _file_binding(Path(java_path)),
        "jdk_release": _file_binding(release_file),
        "test": _file_binding(Path(__file__)),
        "demo_helper": _file_binding(Path(demo.__file__)),
        "plan_helper": _file_binding(Path(plan_mvp.__file__)),
        "sandbox_helper": _file_binding(Path(jvm_sandbox.__file__)),
        "procgroup_helper": _file_binding(ROOT / "scripts/procgroup.py"),
        "agent_env_helper": _file_binding(ROOT / "scripts/agent_env.py"),
    }

    native_bin = native_work / f"{case.label}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    compile_native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    compiled_native = demo.run_child(
        test, logdir, f"{case.label}-native-compile", _limited(compile_native_argv),
        native_work, demo.COMPILE_TIMEOUT, native_env,
    )
    demo.retain_build(logdir, f"{case.label}-native-compile", native_work / "Main.hs", native_bin)
    test.assertEqual(compiled_native.returncode, 0,
                     f"{case.label}: native -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), "native compiler reported success without binary")
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    native_result = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{case.label}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_result.status,
                       stdout=native_result.stdout, stderr=native_result.stderr)
    test.assertIsNone(native_result.ended, f"native process ended abnormally: {native_result.ended}")
    test.assertEqual(native_result.status, 0, f"native process failed; log: {logdir}")
    test.assertEqual(native_result.stderr, b"", "native stderr must be empty")
    native_rows = _canonical_observations(native_result.stdout, case)

    jar = installed_work / f"{case.label}.jar"
    installed_compile_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
    installed_result = demo.run_child(
        test, logdir, f"{case.label}-installed-compile",
        _limited(installed_compile_argv), installed_work,
        demo.COMPILE_TIMEOUT, installed_env,
    )
    demo.retain_build(logdir, f"{case.label}-installed-compile", installed_work / "Main.hs", jar)
    test.assertEqual(installed_result.returncode, 0,
                     f"{case.label}: ordinary installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), "installed CLI reported success without standalone JAR")
    attribution = _check_receipt(test, jar, source, case)

    copy_dir = demo.fresh_work(test, f"sized-cast-{case.label}-jar-copy-")
    copied_jar = copy_dir / f"{case.label}-{uuid.uuid4().hex}.jar"
    cli_prefix = cli_path.parent.parent.resolve()
    test.assertFalse(copied_jar.is_relative_to(cli_prefix),
                     "standalone JAR copy must be outside the installed compiler prefix")
    test.assertFalse(installed_work.resolve().is_relative_to(copy_dir.resolve()),
                     "standalone JAR copy directory must not contain compiler outputs")
    shutil.copy2(jar, copied_jar)
    original_jar_sha256 = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256)
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory must contain only the copied JAR")
    pgrep = shutil.which("pgrep")
    test.assertIsNotNone(pgrep, "owned process cleanup assertion requires pgrep")

    commands = {
        "native_compile_declared": compile_native_argv,
        "native_compile_effective": _limited(compile_native_argv),
        "installed_compile_declared": installed_compile_argv,
        "installed_compile_effective": _limited(installed_compile_argv),
        "native_run_declared": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_declared": [java_path, "-jar", str(copied_jar)],
    }
    bindings_record = logdir / f"{case.label}.inputs.json"
    def write_input_record() -> None:
        bindings_record.write_text(json.dumps({
            "case": case.label, "corpus_count": CORPUS_COUNT, "selected_case_count": 1,
            "installed_route_mode": "ordinary CLI automatic",
            "lease_marker": os.environ.get(plan_mvp.LEASE_VAR),
            "plan_route_config": os.environ.get(plan_mvp.PLAN_ROUTE_VAR),
            "files": bound_files, "commands": commands,
            "jdk_release": release_file.read_text(encoding="utf-8"),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    write_input_record()

    _check_process_probe(test, copied_jar.name, copy_dir, jvm_env)
    outputs: list[bytes] = []
    launch_deltas = []
    for number in (1, 2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        runtime_argv = [java_path, "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(
            test, logdir, f"{case.label}-jar-{number}", runtime_argv, copy_dir, jvm_env,
        )
        commands[f"java_{number}_effective"] = _limited(sandboxed)
        write_input_record()
        launched = demo.run_child(
            test, logdir, f"{case.label}-jar-{number}", _limited(sandboxed),
            copy_dir, demo.RUN_TIMEOUT, jvm_env,
        )
        test.assertEqual(launched.returncode, 0, f"{case.label}: plain java -jar failed; log: {logdir}")
        test.assertEqual(launched.stderr, b"", f"{case.label}: JAR stderr is not empty")
        test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                         f"{case.label}: copied JAR changed during launch {number}")
        test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                         f"{case.label}: compiler output JAR changed during launch {number}")
        rows = _canonical_observations(launched.stdout, case)
        test.assertEqual(launched.stdout, native_result.stdout,
                         f"{case.label}: JAR launch {number} differs byte-for-byte from fresh native GHC")
        test.assertEqual(rows, native_rows)
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        launch_deltas.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"{case.label}: JVM left tmp files {tmp_delta}")
        test.assertEqual(home_delta, [], f"{case.label}: JVM left home files {home_delta}")
        probe_ok, pids = demo.pgrep_marker(copied_jar.name)
        test.assertTrue(probe_ok, f"pgrep failed after {case.label} launch: {pids}")
        test.assertEqual(pids, [], f"{case.label}: Java process remains after launch: {pids}")
        outputs.append(launched.stdout)
    test.assertEqual(outputs[0], outputs[1], "two standalone JAR launches disagree")
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                     "copied JAR changed after both launches")
    test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                     "compiler output JAR changed after both launches")
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"extracted native assets remain: {native_assets}")
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory changed during launches")
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)
    test.assertEqual(fixture.read_bytes(), source, "source fixture changed during the case")
    _assert_file_bindings(test, bound_files)
    write_input_record()
    (logdir / f"{case.label}.attribution.json").write_text(json.dumps({
        "case": case.label, "corpus_count": CORPUS_COUNT, "selected_case_count": 1,
        "fixture": case.fixture, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def _sample_document(case: SizedCastCase) -> tuple[dict, dict]:
    formal = {"entity": "binding", "name": "value", "ns": "v", "ord": 0}
    identity = {"entity": "binding", "unit": "main", "module": "Main",
                "name": "worker", "ns": "v", "ord": 7}
    entry = {
        "binder": {"id": identity, "reps": ["lifted"]},
        "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                "type_reps": [case.output_rep],
                "args": [{"id": formal, "reps": [case.input_rep]}],
                "body": {"e": "op", "result_reps": [case.output_rep],
                         "op": {"k": "primop", "name": case.primitive},
                         "args": [{"var": formal}]}},
    }
    return {"bindings": [{"kind": "bind", "binds": [entry]}]}, identity


def _pure_contract_controls() -> None:
    assert len(CASES) == CORPUS_COUNT
    assert len({case.fixture for case in CASES}) == CORPUS_COUNT
    assert len({case.label for case in CASES}) == CORPUS_COUNT
    assert sum(case.signed for case in CASES) == 6
    assert sum(not case.signed for case in CASES) == 6
    assert {case.width for case in CASES} == {8, 16, 32}
    assert {case.gate for case in CASES} == {"native-plan-v1.1", "native-plan-v1.2"}
    assert _is_ordinal(0) and _is_ordinal(7) and _is_ordinal(MAX_CANONICAL_ORDINAL)
    for invalid_ordinal in (7.0, "7", -1, MAX_CANONICAL_ORDINAL + 1, True, False):
        assert not _is_ordinal(invalid_ordinal), f"accepted invalid ordinal {invalid_ordinal!r}"
    assert _same_typed_json({"slot": 1}, {"slot": 1})
    for left, right in (({"slot": 1}, {"slot": True}),
                        ({"slot": 1}, {"slot": 1.0}),
                        ([{"start": 2}], [{"start": 2.0}]),
                        ({"limits": {"max_slots": 16}},
                         {"limits": {"max_slots": True}})):
        assert not _same_typed_json(left, right), f"accepted type-substituted JSON: {left!r}"
    try:
        _parse_json(b'{"bindings":[],"bindings":[]}')
    except DuplicateJsonKey:
        pass
    else:
        raise AssertionError("accepted duplicate JSON object keys")
    assert _parse_json(b'{"bindings":[],"schema":1}') == {"bindings": [], "schema": 1}

    signed_case = next(case for case in CASES if case.signed and case.width == 8)
    signed_rows = [b"-1", b"0", b"1"] + [b"0"] * (signed_case.observation_count - 3)
    assert _canonical_observations(b"\n".join(signed_rows) + b"\n", signed_case)
    unsigned_case = next(case for case in CASES if not case.signed and case.width == 8)
    unsigned_rows = [b"0", b"1", b"255"] + [b"0"] * (unsigned_case.observation_count - 3)
    assert _canonical_observations(b"\n".join(unsigned_rows) + b"\n", unsigned_case)
    invalid_rows = [
        (b"00", unsigned_rows, unsigned_case),
        (b"-1", unsigned_rows, unsigned_case),
        (b"256", unsigned_rows, unsigned_case),
        (b"-0", signed_rows, signed_case),
        (b"128", signed_rows, signed_case),
        (b"+1", signed_rows, signed_case),
    ]
    for first, rows, case in invalid_rows:
        try:
            _canonical_observations(b"\n".join([first, *rows[1:]]) + b"\n", case)
        except ValueError:
            pass
        else:
            raise AssertionError(f"accepted malformed output rows for {case.label}")
    crlf = b"\r\n".join(unsigned_rows) + b"\r\n"
    try:
        _canonical_observations(crlf, unsigned_case)
    except ValueError:
        pass
    else:
        raise AssertionError("accepted CRLF output")
    for rows in (unsigned_rows[:-1], unsigned_rows + [b"0"]):
        try:
            _canonical_observations(b"\n".join(rows) + b"\n", unsigned_case)
        except ValueError:
            pass
        else:
            raise AssertionError("accepted wrong output row count")

    for case in CASES:
        document, identity = _sample_document(case)
        assert _eligible_identities(document, case) == [identity]
        worker = {key: identity[key] for key in WORKER_KEYS}
        assert _unique_selected_identity(document, worker, case) == identity

        duplicate = json.loads(json.dumps(document))
        duplicate_entry = json.loads(json.dumps(duplicate["bindings"][0]["binds"][0]))
        duplicate_entry["binder"]["id"]["ord"] = 8
        duplicate["bindings"][0]["binds"].append(duplicate_entry)
        assert _unique_selected_identity(duplicate, worker, case) is None
        assert _unique_selected_identity(document, dict(worker, name="decoy"), case) is None
        for invalid_ordinal in (7.0, "7", MAX_CANONICAL_ORDINAL + 1, True):
            bad = json.loads(json.dumps(document))
            bad["bindings"][0]["binds"][0]["binder"]["id"]["ord"] = invalid_ordinal
            assert _eligible_identities(bad, case) == []

        # Original operation, exact local identity, reps, and closed envelope.
        bad = json.loads(json.dumps(document))
        bad["bindings"][0]["binds"][0]["rhs"]["body"]["args"][0]["var"]["ord"] = 1
        assert _eligible_identities(bad, case) == []
        for field, value in (("kind", "con"), ("update", "updatable"),
                             ("free", [{"x": 1}])):
            bad = json.loads(json.dumps(document))
            bad["bindings"][0]["binds"][0]["rhs"][field] = value
            assert _eligible_identities(bad, case) == []
        bad = json.loads(json.dumps(document))
        bad["bindings"][0]["binds"][0]["rhs"]["type_reps"] = [case.input_rep]
        assert _eligible_identities(bad, case) == []
        bad = json.loads(json.dumps(document))
        bad_input_rep = "int" if case.input_rep != "int" else "word"
        bad["bindings"][0]["binds"][0]["rhs"]["args"][0]["reps"] = [bad_input_rep]
        assert _eligible_identities(bad, case) == []
        bad = json.loads(json.dumps(document))
        bad["bindings"][0]["binds"][0]["rhs"]["body"]["op"]["name"] = "decoy#"
        assert _eligible_identities(bad, case) == []

        expected = _expected_code(case)
        assert _plan_is_exact(case, expected)
        for index, replacement in ((0, dict(expected[0], initialized=[True, 1.0])),
                                   (1, dict(expected[1], slot=True)),
                                   (4, {"op": "aaload"})):
            mutated = list(expected)
            mutated[index] = replacement
            assert not _plan_is_exact(case, mutated)
        mutation_index = next(i for i, row in enumerate(expected)
                              if row.get("op") == ("lshr" if case.signed else "land"))
        mutated = list(expected)
        mutated[mutation_index] = {"op": "lushr" if case.signed else "lor"}
        assert not _plan_is_exact(case, mutated)

        assert _same_full_identity(identity, identity)
        assert not _same_full_identity(identity, dict(identity, ord=8))
        assert not _same_full_identity(identity, dict(identity, parent="decoy"))


class NativeSizedCastPipeline(unittest.TestCase):
    maxDiff = None

    @classmethod
    def setUpClass(cls) -> None:
        _pure_contract_controls()
        selectors = [name for name in dir(cls) if name.startswith("test_")]
        assert len(selectors) == CORPUS_COUNT

    def run_case(self, case: SizedCastCase) -> None:
        _run_case(self, case)


def _install_case_method(case: SizedCastCase) -> None:
    method_name = f"test_{case.label.replace('-', '_')}_fresh_pipeline"

    def run(self: NativeSizedCastPipeline) -> None:
        self.run_case(case)

    run.__name__ = method_name
    run.__doc__ = f"Fresh native differential and installed JAR for {case.primitive}."
    setattr(NativeSizedCastPipeline, method_name, run)


for _case in CASES:
    _install_case_method(_case)


if __name__ == "__main__":
    unittest.main()
