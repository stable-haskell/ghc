# SPDX-License-Identifier: Apache-2.0
"""Fresh native differential and installed-JAR acceptance for Int64# predicates.

The 6 normal unittest methods each compile one committed raw-worker fixture
with pinned native GHC -O1 and the installed CLI's ordinary automatic route.
Acceptance requires a v1 29-op signed-LONG plan, a receipt bound to the fresh
source/document/class, and exact binding between the selected document identity
and emitted-class link metadata. A copied standalone JAR runs twice under the
existing deny-default sandbox; its canonical 0/1 output must byte-match native.

The source itself is not qualification: missing fixtures fail before lease,
while route/receipt evidence is checked only after fresh compilation. No GHC,
frontend, JVM, or JAR execution occurs during static preparation.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
import re
import shutil
import sys
import unittest
import uuid
import zipfile
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


signed_predicate = _load(
    "maintained_signed_predicate_helpers_for_int64",
    ROOT / "tests/e2e/test_native_sized_int_predicate_pipeline.py",
)
demo = signed_predicate.demo
plan_mvp = signed_predicate.plan_mvp
jvm_sandbox = signed_predicate.jvm_sandbox
_same_typed_json = signed_predicate._same_typed_json
_is_ordinal = signed_predicate._is_ordinal
_limited = signed_predicate._limited
_file_binding = signed_predicate._file_binding
_assert_file_bindings = signed_predicate._assert_file_bindings
_check_process_probe = signed_predicate._check_process_probe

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
MAX_CANONICAL_ORDINAL = signed_predicate.MAX_CANONICAL_ORDINAL


def _invalid_json_constant(value: str) -> None:
    raise ValueError(f"non-JSON numeric constant: {value}")


def _parse_json(data: bytes) -> object:
    return json.loads(data, object_pairs_hook=signed_predicate._unique_json_object,
                      parse_constant=_invalid_json_constant)


@dataclass(frozen=True)
class PredicateCase:
    op: str
    rep: str
    width: int
    primitive: str
    fixture: str
    branch: str
    taken: int
    fallthrough: int
    reverse_loads: bool

    @property
    def label(self) -> str:
        return f"{self.op}-int{self.width}"


_RELATIONS = {
    "eq": ("ifeq", 1, 0, False),
    "ne": ("ifeq", 0, 1, False),
    "lt": ("iflt", 1, 0, False),
    "le": ("iflt", 0, 1, True),
    "gt": ("iflt", 1, 0, True),
    "ge": ("iflt", 0, 1, False),
}


def _cases() -> tuple[PredicateCase, ...]:
    result = []
    for op in ("lt", "le", "gt", "ge", "eq", "ne"):
        branch, taken, fallthrough, reverse = _RELATIONS[op]
        result.append(PredicateCase(
            op, "int64", 64, f"{op}Int64#",
            f"native-hs/plan-int64-predicate/fixtures/direct-{op}/Main.hs",
            branch, taken, fallthrough, reverse,
        ))
    return tuple(result)


CASES = _cases()


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _getfield() -> dict[str, object]:
    return {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
            "name": "w", "descriptor": "[J"}


def _expected_code(case: PredicateCase) -> list[dict[str, object]]:
    compared = ([{"op": "lload", "slot": 4}, {"op": "lload", "slot": 2}]
                if case.reverse_loads else
                [{"op": "lload", "slot": 2}, {"op": "lload", "slot": 4}])
    return [
        {"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, _getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2},
        {"op": "aload", "slot": 1}, _getfield(),
        {"op": "ldc_int", "value": 1}, {"op": "laload"}, {"op": "lstore", "slot": 4},
        *compared,
        {"op": "lcmp"}, {"op": case.branch, "target": "predicate_taken"},
        {"op": "ldc_long", "value": str(case.fallthrough)}, {"op": "lstore", "slot": 6},
        {"op": "goto", "target": "predicate_join"},
        {"op": "label", "name": "predicate_taken", "initialized": [0, 1, 2, 4]},
        {"op": "ldc_long", "value": str(case.taken)}, {"op": "lstore", "slot": 6},
        {"op": "label", "name": "predicate_join", "initialized": [0, 1, 2, 4, 6]},
        {"op": "aload", "slot": 1}, _getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6},
        {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"},
    ]


def _local_identity(identity: object) -> bool:
    if not isinstance(identity, dict):
        return False
    allowed = {"entity", "name", "ns", "ord"}
    return (set(identity) <= allowed and identity.get("entity") == "binding"
            and identity.get("ns") == "v" and isinstance(identity.get("name"), str)
            and bool(identity["name"]) and type(identity.get("ord")) is int
            and _is_ordinal(identity["ord"]) and "unit" not in identity
            and "module" not in identity)


def _global_value_identity(identity: object) -> bool:
    """Validate a full value identity, including optional parent provenance."""
    if not isinstance(identity, dict):
        return False
    allowed = {"entity", "module", "name", "ns", "unit", "ord", "parent"}
    if (not set(identity) <= allowed or identity.get("entity") != "binding"
            or identity.get("ns") != "v"
            or not isinstance(identity.get("unit"), str) or not identity["unit"]
            or not isinstance(identity.get("module"), str) or not identity["module"]
            or not isinstance(identity.get("name"), str) or not identity["name"]):
        return False
    if "ord" in identity and (type(identity["ord"]) is not int
                               or not _is_ordinal(identity["ord"])):
        return False
    if "parent" in identity and not isinstance(identity["parent"], str):
        return False
    return True


def _document_items(document: object) -> list[dict]:
    """Flatten bind groups while retaining other top-level rows for collision checks."""
    if not isinstance(document, dict) or not isinstance(document.get("bindings"), list):
        return []
    result: list[dict] = []
    for item in document["bindings"]:
        if not isinstance(item, dict):
            continue
        if item.get("kind") == "bind" and isinstance(item.get("binds"), list):
            result.extend(child for child in item["binds"] if isinstance(child, dict))
        else:
            result.append(item)
    return result


def _eligible_identities(document: object, case: PredicateCase) -> list[dict]:
    """Return exact full identities of direct raw workers for this case."""
    result = []
    for entry in _document_items(document):
        binder = entry.get("binder")
        if not isinstance(binder, dict) or binder.get("reps") != ["lifted"]:
            continue
        identity = binder.get("id")
        if not _global_value_identity(identity):
            continue
        rhs = entry.get("rhs")
        if (not isinstance(rhs, dict) or rhs.get("kind") != "closure"
                or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("type_reps") != ["int"]):
            continue
        formals = rhs.get("args")
        if not isinstance(formals, list) or len(formals) != 2:
            continue
        formal_ids = []
        for formal in formals:
            if (not isinstance(formal, dict) or formal.get("reps") != [case.rep]
                    or not _local_identity(formal.get("id"))):
                break
            formal_ids.append(formal["id"])
        if (len(formal_ids) != 2
                or _same_typed_json(formal_ids[0], formal_ids[1])):
            continue
        body = rhs.get("body")
        if (not isinstance(body, dict) or body.get("e") != "op"
                or body.get("result_reps") != ["int"]):
            continue
        operation = body.get("op")
        if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
                or operation.get("k") != "primop" or operation.get("name") != case.primitive):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(operand, dict) or set(operand) != {"var"}
                       for operand in operands)
                or not all(_local_identity(operand["var"]) for operand in operands)
                or not _same_typed_json([operand["var"] for operand in operands], formal_ids)):
            continue
        result.append(identity)
    return result


def _plan_is_exact(case: PredicateCase, code: object) -> bool:
    return (isinstance(code, list) and _same_typed_json(code, _expected_code(case))
            and len(code) == 29)


def _same_full_identity(document_identity: object, link_identity: object) -> bool:
    return (isinstance(document_identity, dict)
            and _same_typed_json(link_identity, document_identity))


def _unique_selected_identity(document: object, worker: object,
                              case: PredicateCase) -> dict | None:
    candidates = _eligible_identities(document, case)
    if len(candidates) != 1 or not isinstance(worker, dict):
        return None
    identity = candidates[0]
    same_identity_occurrences = [
        entry["binder"]["id"] for entry in _document_items(document)
        if isinstance(entry.get("binder"), dict)
        and _same_typed_json(entry["binder"].get("id"), identity)
    ]
    if len(same_identity_occurrences) != 1:
        return None
    return identity if all(identity.get(key) == worker.get(key) for key in WORKER_KEYS) else None


def _canonical_observations(output: bytes) -> list[bytes]:
    if not output.endswith(b"\n") or b"\r" in output:
        raise ValueError("output must use canonical LF rows and end with LF")
    rows = output[:-1].split(b"\n")
    if len(rows) != 13 or any(row not in (b"0", b"1") for row in rows):
        raise ValueError("expected thirteen canonical 0/1 result rows")
    return rows


def _check_receipt(test: unittest.TestCase, jar: Path, source: bytes,
                   case: PredicateCase) -> dict:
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
            {"start": 6, "cat": 2, "type": "long"},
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
        test.assertEqual(admission.get("gate"), "native-plan-v1")
        test.assertTrue(_same_typed_json(admission.get("worker"), worker))
        test.assertEqual(admission.get("source_sha256"), source_hash)
        test.assertEqual(admission.get("doc_sha256"), document_hash)
        code = plan.get("code")
        test.assertTrue(_plan_is_exact(case, code), "typed plan differs from frozen signed v1 ABI")
        assert isinstance(code, list)
        test.assertEqual(sum(item.get("op") == "label" for item in code), 3)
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
                             f"expected one exact direct {case.primitive}/{case.rep} worker")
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


def _run_case(test: unittest.TestCase, case: PredicateCase) -> None:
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
    with cli_path.open("rb") as handle:
        test.assertIn(handle.read(4),
                      (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command is not the admitted native executable")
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
    native_work = demo.fresh_work(test, f"int64-predicate-{case.label}-native-")
    installed_work = demo.fresh_work(test, f"int64-predicate-{case.label}-cli-")
    native_tmp = demo.fresh_work(test, f"int64-predicate-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"int64-predicate-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"int64-predicate-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"int64-predicate-{case.label}-jvm-home-")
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
        "signed_predicate_helper": _file_binding(Path(signed_predicate.__file__)),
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
    native_rows = _canonical_observations(native_result.stdout)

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

    copy_dir = demo.fresh_work(test, f"int64-predicate-{case.label}-jar-copy-")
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
            "case": case.label, "files": bound_files, "commands": commands,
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
        rows = _canonical_observations(launched.stdout)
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
        "fixture": case.fixture, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def _sample_document(case: PredicateCase) -> tuple[dict, dict]:
    first = {"entity": "binding", "name": "lhs", "ns": "v", "ord": 0}
    second = {"entity": "binding", "name": "rhs", "ns": "v", "ord": 1}
    identity = {"entity": "binding", "unit": "main", "module": "Main",
                "name": "worker", "ns": "v", "ord": 7}
    entry = {
        "binder": {"id": identity, "reps": ["lifted"]},
        "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                "type_reps": ["int"],
                "args": [{"id": first, "reps": [case.rep]},
                         {"id": second, "reps": [case.rep]}],
                "body": {"e": "op", "result_reps": ["int"],
                         "op": {"k": "primop", "name": case.primitive},
                         "args": [{"var": first}, {"var": second}]}},
    }
    return {"bindings": [{"kind": "bind", "binds": [entry]}]}, identity


def _pure_contract_controls() -> None:
    assert len(CASES) == 6
    assert len({case.fixture for case in CASES}) == 6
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
    except ValueError:
        pass
    else:
        raise AssertionError("accepted duplicate JSON object keys")
    assert _parse_json(b'{"bindings":[],"schema":1}') == {"bindings": [], "schema": 1}
    for non_json in (b'{"value":NaN}', b'{"value":Infinity}', b'{"value":-Infinity}'):
        try:
            _parse_json(non_json)
        except ValueError:
            pass
        else:
            raise AssertionError(f"accepted non-JSON numeric constant: {non_json!r}")
    valid_output = (b"0\n1\n" * 6) + b"0\n"
    assert len(_canonical_observations(valid_output)) == 13
    for invalid in (b"00\n" * 13, b"-1\n" * 13, b"1\r\n" * 13,
                    b"2\n" * 13, b"0\n" * 12, b"0\n" * 14):
        try:
            _canonical_observations(invalid)
        except ValueError:
            pass
        else:
            raise AssertionError(f"accepted malformed output rows: {invalid[:16]!r}")
    for case in CASES:
        fixture = ROOT / case.fixture
        source = fixture.read_text(encoding="utf-8")
        assert source.count("{-# NOINLINE ") == 1
        assert f"{case.primitive} left right" in source
        assert "main :: IO ()" in source
        input_section = source.split("inputs =", 1)[1].split("main :: IO ()", 1)[0]
        input_pairs = re.findall(
            r"\((?:minBound|maxBound|-?[0-9]+),\s*(?:minBound|maxBound|-?[0-9]+)\)",
            input_section,
        )
        assert len(input_pairs) == 13, f"{case.fixture}: expected thirteen boundary pairs"
        document, identity = _sample_document(case)
        assert _eligible_identities(document, case) == [identity]
        worker = {key: identity[key] for key in WORKER_KEYS}
        assert _unique_selected_identity(document, worker, case) == identity
        parent_identity = copy.deepcopy(document)
        parent_identity["bindings"][0]["binds"][0]["binder"]["id"]["parent"] = "Parent"
        parent_worker = {key: parent_identity["bindings"][0]["binds"][0]["binder"]["id"][key]
                         for key in WORKER_KEYS}
        parent_full_id = parent_identity["bindings"][0]["binds"][0]["binder"]["id"]
        assert _eligible_identities(parent_identity, case) == [parent_full_id]
        assert _unique_selected_identity(parent_identity, parent_worker, case) == parent_full_id
        # JSON round-tripping splits object occurrences like a real parsed
        # document. The mutation touches only the second body var, leaving its
        # formal at the valid ordinal 1.
        parsed_document = json.loads(json.dumps(document))
        for substituted in (True, 1.0):
            bad_occurrence = copy.deepcopy(parsed_document)
            rhs = bad_occurrence["bindings"][0]["binds"][0]["rhs"]
            rhs["body"]["args"][1]["var"]["ord"] = substituted
            assert rhs["args"][1]["id"]["ord"] == 1
            assert _eligible_identities(bad_occurrence, case) == []
        string_ghost = copy.deepcopy(document)
        string_ghost["bindings"].append({
            "kind": "string", "binder": copy.deepcopy(
                document["bindings"][0]["binds"][0]["binder"]), "bytes": "00"})
        assert _unique_selected_identity(string_ghost, worker, case) is None
        duplicate = copy.deepcopy(document)
        duplicate_entry = copy.deepcopy(duplicate["bindings"][0]["binds"][0])
        duplicate_entry["binder"]["id"]["ord"] = 8
        duplicate["bindings"][0]["binds"].append(duplicate_entry)
        assert _unique_selected_identity(duplicate, worker, case) is None
        assert _unique_selected_identity(document, dict(worker, name="decoy"), case) is None
        for invalid_ordinal in (7.0, "7", MAX_CANONICAL_ORDINAL + 1, True):
            bad_ordinal = copy.deepcopy(document)
            bad_ordinal["bindings"][0]["binds"][0]["binder"]["id"]["ord"] = invalid_ordinal
            assert _eligible_identities(bad_ordinal, case) == []
        # Mutate one semantic binding at a time; these must not be mistaken
        # for the plan's unique direct operation or the frozen wire program.
        bad_order = copy.deepcopy(document)
        body = bad_order["bindings"][0]["binds"][0]["rhs"]["body"]
        body["args"].reverse()
        assert _eligible_identities(bad_order, case) == []
        bad_result = copy.deepcopy(document)
        bad_result["bindings"][0]["binds"][0]["rhs"]["type_reps"] = [case.rep]
        assert _eligible_identities(bad_result, case) == []
        bad_formals = copy.deepcopy(document)
        rhs = bad_formals["bindings"][0]["binds"][0]["rhs"]
        rhs["args"][1]["id"] = rhs["args"][0]["id"]
        rhs["body"]["args"][1]["var"] = rhs["args"][0]["id"]
        assert _eligible_identities(bad_formals, case) == []
        assert _plan_is_exact(case, _expected_code(case))
        for bad_value in (True, 1.0):
            mutated = [dict(item) for item in _expected_code(case)]
            mutated[1] = {"op": "aload", "slot": bad_value}
            assert not _plan_is_exact(case, mutated)
        mutated = [dict(item) for item in _expected_code(case)]
        mutated[4] = {"op": "aaload"}
        assert not _plan_is_exact(case, mutated)
        mutated = [dict(item) for item in _expected_code(case)]
        branch_index = next(index for index, item in enumerate(mutated)
                            if item.get("op") in ("ifeq", "iflt"))
        mutated[branch_index] = {"op": "goto", "target": "predicate_taken"}
        assert not _plan_is_exact(case, mutated)
        # Full identity equality is strict: ord and every additional field
        # present in the compiler-selected identity must survive link metadata.
        assert _same_full_identity(identity, identity)
        assert not _same_full_identity(identity, dict(identity, ord=8))
        assert not _same_full_identity(identity, dict(identity, parent="decoy"))


class NativeInt64PredicatePipeline(unittest.TestCase):
    maxDiff = None

    @classmethod
    def setUpClass(cls) -> None:
        _pure_contract_controls()

    def run_case(self, case: PredicateCase) -> None:
        _run_case(self, case)


def _install_case_method(case: PredicateCase) -> None:
    method_name = f"test_{case.op}_int{case.width}_fresh_pipeline"

    def run(self: NativeInt64PredicatePipeline) -> None:
        self.run_case(case)

    run.__name__ = method_name
    run.__doc__ = f"Fresh native differential and installed JAR for {case.primitive}."
    setattr(NativeInt64PredicatePipeline, method_name, run)


for _case in CASES:
    _install_case_method(_case)


if __name__ == "__main__":
    unittest.main()
