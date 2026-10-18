# SPDX-License-Identifier: Apache-2.0
"""Fresh differential acceptance for direct Int64#/Word64# arithmetic.

Each selector compiles one original one-worker source with pinned native GHC
and the installed native source CLI. Acceptance requires the exact direct
primop plan, compiler receipt, document/link identity binding, and two plain
copied-JAR launches matching fresh native output. Runtime selectors skip
explicitly until the existing integration lease and installed native route are
available; a skip is not qualification.
"""
from __future__ import annotations

import hashlib
import importlib.util
import copy
import io
import json
import os
import re
import shutil
import sys
import tempfile
import unittest
import uuid
import warnings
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


demo = _load("source_to_jar_demo_for_int64_word64_arithmetic",
             ROOT / "tests/e2e/test_source_to_jar_demo.py")
plan_mvp = _load("native_plan_mvp_for_int64_word64_arithmetic",
                 ROOT / "tests/e2e/test_native_plan_mvp.py")
sized = _load("sized_pipeline_helpers_for_int64_word64_arithmetic",
              ROOT / "tests/e2e/test_native_sized_arithmetic_pipeline.py")
int64_predicate = _load("int64_predicate_helpers_for_int64_word64_arithmetic",
                        ROOT / "tests/e2e/test_native_int64_predicate_pipeline.py")
int_tree = _load("entry_evidence_for_int64_word64_arithmetic",
                 ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")

PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
DOC_PATH = "META-INF/ghcjvm/jstg.json"
ENTRY_PATH = int_tree.ENTRY_PATH


@dataclass(frozen=True)
class ArithmeticCase:
    label: str
    fixture: str
    family: str
    primop: str
    rep: str
    gate: str
    op: str


_OPS = (("plus", "ladd"), ("sub", "lsub"), ("times", "lmul"))


def _cases() -> tuple[ArithmeticCase, ...]:
    rows = []
    for family, rep, gate in (
        ("int64", "int64", "native-plan-v1"),
        ("word64", "word64", "native-plan-v1"),
    ):
        for name, wire in _OPS:
            rows.append(ArithmeticCase(
                f"{name}-{family}",
                f"tests/e2e/fixtures/native-int64-word64-arithmetic/{name}-{family}/Main.hs",
                family, f"{name}{family.title()}#", rep, gate, wire))
    return tuple(rows)


CASES = _cases()


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _native_cli_magic(path: Path) -> bool:
    """Reject shell/Java wrappers; the installed compiler must be native."""
    with path.open("rb") as handle:
        return handle.read(4) in (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF")


def _canonical_link_label(value: object) -> bool:
    return (type(value) is int and int64_predicate._is_ordinal(value)
            and value <= int64_predicate.MAX_CANONICAL_ORDINAL)


def _eligible_identities(document: object, case: ArithmeticCase) -> list[dict]:
    """Match one original direct operation with typed, full local identities."""
    matches = []
    for entry in int64_predicate._document_items(document):
        binder = entry.get("binder")
        if not isinstance(binder, dict) or binder.get("reps") != ["lifted"]:
            continue
        identity = binder.get("id")
        if not int64_predicate._global_value_identity(identity):
            continue
        rhs = entry.get("rhs")
        if (not isinstance(rhs, dict) or rhs.get("kind") != "closure"
                or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("type_reps") != [case.rep]):
            continue
        args = rhs.get("args")
        if not isinstance(args, list) or len(args) != 2:
            continue
        formals = []
        for arg in args:
            if (not isinstance(arg, dict) or arg.get("reps") != [case.rep]
                    or not int64_predicate._local_identity(arg.get("id"))):
                break
            formals.append(arg["id"])
        if (len(formals) != 2
                or int64_predicate._same_typed_json(formals[0], formals[1])):
            continue
        body = rhs.get("body")
        op = body.get("op") if isinstance(body, dict) else None
        operands = body.get("args") if isinstance(body, dict) else None
        if (not isinstance(body, dict) or body.get("e") != "op"
                or body.get("result_reps") != [case.rep]
                or not isinstance(op, dict) or set(op) != {"k", "name"}
                or op.get("k") != "primop" or op.get("name") != case.primop
                or not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(arg, dict) or set(arg) != {"var"}
                       for arg in operands)
                or not int64_predicate._same_typed_json(
                    [arg["var"] for arg in operands], formals)):
            continue
        matches.append(identity)
    return matches


def _sample_document(case: ArithmeticCase) -> dict:
    top = {"entity": "binding", "unit": "main", "module": "Main",
           "name": "rawWorker", "ns": "v"}
    left = {"entity": "binding", "name": "left", "ns": "v", "ord": 0}
    right = {"entity": "binding", "name": "right", "ns": "v", "ord": 1}
    entry = {"binder": {"id": top, "reps": ["lifted"]},
             "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                     "type_reps": [case.rep],
                     "args": [{"id": copy.deepcopy(left), "reps": [case.rep]},
                              {"id": copy.deepcopy(right), "reps": [case.rep]}],
                     "body": {"e": "op", "result_reps": [case.rep],
                              "op": {"k": "primop", "name": case.primop},
                              "args": [{"var": copy.deepcopy(left)},
                                       {"var": copy.deepcopy(right)}]}}}
    return {"bindings": [{"kind": "bind", "binds": [entry]}]}


def _synthetic_archive(case: ArithmeticCase, *, plan_change=None, link_change=None,
                       duplicate_identity=False, duplicate_class=False) -> io.BytesIO:
    """Evidence-only archive for receipt regressions; fake class bytes never execute."""
    document = int_tree._sample_document()
    candidate = _sample_document(case)["bindings"][0]["binds"][0]
    identity = candidate["binder"]["id"]
    document["bindings"].append({"kind": "bind", "rec": False, "binds": [candidate]})
    if duplicate_identity:
        document["bindings"].append({"kind": "string",
                                     "binder": {"id": copy.deepcopy(identity)}})
    document_bytes = json.dumps(document, sort_keys=True).encode()
    worker = {key: identity[key] for key in ("unit", "module", "name", "ns")}
    source = b"synthetic arithmetic receipt evidence; not an oracle\n"
    emitted, class_bytes = "hs/main/Main.class", b"fake class bytes; never loaded"
    plan = {
        "plan_schema": 1, "profile": "mplan-blockInt-v1",
        "descriptor": "(Lghcjvm/rts/Fiber;)I", "worker": worker,
        "method": {"owner": "hs/main/Main", "name": "b23"},
        "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
        "source_meta": {}, "regions": [],
        "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
        "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                     {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
        "slots": [{"start": slot, "cat": 2, "type": "long"} for slot in (2, 4, 6)],
        "code": _expected_code(case),
        "admission": {"worker": worker, "doc_sha256": _sha(document_bytes),
                      "source_sha256": _sha(source), "gate": case.gate},
    }
    if plan_change:
        plan_change(plan)
    plan_bytes = json.dumps(plan, sort_keys=True).encode()
    receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker),
               "source_sha256": _sha(source), "plan_sha256": _sha(plan_bytes),
               "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
    link = {"bindings": [{"id": copy.deepcopy(identity), "label": 23, "kind": "function"}]}
    if link_change:
        link_change(link)
    result = io.BytesIO()
    with zipfile.ZipFile(result, "w") as archive:
        rows = [
            (DOC_PATH, document_bytes), (PLAN_PATH, plan_bytes),
            (RECEIPT_PATH, json.dumps(receipt).encode()), (emitted, class_bytes),
            ("hs/main/Main.link.json", json.dumps(link).encode()),
            (ENTRY_PATH, json.dumps(int_tree.EXPECTED_ENTRY).encode()),
            ("META-INF/MANIFEST.MF",
             b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"),
            ("ghcjvm/rts/JarMain.class", b"fake launcher; evidence only"),
        ]
        if duplicate_class:
            rows.append((emitted, b"different duplicate class bytes"))
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path, contents in rows:
                archive.writestr(path, contents)
    result.seek(0)
    return result


def _expected_code(case: ArithmeticCase) -> list[dict]:
    def read(index: int, slot: int) -> list[dict]:
        return [
            {"op": "aload", "slot": 1},
            {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w",
             "descriptor": "[J"},
            {"op": "ldc_int", "value": index}, {"op": "laload"},
            {"op": "lstore", "slot": slot},
        ]

    return ([{"op": "label", "name": "entry", "initialized": [0, 1]}]
            + read(0, 2) + read(1, 4)
            + [{"op": "lload", "slot": 2}, {"op": "lload", "slot": 4},
               {"op": case.op}, {"op": "lstore", "slot": 6}]
            + [{"op": "aload", "slot": 1},
               {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w",
                "descriptor": "[J"},
               {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6},
               {"op": "lastore"}, {"op": "ldc_int", "value": 2},
               {"op": "ireturn"}])


def _assert_rows(test: unittest.TestCase, output: bytes, case: ArithmeticCase,
                 context: str) -> None:
    test.assertTrue(output.endswith(b"\n"), f"{context}: missing final LF")
    test.assertNotIn(b"\r", output, f"{context}: CR in output")
    rows = output[:-1].split(b"\n")
    test.assertEqual(len(rows), 12, f"{context}: expected twelve results")
    pattern = rb"(?:0|[1-9][0-9]*)" if case.family == "word64" else rb"(?:0|-?[1-9][0-9]*)"
    for index, row in enumerate(rows):
        test.assertIsNotNone(re.fullmatch(pattern, row),
                             f"{context}: noncanonical decimal row {index}")
        value = int(row, 10)
        if case.family == "word64":
            test.assertGreaterEqual(value, 0, f"{context}: negative Word64 row {index}")
            test.assertLess(value, 1 << 64, f"{context}: Word64 overflow row {index}")
        else:
            test.assertGreaterEqual(value, -(1 << 63), f"{context}: Int64 underflow row {index}")
            test.assertLess(value, 1 << 63, f"{context}: Int64 overflow row {index}")


def _receipt(test: unittest.TestCase, jar: Path, source: bytes,
             case: ArithmeticCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        receipt = int_tree._json(archive.read(RECEIPT_PATH))
        test.assertEqual(set(receipt), {"plan_receipt_schema", "worker", "source_sha256",
                                       "plan_sha256", "emitted_class", "class_sha256"})
        test.assertIs(type(receipt["plan_receipt_schema"]), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = int_tree._json(plan_bytes)
        test.assertEqual(set(plan), {"admission", "code", "descriptor", "doc_sha256",
                                    "limits", "method", "plan_schema", "profile",
                                    "regions", "reserved", "slots", "source_meta",
                                    "source_sha256", "worker"})
        test.assertTrue(int_tree.shared._same_typed_json(
            plan["code"], _expected_code(case)), "physical plan differs from frozen LONG ABI")
        same = int_tree.shared._same_typed_json
        test.assertTrue(same(plan["worker"], receipt["worker"]))
        worker = plan["worker"]
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), {"unit", "module", "name", "ns"})
        test.assertTrue(all(type(worker.get(key)) is str and worker[key]
                            for key in ("unit", "module", "name", "ns")))
        test.assertIs(type(plan["plan_schema"]), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan["profile"], "mplan-blockInt-v1")
        test.assertEqual(plan["descriptor"], "(Lghcjvm/rts/Fiber;)I")
        test.assertTrue(same(plan["limits"], {"max_slots": 16, "max_instructions": 64,
                                                "max_labels": 16}))
        test.assertTrue(same(plan["slots"], [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"},
        ]))
        test.assertTrue(same(plan["reserved"], [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
        ]))
        test.assertTrue(same(plan["regions"], []))
        test.assertTrue(same(plan["source_meta"], {}))
        doc_bytes = archive.read(DOC_PATH)
        doc_hash, source_hash = _sha(doc_bytes), _sha(source)
        test.assertEqual(plan["doc_sha256"], doc_hash)
        test.assertEqual(plan["source_sha256"], source_hash)
        admission = plan["admission"]
        test.assertEqual(set(admission), {"worker", "doc_sha256", "source_sha256", "gate"})
        test.assertTrue(same(admission, {"worker": plan["worker"], "doc_sha256": doc_hash,
                                         "source_sha256": source_hash, "gate": case.gate}))
        emitted = receipt["emitted_class"]
        test.assertIsInstance(emitted, str)
        test.assertTrue(emitted.endswith(".class"))
        test.assertFalse(emitted.startswith("/"))
        test.assertNotIn("..", emitted.split("/"))
        test.assertEqual(names.count(emitted), 1, "emitted class must occur exactly once")
        test.assertEqual(receipt["class_sha256"], _sha(archive.read(emitted)))
        method = plan["method"]
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method["owner"], emitted[:-6])
        test.assertIs(type(method["name"]), str)
        label_match = re.fullmatch(r"b(0|[1-9][0-9]*)", method["name"])
        test.assertIsNotNone(label_match)
        assert label_match is not None
        test.assertLessEqual(int(label_match.group(1)), 2147483647)

        document = int_tree._json(doc_bytes)
        entry = int_tree._check_entry(test, archive, names, document)
        candidates = _eligible_identities(document, case)
        test.assertEqual(len(candidates), 1, "expected one original direct-op worker")
        identity = candidates[0]
        test.assertTrue(same({key: identity.get(key) for key in ("unit", "module", "name", "ns")},
                             worker))
        link = method["owner"] + ".link.json"
        test.assertEqual(names.count(link), 1, "missing/duplicate class link metadata")
        metadata = int_tree._json(archive.read(link))
        bindings = [b for b in metadata.get("bindings", [])
                    if isinstance(b, dict)
                    and int64_predicate._same_full_identity(identity, b.get("id"))]
        test.assertEqual(len(bindings), 1, "link metadata does not uniquely bind full identity")
        test.assertTrue(int_tree.shared._same_typed_json(bindings[0].get("id"), identity),
                        "link metadata changed full document identity")
        test.assertEqual(bindings[0].get("kind"), "function")
        test.assertNotIn("refusal", bindings[0])
        label = bindings[0].get("label")
        test.assertTrue(_canonical_link_label(label), "link label must be a bounded JSON integer")
        test.assertEqual(method["name"], "b" + str(label))
        occurrences = [entry for entry in int64_predicate._document_items(document)
                       if isinstance(entry.get("binder"), dict)
                       and int64_predicate._same_full_identity(
                           identity, entry["binder"].get("id"))]
        test.assertEqual(len(occurrences), 1,
                         "selected full identity must occur exactly once in all document rows")
        return {"identity": identity, "receipt": receipt, "method": method,
                "plan_sha256": _sha(plan_bytes), "doc_sha256": doc_hash, **entry}


def _run_case(test: unittest.TestCase, case: ArithmeticCase, cli: str,
              java: str, tools: dict, logdir: Path) -> None:
    fixture = ROOT / case.fixture
    source = fixture.read_bytes()
    test.assertEqual(source.count(b"{-# NOINLINE "), 1,
                     f"{case.label}: expected one raw worker")
    native_work = demo.fresh_work(test, f"i64w64-{case.label}-native-")
    installed_work = demo.fresh_work(test, f"i64w64-{case.label}-installed-")
    copy_work = demo.fresh_work(test, f"i64w64-{case.label}-jar-copy-")
    native_tmp = demo.fresh_work(test, f"i64w64-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"i64w64-{case.label}-native-home-")
    installed_tmp = demo.fresh_work(test, f"i64w64-{case.label}-installed-tmp-")
    installed_home = demo.fresh_work(test, f"i64w64-{case.label}-installed-home-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)

    native_bin = native_work / f"{case.label}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    test.assertNotIn("GHCRTS", native_env)
    native_argv = [str(plan_mvp.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                   "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_compile = demo.run_child(test, logdir, f"{case.label}-native-compile",
                                    sized._cpu_limited(native_argv), native_work,
                                    demo.COMPILE_TIMEOUT, native_env)
    test.assertEqual(native_compile.returncode, 0,
                     f"{case.label}: pinned native GHC compile failed; {logdir}")
    test.assertTrue(native_bin.is_file())
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    native_run = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)})
    demo.write_run_log(logdir, f"{case.label}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_run.status,
                       stdout=native_run.stdout, stderr=native_run.stderr)
    test.assertIsNone(native_run.ended)
    test.assertEqual(native_run.status, 0)
    test.assertEqual(native_run.stderr, b"")
    _assert_rows(test, native_run.stdout, case, f"{case.label} native")

    jar = installed_work / f"{case.label}.jar"
    installed_env = demo.clean_env(tmpdir=installed_tmp, homedir=installed_home)
    test.assertNotIn("GHCRTS", installed_env)
    installed_argv = [cli, "+RTS", "-M384m", "-RTS", "Main.hs", "-o", str(jar)]
    compiled = demo.run_child(test, logdir, f"{case.label}-installed-compile",
                              sized._cpu_limited(installed_argv), installed_work,
                              demo.COMPILE_TIMEOUT, installed_env)
    test.assertEqual(compiled.returncode, 0,
                     f"{case.label}: installed native source CLI failed; {logdir}")
    test.assertTrue(jar.is_file())
    attribution = _receipt(test, jar, source, case)
    (logdir / f"{case.label}.attribution.json").write_text(
        json.dumps({"case": case.label, "tools": tools, "attribution": attribution,
                    "native_compile_argv": native_argv,
                    "installed_compile_argv": installed_argv},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")

    copied = copy_work / f"{case.label}-{uuid.uuid4().hex}.jar"
    cli_prefix = Path(tools["installed_native_cli"]["path"]).parent.parent.resolve()
    test.assertNotIn(cli_prefix, copy_work.parents,
                     "JAR copy must be outside the installed CLI prefix")
    shutil.copy2(jar, copied)
    test.assertEqual(sorted(p.name for p in copy_work.iterdir()), [copied.name],
                     "copied runtime directory must contain only the JAR")
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    jvm_env = demo.clean_env(tmpdir=installed_tmp, homedir=installed_home)
    java_home = demo.cached_jdk_home(java, logdir, jvm_env)
    test.assertIsNotNone(java_home)
    assert java_home is not None
    release = java_home / "release"
    test.assertTrue(release.is_file())
    release_bytes = release.read_bytes()
    test.assertRegex(release_bytes.decode("utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    tools["jdk_release"] = {"path": str(release), "sha256": _sha(release_bytes)}
    (logdir / f"{case.label}.runtime-bindings.json").write_text(
        json.dumps({"case": case.label, "tools": tools,
                    "runtime_argv": [java, "-jar", f"<owned-copy>/{copied.name}"],
                    "copied_jar_sha256": jar_hash,
                    "source_sha256": _sha(source), "attribution": attribution},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")

    outputs = []
    for index in range(2):
        tmp_before = demo.snapshot_tree(installed_tmp)
        home_before = demo.snapshot_tree(installed_home)
        argv = [java, "-jar", str(copied)]
        run = demo.run_child(test, logdir, f"{case.label}-java-{index + 1}", argv,
                             copy_work, demo.RUN_TIMEOUT, jvm_env)
        test.assertEqual(run.returncode, 0, f"{case.label}: plain java -jar failed")
        test.assertEqual(run.stderr, b"")
        _assert_rows(test, run.stdout, case, f"{case.label} JAR launch {index + 1}")
        test.assertEqual(run.stdout, native_run.stdout,
                         f"{case.label}: JAR differs from fresh pinned native output")
        outputs.append(run.stdout)
        test.assertEqual(demo.without_jvm_admin(
            demo.snapshot_tree(installed_tmp) - tmp_before), [])
        test.assertEqual(sorted(demo.snapshot_tree(installed_home) - home_before), [])
        probe_ok, matches = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"pgrep failed after launch: {matches}")
        test.assertEqual(matches, [], f"owned Java process remains: {matches}")
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(_sha(copied.read_bytes()), jar_hash,
                     "copied JAR changed across launches")
    test.assertEqual(sorted(path.name for path in copy_work.iterdir()), [copied.name],
                     "copied runtime directory changed during launches")
    test.assertEqual(_sha(fixture.read_bytes()), _sha(source),
                     "original fixture changed during the run")
    for tool_name, item in tools.items():
        test.assertEqual(_sha(Path(item["path"]).read_bytes()), item["sha256"],
                         f"{tool_name} changed during the run")
    assets = sorted(path for path in demo.snapshot_tree(installed_tmp)
                    if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [], f"extracted native assets remain: {assets}")


class NativeInt64Word64ArithmeticPipeline(unittest.TestCase):
    maxDiff = None

    def test_native_cli_magic_rejects_wrappers_without_running_them(self) -> None:
        with tempfile.TemporaryDirectory(prefix="native-cli-magic-") as directory:
            candidate = Path(directory) / "candidate"
            candidate.write_bytes(b"#!/bin/sh\necho must-not-run\n")
            self.assertFalse(_native_cli_magic(candidate))
            for header in (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"):
                candidate.write_bytes(header + b"synthetic header only")
                self.assertTrue(_native_cli_magic(candidate))

    def test_receipt_wire_types_metadata_and_duplicate_class_are_strict(self) -> None:
        case = CASES[0]
        source = b"synthetic arithmetic receipt evidence; not an oracle\n"
        valid = _synthetic_archive(case)
        selected = _receipt(self, valid, source, case)
        self.assertEqual(selected["identity"]["name"], "rawWorker")

        malformed_plans = (
            lambda plan: plan["limits"].update(max_slots=16.0),
            lambda plan: plan["reserved"][0].update(slot=False),
            lambda plan: plan["slots"][0].update(cat=2.0),
            lambda plan: plan.update(regions=[{"region": "unexpected"}]),
            lambda plan: plan.update(source_meta={"unexpected": True}),
        )
        for change in malformed_plans:
            with self.subTest(change=change), self.assertRaises(AssertionError):
                _receipt(self, _synthetic_archive(case, plan_change=change), source, case)
        with self.assertRaises(AssertionError):
            _receipt(self, _synthetic_archive(
                case, link_change=lambda link: link["bindings"][0].update(label="23")),
                source, case)
        with self.assertRaises(AssertionError):
            _receipt(self, _synthetic_archive(case, duplicate_identity=True), source, case)
        with self.assertRaises(AssertionError):
            _receipt(self, _synthetic_archive(case, duplicate_class=True), source, case)

    def test_static_six_case_matrix_and_physical_abi(self) -> None:
        self.assertEqual(len(CASES), 6)
        self.assertEqual({case.family for case in CASES}, {"int64", "word64"})
        self.assertEqual({case.op for case in CASES}, {"ladd", "lsub", "lmul"})
        self.assertEqual({case.gate for case in CASES}, {"native-plan-v1"})
        for case in CASES:
            code = _expected_code(case)
            self.assertEqual(len(code), 22)
            self.assertEqual(code[13]["op"], case.op)
            self.assertEqual(code[-2:], [{"op": "ldc_int", "value": 2},
                                         {"op": "ireturn"}])
            self.assertEqual([op["slot"] for op in code
                              if op["op"] == "lstore"], [2, 4, 6])
            self.assertEqual([op["value"] for op in code
                              if op["op"] == "ldc_int"], [0, 1, 0, 2])

    def test_independent_64_bit_modular_reference_edges(self) -> None:
        signed = [0, 1, -1, -(1 << 63), (1 << 63) - 1]
        unsigned = [0, 1, (1 << 63), (1 << 64) - 1]
        for family, values in (("int64", signed), ("word64", unsigned)):
            for left, right in zip(values, reversed(values)):
                for name, _wire in _OPS:
                    raw = {"plus": left + right, "sub": left - right,
                           "times": left * right}[name] % (1 << 64)
                    observed = raw if family == "word64" or raw < (1 << 63) else raw - (1 << 64)
                    self.assertGreaterEqual(observed, 0 if family == "word64" else -(1 << 63))
                    self.assertLess(observed, (1 << 64) if family == "word64" else (1 << 63))
        signed = lambda value: ((value + (1 << 63)) % (1 << 64)) - (1 << 63)
        self.assertEqual(signed(((1 << 63) - 1) + 1), -(1 << 63))
        self.assertEqual(signed((-(1 << 63)) - 1), (1 << 63) - 1)
        self.assertEqual(signed(((1 << 63) - 1) * 2), -2)
        self.assertEqual(((1 << 64) - 1 + 1) % (1 << 64), 0)
        self.assertEqual((0 - 1) % (1 << 64), (1 << 64) - 1)
        self.assertEqual(((1 << 64) - 1) * 2 % (1 << 64), (1 << 64) - 2)

    def test_fixture_bindings_are_distinct_and_original(self) -> None:
        self.assertEqual(len({case.fixture for case in CASES}), 6)
        for case in CASES:
            source = (ROOT / case.fixture).read_bytes()
            self.assertEqual(source.count(b"{-# NOINLINE "), 1, case.label)
            self.assertIn(case.primop.encode("ascii"), source)
            self.assertIn(b"main :: IO ()", source)
            pairs_source = source.split(b"pairs =", 1)[1].split(b"main :: IO ()", 1)[0]
            self.assertEqual(pairs_source.count(b"("), 12, case.label)

    def test_candidate_scan_preserves_order_and_typed_identity(self) -> None:
        case = CASES[0]
        document = _sample_document(case)
        entry = document["bindings"][0]["binds"][0]
        identity = entry["binder"]["id"]
        self.assertEqual(_eligible_identities(document, case), [identity])
        reversed_doc = copy.deepcopy(document)
        reversed_entry = reversed_doc["bindings"][0]["binds"][0]
        reversed_entry["rhs"]["body"]["args"].reverse()
        self.assertEqual(_eligible_identities(reversed_doc, case), [])
        coerced_doc = copy.deepcopy(document)
        coerced_entry = coerced_doc["bindings"][0]["binds"][0]
        coerced_entry["rhs"]["body"]["args"][1]["var"]["ord"] = True
        self.assertEqual(_eligible_identities(coerced_doc, case), [])
        duplicate_doc = copy.deepcopy(document)
        duplicate_doc["bindings"][0]["binds"].append(
            copy.deepcopy(duplicate_doc["bindings"][0]["binds"][0]))
        self.assertEqual(len(_eligible_identities(duplicate_doc, case)), 2)

    def run_case(self, case: ArithmeticCase) -> None:
        fixture = ROOT / case.fixture
        self.assertTrue(fixture.is_file(),
                        f"missing original fixture {fixture}; no cached substitute accepted")
        cli = plan_mvp.need_leased(self)
        ghc = plan_mvp.PINNED_GHC
        self.assertTrue(ghc.is_file(), f"pinned native GHC missing: {ghc}")
        ghc_hash = _sha(ghc.read_bytes())
        self.assertEqual(ghc_hash, plan_mvp.PINNED_GHC_SHA256)
        cli_path = Path(shutil.which(cli) or cli).resolve(strict=True)
        self.assertTrue(os.access(cli_path, os.X_OK))
        self.assertTrue(_native_cli_magic(cli_path),
                        f"installed native CLI is not a Mach-O/ELF executable: {cli_path}")
        java = demo.resolve_java()
        java_path = Path(shutil.which(java) or java).resolve(strict=True)
        self.assertTrue(os.access(java_path, os.X_OK))
        tools = {"pinned_native_ghc": {"path": str(ghc), "sha256": ghc_hash},
                 "installed_native_cli": {"path": str(cli_path),
                                          "sha256": _sha(cli_path.read_bytes())},
                 "java": {"path": str(java_path), "sha256": _sha(java_path.read_bytes())}}
        _run_case(self, case, str(cli_path), str(java_path), tools, demo.case_log(self))


for _case in CASES:
    _test_name = "test_fresh_native_and_installed_jar_" + _case.label.replace("-", "_")
    setattr(NativeInt64Word64ArithmeticPipeline, _test_name,
            lambda self, case=_case: self.run_case(case))


if __name__ == "__main__":
    unittest.main()
