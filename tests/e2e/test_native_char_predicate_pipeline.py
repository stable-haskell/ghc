# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed native-plan acceptance for six Char# predicates.

Select individual cases with normal unittest names, for example
``NativeCharPredicatePipeline.test_lt``. The corpus denominator
is 6 (lt/le/gt/ge/eq/ne over Char#); an unselected/skipped case is
not qualified. Each selected case uses its committed one-worker
fixture pair, fresh pinned native GHC -O1, installed native CLI
automatic selection, and two copied-only-JAR plain Java runs. No
route/worker selection flag is used.

The exact v1 plan, six-key receipt, original direct-op document and full
compiler link identity must agree. Ordinary Java fallback output cannot pass.
The synthetic controls below test those evidence checks, not class validity,
JSTG admission or native/JVM semantics; FullValidation stays caller-owned.

Compiled cases require GHC_JVM_NATIVE_PLAN_LEASED=1 and the existing external
whole-tree resource/ownership/compiler-sandbox controller. That environment
marker alone does not implement a lease or the compiler sandbox. This module
reuses demo/procgroup and guest sandbox/cleanup helpers; it adds no controller.
The controller must bound the selected subset's cumulative window and admit its
exact inputs/tools. CLI RTS arguments bound its heap without leaking
GHCRTS into the qualified frontend. FE retains the controller's tree/CPU/wall
bounds; no individual FE heap override is claimed. Static/pure tests execute
no GHC/frontend/Java processes and establish no compiled qualification.

Java CharFamily orders lt/le/gt/ge UNSIGNED (eq/ne are sign-agnostic) over
Unicode code points NUL..max-Unicode; the independent oracle below is exact
unsigned code-point comparison, never a captured stdout golden.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import io
import json
import operator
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


demo = _load("source_to_jar_demo_for_char_predicates",
             ROOT / "tests/e2e/test_source_to_jar_demo.py")
plan_mvp = _load("native_plan_mvp_for_char_predicates",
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
COMPILE_TIMEOUT = 300  # Each phase is also bounded by the external work cut.
CORPUS_COUNT = 6
FIXTURE = "tests/e2e/fixtures/native-char-predicate/char/Main.hs"
OBSERVATION_COUNT = 72  # Twelve pairs times six operations.
BIAS = -(1 << 63)
MASK64 = (1 << 64) - 1


@dataclass(frozen=True)
class PredicateCase:
    label: str
    primop: str
    comparison: str
    swapped: bool
    ordered: bool
    branch: str
    taken: str
    fall: str
    gate: str = "native-plan-v1"


# The control rows are the frozen v1 method: eq/ne are 29-op direct LONG
# comparisons; lt/le/gt/ge add a -2^63 bias wrap to each ordered lane
# (33-op) so signed lcmp reports unsigned code-point order. Source
# operands stay ordered; only the physical gt/le comparison is reversed.
_CONTROLS = (
    ("eq", "eqChar#", False, True, "ifeq", "1", "0"),
    ("ne", "neChar#", False, True, "ifeq", "0", "1"),
    ("lt", "ltChar#", False, True, "iflt", "1", "0"),
    ("le", "leChar#", True, True, "iflt", "0", "1"),
    ("gt", "gtChar#", True, True, "iflt", "1", "0"),
    ("ge", "geChar#", False, True, "iflt", "0", "1"),
)
CASES = tuple(
    PredicateCase(op, primop, op, swapped, ordered, branch, taken, fall)
    for op, primop, swapped, ordered, branch, taken, fall in _CONTROLS
)

RELATIONS = {"eq": operator.eq, "ne": operator.ne, "lt": operator.lt,
             "le": operator.le, "gt": operator.gt, "ge": operator.ge}

# NUL/ASCII/Latin-1/BMP/supplementary/max-Unicode edges from the fixture.
EDGE_POOL = (0, 1, 65, 0x7F, 0x80, 0xFF, 0x100, 0x7FF, 0x800,
             0xD800, 0xFFFF, 0x10000, 0x10FFFF)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _exact_json(test: unittest.TestCase, actual: object, expected: object,
                message: str) -> None:
    # Python's True == 1 and 2.0 == 2 must not weaken exact wire comparisons.
    test.assertEqual(json.dumps(actual, sort_keys=True),
                     json.dumps(expected, sort_keys=True), message)


def _json(data: bytes):
    def unique(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError(f"duplicate JSON key: {key}")
            result[key] = value
        return result
    return json.loads(data, object_pairs_hook=unique)


def _expected_code(case: PredicateCase) -> list[dict]:
    def getfield() -> dict:
        return {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
                "name": "w", "descriptor": "[J"}
    slots = ((4, 2) if case.swapped else (2, 4))
    loads: list[dict] = []
    for slot in slots:
        loads.append({"op": "lload", "slot": slot})
        if case.ordered:
            loads += [{"op": "ldc_long", "value": str(BIAS)}, {"op": "ladd"}]
    return [
        {"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 1}, {"op": "laload"}, {"op": "lstore", "slot": 4},
        *loads, {"op": "lcmp"}, {"op": case.branch, "target": "predicate_taken"},
        {"op": "ldc_long", "value": case.fall}, {"op": "lstore", "slot": 6},
        {"op": "goto", "target": "predicate_join"},
        {"op": "label", "name": "predicate_taken", "initialized": [0, 1, 2, 4]},
        {"op": "ldc_long", "value": case.taken}, {"op": "lstore", "slot": 6},
        {"op": "label", "name": "predicate_join", "initialized": [0, 1, 2, 4, 6]},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6},
        {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"},
    ]


def _value_identity(value: object, *, local: bool) -> bool:
    # Mirrors the projector's closed ns=v identity boundary, not the broader
    # JSTG field-identity grammar. parent-bearing ns=f rows are not candidates.
    if not isinstance(value, dict) or not set(value) <= {
        "entity", "name", "ns", "unit", "module", "ord"
    }:
        return False
    if (value.get("entity") != "binding" or value.get("ns") != "v"
            or not isinstance(value.get("name"), str) or not value["name"]):
        return False
    if "ord" in value and (type(value["ord"]) is not int
                           or not 0 <= value["ord"] <= 2147483647):
        return False
    if local:
        return "unit" not in value and "module" not in value and "ord" in value
    return all(isinstance(value.get(key), str) and value[key] for key in ("unit", "module"))


def _document_bindings(document: object) -> list[dict]:
    if not isinstance(document, dict) or not isinstance(document.get("bindings"), list):
        return []
    flattened = []
    for entry in document["bindings"]:
        if not isinstance(entry, dict):
            continue
        if entry.get("kind") == "bind" and isinstance(entry.get("binds"), list):
            flattened.extend(item for item in entry["binds"] if isinstance(item, dict))
        elif "binder" in entry and "rhs" in entry:
            flattened.append(entry)
    return flattened


def _eligible_candidates(document: object) -> list[tuple[dict, PredicateCase]]:
    """Inspect all six shapes; never choose by guessed name or label.

    This focused shape assertion is not Auto's complete classifier nor an
    admission validator. A real receipt/plan is additionally mandatory.
    """
    matches = []
    by_primop = {case.primop: case for case in CASES}
    for entry in _document_bindings(document):
        binder = entry.get("binder")
        if not isinstance(binder, dict) or binder.get("reps") != ["lifted"]:
            continue
        identity = binder.get("id")
        if not _value_identity(identity, local=False):
            continue
        rhs = entry.get("rhs")
        if (not isinstance(rhs, dict) or rhs.get("kind") != "closure"
                or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("type_reps") != ["int"]):
            continue
        body = rhs.get("body")
        if (not isinstance(body, dict) or body.get("e") != "op"
                or body.get("result_reps") != ["int"]):
            continue
        operation = body.get("op")
        if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
                or operation.get("k") != "primop"):
            continue
        case = by_primop.get(operation.get("name")) if isinstance(operation.get("name"), str) else None
        if case is None:
            continue
        formals = rhs.get("args")
        if not isinstance(formals, list) or len(formals) != 2:
            continue
        formal_ids = []
        for formal in formals:
            if (not isinstance(formal, dict) or formal.get("reps") != ["word"]
                    or not _value_identity(formal.get("id"), local=True)):
                break
            formal_ids.append(formal["id"])
        if len(formal_ids) != 2 or formal_ids[0] == formal_ids[1]:
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(arg, dict) or set(arg) != {"var"} for arg in operands)
                or any(not _value_identity(arg["var"], local=True) for arg in operands)
                or [arg["var"] for arg in operands] != formal_ids):
            continue
        matches.append((identity, case))
    return matches


def _check_receipt(test: unittest.TestCase, jar: Path | io.BytesIO, source: bytes,
                   case: PredicateCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for required in (RECEIPT_PATH, PLAN_PATH, DOC_PATH):
            test.assertEqual(names.count(required), 1, f"missing/duplicate {required}")
        receipt = _json(archive.read(RECEIPT_PATH))
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _json(plan_bytes)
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
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        _exact_json(test, plan.get("limits"),
                    {"max_slots": 16, "max_instructions": 64, "max_labels": 16}, "plan limits")
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        _exact_json(test, plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"},
        ], "plan slots")
        _exact_json(test, plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
        ], "plan reserved slots")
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
        _exact_json(test, code, _expected_code(case), "physical plan differs from frozen LONG ABI")

        emitted = receipt.get("emitted_class")
        test.assertIsInstance(emitted, str)
        assert isinstance(emitted, str)
        test.assertTrue(emitted.endswith(".class"))
        test.assertFalse(emitted.startswith("/"))
        test.assertNotIn("..", emitted.split("/"))
        test.assertEqual(names.count(emitted), 1, "missing/duplicate emitted class")
        test.assertEqual(receipt["class_sha256"], _sha(archive.read(emitted)))
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method.get("owner"), emitted[:-6])
        method_name = method.get("name")
        test.assertIsInstance(method_name, str)
        assert isinstance(method_name, str)
        test.assertIsNotNone(re.fullmatch(r"b[0-9]+", method_name))

        document = _json(document_bytes)
        candidates = _eligible_candidates(document)
        test.assertEqual(len(candidates), 1,
                         f"expected one eligible {case.primop}/word worker")
        selected_identity, selected_case = candidates[0]
        test.assertEqual(selected_case, case, "receipt selected a different predicate shape")
        test.assertTrue(all(selected_identity.get(key) == worker.get(key)
                            for key in WORKER_KEYS))
        link_path = method["owner"] + ".link.json"
        test.assertEqual(names.count(link_path), 1, "missing/duplicate emitted-class link metadata")
        metadata = _json(archive.read(link_path))
        test.assertIsInstance(metadata, dict)
        bindings = metadata.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [binding for binding in bindings
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(binding["id"].get(key) == worker.get(key)
                          for key in WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link metadata does not uniquely bind receipt worker")
        _exact_json(test, linked[0].get("id"), selected_identity,
                    "link metadata lost or changed full document identity")
        test.assertEqual(linked[0].get("kind"), "function")
        test.assertNotIn("refusal", linked[0])
        test.assertIs(type(linked[0].get("label")), int)
        test.assertGreaterEqual(linked[0]["label"], 0)
        test.assertLessEqual(linked[0]["label"], 2147483647)
        test.assertEqual("b" + str(linked[0]["label"]), method_name)
        return {"receipt": receipt, "selected_document_identity": selected_identity,
                "linked_binding": linked[0], "doc_sha256": document_hash,
                "plan_sha256": _sha(plan_bytes), "method": method}


def _fixture_pairs(test: unittest.TestCase) -> tuple[Path, bytes, list[tuple[int, int]]]:
    path = ROOT / FIXTURE
    test.assertTrue(path.is_file(), f"missing immutable FIRST char fixture {path}")
    source = path.read_bytes()
    text = source.decode("utf-8")
    for primop in ("ltChar#", "leChar#", "gtChar#", "geChar#", "eqChar#", "neChar#"):
        test.assertEqual(text.count(primop), 2, f"fixture must import and use {primop} once each")
        worker = {"ltChar#": "rawLtC", "leChar#": "rawLeC", "gtChar#": "rawGtC",
                  "geChar#": "rawGeC", "eqChar#": "rawEqC", "neChar#": "rawNeC"}[primop]
        test.assertEqual(text.count("{-# NOINLINE " + worker + " #-}"), 1)
        test.assertIn(f"{worker} x y = {primop} x y", text)
        test.assertIn(f"{worker} :: Char# -> Char# -> Int#", text)
    match = re.search(r"pairs :: \[\(Char, Char\)\]\npairs =\n  \[(.*?)\]", text, re.S)
    test.assertIsNotNone(match, "original static input pool changed")
    assert match is not None
    flat = re.findall(r"toEnum (0x[0-9A-Fa-f]+|\d+)", match.group(1))
    test.assertEqual(len(flat), 24, "twelve pairs use two code points each")
    pairs = [(int(flat[i], 0), int(flat[i + 1], 0)) for i in range(0, 24, 2)]
    test.assertEqual(len(pairs), 12)
    test.assertTrue(all(0 <= a <= 0x10FFFF and 0 <= b <= 0x10FFFF for a, b in pairs))
    test.assertIn((0, 0), pairs)
    test.assertIn((0x10FFFF, 0x10FFFF), pairs)
    test.assertIn((0xFFFF, 0x10000), pairs)
    test.assertTrue(all(0 <= b <= 0x10FFFF for _, b in pairs))
    return path, source, pairs


def _oracle(case: PredicateCase, a: int, b: int) -> int:
    """Exact unsigned code-point comparison, never captured stdout."""
    return int(RELATIONS[case.comparison](a, b))


def _assert_raw_observations(test: unittest.TestCase, output: bytes,
                             pairs: list[tuple[int, int]], label: str) -> None:
    test.assertTrue(output.endswith(b"\n"), f"{label}: output lacks final LF")
    rows = output[:-1].split(b"\n")
    test.assertEqual(len(rows), OBSERVATION_COUNT, f"{label}: expected 72 observations")
    index = 0
    for (a, b) in pairs:
        for case in CASES:
            test.assertIn(rows[index], (b"0", b"1"), f"{label}: noncanonical row {index}")
            test.assertEqual(int(rows[index]), _oracle(case, a, b),
                             f"{label}: {case.label}({a:#x},{b:#x}) row {index}")
            index += 1


def _cpu_limited(argv: list[str]) -> list[str]:
    """Apply a per-child CPU ceiling without shell interpolation of argv."""
    return ["/bin/sh", "-c",
            'ulimit -t "$1" || exit 125; shift; exec "$@"',
            "char-predicate-cpu-limit", "60", *argv]


def _run_case(test: unittest.TestCase, case: PredicateCase, cli: str, java: str,
              tools: dict, logdir: Path) -> None:
    fixture = ROOT / FIXTURE
    source = fixture.read_bytes()
    _, _, pairs = _fixture_pairs(test)
    test.assertEqual(source, (ROOT / FIXTURE).read_bytes())
    native_work = demo.fresh_work(test, f"char-{case.label}-native-")
    jvm_work = demo.fresh_work(test, f"char-{case.label}-installed-")
    native_tmp = demo.fresh_work(test, f"char-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"char-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"char-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"char-{case.label}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (jvm_work / "Main.hs").write_bytes(source)
    demo.retain_build(logdir, f"{case.label}-input", jvm_work / "Main.hs")
    (logdir / f"{case.label}.source.sha256").write_text(_sha(source) + "\n", encoding="ascii")
    test.assertEqual(tools["pinned_native_ghc"]["sha256"], PINNED_GHC_SHA256,
                     "pinned native GHC hash changed")
    native_bin = native_work / f"{case.label}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    native_compile_argv = [
        str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts",
        "Main.hs", "-o", str(native_bin),
    ]
    jar = jvm_work / f"{case.label}.jar"
    declared_compile_argv = [cli, "-O1", "Main.hs", "-o", str(jar)]
    compile_argv = [cli, "+RTS", "-M384m", "-RTS", *declared_compile_argv[1:]]
    inputs = {"case": case.label, "corpus_count": CORPUS_COUNT,
              "selected_case_count": 1, "fixture": FIXTURE,
              "source_sha256": _sha(source), "tools": tools,
              "native_compile_argv": native_compile_argv,
              "installed_declared_argv": declared_compile_argv,
              "installed_effective_argv": compile_argv,
              "GHCRTS": "absent", "frontend_heap_override": None}
    (logdir / f"{case.label}.inputs.json").write_text(
        json.dumps(inputs, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    native_compile = demo.run_child(
        test, logdir, f"{case.label}-native-compile", _cpu_limited(native_compile_argv),
        native_work, COMPILE_TIMEOUT, native_env,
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
    _assert_raw_observations(test, native_run.stdout, pairs, f"{case.label} native")

    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    compiled = demo.run_child(
        test, logdir, f"{case.label}-installed-compile", _cpu_limited(compile_argv),
        jvm_work, COMPILE_TIMEOUT, installed_env,
    )
    demo.retain_build(logdir, f"{case.label}-installed", jar)
    test.assertEqual(compiled.returncode, 0,
                     f"{case.label}: installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), f"{case.label}: installed CLI did not produce a JAR")
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((jvm_work / "Main.hs").read_bytes(), source)
    test.assertEqual(fixture.read_bytes(), source)
    receipt = _check_receipt(test, jar, source, case)
    (logdir / f"{case.label}.attribution.json").write_text(
        json.dumps({"case": case.label, "source_sha256": _sha(source),
                    "jar_sha256": _sha(jar.read_bytes()), "attribution": receipt,
                    "tools": tools,
                    "native_compile_flags": ["-O1", "-rtsopts", "+RTS -M384m -RTS"]},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")

    copy_dir = demo.fresh_work(test, f"char-{case.label}-jar-copy-")
    test.assertFalse(copy_dir.is_relative_to(Path(tools["installed_native_cli"]["path"]).parent.parent),
                     "copied JAR must be outside the compiler prefix")
    copied_jar = copy_dir / f"{case.label}-{uuid.uuid4().hex}.jar"
    shutil.copy2(jar, copied_jar)
    test.assertEqual(_sha(copied_jar.read_bytes()), _sha(jar.read_bytes()))
    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    jvm_env.pop("GHCRTS", None)
    java_home = demo.cached_jdk_home(java, logdir, jvm_env)
    test.assertIsNotNone(java_home, "cannot determine Java runtime home")
    assert java_home is not None
    release_path = java_home / "release"
    test.assertTrue(release_path.is_file(), f"JDK release metadata missing: {release_path}")
    release = release_path.read_text(encoding="utf-8")
    test.assertRegex(release, r'(?m)^JAVA_VERSION="25(?:\.|\")')
    runtime_tools = {**tools, "jdk_home": str(java_home),
                     "jdk_release_sha256": _sha(release_path.read_bytes())}
    inputs.update(tools=runtime_tools, runtime_argv=[java, "-jar", str(copied_jar)])
    (logdir / f"{case.label}.inputs.json").write_text(
        json.dumps(inputs, sort_keys=True, indent=2) + "\n", encoding="utf-8")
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
        _assert_raw_observations(test, run.stdout, pairs,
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
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "copied runtime directory must contain only the JAR")
    test.assertEqual(_sha(copied_jar.read_bytes()), _sha(jar.read_bytes()))
    test.assertEqual(outputs[0], outputs[1], f"{case.label}: two JAR launches disagree")
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"{case.label}: extracted native assets remain")
    for binding in tools.values():
        test.assertEqual(_sha(Path(binding["path"]).read_bytes()), binding["sha256"],
                         "bound input/tool changed during the case")
    test.assertEqual(_sha(release_path.read_bytes()), runtime_tools["jdk_release_sha256"])
    (logdir / f"{case.label}.comparison.json").write_text(
        json.dumps({"case": case.label,
                    "corpus_count": CORPUS_COUNT, "selected_case_count": 1,
                    "native_stdout_sha256": _sha(native_run.stdout),
                    "jvm_stdout_sha256": [_sha(output) for output in outputs],
                    "observation_count": len(native_run.stdout.split(b"\n")) - 1,
                    "two_launch_owned_dir_deltas": per_launch,
                    "owned_process_matches_after_runs": matches,
                    "tools": runtime_tools,
                    "extracted_native_asset_dirs": native_assets},
                   sort_keys=True, indent=2) + "\n", encoding="utf-8")


class NativeCharPredicatePipeline(unittest.TestCase):
    """Normal unittest selectors: each method qualifies one of six cases."""
    maxDiff = None

    def _selected(self, label: str) -> None:
        case = next(case for case in CASES if case.label == label)
        cli = plan_mvp.need_leased(self)
        self.assertTrue((ROOT / FIXTURE).is_file(),
                        f"required committed fixture is absent: {FIXTURE}")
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
            "test_source": {"path": str(Path(__file__).resolve()),
                            "sha256": _sha(Path(__file__).read_bytes())},
            "fixture": {"path": str(ROOT / FIXTURE),
                        "sha256": _sha((ROOT / FIXTURE).read_bytes())},
            "pinned_native_ghc": {"path": str(PINNED_GHC), "sha256": native_hash},
            "installed_native_cli": {"path": str(cli_path),
                                     "declared_path": cli,
                                     "sha256": _sha(cli_path.read_bytes())},
            "java_executable": {"path": str(java_path),
                                "declared_path": java,
                                "sha256": _sha(java_path.read_bytes())},
        }
        for name, path in (
            ("demo_helper", Path(demo.__file__)),
            ("plan_helper", Path(plan_mvp.__file__)),
            ("sandbox_helper", ROOT / "scripts/jvm_sandbox.py"),
            ("process_helper", ROOT / "scripts/procgroup.py"),
            ("environment_helper", ROOT / "scripts/agent_env.py"),
        ):
            tools[name] = {"path": str(path), "sha256": _sha(path.read_bytes())}
        _run_case(self, case, cli, java, tools, demo.case_log(self))

    def test_eq(self) -> None:
        self._selected("eq")

    def test_ne(self) -> None:
        self._selected("ne")

    def test_lt(self) -> None:
        self._selected("lt")

    def test_le(self) -> None:
        self._selected("le")

    def test_gt(self) -> None:
        self._selected("gt")

    def test_ge(self) -> None:
        self._selected("ge")


class CharPredicateEvidenceChecks(unittest.TestCase):
    """Pure evidence-check regressions; synthetic class bytes are never run."""
    maxDiff = None
    source = b"synthetic source bytes for evidence checks only\n"

    def document(self, case: PredicateCase) -> dict:
        identity = {"entity": "binding", "unit": "unit-x", "module": "Module.X",
                    "name": "$wcompilerChosen", "ns": "v", "ord": 7}
        left = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        right = {"entity": "binding", "name": "x", "ns": "v", "ord": 2147483647}
        return {"bindings": [{"kind": "bind", "binds": [{
            "binder": {"id": identity, "reps": ["lifted"]},
            "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                    "type_reps": ["int"],
                    "args": [{"id": left, "reps": ["word"]},
                             {"id": right, "reps": ["word"]}],
                    "body": {"e": "op", "op": {"k": "primop", "name": case.primop},
                             "result_reps": ["int"],
                             "args": [{"var": left}, {"var": right}]}},
        }]}]}

    def archive(self, case: PredicateCase, *, document=None, plan_change=None,
                receipt_change=None, link_change=None, class_bytes=b"synthetic class",
                extra=()) -> io.BytesIO:
        # This builds only a small protocol artifact for refusal controls. It
        # cannot prove these bytes are a JVM class or that JSTG is admitted.
        document = copy.deepcopy(self.document(case) if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in WORKER_KEYS}
        doc_bytes = json.dumps(document, sort_keys=True).encode()
        method = {"owner": "hs/unit_x/Module_X", "name": "b23"}
        plan = {
            "plan_schema": 1, "profile": "mplan-blockInt-v1",
            "descriptor": "(Lghcjvm/rts/Fiber;)I", "worker": worker,
            "method": method, "doc_sha256": _sha(doc_bytes),
            "source_sha256": _sha(self.source), "source_meta": {}, "regions": [],
            "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
            "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                         {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
            "slots": [{"start": slot, "cat": 2, "type": "long"} for slot in (2, 4, 6)],
            "code": _expected_code(case),
            "admission": {"worker": worker, "gate": "native-plan-v1",
                          "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)},
        }
        if plan_change:
            plan_change(plan)
        plan_bytes = json.dumps(plan, sort_keys=True).encode()
        emitted = method["owner"] + ".class"
        receipt = {"plan_receipt_schema": 1, "worker": worker,
                   "source_sha256": _sha(self.source), "plan_sha256": _sha(plan_bytes),
                   "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        if receipt_change:
            receipt_change(receipt)
        link = {"bindings": [{"id": identity, "label": 23, "kind": "function"}]}
        if link_change:
            link_change(link)
        result = io.BytesIO()
        with zipfile.ZipFile(result, "w") as out:
            for path, value in ((DOC_PATH, doc_bytes), (PLAN_PATH, plan_bytes),
                                (RECEIPT_PATH, json.dumps(receipt).encode()),
                                (emitted, class_bytes),
                                (method["owner"] + ".link.json", json.dumps(link).encode()),
                                *extra):
                out.writestr(path, value)
        result.seek(0)
        return result

    def check(self, case: PredicateCase, **kwargs) -> dict:
        with self.archive(case, **kwargs) as artifact:
            return _check_receipt(self, artifact, self.source, case)

    def test_matrix_fixtures_and_normal_unittest_selectors(self) -> None:
        self.assertEqual(len(CASES), CORPUS_COUNT)
        names = unittest.defaultTestLoader.getTestCaseNames(NativeCharPredicatePipeline)
        self.assertEqual(names, ["test_eq", "test_ge", "test_gt", "test_le", "test_lt", "test_ne"])
        _, _, pairs = _fixture_pairs(self)
        self.assertEqual(len(pairs), 12)
        for case in CASES:
            with self.subTest(case=case.label):
                source = (ROOT / FIXTURE).read_text()
                self.assertEqual(source.count("{-# NOINLINE " + {
                    "eq": "rawEqC", "ne": "rawNeC", "lt": "rawLtC",
                    "le": "rawLeC", "gt": "rawGtC", "ge": "rawGeC"}[case.label] + " #-}"), 1)
                self.assertIn(f"= {case.primop} x y", source)
                self.assertNotIn("expectedOutput", source)
                code = _expected_code(case)
                self.assertEqual(len(code), 33 if case.ordered else 29)
                self.assertEqual(sum(op["op"] == "label" for op in code), 3)
                self.check(case)

    def test_wire_laload_field_and_admission_match_protected_fixture(self) -> None:
        wire = _json((ROOT / "native-hs/plan-model/fixtures/accept-mvp.json").read_bytes())
        fields = [op for op in wire["code"] if op["op"] == "getfield"]
        loads = [op for op in wire["code"] if op["op"] in {"laload", "aaload"}]
        self.assertTrue(fields and loads)
        self.assertTrue(all(op == {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
                                   "name": "w", "descriptor": "[J"} for op in fields))
        self.assertTrue(all(op == {"op": "laload"} for op in loads))
        self.assertEqual(wire["admission"]["gate"], "native-plan-v1")
        self.assertEqual(set(wire["admission"]), ADMISSION_KEYS)
        self.assertEqual(set(wire["admission"]["worker"]), WORKER_KEYS)
        for case in CASES:
            code = _expected_code(case)
            self.assertEqual([op for op in code if op["op"] == "getfield"], [fields[0]] * 3)
            self.assertEqual([op for op in code if op["op"] in {"laload", "aaload"}],
                             [loads[0]] * 2)
            self.assertEqual(case.gate, wire["admission"]["gate"])

    def test_branch_truth_at_unsigned_char_boundaries(self) -> None:
        # Independent exact unsigned code-point relations discriminate
        # reversed physical loads, both branch constants and the bias wrap;
        # no native expected output is stored.
        for case in CASES:
            code = _expected_code(case)
            lcmp_at = next(i for i, op in enumerate(code) if op["op"] == "lcmp")
            branch_at = lcmp_at + 1
            fall_at = lcmp_at + 2
            taken_at = next(i for i, op in enumerate(code)
                            if op["op"] == "label" and op["name"] == "predicate_taken") + 1
            load_ops = [op for op in code[:lcmp_at] if op["op"] in {"lload", "ldc_long", "ladd"}]
            self.assertEqual(code[branch_at]["op"], case.branch)
            self.assertEqual(code[branch_at]["target"], "predicate_taken")
            for x in EDGE_POOL:
                for y in EDGE_POOL:
                    bank = {2: x, 4: y}
                    lanes = []
                    index = 0
                    while index < len(load_ops):
                        op = load_ops[index]
                        if op["op"] == "lload":
                            value = bank[op["slot"]] & MASK64
                            if index + 2 < len(load_ops) and load_ops[index + 1]["op"] == "ldc_long":
                                value = (value + int(load_ops[index + 1]["value"])) & MASK64
                                index += 2
                            lanes.append(value)
                        index += 1
                    self.assertEqual(len(lanes), 2)
                    a, b = lanes
                    signed = lambda v: v - (1 << 64) if v & (1 << 63) else v
                    comparison = (signed(a) > signed(b)) - (signed(a) < signed(b))
                    is_eq = code[branch_at]["op"] == "ifeq"
                    taken = (comparison == 0) if is_eq else comparison < 0
                    actual = int(code[taken_at if taken else fall_at]["value"])
                    self.assertEqual(actual, _oracle(case, x, y), (case.label, hex(x), hex(y)))

    def test_scanner_full_identity_ordinal_boundaries_and_group_forms(self) -> None:
        case = CASES[0]
        document = self.document(case)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        self.assertEqual(_eligible_candidates(document), [(identity, case)])
        entry = document["bindings"][0]["binds"][0]
        self.assertEqual(_eligible_candidates({"bindings": [entry]}), [(identity, case)])
        del identity["ord"]
        self.assertEqual(_eligible_candidates(document), [(identity, case)])
        for bad in (True, -1, 2147483648, "0", 1.0, None):
            mutant = self.document(case)
            mutant["bindings"][0]["binds"][0]["rhs"]["args"][0]["id"]["ord"] = bad
            self.assertEqual(_eligible_candidates(mutant), [], bad)

    def test_scanner_refuses_parent_field_namespace_and_unordered_or_captured_workers(self) -> None:
        case = CASES[2]
        mutations = (
            lambda e: e["binder"]["id"].update(parent="FieldParent"),
            lambda e: e["binder"]["id"].update(ns="f", parent="FieldParent"),
            lambda e: e["binder"]["id"].pop("unit"),
            lambda e: e["binder"].update(reps=["int"]),
            lambda e: e["rhs"].update(update="updatable"),
            lambda e: e["rhs"].update(free=[e["rhs"]["args"][0]["id"]]),
            lambda e: e["rhs"].update(type_reps=["word"]),
            lambda e: e["rhs"]["body"].update(result_reps=["word"]),
            lambda e: e["rhs"]["args"][0].update(reps=["int"]),
            lambda e: e["rhs"]["body"]["args"].reverse(),
            lambda e: e["rhs"]["args"].__setitem__(1, copy.deepcopy(e["rhs"]["args"][0])),
            lambda e: e["rhs"]["body"]["args"][0]["var"].update(ord=1),
            lambda e: e["rhs"]["body"]["args"][0]["var"].update(ord=0.0),
            lambda e: e["rhs"]["body"]["op"].update(name="ltWord#"),
            lambda e: e["rhs"]["body"]["op"].update(name="<#"),
            lambda e: e["rhs"]["body"].update(e="app"),
        )
        for index, mutate in enumerate(mutations):
            document = self.document(case)
            # Copies in JSON are separate occurrences, as in a real document.
            document = _json(json.dumps(document).encode())
            mutate(document["bindings"][0]["binds"][0])
            self.assertEqual(_eligible_candidates(document), [], index)

    def test_duplicate_or_other_case_candidate_cannot_be_hidden_by_case_filter(self) -> None:
        case = CASES[0]
        for other in (case, CASES[-1]):
            document = self.document(case)
            extra = self.document(other)["bindings"][0]["binds"][0]
            extra["binder"]["id"]["ord"] = 8
            document["bindings"][0]["binds"].append(extra)
            self.assertEqual(len(_eligible_candidates(document)), 2)
            with self.assertRaisesRegex(AssertionError, "expected one eligible"):
                self.check(case, document=document)
        for other in (CASES[1], CASES[2]):
            with self.subTest(single_wrong_case=other.label), self.assertRaisesRegex(
                AssertionError, "different predicate shape"
            ):
                self.check(case, document=self.document(other))

    def test_link_requires_exact_full_identity_and_recorded_method(self) -> None:
        case = CASES[0]
        for field, value in (("ord", 8), ("ord", 7.0), ("parent", "FieldParent"), ("ns", "f"),
                             ("unit", "other"), ("module", "Other"), ("name", "impostor")):
            with self.subTest(field=field), self.assertRaises(AssertionError):
                self.check(case, link_change=lambda m, k=field, v=value:
                           m["bindings"][0]["id"].update({k: v}))
        for label in (True, -1, "23", 24, 2147483648):
            with self.subTest(label=label), self.assertRaises(AssertionError):
                self.check(case, link_change=lambda m, v=label: m["bindings"][0].update(label=v))
        for change in (
            lambda m: m["bindings"].append(copy.deepcopy(m["bindings"][0])),
            lambda m: m["bindings"][0].update(kind="thunk"),
            lambda m: m["bindings"][0].update(refusal="unsupported"),
        ):
            with self.assertRaises(AssertionError):
                self.check(case, link_change=change)

    def test_physical_wire_gate_and_layout_mutants_are_refused_even_with_fresh_hashes(self) -> None:
        case = CASES[2]
        changes = (
            lambda p: p["code"][4].update(op="aaload"),
            lambda p: p["code"][2].update(name="r", descriptor="[Ljava/lang/Object;"),
            lambda p: p["code"][11].update(slot=8),
            lambda p: (p["code"][23 if case.ordered else 19].update(value="0")),
            lambda p: p["code"][22 if case.ordered else 18].update(
                initialized=[0, 1, 2, 4, 6]),
            lambda p: p["code"][1].update(slot=True),
            lambda p: p["code"][3].update(value=0.0),
            lambda p: p["admission"].update(gate="native-plan-v1.1"),
            lambda p: p["admission"].update(extra=True),
            lambda p: p["slots"][0].update(type="int", cat=1),
            lambda p: p["slots"][0].update(cat=2.0),
            lambda p: p["reserved"][1].update(slot=True),
            lambda p: p["limits"].update(max_instructions=65),
            lambda p: p.update(plan_schema=True),
            lambda p: p["worker"].update(ord=7),
        )
        for index, change in enumerate(changes):
            with self.subTest(index=index), self.assertRaises(AssertionError):
                self.check(case, plan_change=change)

    def test_source_document_plan_and_class_hashes_all_bind_bytes(self) -> None:
        case = CASES[0]
        for field in ("source_sha256", "plan_sha256", "class_sha256"):
            with self.subTest(field=field), self.assertRaises(AssertionError):
                self.check(case, receipt_change=lambda r, k=field: r.update({k: "0" * 64}))
        for field in ("source_sha256", "doc_sha256"):
            for site in ("plan", "admission"):
                def change(plan, k=field, where=site):
                    (plan if where == "plan" else plan["admission"])[k] = "0" * 64
                with self.subTest(field=field, site=site), self.assertRaises(AssertionError):
                    self.check(case, plan_change=change)
        for change in (lambda r: r.update(plan_receipt_schema=True),
                       lambda r: r.update(t1=True),
                       lambda r: r.update(emitted_class="../foreign.class")):
            with self.assertRaises(AssertionError):
                self.check(case, receipt_change=change)

    def test_missing_fallback_jar_duplicate_entries_and_duplicate_json_are_refused(self) -> None:
        case = CASES[0]
        empty = io.BytesIO()
        with zipfile.ZipFile(empty, "w") as out:
            out.writestr("Main.class", b"ordinary fallback")
        empty.seek(0)
        with self.assertRaisesRegex(AssertionError, "missing/duplicate"):
            _check_receipt(self, empty, self.source, case)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH,
                         "hs/unit_x/Module_X.class", "hs/unit_x/Module_X.link.json"):
                with self.subTest(path=path), self.assertRaisesRegex(AssertionError, "duplicate"):
                    self.check(case, extra=((path, b"duplicate"),))
        for raw in (b'{"ord":0,"ord":1}', b'{"outer":{"x":0,"x":1}}'):
            with self.assertRaisesRegex(ValueError, "duplicate JSON key"):
                _json(raw)

    def test_rows_are_exact_boolean_lines_with_oracle_spot_checks(self) -> None:
        case = CASES[2]
        _, _, pairs = _fixture_pairs(self)
        expected = b"".join(
            f"{_oracle(op, a, b)}\n".encode() for (a, b) in pairs for op in CASES)
        self.assertEqual(len(expected.split(b"\n")) - 1, OBSERVATION_COUNT)
        _assert_raw_observations(self, expected, pairs, "math oracle control")
        for output in (b"0\n" * 71, b"0\n" * 73, b"0\n" * 71 + b"0",
                       b"00\n" * 72, b"-0\n" * 72, b"2\n" * 72,
                       b"1\r\n" * 72, b"True\n" * 72, b"\xff\n" * 72):
            with self.subTest(output=output), self.assertRaises(AssertionError):
                _assert_raw_observations(self, output, pairs, "raw row mutant")
        # Swapped-operand and wrong-constant mutants observably change rows.
        mutant = bytearray(expected)
        mutant[0] = ord("1") if mutant[0:1] == b"0" else ord("0")
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, bytes(mutant), pairs, "flipped row")


if __name__ == "__main__":
    unittest.main()
