# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed native-plan acceptance for six Char# predicate literals.

Select individual cases with normal unittest names, for example
``NativeCharPredicateLiteralPipeline.test_lt``. The corpus denominator
is 12 (eq/ne/lt/le/gt/ge over Char# against one literal, literal in
either operand position); an unselected/skipped case is not qualified. Each selected
case uses its committed one-worker fixture pair, fresh pinned native
GHC -O1, installed native CLI automatic selection, and two
copied-only-JAR plain Java runs. No route/worker selection flag is used.

The exact v1 plan, six-key receipt, original direct-op document and full
compiler link identity must agree. Ordinary Java fallback output cannot pass.
The synthetic controls below test those evidence checks, not class validity,
JSTG admission or native/JVM semantics; FullValidation stays caller-owned.

Compiled cases require GHC_JVM_NATIVE_PLAN_LEASED=1 and the existing external
whole-tree resource/ownership/compiler-sandbox controller. That environment
marker alone does not implement a lease or the compiler sandbox. The
compiled path reuses the maintained native-first/copied-JAR driver
(tests/e2e/test_native_word_clz_pipeline.py) unchanged with per-case
family callbacks; this module adds no controller.
The controller must bound the selected subset's cumulative window and admit its
exact inputs/tools. CLI RTS arguments bound its heap without leaking
GHCRTS into the qualified frontend. FE retains the controller's tree/CPU/wall
bounds; no individual FE heap override is claimed. Static/pure tests execute
no GHC/frontend/Java processes and establish no compiled qualification.

All six Char# comparisons (eqChar#/neChar#/ltChar#/leChar#/gtChar#/
geChar#) admit in this literal lane; every other operator,
both-literal bodies, two-formal wrappers and non-scalar or
surrogate literals refuse. The independent oracle below is exact
unsigned code-point comparison against the literal, never a captured
stdout golden. Fresh pinned capture, native execution and planned-JAR
checks remain UNRUN until the controller admits them.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import io
import json
import sys
import types
import unittest
import zipfile
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("clz_pipeline_binding_driver_for_char_predicate_literal",
    ROOT / "tests/e2e/test_native_word_clz_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
reused = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = reused
SPEC.loader.exec_module(reused)
runtime, common = reused.runtime, reused.common
tree_helpers, canonical, shared = reused.tree_helpers, reused.canonical, reused.shared

PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
DOC_PATH = "META-INF/ghcjvm/jstg.json"
RECEIPT_KEYS = frozenset({
    "plan_receipt_schema", "worker", "source_sha256", "plan_sha256",
    "emitted_class", "class_sha256",
})
WORKER_KEYS = frozenset({"unit", "module", "name", "ns"})
ADMISSION_KEYS = frozenset({"worker", "doc_sha256", "source_sha256", "gate"})
SOURCE_SHA256 = "a86265865a60171796a431399f288c11f61804c1ddb7542079583b4dfb96cb4c"
CORPUS_COUNT = 12
FIXTURE = "tests/e2e/fixtures/native-char-predicate-literal/charliteral/Main.hs"
OBSERVATION_COUNT = 108  # Nine formal inputs times twelve literal workers.
BIAS = -(1 << 63)
MASK64 = (1 << 64) - 1
LF = bytes([10])


@dataclass(frozen=True)
class PredicateLiteralCase:
    label: str
    worker: str
    primop: str
    literal: int
    literal_first: bool
    branch: str
    taken: str
    fall: str
    ordered: bool
    # gt/le compare biased right against biased left (swapped physical
    # lanes), matching the parent two-var lane polarity map exactly.
    swapped: bool = False
    gate: str = "native-plan-v1"


# The control rows are the frozen v1 method: eq/ne are 24-op direct LONG
# comparisons (ne inverts the taken/fall arms); the ordered four add a
# -2^63 bias wrap to each lane (28-op) so signed lcmp reports unsigned
# code-point order, with gt/le lanes swapped. Source operand order is
# preserved, including literal-first comparisons.
CASES = (
    PredicateLiteralCase("eq", "rawEqLitC", "eqChar#", 65, False, "ifeq", "1", "0", False),
    PredicateLiteralCase("eqLeft", "rawEqLitCLeft", "eqChar#", 65, True, "ifeq", "1", "0", False),
    PredicateLiteralCase("ne", "rawNeLitC", "neChar#", 65, False, "ifeq", "0", "1", False),
    PredicateLiteralCase("neLeft", "rawNeLitCLeft", "neChar#", 65, True, "ifeq", "0", "1", False),
    PredicateLiteralCase("lt", "rawLtLitC", "ltChar#", 65536, False, "iflt", "1", "0", True),
    PredicateLiteralCase("ltLeft", "rawLtLitCLeft", "ltChar#", 0, True, "iflt", "1", "0", True),
    PredicateLiteralCase("le", "rawLeLitC", "leChar#", 65536, False, "iflt", "0", "1", True, True),
    PredicateLiteralCase("leLeft", "rawLeLitCLeft", "leChar#", 0, True, "iflt", "0", "1", True, True),
    PredicateLiteralCase("gt", "rawGtLitC", "gtChar#", 0, False, "iflt", "1", "0", True, True),
    PredicateLiteralCase("gtLeft", "rawGtLitCLeft", "gtChar#", 65536, True, "iflt", "1", "0", True, True),
    PredicateLiteralCase("ge", "rawGeLitC", "geChar#", 0, False, "iflt", "0", "1", True),
    PredicateLiteralCase("geLeft", "rawGeLitCLeft", "geChar#", 65536, True, "iflt", "0", "1", True),
)

# NUL/ASCII/Latin-1/surrogate-edge/BMP/non-BMP/max-Unicode formal inputs.
EDGE_POOL = (0, 65, 0x7F, 0x80, 0xD7FF, 0xE000, 0xFFFF, 0x10000, 0x10FFFF)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _bs() -> str:
    # Single backslash without writing an escape in this source.
    return chr(92)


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
                raise ValueError("duplicate JSON key: " + str(key))
            result[key] = value
        return result
    return json.loads(data, object_pairs_hook=unique)


def _expected_code(case: PredicateLiteralCase) -> list[dict]:
    def getfield() -> dict:
        return {"op": "getfield", "owner": "ghcjvm/rts/Fiber",
                "name": "w", "descriptor": "[J"}
    def biased(load: dict) -> list[dict]:
        if not case.ordered:
            return [load]
        return [load, {"op": "ldc_long", "value": str(BIAS)}, {"op": "ladd"}]
    var_side = biased({"op": "lload", "slot": 2})
    lit_side = biased({"op": "ldc_long", "value": str(case.literal)})
    first, second = ((lit_side, var_side) if case.literal_first
                        else (var_side, lit_side))
    loads = (second + first) if case.swapped else (first + second)
    return [
        {"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2},
        *loads, {"op": "lcmp"}, {"op": case.branch, "target": "predicate_taken"},
        {"op": "ldc_long", "value": case.fall}, {"op": "lstore", "slot": 4},
        {"op": "goto", "target": "predicate_join"},
        {"op": "label", "name": "predicate_taken", "initialized": [0, 1, 2]},
        {"op": "ldc_long", "value": case.taken}, {"op": "lstore", "slot": 4},
        {"op": "label", "name": "predicate_join", "initialized": [0, 1, 2, 4]},
        {"op": "aload", "slot": 1}, getfield(),
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 4},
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


def _char_literal(value: object) -> int | None:
    # The REAL char literal kind only: exactly l/value keys, decimal scalar
    # spelling, Unicode scalar range excluding surrogates. Returns the code
    # point, or None for every refusal shape.
    if not isinstance(value, dict) or set(value) != {"l", "value"}:
        return None
    if value.get("l") != "char":
        return None
    digits = value.get("value")
    if not isinstance(digits, str) or len(digits) > 7 or not digits:
        return None
    if digits == "0":
        return 0
    if digits[0] not in "123456789":
        return None
    for char in digits[1:]:
        if char not in "0123456789":
            return None
    number = int(digits)
    if number > 1114111 or 55296 <= number <= 57343:
        return None
    return number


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


def _eligible_candidates(document: object) -> list[tuple[dict, PredicateLiteralCase]]:
    """Inspect all twelve shapes; never choose by guessed name or label.

    This focused shape assertion is not Auto's complete classifier nor an
    admission validator. A real receipt/plan is additionally mandatory.
    """
    matches = []
    by_shape = {(case.primop, case.literal, case.literal_first): case for case in CASES}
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
        formals = rhs.get("args")
        if not isinstance(formals, list) or len(formals) != 1:
            continue
        formal = formals[0]
        if (not isinstance(formal, dict) or formal.get("reps") != ["word"]
                or not _value_identity(formal.get("id"), local=True)):
            continue
        formal_id = formal["id"]
        body = rhs.get("body")
        if (not isinstance(body, dict) or body.get("e") != "op"
                or body.get("result_reps") != ["int"]):
            continue
        operation = body.get("op")
        if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
                or operation.get("k") != "primop"):
            continue
        operands = body.get("args")
        if not isinstance(operands, list) or len(operands) != 2:
            continue
        seen_var = seen_lit = False
        lit_first = None
        lit_value = None
        good = True
        for position, arg in enumerate(operands):
            if not isinstance(arg, dict) or set(arg) not in ({"var"}, {"lit"}):
                good = False
                break
            if set(arg) == {"var"}:
                if seen_var or arg["var"] != formal_id:
                    good = False
                    break
                seen_var = True
            elif set(arg) == {"lit"}:
                if seen_lit:
                    good = False
                    break
                lit_value = _char_literal(arg["lit"])
                if lit_value is None:
                    good = False
                    break
                seen_lit = True
                lit_first = position == 0
            else:
                good = False
                break
        if not good or not (seen_var and seen_lit):
            continue
        case = by_shape.get((operation.get("name"), lit_value, lit_first))
        if case is None:
            continue
        matches.append((identity, case))
    return matches


def _check_receipt(test: unittest.TestCase, jar: Path | io.BytesIO, source: bytes,
                   case: PredicateLiteralCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for required in (RECEIPT_PATH, PLAN_PATH, DOC_PATH):
            test.assertEqual(names.count(required), 1, "missing/duplicate " + required)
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
        test.assertTrue(method_name.startswith("b") and method_name[1:].isdigit()
                        and len(method_name) > 1, "method name is not b<label>")

        document = _json(document_bytes)
        candidates = _eligible_candidates(document)
        test.assertEqual(len(candidates), 1,
                         "expected one eligible " + case.primop + "/literal worker")
        selected_identity, selected_case = candidates[0]
        test.assertEqual(selected_case, case, "receipt selected a different literal shape")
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


def _parse_inputs(text: str) -> list[int]:
    start = text.find("inputs = [")
    if start < 0:
        return []
    end = text.find("]", start)
    pool = text[start:end]
    values = []
    for chunk in pool.split("toEnum")[1:]:
        token = chunk.strip()
        digits = ""
        for char in token:
            if char in "0123456789xXabcdefABCDEF":
                digits += char
            else:
                break
        if digits:
            values.append(int(digits, 0))
    return values


def _fixture_inputs(test: unittest.TestCase) -> tuple[Path, bytes, list[int]]:
    path = ROOT / FIXTURE
    test.assertTrue(path.is_file(), "missing immutable FIRST literal fixture " + str(path))
    source = path.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "FIRST source must not change to force capture")
    text = source.decode("utf-8")
    backslash = _bs()
    for worker, primop in (("rawEqLitC", "eqChar#"), ("rawEqLitCLeft", "eqChar#"),
                           ("rawNeLitC", "neChar#"), ("rawNeLitCLeft", "neChar#"),
                           ("rawLtLitC", "ltChar#"), ("rawLtLitCLeft", "ltChar#"),
                           ("rawLeLitC", "leChar#"), ("rawLeLitCLeft", "leChar#"),
                           ("rawGtLitC", "gtChar#"), ("rawGtLitCLeft", "gtChar#"),
                           ("rawGeLitC", "geChar#"), ("rawGeLitCLeft", "geChar#")):
        pragma = "{-# NOINLINE " + worker + " #-}"
        test.assertEqual(text.count(pragma), 1)
        test.assertIn(worker + " :: Char# -> Int#", text)
    test.assertIn("rawEqLitC c = eqChar# c 'A'#", text)
    test.assertIn("rawEqLitCLeft c = eqChar# 'A'# c", text)
    test.assertIn("rawNeLitC c = neChar# c 'A'#", text)
    test.assertIn("rawNeLitCLeft c = neChar# 'A'# c", text)
    test.assertIn("rawLtLitC c = ltChar# c '" + backslash + "x10000'#", text)
    test.assertIn("rawLtLitCLeft c = ltChar# '" + backslash + "NUL'# c", text)
    test.assertIn("rawLeLitC c = leChar# c '" + backslash + "x10000'#", text)
    test.assertIn("rawLeLitCLeft c = leChar# '" + backslash + "NUL'# c", text)
    test.assertIn("rawGtLitC c = gtChar# c '" + backslash + "NUL'#", text)
    test.assertIn("rawGtLitCLeft c = gtChar# '" + backslash + "x10000'# c", text)
    test.assertIn("rawGeLitC c = geChar# c '" + backslash + "NUL'#", text)
    test.assertIn("rawGeLitCLeft c = geChar# '" + backslash + "x10000'# c", text)
    test.assertIn("import GHC.Exts (Char (C#), Char#, Int (I#), Int#,", text)
    values = _parse_inputs(text)
    test.assertEqual(len(values), 9, "original static input pool changed")
    test.assertTrue(all(0 <= n <= 0x10FFFF for n in values))
    for required in (0, 0xFFFF, 0x10000, 0x10FFFF):
        test.assertIn(required, values)
    return path, source, values


def _oracle(case: PredicateLiteralCase, x: int) -> int:
    """Exact unsigned code-point comparison against the literal."""
    left = case.literal if case.literal_first else x
    right = x if case.literal_first else case.literal
    if case.primop == "eqChar#":
        return int(left == right)
    if case.primop == "neChar#":
        return int(left != right)
    if case.primop == "ltChar#":
        return int(left < right)
    if case.primop == "leChar#":
        return int(left <= right)
    if case.primop == "gtChar#":
        return int(left > right)
    assert case.primop == "geChar#"
    return int(left >= right)


def _assert_raw_observations(test: unittest.TestCase, output: bytes,
                             inputs: list[int], label: str) -> None:
    test.assertTrue(output[-1:] == LF, label + ": output lacks final LF")
    rows = output[:-1].split(LF)
    test.assertEqual(len(rows), OBSERVATION_COUNT, label + ": expected 108 observations")
    index = 0
    for x in inputs:
        for case in CASES:
            test.assertIn(rows[index], (b"0", b"1"), label + ": noncanonical row")
            test.assertEqual(int(rows[index]), _oracle(case, x),
                             label + ": " + case.label + " row " + str(index))
            index += 1


REUSED_FILES = {"clz_binding_driver": Path(reused.__file__),
                "clz64_binding_driver": Path(reused.reused.__file__),
                "clz32_binding_driver": Path(reused.reused.reused.__file__),
                "clz16_runtime_driver": Path(runtime.__file__)}


def _family_binding(path):
    result = shared._file_binding(path)
    if Path(path).resolve() == Path(__file__).resolve():
        result["reused_sources"] = {name: shared._file_binding(source) for name, source in REUSED_FILES.items()}
    return result


def _assert_family_bindings(test, bindings):
    ordinary = copy.deepcopy(bindings)
    inherited = ordinary["test"].pop("reused_sources")
    test.assertEqual(set(inherited), set(REUSED_FILES))
    shared._assert_file_bindings(test, ordinary)
    shared._assert_file_bindings(test, inherited)


def _bound_driver(case):
    # Reuse the maintained native-first/copied-JAR driver unchanged. Family
    # callbacks are bound per literal case: the shared fixture/output pair
    # plus this case's entry/plan/receipt selection. Execution helpers
    # (compile/oracle/sandbox/CPU/process/cleanup) stay identical.
    def _fixture_case(test):
        return _fixture_inputs(test)
    def _check_output_case(test, probes, data):
        _assert_raw_observations(test, data, probes, case.label + " shared-driver")
    def _check_receipt_case(test, jar, source):
        return _check_receipt(test, jar, source, case)
    scope = dict(reused._bound_driver.__globals__, __file__=__file__,
                 _fixture=_fixture_case, _check_output=_check_output_case,
                 _check_receipt=_check_receipt_case,
                 SOURCE_SHA256=SOURCE_SHA256, _family_binding=_family_binding,
                 _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(reused._bound_driver.__code__, scope)()


class NativeCharPredicateLiteralPipeline(unittest.TestCase):
    """Normal unittest selectors: each method qualifies one of twelve cases."""
    maxDiff = None

    def _selected(self, label: str) -> None:
        case = next(case for case in CASES if case.label == label)
        _bound_driver(case)(self)

    def test_eq(self) -> None:
        self._selected("eq")

    def test_eq_left(self) -> None:
        self._selected("eqLeft")

    def test_ne(self) -> None:
        self._selected("ne")

    def test_ne_left(self) -> None:
        self._selected("neLeft")

    def test_lt(self) -> None:
        self._selected("lt")

    def test_lt_left(self) -> None:
        self._selected("ltLeft")

    def test_le(self) -> None:
        self._selected("le")

    def test_le_left(self) -> None:
        self._selected("leLeft")

    def test_gt(self) -> None:
        self._selected("gt")

    def test_gt_left(self) -> None:
        self._selected("gtLeft")

    def test_ge(self) -> None:
        self._selected("ge")

    def test_ge_left(self) -> None:
        self._selected("geLeft")


class CharPredicateLiteralEvidenceChecks(unittest.TestCase):
    """Pure evidence-check regressions; synthetic class bytes are never run."""
    maxDiff = None
    source = b"synthetic source bytes for evidence checks only"

    def document(self, case: PredicateLiteralCase) -> dict:
        identity = {"entity": "binding", "unit": "unit-x", "module": "Module.X",
                    "name": "$wcompilerChosen", "ns": "v", "ord": 7}
        formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        var_side: dict = {"var": formal}
        lit_side: dict = {"lit": {"l": "char", "value": str(case.literal)}}
        operands = [lit_side, var_side] if case.literal_first else [var_side, lit_side]
        return {"bindings": [{"kind": "bind", "binds": [{
            "binder": {"id": identity, "reps": ["lifted"]},
            "rhs": {"kind": "closure", "update": "reentrant", "free": [],
                    "type_reps": ["int"],
                    "args": [{"id": formal, "reps": ["word"]}],
                    "body": {"e": "op", "op": {"k": "primop", "name": case.primop},
                             "result_reps": ["int"],
                             "args": operands}},
        }]}]}

    def archive(self, case: PredicateLiteralCase, *, document=None, plan_change=None,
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
            "slots": [{"start": slot, "cat": 2, "type": "long"} for slot in (2, 4)],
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

    def check(self, case: PredicateLiteralCase, **kwargs) -> dict:
        with self.archive(case, **kwargs) as artifact:
            return _check_receipt(self, artifact, self.source, case)

    def test_matrix_fixtures_and_normal_unittest_selectors(self) -> None:
        self.assertEqual(len(CASES), CORPUS_COUNT)
        names = unittest.defaultTestLoader.getTestCaseNames(NativeCharPredicateLiteralPipeline)
        self.assertEqual(names, ["test_eq", "test_eq_left",
                                 "test_ge", "test_ge_left", "test_gt", "test_gt_left",
                                 "test_le", "test_le_left", "test_lt", "test_lt_left",
                                 "test_ne", "test_ne_left"])
        _, _, inputs = _fixture_inputs(self)
        self.assertEqual(len(inputs), 9)
        for case in CASES:
            with self.subTest(case=case.label):
                source = (ROOT / FIXTURE).read_text()
                self.assertEqual(source.count("{-# NOINLINE " + case.worker + " #-}"), 1)
                self.assertIn(case.worker + " :: Char# -> Int#", source)
                self.assertNotIn("expectedOutput", source)
                code = _expected_code(case)
                self.assertEqual(len(code), 28 if case.ordered else 24)
                self.assertEqual(sum(op["op"] == "label" for op in code), 3)
                self.check(case)

    def test_wire_laload_field_and_admission_match_protected_fixture(self) -> None:
        wire = _json((ROOT / "native-hs/plan/fixtures/plan-model/accept-mvp.json").read_bytes())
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
            self.assertEqual([op for op in code if op["op"] == "getfield"], [fields[0]] * 2)
            self.assertEqual([op for op in code if op["op"] in {"laload", "aaload"}],
                             [loads[0]] * 1)
            self.assertEqual(case.gate, wire["admission"]["gate"])

    def test_branch_truth_at_scalar_boundaries(self) -> None:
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
                bank = {2: x}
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
                    elif op["op"] == "ldc_long":
                        value = int(op["value"]) & MASK64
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
                self.assertEqual(actual, _oracle(case, x), (case.label, hex(x)))

    def test_scanner_shape_and_refusals(self) -> None:
        for case in CASES:
            document = self.document(case)
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            self.assertEqual(_eligible_candidates(document), [(identity, case)])
        def var_index(entry):
            args = entry["rhs"]["body"]["args"]
            return next(i for i, arg in enumerate(args) if set(arg) == {"var"})
        for case in CASES:
            refusal_mutations = (
                lambda e: e["rhs"]["body"]["args"][1 - var_index(e)].update(
                    {"lit": {"l": "number", "type": "word", "value": "65"}}),
                lambda e: e["rhs"]["body"]["op"].update(name="ord#"),
                lambda e: e["rhs"]["body"].update(e="app"),
                lambda e: e["rhs"].update(update="updatable"),
                lambda e: e["rhs"].update(free=[e["rhs"]["args"][0]["id"]]),
                lambda e: e["rhs"]["args"][0].update(reps=["int"]),
                lambda e, v=var_index: e["rhs"]["body"]["args"][0]["var"].update(ord=1)
                if set(e["rhs"]["body"]["args"][0]) == {"var"} else e["rhs"]["body"]["args"][1]["var"].update(ord=1),
            )
            for index, mutate in enumerate(refusal_mutations):
                document = _json(json.dumps(self.document(case)).encode())
                mutate(document["bindings"][0]["binds"][0])
                self.assertEqual(_eligible_candidates(document), [], (case.label, index))
        # Non-scalar, surrogate, noncanonical and out-of-range spellings refuse.
        lit_case = next(case for case in CASES if not case.literal_first)
        for digits in ("55296", "56064", "57343", "1114112", "00", "01", "", "-1"):
            document = self.document(lit_case)
            entry = document["bindings"][0]["binds"][0]
            for arg in entry["rhs"]["body"]["args"]:
                if set(arg) == {"lit"}:
                    arg["lit"] = {"l": "char", "value": digits}
            self.assertEqual(_eligible_candidates(document), [], digits)
        # Two formal vars stay in the sibling lane, never here.
        two_var = self.document(lit_case)
        other = {"entity": "binding", "name": "y", "ns": "v", "ord": 1}
        two_var["bindings"][0]["binds"][0]["rhs"]["args"].append({"id": other, "reps": ["word"]})
        two_var["bindings"][0]["binds"][0]["rhs"]["body"]["args"] = [{"var": {"entity": "binding",
            "name": "x", "ns": "v", "ord": 0}}, {"var": other}]
        self.assertEqual(_eligible_candidates(two_var), [])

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
                AssertionError, "different literal shape"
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

    def test_physical_wire_gate_and_layout_mutants_are_refused_even_with_fresh_hashes(self) -> None:
        case = next(case for case in CASES if case.label == "lt")
        changes = (
            lambda p: p["code"][4].update(op="aaload"),
            lambda p: p["code"][2].update(name="r", descriptor="[Ljava/lang/Object;"),
            lambda p: p["code"][11].update(slot=8),
            lambda p: (p["code"][19].update(value="0")),
            lambda p: p["code"][18].update(
                initialized=[0, 1, 2, 4]),
            lambda p: p["code"][1].update(slot=True),
            lambda p: p["code"][3].update(value=0.0),
            lambda p: p["admission"].update(gate="native-plan-v1.1"),
            lambda p: p["slots"].append({"start": 16, "cat": 2, "type": "long"}),
            lambda p: p["limits"].update(max_slots=15),
        )
        for index, change in enumerate(changes):
            with self.subTest(mutant=index), self.assertRaises(AssertionError):
                self.check(case, plan_change=change)

    def test_source_document_plan_and_class_hashes_all_bind_bytes(self) -> None:
        case = CASES[1]
        info = self.check(case)
        self.assertEqual(info["doc_sha256"], _sha(json.dumps(
            self.document(case), sort_keys=True).encode()))
        with self.archive(case) as artifact:
            with zipfile.ZipFile(artifact) as archive:
                plan_bytes = archive.read(PLAN_PATH)
        self.assertEqual(info["plan_sha256"], _sha(plan_bytes))
        with self.assertRaises(AssertionError):
            self.check(case, receipt_change=lambda r: r.update(plan_sha256="0" * 64))
        with self.assertRaises(AssertionError):
            self.check(case, receipt_change=lambda r: r.update(source_sha256="0" * 64))

    def test_rows_are_exact_boolean_lines_with_oracle_spot_checks(self) -> None:
        _, _, inputs = _fixture_inputs(self)
        self.assertEqual(len(inputs), 9)
        rows = []
        for x in inputs:
            for case in CASES:
                rows.append(str(_oracle(case, x)).encode())
        output = LF.join(rows) + LF
        _assert_raw_observations(self, output, inputs, "synthetic oracle")
        bad = output.replace(b"0", b"2", 1)
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, bad, inputs, "rejected")
        with self.assertRaises(AssertionError):
            _assert_raw_observations(self, output[:-1], inputs, "rejected")


if __name__ == "__main__":
    unittest.main()
