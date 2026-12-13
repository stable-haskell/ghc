# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and installed-JAR checks for Int8/Int16 literals.

Uses the existing Clz driver/adapter execution path, automatic native plan
selection, exact source/JSTG/receipt/class checks, and copied-JAR launches.
Source presence and synthetic checks are not qualification; actual execution
is UNRUN until a compatible installed CLI and admitted resource window exist.
"""
from __future__ import annotations

import copy
from dataclasses import dataclass
import hashlib
import io
import json
import importlib.util
import re
import sys
import types
import zipfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("sized_int_literal_driver_base",
    ROOT / "tests/e2e/test_native_sized_word_arithmetic_literal_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)
reused, runtime, common = base.reused, base.runtime, base.common
shared, canonical, tree_helpers = base.shared, base.canonical, base.tree_helpers
PLAN_PATH, RECEIPT_PATH, DOC_PATH = base.PLAN_PATH, base.RECEIPT_PATH, base.DOC_PATH

GATE = "native-plan-v1.2"
LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}
PROBES_8 = (0, 1, -1, 7, -9, -128, 127, -127, 126, -127, -64, 63, 126, 127)
PROBES_16 = (0, 1, -1, 7, -9, -32768, 32767, -32767, 32766, -16384, 16383, 16384, 2048, -2048)
PROBES_32 = (0, 1, -1, 7, -9, -2147483648, 2147483647, -2147483647, 2147483646,
             -1073741824, 1073741823, 1073741824, 2147483646, -2147483646)


@dataclass(frozen=True)
class LiteralCase:
    label: str
    worker: str
    primitive: str
    fixture: str
    source_sha256: str
    rep: str
    width: int
    literal: int
    literal_first: bool = False


CASES = (
    LiteralCase("PlusInt8Literal", "rawPlusInt8Lit", "plusInt8#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int8plusliteral/Main.hs",
        "00de0bd2a1a69f5d266fd5b2fa0bb8df7b65289127b3ea16926e29bbfe4a3501", "int8", 8, 1),
    LiteralCase("SubInt8Literal", "rawSubInt8Lit", "subInt8#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int8subliteral/Main.hs",
        "bf3b45d7107a88247d81e5c760458b8cbf22e80620814a300e97635f34d9c1a8", "int8", 8, 1),
    LiteralCase("SubInt8LiteralRev", "rawSubInt8LitR", "subInt8#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int8subliteral-rev/Main.hs",
        "d9f8dd783f4c35dbfaf44b68ea70956d8c9fafbaa5752b460c0fceec48e7ea44", "int8", 8, 1, True),
    LiteralCase("TimesInt8Literal", "rawTimesInt8Lit", "timesInt8#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int8timesliteral/Main.hs",
        "407cfe50989cb0f35ad1a2749111a8720c36b543fa0367df2a23d3952a43b7ff", "int8", 8, 3),
    LiteralCase("PlusInt16Literal", "rawPlusInt16Lit", "plusInt16#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int16plusliteral/Main.hs", "b825f946778f8a2457509f02f1a5caffdbf5b426a2bb412026aa87004a005b27", "int16", 16, 1),
    LiteralCase("SubInt16Literal", "rawSubInt16Lit", "subInt16#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int16subliteral/Main.hs", "67a8d98edf108348ba7f7c0f313dfe154cca1cafd04f31410e582770514fe797", "int16", 16, 1),
    LiteralCase("SubInt16LiteralRev", "rawSubInt16LitR", "subInt16#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int16subliteral-rev/Main.hs", "e7e4ef69a711fbf30a381ebceb97599692f92417a4c767b218f99abe4ebbae03", "int16", 16, 1, True),
    LiteralCase("TimesInt16Literal", "rawTimesInt16Lit", "timesInt16#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int16timesliteral/Main.hs", "c164ba68a11981f31797adf63824c50b1ece2d286789f50c5e8de40eb012d37b", "int16", 16, 3),
    LiteralCase("PlusInt32Literal", "rawPlusInt32Lit", "plusInt32#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int32plusliteral/Main.hs", "982074c77b78d19385793c8af04516683c78217f93cc160f5781293118366d21", "int32", 32, -1),
    LiteralCase("SubInt32Literal", "rawSubInt32Lit", "subInt32#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int32subliteral/Main.hs", "ada8147932bd4adf2b64466887ce9a7e31f7b746d8e830607fe3a545ffe695ca", "int32", 32, 1),
    LiteralCase("SubInt32LiteralRev", "rawSubInt32LitR", "subInt32#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int32subliteral-rev/Main.hs", "d9b7f5ca4b6e3057068625ffbe1fdd49dd2b9ac8fae6c8f1f03653f11b934d90", "int32", 32, 1, True),
    LiteralCase("TimesInt32Literal", "rawTimesInt32Lit", "timesInt32#",
        "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int32timesliteral/Main.hs", "b4bdc49e71710b7d938c573cc21e354e18440bcb5c122baa96cc2f28f39ea83c", "int32", 32, 3),
)

def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _signed(value: int, width: int) -> int:
    modulus = 1 << width
    bits = int(value) % modulus
    return bits - modulus if bits >= modulus // 2 else bits


def _fixture(test, case):
    path = ROOT / case.fixture
    native_path = ROOT / "native-hs/plan/fixtures/plan-sized-int-arithmetic-literal" / Path(case.fixture).parent.name / "Main.hs"
    test.assertTrue(path.is_file(), f"missing original sized Int literal fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "owned source fixture must stay immutable")
    test.assertEqual(source, native_path.read_bytes())
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE " + case.worker + " #-}"), 1)
    raw, suffix = {8: ("Int8#", "Int8"), 16: ("Int16#", "Int16"), 32: ("Int32#", "Int32")}[case.width]
    test.assertIn(f"{case.worker} :: {raw} -> {raw}", text)
    literal = f"{case.literal}#{suffix}"
    expression = f"{literal} x" if case.literal_first else (f"x ({literal})" if case.literal < 0 else f"x {literal}")
    test.assertIn(f"{case.worker} x = {case.primitive} {expression}", text)
    test.assertIn(f"import GHC.Exts ({raw}, {case.primitive})", text)
    wrapper = {8: "Int8 (I8#)", 16: "Int16 (I16#)", 32: "Int32 (I32#)"}[case.width]
    test.assertIn(f"import GHC.Int ({wrapper})", text)
    return path, source, {8: PROBES_8, 16: PROBES_16, 32: PROBES_32}[case.width]


def _apply_case(case, value):
    left, right = ((case.literal, int(value)) if case.literal_first else (int(value), case.literal))
    raw = {"plusInt8#": lambda: left + right, "subInt8#": lambda: left - right,
           "timesInt8#": lambda: left * right, "plusInt16#": lambda: left + right,
           "subInt16#": lambda: left - right, "timesInt16#": lambda: left * right,
           "plusInt32#": lambda: left + right, "subInt32#": lambda: left - right,
           "timesInt32#": lambda: left * right}[case.primitive]()
    return _signed(raw, case.width)


def _check_output(test, case, probes, data):
    rows = data.split(b"\n")
    if len(rows) != len(probes) + 1 or rows[-1] != b"":
        raise ValueError("expected signed Int observations plus final LF")
    for i, (row, value) in enumerate(zip(rows[:-1], probes)):
        if re.fullmatch(rb"(?:0|-?[1-9][0-9]*)", row) is None:
            raise ValueError("observation is not canonical signed decimal")
        actual = int(row)
        test.assertGreaterEqual(actual, -(1 << (case.width - 1)))
        test.assertLessEqual(actual, (1 << (case.width - 1)) - 1)
        test.assertEqual(actual, _apply_case(case, value), f"{case.primitive} literal bits {i}")
    return rows[:-1]


def _expected_code(case):
    op = lambda opcode, **fields: {"op": opcode, **fields}
    operands = ([op("ldc_long", value=str(case.literal)), op("lload", slot=2)]
                if case.literal_first else [op("lload", slot=2), op("ldc_long", value=str(case.literal))])
    opcode = {"plusInt8#": "ladd", "subInt8#": "lsub", "timesInt8#": "lmul",
              "plusInt16#": "ladd", "subInt16#": "lsub", "timesInt16#": "lmul",
              "plusInt32#": "ladd", "subInt32#": "lsub", "timesInt32#": "lmul"}[case.primitive]
    return [op("label", name="entry", initialized=[0, 1]), op("aload", slot=1), shared._getfield(),
        op("ldc_int", value=0), op("laload"), op("lstore", slot=2)] + operands + [op(opcode),
        op("ldc_int", value=64-case.width), op("lshl"), op("ldc_int", value=64-case.width), op("lshr"), op("lstore", slot=4),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=4), op("lastore"),
        op("ldc_int", value=2), op("ireturn")]



def _fixture_worker(test, document, worker, case):
    entries = [e for e in tree_helpers._top_entries(document) if
        all(common._same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
    test.assertEqual(len(entries), 1)
    selected = entries[0]
    identity = selected["binder"]["id"]
    test.assertTrue(common._identity(identity))
    test.assertTrue(common._same(selected["binder"].get("reps"), ["lifted"]))
    rhs = selected["rhs"]
    test.assertEqual(set(rhs), {"kind", "update", "ccs", "free", "args", "body", "type_reps"})
    test.assertEqual(rhs.get("kind"), "closure")
    test.assertEqual(rhs.get("update"), "reentrant")
    test.assertEqual(rhs.get("free"), [])
    test.assertIn(rhs.get("ccs"), ("current", "dont-care"))
    test.assertTrue(common._same(rhs.get("type_reps"), [case.rep]))
    test.assertEqual(len(rhs.get("args", [])), 1)
    formal = rhs["args"][0]
    test.assertEqual(set(formal), {"id", "reps"})
    test.assertTrue(common._local(formal["id"]))
    test.assertTrue(common._ordinal(formal["id"].get("ord")))
    test.assertTrue(common._same(formal.get("reps"), [case.rep]))
    body = rhs["body"]
    test.assertEqual(set(body), {"e", "op", "args", "result_reps"})
    test.assertEqual(body.get("e"), "op")
    test.assertTrue(common._same(body.get("result_reps"), [case.rep]))
    test.assertTrue(common._same(body.get("op"), {"k": "primop", "name": case.primitive}))
    literal = {"lit": {"l": "number", "type": case.rep, "value": str(case.literal)}}
    expected_args = ([literal, {"var": formal["id"]}] if case.literal_first
                     else [{"var": formal["id"]}, literal])
    test.assertTrue(common._same(body.get("args"), expected_args))
    test.assertNotIn("dead_end", rhs)
    return selected, formal


def _check_receipt(test, case, jar, source):
    import zipfile
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1)
        plan_bytes, receipt_bytes, doc_bytes = (archive.read(p) for p in (PLAN_PATH, RECEIPT_PATH, DOC_PATH))
        plan, receipt = common._json(plan_bytes), common._json(receipt_bytes)
        document = canonical.parse(doc_bytes)
        test.assertEqual(canonical.render(document), doc_bytes)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method.get("owner"), "hs/main/Main")
        test.assertRegex(method.get("name", ""), r"^b(?:0|[1-9][0-9]*)$")
        test.assertTrue(common._same(plan.get("limits"), LIMITS))
        test.assertTrue(common._same(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
        test.assertTrue(common._same(plan.get("slots"), [{"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code(case)))
        test.assertEqual(sum(row["op"] == "label" for row in plan["code"]), 1)
        test.assertEqual(len(plan["code"]), 21)
        test.assertEqual(plan.get("admission", {}).get("gate"), GATE)
        worker = plan.get("worker")
        test.assertTrue(common._same(worker, {"unit": "main", "module": "Main", "name": case.worker, "ns": "v"}))
        test.assertEqual(set(plan["admission"]), shared.ADMISSION_KEYS)
        test.assertTrue(common._same(plan["admission"].get("worker"), worker))
        for item in (plan, plan["admission"]):
            test.assertEqual(item.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(item.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertTrue(common._same(receipt.get("worker"), worker))
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        selected_entry, formal = _fixture_worker(test, document, worker, case)
        identity = selected_entry["binder"]["id"]
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        test.assertEqual(names.count("ghcjvm/rts/JarMain.class"), 1)
        manifest = archive.read("META-INF/MANIFEST.MF")
        test.assertIn(b"Main-Class: ghcjvm.rts.JarMain\r\n", manifest)
        emitted = receipt.get("emitted_class")
        test.assertEqual(emitted, method["owner"] + ".class")
        test.assertEqual(names.count(emitted), 1)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        link_path = method["owner"] + ".link.json"
        test.assertEqual(names.count(link_path), 1)
        link = common._json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")),
                         ("main", "Main", method["owner"]))
        selected = [b for b in link.get("bindings", []) if isinstance(b, dict) and
            all(common._same(b.get("id", {}).get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(selected), 1)
        test.assertTrue(common._same(selected[0].get("id"), identity))
        test.assertEqual(selected[0].get("kind"), "function")
        test.assertIs(type(selected[0].get("arity")), int)
        test.assertEqual(selected[0].get("arity"), 1)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertTrue(common._same(selected[0].get("arg_reps"), [case.rep]))
        test.assertTrue(common._same(selected[0].get("result_reps"), [case.rep]))
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "method": plan["method"], "entry": entry}


def _synthetic_document(case, *, extra_formal=False):
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    identity = raw["binder"]["id"]
    identity.update(unit="main", module="Main", name=case.worker, ns="v")
    formal_id = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    formal = {"id": formal_id, "reps": [case.rep]}
    if extra_formal:
        formal["exported"] = True
    rhs = raw["rhs"]
    rhs.update(update="reentrant", ccs="dont-care", free=[], args=[formal], type_reps=[case.rep])
    literal = {"lit": {"l": "number", "type": case.rep, "value": str(case.literal)}}
    body_args = ([literal, {"var": copy.deepcopy(formal_id)}] if case.literal_first
                 else [{"var": copy.deepcopy(formal_id)}, literal])
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                    "args": body_args, "result_reps": [case.rep]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    return document


def _synthetic_archive(source, case, *, arity=1):
    document = _synthetic_document(case)
    doc_bytes = canonical.render(document)
    identity = document["bindings"][0]["binds"][0]["binder"]["id"]
    worker = {key: identity[key] for key in shared.WORKER_KEYS}
    class_bytes = b"\xca\xfe\xba\xbe synthetic bytes; never loaded"
    method = {"owner": "hs/main/Main", "name": "b7"}
    plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1",
        "descriptor": "(Lghcjvm/rts/Fiber;)I", "worker": worker, "method": method,
        "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source), "limits": dict(LIMITS),
        "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                     {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
        "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
        "regions": [], "source_meta": {}, "code": _expected_code(case),
        "admission": {"worker": copy.deepcopy(worker), "gate": GATE,
                      "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source)}}
    plan_bytes = json.dumps(plan, sort_keys=True, separators=(",", ":")).encode()
    receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker),
        "source_sha256": _sha(source), "plan_sha256": _sha(plan_bytes),
        "emitted_class": method["owner"] + ".class", "class_sha256": _sha(class_bytes)}
    link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
        "unit": "main", "module": "Main", "class": method["owner"],
        "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 7,
                      "arity": arity, "arg_reps": [case.rep], "result_reps": [case.rep]}]}
    values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
        method["owner"] + ".class": class_bytes,
        method["owner"] + ".link.json": json.dumps(link, separators=(",", ":")).encode(),
        tree_helpers.ENTRY_PATH: canonical.render(tree_helpers.EXPECTED_ENTRY),
        "ghcjvm/rts/JarMain.class": b"synthetic launcher",
        "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
    jar = io.BytesIO()
    with zipfile.ZipFile(jar, "w") as archive:
        for path, payload in values.items():
            archive.writestr(path, payload)
    jar.seek(0)
    return jar


REUSED_FILES = base.REUSED_FILES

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
    scope = dict(base._bound_driver.__globals__, __file__=__file__,
        _fixture=lambda test, bound_case: _fixture(test, bound_case),
        _check_output=lambda test, _case, probes, data: _check_output(test, _case, probes, data),
        _check_receipt=lambda test, _case, jar, source: _check_receipt(test, _case, jar, source),
        _family_binding=_family_binding, _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(base._bound_driver.__code__, scope)(case)


class NativeSizedIntArithmeticLiteralPipeline(unittest.TestCase):
    def test_plus_int8_literal(self):
        _bound_driver(CASES[0])(self)

    def test_sub_int8_literal(self):
        _bound_driver(CASES[1])(self)

    def test_sub_int8_literal_reverse(self):
        _bound_driver(CASES[2])(self)

    def test_times_int8_literal(self):
        _bound_driver(CASES[3])(self)

    def test_plus_int16_literal(self):
        _bound_driver(CASES[4])(self)

    def test_sub_int16_literal(self):
        _bound_driver(CASES[5])(self)

    def test_sub_int16_literal_reverse(self):
        _bound_driver(CASES[6])(self)

    def test_times_int16_literal(self):
        _bound_driver(CASES[7])(self)

    def test_plus_int32_negative_literal(self):
        _bound_driver(CASES[8])(self)

    def test_sub_int32_literal(self):
        _bound_driver(CASES[9])(self)

    def test_sub_int32_literal_reverse(self):
        _bound_driver(CASES[10])(self)

    def test_times_int32_literal(self):
        _bound_driver(CASES[11])(self)


class SizedIntArithmeticLiteralEvidenceChecks(unittest.TestCase):
    """Pure source/oracle controls; integration methods above launch tools."""
    def test_fixture_shape_and_signed_wrap_oracles(self):
        for case in CASES:
            with self.subTest(case=case.label):
                _, source, probes = _fixture(self, case)
                self.assertEqual(len(probes), 14)
                expected = [_apply_case(case, value) for value in probes]
                data = b"".join(f"{value}\n".encode("ascii") for value in expected)
                self.assertEqual(len(_check_output(self, case, probes, data)), len(probes))
                for malformed in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                                  b"-0\n" + data.split(b"\n", 1)[1]):
                    with self.assertRaises((AssertionError, ValueError)):
                        _check_output(self, case, probes, malformed)
        plus = CASES[0]
        self.assertEqual([_apply_case(plus, x) for x in (-129, -128, -1, 0, 126, 127, 128, 255, 256)],
                         [-128, -127, 0, 1, 127, -128, -127, 0, 1])
        sub, reverse, times = CASES[1:4]
        self.assertEqual([_apply_case(sub, x) for x in (-128, 0, 127)], [127, -1, 126])
        self.assertEqual([_apply_case(reverse, x) for x in (-128, 0, 127)], [-127, 1, -126])
        self.assertEqual([_apply_case(times, x) for x in (-128, -1, 42, 127)], [-128, -3, 126, 125])
        sub16, reverse16, times16 = CASES[5:8]
        self.assertEqual([_apply_case(sub16, x) for x in (-32768, 0, 32767)], [32767, -1, 32766])
        self.assertEqual([_apply_case(reverse16, x) for x in (-32768, 0, 32767)], [-32767, 1, -32766])
        self.assertEqual([_apply_case(times16, x) for x in (-32768, -1, 10923, 32767)], [-32768, -3, -32767, 32765])
        plus32, sub32, reverse32, times32 = CASES[8:]
        self.assertEqual([_apply_case(plus32, x) for x in (-2147483648, -1, 0, 2147483647)],
                         [2147483647, -2, -1, 2147483646])
        self.assertEqual([_apply_case(sub32, x) for x in (-2147483648, 0, 2147483647)],
                         [2147483647, -1, 2147483646])
        self.assertEqual([_apply_case(reverse32, x) for x in (-2147483648, 0, 2147483647)],
                         [-2147483647, 1, -2147483646])
        self.assertEqual([_apply_case(times32, x) for x in (-2147483648, -1, 715827883, 2147483647)],
                         [-2147483648, -3, -2147483647, 2147483645])

    def test_exact_plan_shapes_v12_gate_and_literal_order(self):
        for case in CASES:
            with self.subTest(case=case.label):
                code = _expected_code(case)
                self.assertEqual(len(code), 21)
                self.assertEqual(code[6:9], ([{"op": "ldc_long", "value": str(case.literal)}, {"op": "lload", "slot": 2},
                    {"op": {"plusInt8#": "ladd", "subInt8#": "lsub", "timesInt8#": "lmul",
                            "plusInt16#": "ladd", "subInt16#": "lsub", "timesInt16#": "lmul",
                            "plusInt32#": "ladd", "subInt32#": "lsub", "timesInt32#": "lmul"}[case.primitive]}]
                    if case.literal_first else [{"op": "lload", "slot": 2}, {"op": "ldc_long", "value": str(case.literal)},
                    {"op": {"plusInt8#": "ladd", "subInt8#": "lsub", "timesInt8#": "lmul",
                            "plusInt16#": "ladd", "subInt16#": "lsub", "timesInt16#": "lmul",
                            "plusInt32#": "ladd", "subInt32#": "lsub", "timesInt32#": "lmul"}[case.primitive]}]))
                shift = 64 - case.width
                self.assertEqual(code[9:14], [{"op": "ldc_int", "value": shift}, {"op": "lshl"},
                    {"op": "ldc_int", "value": shift}, {"op": "lshr"}, {"op": "lstore", "slot": 4}])
                self.assertLessEqual(len(code), LIMITS["max_instructions"])
        self.assertEqual(GATE, "native-plan-v1.2")

    def test_formal_schema_rejects_extra_keys(self):
        case = CASES[0]
        document = _synthetic_document(case)
        worker = {"unit": "main", "module": "Main", "name": case.worker, "ns": "v"}
        selected, formal = _fixture_worker(self, document, worker, case)
        self.assertEqual(set(formal), {"id", "reps"})
        mutant = _synthetic_document(case, extra_formal=True)
        with self.assertRaises(AssertionError):
            _fixture_worker(self, mutant, worker, case)

    def test_link_arity_requires_json_integer_not_boolean(self):
        for case in CASES:
            source = (ROOT / case.fixture).read_bytes()
            result = _check_receipt(self, case, _synthetic_archive(source, case, arity=1), source)
            self.assertEqual(result["worker"]["name"], case.worker)
        case = CASES[0]
        source = (ROOT / case.fixture).read_bytes()
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, _synthetic_archive(source, case, arity=True), source)

    def test_bound_driver_reuses_original_runtime_code(self):
        driver = _bound_driver(CASES[0])
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        for name in ("_run_compiler", "_run_native_oracle", "_limited"):
            self.assertIs(getattr(driver.__globals__["common"], name), getattr(common, name))
        self.assertEqual(driver.__globals__["_fixture"].__name__, "_fixture_case")


if __name__ == "__main__":
    unittest.main()
