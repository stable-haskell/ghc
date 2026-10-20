# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and installed-JAR check for plusInt8# + literal.

Uses the existing Clz driver/adapter execution path, automatic native plan
selection, exact source/JSTG/receipt/class checks, and copied-JAR launches.
Source presence and synthetic checks are not qualification; actual execution
is UNRUN until a compatible installed CLI and admitted resource window exist.
"""
from __future__ import annotations

import copy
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
SPEC = importlib.util.spec_from_file_location("sized_int8_literal_driver_base",
    ROOT / "tests/e2e/test_native_sized_word_arithmetic_literal_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)
reused, runtime, common = base.reused, base.runtime, base.common
shared, canonical, tree_helpers = base.shared, base.canonical, base.tree_helpers
PLAN_PATH, RECEIPT_PATH, DOC_PATH = base.PLAN_PATH, base.RECEIPT_PATH, base.DOC_PATH

FIXTURE = "tests/e2e/fixtures/native-sized-int-arithmetic-literal/int8plusliteral/Main.hs"
WORKER = "rawPlusInt8Lit"
SOURCE_SHA256 = "00de0bd2a1a69f5d266fd5b2fa0bb8df7b65289127b3ea16926e29bbfe4a3501"
GATE = "native-plan-v1.2"
LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}
PROBES = (0, 1, -1, 7, -9, -128, 127, -127, 126, -127, -64, 63, 126, 127)

def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _signed8(value: int) -> int:
    byte = int(value) % 256
    return byte - 256 if byte >= 128 else byte


def _fixture(test):
    path = ROOT / FIXTURE
    test.assertTrue(path.is_file(), f"missing original Int8 literal fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "owned source fixture must stay immutable")
    test.assertEqual(source, (ROOT / "native-hs/plan-sized-int-arithmetic-literal/fixtures/int8plusliteral/Main.hs").read_bytes())
    text = source.decode("utf-8")
    test.assertIn("{-# NOINLINE rawPlusInt8Lit #-}", text)
    test.assertIn("rawPlusInt8Lit :: Int8# -> Int8#", text)
    test.assertIn("rawPlusInt8Lit x = plusInt8# x 1#Int8", text)
    test.assertIn("import GHC.Exts (Int8#, plusInt8#)", text)
    test.assertIn("import GHC.Int (Int8 (I8#))", text)
    test.assertEqual(PROBES, (0, 1, -1, 7, -9, -128, 127, -127, 126, -127, -64, 63, 126, 127))
    return path, source, PROBES


def _check_output(test, case, probes, data):
    rows = data.split(b"\n")
    if len(rows) != len(probes) + 1 or rows[-1] != b"":
        raise ValueError("expected signed Int8 observations plus final LF")
    for i, (row, value) in enumerate(zip(rows[:-1], probes)):
        if re.fullmatch(rb"(?:0|-?[1-9][0-9]*)", row) is None:
            raise ValueError("observation is not canonical signed decimal")
        actual = int(row)
        test.assertGreaterEqual(actual, -128)
        test.assertLessEqual(actual, 127)
        test.assertEqual(actual, _signed8(value + 1), f"Int8 literal bits {i}")
    return rows[:-1]


def _expected_code():
    op = lambda opcode, **fields: {"op": opcode, **fields}
    return [op("label", name="entry", initialized=[0, 1]), op("aload", slot=1), shared._getfield(),
        op("ldc_int", value=0), op("laload"), op("lstore", slot=2), op("lload", slot=2),
        op("ldc_long", value="1"), op("ladd"), op("ldc_int", value=56), op("lshl"),
        op("ldc_int", value=56), op("lshr"), op("lstore", slot=4), op("aload", slot=1),
        shared._getfield(), op("ldc_int", value=0), op("lload", slot=4), op("lastore"),
        op("ldc_int", value=2), op("ireturn")]



def _fixture_worker(test, document, worker):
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
    test.assertTrue(common._same(rhs.get("type_reps"), ["int8"]))
    test.assertEqual(len(rhs.get("args", [])), 1)
    formal = rhs["args"][0]
    test.assertEqual(set(formal), {"id", "reps"})
    test.assertTrue(common._local(formal["id"]))
    test.assertTrue(common._ordinal(formal["id"].get("ord")))
    test.assertTrue(common._same(formal.get("reps"), ["int8"]))
    body = rhs["body"]
    test.assertEqual(set(body), {"e", "op", "args", "result_reps"})
    test.assertEqual(body.get("e"), "op")
    test.assertTrue(common._same(body.get("result_reps"), ["int8"]))
    test.assertTrue(common._same(body.get("op"), {"k": "primop", "name": "plusInt8#"}))
    test.assertTrue(common._same(body.get("args"), [{"var": formal["id"]},
        {"lit": {"l": "number", "type": "int8", "value": "1"}}]))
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
        test.assertTrue(common._same(plan.get("code"), _expected_code()))
        test.assertEqual(sum(row["op"] == "label" for row in plan["code"]), 1)
        test.assertEqual(len(plan["code"]), 21)
        test.assertEqual(plan.get("admission", {}).get("gate"), GATE)
        worker = plan.get("worker")
        test.assertTrue(common._same(worker, {"unit": "main", "module": "Main", "name": WORKER, "ns": "v"}))
        test.assertEqual(set(plan["admission"]), shared.ADMISSION_KEYS)
        test.assertTrue(common._same(plan["admission"].get("worker"), worker))
        for item in (plan, plan["admission"]):
            test.assertEqual(item.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(item.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertTrue(common._same(receipt.get("worker"), worker))
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        selected_entry, formal = _fixture_worker(test, document, worker)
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
                         ("ghc-jvm-link", 2, "ghc-jvm-rts-0.4-draft"))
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
        test.assertTrue(common._same(selected[0].get("arg_reps"), ["int8"]))
        test.assertTrue(common._same(selected[0].get("result_reps"), ["int8"]))
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "method": plan["method"], "entry": entry}


def _synthetic_document(*, extra_formal=False):
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    identity = raw["binder"]["id"]
    identity.update(unit="main", module="Main", name=WORKER, ns="v")
    formal_id = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    formal = {"id": formal_id, "reps": ["int8"]}
    if extra_formal:
        formal["exported"] = True
    rhs = raw["rhs"]
    rhs.update(update="reentrant", ccs="dont-care", free=[], args=[formal], type_reps=["int8"])
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": "plusInt8#"},
                    "args": [{"var": copy.deepcopy(formal_id)},
                             {"lit": {"l": "number", "type": "int8", "value": "1"}}],
                    "result_reps": ["int8"]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    return document


def _synthetic_archive(source, *, arity=1):
    document = _synthetic_document()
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
        "regions": [], "source_meta": {}, "code": _expected_code(),
        "admission": {"worker": copy.deepcopy(worker), "gate": GATE,
                      "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source)}}
    plan_bytes = json.dumps(plan, sort_keys=True, separators=(",", ":")).encode()
    receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker),
        "source_sha256": _sha(source), "plan_sha256": _sha(plan_bytes),
        "emitted_class": method["owner"] + ".class", "class_sha256": _sha(class_bytes)}
    link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
        "unit": "main", "module": "Main", "class": method["owner"],
        "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 7,
                      "arity": arity, "arg_reps": ["int8"], "result_reps": ["int8"]}]}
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


def _bound_driver():
    from types import SimpleNamespace
    case = SimpleNamespace(source_sha256=SOURCE_SHA256)
    scope = dict(base._bound_driver.__globals__, __file__=__file__,
        _fixture=lambda test, _case: _fixture(test),
        _check_output=lambda test, _case, probes, data: _check_output(test, _case, probes, data),
        _check_receipt=lambda test, _case, jar, source: _check_receipt(test, _case, jar, source),
        _family_binding=_family_binding, _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(base._bound_driver.__code__, scope)(case)


class NativeSizedIntArithmeticLiteralPipeline(unittest.TestCase):
    def test_plus_int8_literal(self):
        _bound_driver()(self)


class SizedIntArithmeticLiteralEvidenceChecks(unittest.TestCase):
    """Pure source/oracle controls; the integration method above launches tools."""
    def test_fixture_shape_and_signed_wrap_oracle(self):
        _, source, probes = _fixture(self)
        self.assertEqual(len(probes), 14)
        self.assertEqual(_sha(source), _sha((ROOT / FIXTURE).read_bytes()))
        expected = [_signed8(value + 1) for value in probes]
        data = b"".join(f"{value}\n".encode("ascii") for value in expected)
        self.assertEqual(len(_check_output(self, None, probes, data)), len(probes))
        self.assertEqual([_signed8(value + 1) for value in (-129, -128, -1, 0, 126, 127, 128, 255, 256)],
                         [-128, -127, 0, 1, 127, -128, -127, 0, 1])
        for malformed in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"), b"-0\n" + data.split(b"\n", 1)[1]):
            with self.assertRaises((AssertionError, ValueError)):
                _check_output(self, None, probes, malformed)

    def test_exact_plan_shape_and_gate_boundary(self):
        code = _expected_code()
        self.assertEqual(len(code), 21)
        self.assertEqual([row["op"] for row in code].count("ladd"), 1)
        self.assertEqual(code[9:14], [
            {"op": "ldc_int", "value": 56}, {"op": "lshl"},
            {"op": "ldc_int", "value": 56}, {"op": "lshr"}, {"op": "lstore", "slot": 4}])
        self.assertEqual(GATE, "native-plan-v1.2")
        self.assertLessEqual(len(code), LIMITS["max_instructions"])

    def test_formal_schema_rejects_extra_keys(self):
        document = _synthetic_document()
        worker = {"unit": "main", "module": "Main", "name": WORKER, "ns": "v"}
        selected, formal = _fixture_worker(self, document, worker)
        self.assertEqual(set(formal), {"id", "reps"})
        mutant = _synthetic_document(extra_formal=True)
        with self.assertRaises(AssertionError):
            _fixture_worker(self, mutant, worker)

    def test_link_arity_requires_json_integer_not_boolean(self):
        source = (ROOT / FIXTURE).read_bytes()
        result = _check_receipt(self, None, _synthetic_archive(source, arity=1), source)
        self.assertEqual(result["worker"]["name"], WORKER)
        # Rebuild every bound document/plan/receipt/class hash around the
        # malformed link value; rejection must come from exact JSON typing.
        with self.assertRaises(AssertionError):
            _check_receipt(self, None, _synthetic_archive(source, arity=True), source)

    def test_bound_driver_reuses_original_runtime_code(self):
        driver = _bound_driver()
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        for name in ("_run_compiler", "_run_native_oracle", "_limited"):
            self.assertIs(getattr(driver.__globals__["common"], name), getattr(common, name))
        self.assertEqual(driver.__globals__["_fixture"].__name__, "_fixture_case")


if __name__ == "__main__":
    unittest.main()
